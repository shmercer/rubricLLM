"""Run the installed-backend tests with Linux socket creation blocked."""

import base64
import errno
import gzip
import hashlib
import json
import os
import runpy
import shutil
import signal
import socket
import subprocess
import sys
import time
from ctypes import CDLL, Structure, byref, c_char_p, c_int, c_uint, c_uint32, c_uint64, c_void_p
from datetime import UTC, datetime, timedelta
from pathlib import Path


def block_sockets(*, allow_unix=False):
    # libseccomp enables no_new_privs and loads an inherited filter without
    # needing root, a user namespace or changes to the runner's policy.
    lib = CDLL("libseccomp.so.2")
    lib.seccomp_init.argtypes = [c_uint32]
    lib.seccomp_init.restype = c_void_p
    lib.seccomp_syscall_resolve_name.argtypes = [c_char_p]
    lib.seccomp_rule_add_array.argtypes = [c_void_p, c_uint32, c_int, c_uint, c_void_p]
    lib.seccomp_load.argtypes = [c_void_p]
    lib.seccomp_release.argtypes = [c_void_p]
    lib.seccomp_release.restype = None

    SCMP_ACT_ALLOW = 0x7FFF0000
    SCMP_ACT_ERRNO = 0x00050000
    policy = lib.seccomp_init(SCMP_ACT_ALLOW)
    if not policy:
        raise SystemExit("Could not initialize Linux network isolation.")
    try:
        class ArgCompare(Structure):
            _fields_ = [("arg", c_uint), ("op", c_int),
                        ("datum_a", c_uint64), ("datum_b", c_uint64)]

        # Keep local subprocess IPC. Gemini's installed SDK fixture also
        # needs AF_UNIX sockets. Continue blocking other socket families.
        for name in (b"socket", b"io_uring_setup", b"socketcall"):
            number = lib.seccomp_syscall_resolve_name(name)
            guard = ArgCompare(0, 1, socket.AF_UNIX, 0) if allow_unix and name == b"socket" else None
            if number == -1 or lib.seccomp_rule_add_array(
                policy, SCMP_ACT_ERRNO | errno.EPERM, number,
                int(guard is not None), byref(guard) if guard is not None else None
            ):
                raise SystemExit(f"Could not block {name.decode()} for offline tests.")
        if lib.seccomp_load(policy):
            raise SystemExit("Could not activate Linux network isolation.")
    finally:
        lib.seccomp_release(policy)

    for family in (socket.AF_INET, socket.AF_INET6):
        try:
            with socket.socket(family):
                raise SystemExit("An IP socket opened during the offline check.")
        except OSError as exc:
            if exc.errno != errno.EPERM:
                raise
    print("Linux socket isolation verified.", flush=True)


def check_saved_batch_audit(scripts, home, console, wheel, fixture_source):
    pin = verify_scoped_wheel(scripts, wheel, "named_batch_audit_backend")
    git = ["git", "--no-replace-objects", "-C", fixture_source]
    tree = subprocess.check_output([*git, "rev-parse", "HEAD^{tree}"], text=True).strip()
    if tree != pin["tree"]:
        raise SystemExit("The saved Batch fixture checkout does not match the reviewed tree.")
    fixture = home / "openai_batch_fixture.py"
    fixture.write_bytes(subprocess.check_output([
        *git, "show", f"{tree}:scripts/openai_batch_fixture.py",
    ]))
    # The original #39 sources and archive are unchanged at the audit pin.
    original = f"{tree}:examples/study-native"
    study = home / "original-study"
    sources = ["responses_demo.csv", "rubric_12_traits.yaml"]
    for condition in ("all_12_score_only", "all_12_score_explanation"):
        sources.extend((f"configs/gpt_6_luna__{condition}.yaml", f"prompts/{condition}.txt"))
    for name in sources:
        target = study / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(subprocess.check_output([
            *git, "show", f"{original}/sources/rubric/{name}",
        ]))
    (study / "native-previews.jsonl.gz.base64").write_bytes(subprocess.check_output([
        *git, "show", f"{original}/native-previews.jsonl.gz.base64",
    ]))
    subprocess.run([
        "Rscript", "--vanilla", scripts / "check-saved-batch-audit.R", console, sys.executable,
        fixture, home, study, scripts / "check-study-ledger.R",
    ], check=True)
    check_saved_gemini_audit(scripts, home, console, git, tree)
    check_saved_anthropic_audit(scripts, home, console, git, tree)


def check_saved_gemini_audit(scripts, home, console, git, tree):
    fixture = home / "gemini_batch_fixture.py"
    fixture.write_bytes(subprocess.check_output([
        *git, "show", f"{tree}:scripts/gemini_batch_fixture.py",
    ]))
    helpers = runpy.run_path(str(fixture))
    case = home / "gemini-batch-grouped-full"
    config = helpers["write_case"](case)
    spec = json.loads(config.read_text(encoding="utf-8"))
    spec["model"] = "gemini-3.8-flash"
    spec["prompt"].update(
        structured_output="native",
        native_mechanism="gemini.generate_content.response_json_schema",
    )
    config.write_text(json.dumps(spec), encoding="utf-8")
    service = helpers["Service"](case)
    service.set("model", f"models/{spec['model']}")
    store = case / "store"

    def cli(*args, synthetic_transport=False, expected=0):
        command = [console]
        if synthetic_transport:
            command = [sys.executable, "-IB", fixture, "cli", case, console]
        reply = subprocess.run(
            [*command, *args, "--run", "001", "--store", store, "--json"],
            text=True, capture_output=True, timeout=60,
        )
        if reply.returncode != expected:
            raise SystemExit(f"{args} returned {reply.returncode}: {reply.stdout}\n{reply.stderr}")
        return json.loads(reply.stdout)

    cli("batch", "prepare", "--enable-remote", "--config", config)
    submitted = cli("batch", "submit", synthetic_transport=True)
    cli("batch", "status", "--refresh", synthetic_transport=True)
    cli("batch", "collect", "--max-result-rows", "1", synthetic_transport=True, expected=3)
    partial = cli("results", "provenance")["data"]
    cli("batch", "resume", synthetic_transport=True)
    final = cli("results", "provenance")["data"]
    assert service.calls().count("create") == 1
    receipt = case / "submitted.json"
    receipt.write_text(json.dumps(submitted), encoding="utf-8")
    subprocess.run([
        "Rscript", "--vanilla", scripts / "check-saved-gemini-batch-audit.R",
        console, receipt, partial["manifest_path"], final["manifest_path"],
    ], check=True)


def check_saved_anthropic_audit(scripts, home, console, git, tree):
    fixture = home / "anthropic_batch_fixture.py"
    fixture.write_bytes(subprocess.check_output([
        *git, "show", f"{tree}:scripts/anthropic_batch_fixture.py",
    ]))
    helpers = runpy.run_path(str(fixture))
    case = home / "anthropic-batch-grouped-full"
    config = helpers["write_case"](case, capture="full")
    service = helpers["Service"](case / "service.sqlite")
    service.set("first_result", "errored")
    store = case / "store"

    def cli(*args, synthetic_transport=False, expected=0):
        command = [console]
        if synthetic_transport:
            command = [sys.executable, "-IB", fixture, "cli", case, console]
        reply = subprocess.run(
            [*command, *args, "--run", "001", "--store", store, "--json"],
            text=True, capture_output=True, timeout=60,
        )
        if reply.returncode != expected:
            raise SystemExit(f"{args} returned {reply.returncode}: {reply.stdout}\n{reply.stderr}")
        return json.loads(reply.stdout)

    cli("batch", "prepare", "--config", config)
    submitted = cli("batch", "submit", synthetic_transport=True)
    cli("batch", "status", "--refresh", synthetic_transport=True)
    cli("batch", "collect", "--max-result-rows", "1", synthetic_transport=True, expected=3)
    partial = cli("results", "provenance")["data"]
    cli("batch", "resume", synthetic_transport=True)
    final = cli("results", "provenance")["data"]
    assert sum(method == "POST" for method, _ in service.events()) == 1
    receipt = case / "submitted.json"
    receipt.write_text(json.dumps(submitted), encoding="utf-8")
    subprocess.run([
        "Rscript", "--vanilla", scripts / "check-saved-anthropic-batch-audit.R",
        console, receipt, partial["manifest_path"], final["manifest_path"],
    ], check=True)


def verify_scoped_wheel(scripts, wheel, pin_name):
    pin = json.loads((scripts.parent / "inst/compatibility.json").read_text())[
        pin_name
    ]
    verify_wheel = runpy.run_path(str(scripts / "check-scoring-contract.py"))["verify_wheel"]
    verify_wheel(wheel, pin, check_console=True)
    return pin


def check_responses_batch_preview(scripts, console, wheel, home, checkout, pin_name, model):
    pin = verify_scoped_wheel(scripts, wheel, pin_name)
    git = ["git", "-C", checkout]
    tree = subprocess.check_output([*git, "rev-parse", f"{pin['commit']}^{{tree}}"], text=True).strip()
    if tree != pin["tree"]:
        raise SystemExit(f"The {model} preview fixture checkout does not match the pinned tree.")
    study = home / "original-study"
    for name in ("responses_demo.csv", "rubric_12_traits.yaml", "prompts/all_12_score_explanation.txt"):
        relative = f"sources/rubric/{name}"
        target = study / relative
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(subprocess.check_output([
            *git, "show", f"{pin['commit']}:examples/study-native/{relative}",
        ]))
    subprocess.run([
        "Rscript", "--vanilla", scripts / "check-responses-batch-preview.R", console, study, model,
    ], check=True)


def direct_batch_collect_console(console, fixture, case):
    """Expose the existing SDK fixture to R only for the collect invocation."""
    wrapper = case / "collect-console"
    wrapper.write_text(
        f"#!{sys.executable} -IB\n"
        "import os, runpy, sys, time\n"
        "args = sys.argv[1:]\n"
        "assert 'synthetic-batch-key' not in ' '.join(args)\n"
        f"console = {str(console)!r}\n"
        "if args == ['--version'] or args == ['batch', 'collect', '--help']:\n"
        "    os.execv(console, [console, *args])\n"
        "assert args[:2] == ['batch', 'collect']\n"
        # Exercise real R subprocess headroom for startup beyond the backend's wait.
        "if '--wait-seconds' in args: time.sleep(5)\n"
        "os.environ['JUDGMENTLLM_TEST_OPENAI_STUDY'] = '1'\n"
        f"sys.argv = [{str(fixture)!r}, 'cli', {str(case)!r}, console, *args]\n"
        f"runpy.run_path({str(fixture)!r}, run_name='__main__')\n",
        encoding="utf-8",
    )
    wrapper.chmod(0o700)
    return wrapper


def installed_named_audit_console():
    console = os.environ.get("RUBRICLLM_TEST_NAMED_AUDIT_CONSOLE")
    if not console or not Path(console).is_absolute() or not os.access(console, os.X_OK):
        raise SystemExit("Set RUBRICLLM_TEST_NAMED_AUDIT_CONSOLE to the reviewed named audit console.")
    return console


def check_openai_direct_batch(scripts, console, wheel, home, checkout, *, collect_only=False):
    pin = verify_scoped_wheel(scripts, wheel, "openai_direct_batch_backend")
    audit_console = installed_named_audit_console()
    git = ["git", "--no-replace-objects", "-C", checkout]
    tree = subprocess.check_output([*git, "rev-parse", f"{pin['commit']}^{{tree}}"], text=True).strip()
    if tree != pin["tree"]:
        raise SystemExit("The direct Responses Batch fixture checkout does not match the pinned tree.")
    fixture = home / "openai_batch_fixture.py"
    fixture.write_bytes(subprocess.check_output([
        *git, "show", f"{pin['commit']}:scripts/openai_batch_fixture.py",
    ]))
    study = home / "original-study"
    for name in ("responses_demo.csv", "rubric_12_traits.yaml", "prompts/all_12_score_explanation.txt",
                 "prompts/one_trait_score_explanation.txt"):
        target = study / "sources" / "rubric" / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(subprocess.check_output([
            *git, "show", f"{pin['commit']}:examples/study-native/sources/rubric/{name}",
        ]))
    service_type = runpy.run_path(str(fixture))["Service"]
    for model in ("gpt-6-luna", "gpt-6.1-terra"):
        payloads = set()
        for order in ("together", "scores_first", "explanations_first"):
            collect_in_r = (model, order) == ("gpt-6-luna", "explanations_first")
            if collect_only and not collect_in_r:
                continue
            case = home / f"{model}-{order}"
            case.mkdir(mode=0o700)
            evidence = case / "prepared.json"
            r_check = ["Rscript", "--vanilla", scripts / "check-openai-direct-batch.R",
                       console, study, case, model, order, audit_console]
            subprocess.run([*r_check, "prepare"], check=True, timeout=60)
            prepared = json.loads(evidence.read_text(encoding="utf-8"))
            payloads.add(tuple(prepared["payloads"]))
            store = case / "store"
            handle = store / "run-handle.json"
            handle_bytes = handle.read_bytes()
            selection = ["--run", prepared["run_id"], "--store", store, "--json"]
            config = ["--config", store / "scoring.json"]
            seal = prepared["seal"]
            sealed = ["--openai-study-seal", seal]
            service = service_type(case / "service.sqlite")
            # Seed only the synthetic provider ledger, using public prepared member keys.
            with service.connect() as ledger:
                ledger.executemany("INSERT INTO outputs VALUES (?,?)", (
                    (key, json.dumps(output, ensure_ascii=False))
                    for key, output in prepared["outputs"].items()
                ))

            def cli(*args, status=0, synthetic=False, cut=""):
                command = [console]
                env = os.environ.copy()
                if synthetic:
                    command = [sys.executable, "-IB", fixture, "cli", case, console]
                    env.update(JUDGMENTLLM_TEST_OPENAI_STUDY="1", JUDGMENTLLM_TEST_OPENAI_CUT=cut,
                               OPENAI_API_KEY="synthetic-batch-key")
                reply = subprocess.run([*command, *args, *selection], env=env, encoding="utf-8",
                                       capture_output=True, timeout=65)
                assert not (case / "forbidden-io").exists()
                assert "synthetic-batch-key" not in reply.stdout + reply.stderr
                assert reply.returncode == status, (args[:2], reply.stdout, reply.stderr)
                if status == 77:
                    assert not reply.stdout
                    return None
                envelope = json.loads(reply.stdout)
                assert envelope["schema_version"] == 1
                assert envelope["command"] == " ".join(args[:2])
                return envelope

            denied = cli("batch", "submit", *config, status=2)
            assert denied["error"]["category"] == "validation", denied["error"]
            assert "requires its exact seal and owner approval" in denied["error"]["message"]
            cli("batch", "approve-openai-submit", *config, "--manifest-sha256", seal,
                "--credential-selector", "OPENAI_API_KEY", "--expires-at",
                (datetime.now(UTC) + timedelta(minutes=10)).isoformat(timespec="seconds"),
                "--max-members", str(len(prepared["outputs"])), "--max-input-bytes",
                str(prepared["input_bytes"]), "--max-output-tokens", "8192", synthetic=True)
            assert not [event for event in service.events() if event[0] != "LOOKUP"]
            cli("batch", "submit", *config, *sealed, synthetic=True, cut="create_receipt", status=77)
            assert cli("batch", "status")["data"]["batch"]["accepted_jobs"] == 0
            interrupted = cli("results", "provenance")["data"]
            recovered = cli("batch", "status", *config, *sealed, "--refresh", synthetic=True)
            assert recovered["data"]["batch"]["accepted_jobs"] == 1
            if collect_in_r:
                wrapper = direct_batch_collect_console(console, fixture, case)
                projected = cli("results", "provenance")["data"]

                def r_collect(phase, prior_cut):
                    subprocess.run([*r_check, phase, wrapper, prior_cut["manifest_path"]],
                                   check=True, timeout=65)
                    assert not (case / "forbidden-io").exists()
                    return cli("results", "provenance")["data"]

                before = service.events()
                pending = r_collect("pending", projected)
                assert not [event for event in service.events()[len(before):] if event[0] != "LOOKUP"]
                partial_cut = r_collect("partial", pending)
                completed = r_collect("settle", partial_cut)
            else:
                partial = cli("batch", "collect", *config, *sealed, "--wait", synthetic=True, status=3)
                assert partial["data"]["batch"]["accepted_jobs"] == 1
                final = cli("batch", "collect", *config, *sealed, "--wait", synthetic=True)
                assert final["run_id"] == prepared["run_id"]
                assert final["data"]["source_manifest_sha256"] == seal
                assert final["data"]["batch"]["accepted_jobs"] == 1
                assert not final["data"]["batch"]["recovery_required"]
                completed = cli("results", "provenance")["data"]
            before = service.events()
            reopen = [*r_check, "reopen", interrupted["manifest_path"], completed["manifest_path"]]
            if collect_in_r:
                reopen.extend((projected["manifest_path"], wrapper))
            subprocess.run(reopen, check=True, timeout=60)
            assert not [event for event in service.events()[len(before):] if event[0] != "LOOKUP"]
            assert not (case / "forbidden-io").exists()
            assert handle.read_bytes() == handle_bytes
            assert service.file("file-input_1")[0] == Path(prepared["input_path"]).read_bytes()
            assert [event for event in service.events() if event[0] == "POST"] == [
                ("POST", "/v1/files"), ("POST", "/v1/batches"),
            ]
            print(f"{model} {order}: one upload, one create, recovered batch_1; seal {seal}.", flush=True)
        if not collect_only:
            assert len(payloads) == 3, f"{model} must seal three distinct explanation orders"


def check_study_inputs(scripts, console, home, study_checkout, fixture):
    study = home / "original-study"
    original = "80c89603884483b10935047c26aec6d685d1c01c:examples/study-native"
    sources = ["sources/rubric/rubric_12_traits.yaml", "sources/rubric/responses_demo.csv",
               "sources/rubric/prompts/one_trait_score_only.txt"]
    if fixture != "check-decisions-study-inputs.R":
        sources.append("native-previews.jsonl.gz.base64")
        sources.extend(f"sources/rubric/prompts/{name}.txt" for name in (
            "all_12_score_only", "all_12_score_explanation", "one_trait_score_explanation",
        ))
    for name in sources:
        target = study / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(subprocess.check_output([
            "git", "-C", study_checkout, "show", f"{original}/{name}",
        ]))
    subprocess.run(["Rscript", "--vanilla", scripts / fixture, console, study], check=True)


def check_scoped_previews(scripts, console, wheel, home, study_checkout=None):
    verify_scoped_wheel(scripts, wheel, "prepared_preview_backend")
    if study_checkout is not None:
        check_study_inputs(scripts, console, home, study_checkout, "check-gemini-batch-preview.R")
        return
    for fixture in ("check-prepared-preview.R", "check-gemini-batch-preview.R"):
        subprocess.run(["Rscript", "--vanilla", scripts / fixture, console], check=True)


def check_grouped_decisions(scripts, console, wheel, home):
    pin = verify_scoped_wheel(scripts, wheel, "grouped_decisions_backend")
    print(f"Verified grouped Decisions {pin['commit']} wheel {pin['wheel_sha256']}.", flush=True)
    # Intercept only the control reply from the real installed console. No
    # provider fixtures or Python module substitutions are involved.
    wrapper = home / "interrupt-grouped-console"
    r_environment = {key: os.environ[key] for key in ("R_LIBS", "R_LIBS_USER", "R_LIBS_SITE")
                     if key in os.environ}
    r_environment["HOME"] = str(home)
    wrapper.write_text(
        f"#!{sys.executable} -IB\n"
        "import json, os, pathlib, signal, subprocess, sys\n"
        f"console = {str(console)!r}\n"
        f"fixture = {str(scripts / 'check-grouped-decisions.R')!r}\n"
        f"r_environment = {r_environment!r}\n"
        "args = sys.argv[1:]\n"
        "if '--store' in args:\n"
        "    store = pathlib.Path(args[args.index('--store') + 1])\n"
        "    if args[:2] == ['runs', 'prepare-identity'] and store.name == 'sync-failure':\n"
        "        reply = subprocess.check_output([console, *args], timeout=30)\n"
        "        config = store / 'scoring.json'\n"
        "        config.rename(store / 'scoring-original.json')\n"
        "        config.mkdir()\n"
        "        sys.stdout.buffer.write(reply)\n"
        "        sys.exit()\n"
        "    if args[:2] == ['runs', 'status'] and store.name in "
        "('live-conflict-lost-prepare', 'bulk_live-match-lost-prepare'):\n"
        "        reply = subprocess.check_output([console, *args], timeout=30)\n"
        "        seal = json.loads(reply)['data']['preparation']['source_manifest_sha256']\n"
        "        subprocess.run(['Rscript', '--vanilla', fixture, str(store), seal, 'compete'],\n"
        "                       env={**os.environ, **r_environment}, check=True, timeout=15)\n"
        "        sys.stdout.buffer.write(reply)\n"
        "        sys.exit()\n"
        "    if args[:2] == ['runs', 'prepare'] and store.name == 'sync-failure':\n"
        "        (store / 'unexpected-prepare').touch()\n"
        "    if args[:2] == ['runs', 'start'] and store.name == 'live-conflict-lost-prepare':\n"
        "        (store / 'unexpected-start').touch()\n"
        "if args[:2] in (['runs', 'prepare'], ['runs', 'start']):\n"
        "    if store.name == 'unproved' and args[1] == 'prepare':\n"
        "        sys.exit(79)\n"
        "    if store.name.endswith('-timed-out-start') and args[1] == 'start':\n"
        "        subprocess.run([console, *args], capture_output=True, check=True, timeout=30)\n"
        "        (store / 'timed-out-after-commit').touch()\n"
        "        signal.pause()\n"
        "    if store.name.endswith('-lost-' + args[1]):\n"
        "        subprocess.run([console, *args], capture_output=True, check=True, timeout=30)\n"
        "        (store / 'interrupted-after-commit').touch()\n"
        "        os.kill(os.getppid(), signal.SIGINT)\n"
        "        signal.pause()\n"
        "os.execv(console, [console, *args])\n",
        encoding="utf-8",
    )
    wrapper.chmod(0o700)
    for phase in ("initial", "reopen"):
        subprocess.run(
            ["Rscript", "--vanilla", scripts / "check-grouped-decisions.R", console, wrapper, phase],
            check=True,
        )


def check_ordinary_grouped_openai_decisions(scripts, wheel, home, checkout):
    compatibility = json.loads((scripts.parent / "inst/compatibility.json").read_text())
    independent_pin = "openai_decisions_results_backend"
    handoff_pins = (independent_pin, "grouped_decisions_results_backend")
    distinct_pins = (*handoff_pins, "scoring_receipt_progress_backend")
    digest = hashlib.sha256(wheel.read_bytes()).hexdigest()
    pin_name = next((name for name in distinct_pins if digest == compatibility[name]["wheel_sha256"]),
                    "ordinary_grouped_openai_decisions_backend")
    distinct_results = pin_name in distinct_pins
    handoff_results = pin_name in handoff_pins
    independent = pin_name == independent_pin
    pin = verify_scoped_wheel(scripts, wheel, pin_name)
    git = ["git", "--no-replace-objects", "-C", checkout]
    commit = pin["commit"]
    ref = commit
    if handoff_results and subprocess.run([*git, "cat-file", "-e", commit],
                                         stderr=subprocess.DEVNULL).returncode:
        # An offline checkout may hold only the independently reviewed, identical tree.
        ref = pin["tree"]
    tree = subprocess.check_output([*git, "rev-parse", f"{ref}^{{tree}}"], text=True).strip()
    if tree != pin["tree"]:
        raise SystemExit("The ordinary grouped OpenAI Decisions fixture tree does not match the pin.")
    print(f"Verified JudgmentLLM tree {tree} for pin {commit} and wheel {pin['wheel_sha256']}.",
          flush=True)

    def extract(source, target):
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(subprocess.check_output([*git, "show", f"{tree}:{source}"]))

    source_digests = {
        "responses_demo.csv": "cac5194f4e5d0c7bce83c920e04561d500ccc84a985b05ff5330a790d692e038",
        "rubric_12_traits.yaml": "ba14a2fbdf515fbba806ed484cbb0c7295f93cc656da3c78706b023ccc4b4d63",
        "prompts/one_trait_score_only.txt": "ac1499b2b47ad2aaf635078d68b763546ec10ef5f96cab6b5a5837f97e24ab61",
    }
    for name, digest in source_digests.items():
        path = f"sources/rubric/{name}"
        extract(f"examples/study-native/{path}", home / path)
        if independent and hashlib.sha256((home / path).read_bytes()).hexdigest() != digest:
            raise SystemExit(f"Original #39 fixture differs: {name}")
    extract("tests/fixtures/decisions_parity/run_offline.py", home / "run_offline.py")
    extract("tests/fixtures/openai_decisions/sitecustomize.py", home / "sitecustomize.py")
    if distinct_results:
        shutil.copyfile(scripts / "ordinary-decisions-result-fixture.py", home / "result-fixture.py")

    wrapper = home / "judgmentllm-fixture"
    wrapper.write_text(
        f"#!{sys.executable} -IB\n"
        + (scripts / "ordinary-decisions-console.py").read_text(encoding="utf-8"),
        encoding="utf-8",
    )
    wrapper.chmod(0o700)
    r_check = scripts / "check-ordinary-grouped-openai-decisions.R"
    if independent:
        phases = ("score", "recover", "publish", "results")
    elif handoff_results:
        phases = ("score", "publish", "results")
    else:
        phases = ("score", "results") if distinct_results else ("score", "recover", "results")
    for phase in phases:
        started = time.monotonic()
        subprocess.run(["Rscript", "--vanilla", r_check, wrapper, phase,
                        "handoff" if handoff_results else "export",
                        "independent" if independent else "grouped"],
                       stdin=subprocess.DEVNULL, check=True, timeout=180)
        print(f"Decisions {phase} {time.monotonic() - started:.2f}s", flush=True)
    sentinels = (b"synthetic-decisions-key", b"r89-unrelated-key")
    for path in home.rglob("*"):
        if path.is_file() and any(key in path.read_bytes() for key in sentinels):
            raise SystemExit(f"Synthetic key found in {path.relative_to(home)}.")
    if list(home.rglob("unexpected-credential-lookup")):
        raise SystemExit("An offline Decisions operation attempted credential lookup.")
    print("Verified child-only credentials and scanned the fixture artifacts for key echoes.", flush=True)


def check_ordinary_haiku_batch(scripts, wheel, home, checkout):
    pin = verify_scoped_wheel(scripts, wheel, "ordinary_haiku_batch_backend")
    audit_console = installed_named_audit_console()
    git = ["git", "--no-replace-objects", "-C", checkout]
    commit = pin["commit"]
    tree = subprocess.check_output([*git, "rev-parse", f"{commit}^{{tree}}"], text=True).strip()
    if tree != pin["tree"]:
        raise SystemExit("The ordinary Haiku Batch fixture tree does not match the pin.")
    print(f"Verified JudgmentLLM {commit} tree {tree}.", flush=True)

    study = home / "examples/study-native"
    fixture_path = home / "scripts/anthropic_batch_fixture.py"
    bootstrap = home / "tests/fixtures/anthropic_study_batch_cli.py"
    for target in (
        fixture_path, bootstrap, study / "native-previews.jsonl.gz.base64",
        study / "sources/rubric/responses_demo.csv",
        study / "sources/rubric/rubric_12_traits.yaml",
        study / "sources/rubric/prompts/one_trait_score_only.txt",
    ):
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(subprocess.check_output([
            *git, "show", f"{commit}:{target.relative_to(home)}",
        ]))

    service_factory = runpy.run_path(str(fixture_path))["Service"]
    trait = "introductory_sentence"
    archive = gzip.decompress(base64.b64decode((study / "native-previews.jsonl.gz.base64").read_bytes()))
    original, = (
        row["files"]["00.payload.json"] for row in map(json.loads, archive.splitlines())
        if (row["model"], row["scenario"], row["tier"])
        == ("claude-haiku-5-5", "independent_scores", "standard_only")
        and f"Trait ID: `{trait}`" in row["files"]["00.prompt.txt"]
    )
    scenarios = {
        "publication_error": "receipt_publication_error",
        "normal": "",
        "committed": "after_ordinary_create_binding",
        "projected": "after_batch_operation_commit",
        "unknown": "lost_ack",
    }
    for case, fault in scenarios.items():
        root = home / case
        root.mkdir(mode=0o700)
        service = service_factory(root / "service.sqlite")
        service.set("message_override", json.dumps({
            "scores": [{"trait_id": trait, "category_label": "2"}],
        }))
        check_haiku_batch_recovery(scripts, study, bootstrap, root, service, fault, original,
                                   audit_console)


def check_haiku_batch_recovery(scripts, study, bootstrap, root, service, fault, original,
                               audit_console):
    console = Path(sys.executable).with_name("judgmentllm")
    wrapper = root / "judgmentllm-fixture"
    wrapper.write_text(f"""#!{sys.executable} -IB
import os
import runpy
import sys
from contextlib import ExitStack
from pathlib import Path
from unittest.mock import patch

os.chdir({str(root)!r})
assert "OPENAI_API_KEY" not in os.environ
command = sys.argv[1:3]
if command == ["batch", "status"] and "--refresh" in sys.argv:
    with open("refreshes", "a", encoding="utf-8") as calls:
        print("status --refresh", file=calls)
fault = {fault!r} if command == ["batch", "submit"] else ""
with ExitStack() as stack:
    if fault == "receipt_publication_error":
        original_link = os.link

        def fail_named_receipt(source, target, *args, **kwargs):
            if Path(target).parent.parts[-2:] == ("batch", "operations"):
                raise OSError("synthetic named receipt publication failure")
            return original_link(source, target, *args, **kwargs)

        stack.enter_context(patch.object(os, "link", fail_named_receipt))
        fault = ""
    sys.argv = [{str(bootstrap)!r}, {str(console)!r}, "wheel", "ordinary", fault, *sys.argv[1:]]
    runpy.run_path(sys.argv[0], run_name="__main__")
""", encoding="utf-8")
    wrapper.chmod(0o700)
    r_check = scripts / "check-ordinary-haiku-batch.R"

    committed_digest = None
    for phase in ("submit", "collect"):
        subprocess.run(["Rscript", "--vanilla", r_check, wrapper, study, phase, root, audit_console],
                       stdin=subprocess.DEVNULL, check=True, timeout=180)
        assert not (root / "forbidden-io").exists()
        posts = [path for method, path in service.events() if method == "POST"]
        assert posts == ["/v1/messages/batches"]
        if phase == "submit" and fault and fault != "lost_ack":
            binding, = root.glob("store/runs/*/batch/anthropic-ordinary-haiku-create.json")
            committed_digest = json.loads(binding.read_bytes())["receipt_sha256"]
            if fault != "after_batch_operation_commit":
                assert not list(root.glob("store/runs/*/batch/operations/*.json"))

    body = service.body()
    request, = json.loads(body)["requests"]
    assert body == (
        b'{"requests":[{"custom_id":' + json.dumps(request["custom_id"]).encode()
        + b',"params":' + original.encode() + b"}]}"
    )
    refreshes = root / "refreshes"
    if fault in ("after_ordinary_create_binding", "receipt_publication_error", "lost_ack"):
        assert refreshes.read_text(encoding="utf-8").splitlines() == ["status --refresh"]
    else:
        assert not refreshes.exists()
    batch = json.loads((root / "store/run-handle.json").read_bytes())["batch"]
    if fault == "lost_ack":
        assert service.events() == [("POST", "/v1/messages/batches")]
        assert batch.get("create_receipt") is None
    else:
        receipt = batch["create_receipt"]
        job = f"/v1/messages/batches/{receipt['remote_id']}"
        assert {path for method, path in service.events() if method == "GET"} == {job, job + "/results"}
        if fault:
            published, = root.glob("store/runs/*/batch/operations/*.json")
            assert hashlib.sha256(published.read_bytes()).hexdigest() == committed_digest
    assert not list(root.glob("store/runs/*/batch/anthropic-study-approval.json"))
    keys = (b"synthetic-anthropic-carrier-alpha-key", b"synthetic-haiku-unrelated", b"synthetic-replaced-key")
    for file in (root / "store").rglob("*"):
        if file.is_file():
            content = file.read_bytes()
            assert not any(key in content for key in keys)
    print(f"{root.name}: one POST with the exact #39 payload and no redispatch.", flush=True)


def check_synthetic_study(scripts, wheel, home, console):
    pin = verify_scoped_wheel(scripts, wheel, "consolidated_native_batch_backend")
    identity = json.loads(subprocess.check_output([console, "installed-identity", "--json"]))
    assert identity["data"]["package_payload_sha256"] == pin["package_payload_sha256"]
    env = dict(os.environ, PATH=os.pathsep.join((str(console.parent), os.environ["PATH"])))
    r = ["Rscript", "--vanilla", scripts / "check-synthetic-study.R"]
    project = home / "synthetic-offline-study"
    project.mkdir()
    subprocess.run([*r, project, "study"], cwd=project, env=env, check=True, timeout=120)

    interrupted = home / "synthetic-interruption"
    interrupted.mkdir()
    with subprocess.Popen([*r, interrupted, "interrupt"], env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE) as process:
        def pause_original_start():
            proc = Path("/proc")
            children = proc / str(process.pid) / "task" / str(process.pid) / "children"
            try:
                for child in children.read_text().split():
                    try:
                        args = (proc / child / "cmdline").read_bytes()
                    except FileNotFoundError:
                        continue
                    if b"\0runs\0start\0" in args and b"\0--preparation-seal\0" in args:
                        try:
                            worker = os.pidfd_open(int(child))
                        except ProcessLookupError:
                            continue
                        try:
                            # Hold only this synthetic worker so the R call
                            # cannot finish between observation and SIGINT.
                            signal.pidfd_send_signal(worker, signal.SIGSTOP)
                        except ProcessLookupError:
                            os.close(worker)
                            continue
                        return worker
            except FileNotFoundError:
                pass
            return None

        worker = None
        try:
            deadline = time.monotonic() + 30
            while worker is None:
                if process.poll() is not None or time.monotonic() >= deadline:
                    raise RuntimeError("Synthetic scoring did not reach the interruption point.")
                worker = pause_original_start()
                if worker is None:
                    time.sleep(0.025)
            process.send_signal(signal.SIGINT)
            output, errors = process.communicate(timeout=15)
            if process.returncode != 130 or output.strip():
                raise RuntimeError(f"Expected interruption before an R result: {errors.decode()}")
        finally:
            if process.poll() is None:
                process.kill()
            if worker is not None:
                try:
                    signal.pidfd_send_signal(worker, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                finally:
                    os.close(worker)
    subprocess.run([*r, interrupted, "restart"], env=env, check=True, timeout=45)
    # The discovery checks repeatedly launch the CLI to verify installed identity.
    # Keep this subprocess bounded within the seven-minute CI step.
    subprocess.run(["Rscript", "--vanilla", scripts / "check-prepared-preview.R", console,
                    "--require-prompt-text", "--discover"], env=env, check=True, timeout=180)


if __name__ == "__main__":
    block_sockets()
    home = Path(os.environ["HOME"])
    os.chdir(home)
    scripts = Path(__file__).resolve().parent
    console = Path(sys.executable).with_name("judgmentllm")
    if sys.argv[2:] == ["--synthetic-study"]:
        check_synthetic_study(scripts, Path(sys.argv[1]), home, console)
        sys.exit()
    if sys.argv[2:] == ["--batch-progress"]:
        pin = verify_scoped_wheel(scripts, Path(sys.argv[1]), "batch_progress_backend")
        print(f"Verified JudgmentLLM {pin['commit']} wheel {pin['wheel_sha256']}.", flush=True)
        subprocess.run(["Rscript", "--vanilla", scripts / "check-batch-progress.R", console],
                       stdin=subprocess.DEVNULL, check=True, timeout=120)
        sys.exit()
    if sys.argv[2:] == ["--grouped-decisions"]:
        check_grouped_decisions(scripts, console, Path(sys.argv[1]), home)
        sys.exit()
    if sys.argv[2:3] == ["--ordinary-grouped-openai-decisions"]:
        check_ordinary_grouped_openai_decisions(scripts, Path(sys.argv[1]), home, sys.argv[3])
        sys.exit()
    if sys.argv[2:3] in (["--scoring-progress"], ["--bound-decisions-progress"]):
        check_name = "check_bound" if sys.argv[2] == "--bound-decisions-progress" else "check"
        check_progress = runpy.run_path(str(scripts / "check-scoring-progress.py"))[check_name]
        check_progress(scripts, Path(sys.argv[1]), home, sys.argv[3])
        sys.exit()
    if sys.argv[2:3] == ["--ordinary-haiku-batch"]:
        check_ordinary_haiku_batch(scripts, Path(sys.argv[1]), home, sys.argv[3])
        sys.exit()
    if sys.argv[2:3] in (["--ordinary-sonnet-batch"], ["--ordinary-openai-batch"],
                         ["--openai-batch-retry"], ["--anthropic-batch-retry"]):
        script = scripts / f"check-{sys.argv[2].removeprefix('--')}.py"
        check = runpy.run_path(str(script))["check"]
        check(scripts, Path(sys.argv[1]), home, sys.argv[3], verify_scoped_wheel)
        sys.exit()
    if sys.argv[2:3] in (["--openai-batch-wave-retry"], ["--openai-partitioned-retry"],
                         ["--openai-retry-wait"]):
        check = runpy.run_path(str(scripts / "check-openai-batch-retry.py"))["check"]
        check(scripts, Path(sys.argv[1]), home, sys.argv[3], verify_scoped_wheel, waves=True,
              partitioned=sys.argv[2] != "--openai-batch-wave-retry",
              wait=sys.argv[2] == "--openai-retry-wait")
        sys.exit()
    if sys.argv[2:3] == ["--ordinary-anthropic-batch"]:
        check = runpy.run_path(str(scripts / "check-ordinary-sonnet-batch.py"))["check"]
        check(scripts, Path(sys.argv[1]), home, sys.argv[3], verify_scoped_wheel, both_models=True)
        sys.exit()
    if sys.argv[2:3] in (["--settled-openai-batch"], ["--settled-anthropic-batch"]):
        family = "openai" if sys.argv[2] == "--settled-openai-batch" else "sonnet"
        check = runpy.run_path(str(scripts / f"check-ordinary-{family}-batch.py"))["check"]
        check(scripts, Path(sys.argv[1]), home, sys.argv[3], verify_scoped_wheel, settled=True)
        sys.exit()
    if sys.argv[2:3] == ["--coverage-anthropic-batch"]:
        check = runpy.run_path(str(scripts / "check-ordinary-sonnet-batch.py"))["check"]
        check(scripts, Path(sys.argv[1]), home, sys.argv[3], verify_scoped_wheel,
              settled=True, coverage=True)
        sys.exit()
    study_checks = {
        "--openai-study": ("saved_batch_audit_backend", "check-openai-study-inputs.R"),
        "--openai-combined-study": ("saved_batch_audit_backend", "check-openai-combined-study.R"),
        "--anthropic-study": ("saved_batch_audit_backend", "check-anthropic-study-inputs.R"),
        "--decisions-study": ("prepared_preview_backend", "check-decisions-study-inputs.R"),
    }
    if len(sys.argv) >= 3 and sys.argv[2] in study_checks:
        pin_name, fixture = study_checks[sys.argv[2]]
        verify_scoped_wheel(scripts, Path(sys.argv[1]), pin_name)
        check_study_inputs(scripts, console, home, sys.argv[3], fixture)
        sys.exit()
    if sys.argv[2:3] == ["--prepared-preview"]:
        check_scoped_previews(scripts, console, Path(sys.argv[1]), home, *sys.argv[3:])
        sys.exit()
    responses_batch_checks = {
        "--terra-batch-preview": ("terra_batch_preview_backend", "gpt-6.1-terra"),
        "--luna-batch-preview": ("luna_batch_preview_backend", "gpt-6-luna"),
    }
    if len(sys.argv) >= 3 and sys.argv[2] in responses_batch_checks:
        check_responses_batch_preview(
            scripts, console, Path(sys.argv[1]), home, sys.argv[3], *responses_batch_checks[sys.argv[2]]
        )
        sys.exit()
    if sys.argv[2:3] in (["--openai-direct-batch"], ["--openai-direct-batch-collect"]):
        check_openai_direct_batch(scripts, console, Path(sys.argv[1]), home, sys.argv[3],
                                  collect_only=sys.argv[2] == "--openai-direct-batch-collect")
        sys.exit()
    scoring_receipt = sys.argv[2:] == ["--scoring-receipt"]
    if len(sys.argv) == 3 and not scoring_receipt:
        check_saved_batch_audit(scripts, home, console, Path(sys.argv[1]), sys.argv[2])
        sys.exit()
    probe = home / "console-check"
    probe.mkdir()
    shutil.copyfile(scripts / "check-console-startup.py", probe / "sitecustomize.py")
    wait_backend = {}
    if len(sys.argv) == 4:
        wait_wheel, wait_venv = map(Path, sys.argv[2:])
        pin = json.loads((scripts.parent / "inst/compatibility.json").read_text())[
            "batch_wait_backend"
        ]
        subprocess.run([
            wait_venv / "bin/python", "-IB", "-c",
            "import json, os, runpy, sys; from pathlib import Path; "
            "_, origin, _, (console, launcher), _ = runpy.run_path(sys.argv[1])['verify_wheel']("
            "Path(sys.argv[2]), json.loads(sys.argv[3]), check_console=True); "
            "Path(sys.argv[4]).write_text(json.dumps(dict(python=sys.executable, "
            "console=str(console), launcher_sha256=launcher, origin=str(origin), home=os.environ['HOME'])))",
            scripts / "check-scoring-contract.py", wait_wheel, json.dumps(pin), probe / "expected-wait.json",
        ], check=True)
        wait_backend["RUBRICLLM_TEST_BATCH_WAIT_CONSOLE"] = str(wait_venv / "bin/judgmentllm")
    pin_name = "scoring_receipt_backend" if scoring_receipt else "backend"
    subprocess.run([sys.executable, "-IB", scripts / "check-scoring-contract.py", sys.argv[1],
                    "--console-check", probe, "--pin", pin_name], check=True)
    r_check = ["Rscript", "--vanilla", scripts / "check-scoring-config.R", console, probe]
    if scoring_receipt:
        (probe / "scoring-receipt").touch()
        for phase in ("score", "reopen"):
            subprocess.run([*r_check, scripts / "check-live-scoring.R", phase], check=True)
    else:
        subprocess.run(r_check, check=True)
        for phase in ("prepare", "recover"):
            subprocess.run([*r_check, scripts / "check-credentials.R", phase],
                           env={**os.environ, **wait_backend}, check=True)
        for phase in ("prepare", "submit", "reopen"):
            subprocess.run([*r_check, scripts / "check-batch-scoring.R", phase],
                           env={**os.environ, **wait_backend}, check=True)
    expected = json.loads((probe / "expected.json").read_text(encoding="utf-8"))
    verify_cache_inventory = runpy.run_path(str(scripts / "check-scoring-contract.py"))["verify_cache_inventory"]
    verify_cache_inventory(probe / "cache", expected["cache_files"])
    print(f"Private bytecode cache still contains exactly {len(expected['cache_files'])} approved files.")

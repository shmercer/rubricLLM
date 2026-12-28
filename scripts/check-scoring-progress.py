"""Socket-isolated installed R checks for grouped Decisions receipt progress."""

import csv
import fcntl
import json
import os
import re
import runpy
import select
import signal
import subprocess
import sys
from pathlib import Path
from time import monotonic, sleep
from zipfile import ZipFile


def fixture_console():
    home = Path(__file__).resolve().parent
    console = Path(sys.executable).with_name("judgmentllm")
    args = sys.argv[1:]
    assert "OPENAI_API_KEY" not in os.environ
    if Path(__file__).name.endswith("-legacy"):
        old_console = home / "legacy-console.txt"
        if old_console.exists():
            console = Path(old_console.read_text())
        elif args == ["--capabilities"]:
            return 2
    if "--store" not in args:
        os.execv(console, [console, *args])

    store = Path(args[args.index("--store") + 1])
    root = home / f"fixture-{store.name}"
    root.mkdir(exist_ok=True)
    env = dict(os.environ, DECISIONS_FIXTURE_ROOT=str(root), DECISIONS_FIXTURE_OFFLINE_AUTH="1")
    command = [console.with_name("python"), "-IB", home / "run_offline.py", home / "sitecustomize.py",
               console, *args]
    if Path(__file__).name.endswith("-bound"):
        if args[:2] == ["runs", "start"]:
            streamed = "--progress-jsonl" in args
            run = args[args.index("--run") + 1]
            proof = json.loads((store / "preparation-proof.json").read_bytes())
            receipt = json.loads((store / "run-handle.json").read_bytes())
            assert proof["run_id"] == receipt["run_id"] == run and proof["store"] == str(store)
            assert proof["preparation_identity"] == receipt["preparation_identity"]
            assert args == ["runs", "start", "--run", run, "--store", str(store),
                            "--preparation-seal", proof["source_manifest_sha256"],
                            *(["--progress-jsonl"] if streamed else []), "--json"]
            with (root / "starts").open("a", encoding="utf-8") as stream:
                stream.write("progress\n" if streamed else "quiet\n")
            if streamed:
                os.write(2, b'{"event":"diagnostic","message":"private fixture stderr"}\n')
            if store.name.endswith("-gated") and not (root / "release-1").exists():
                env["DECISIONS_FIXTURE_GATE_CONCURRENT"] = "1"
            if store.name.endswith("-lost") and not (root / "forwarding.jsonl").exists():
                env["DECISIONS_FIXTURE_CRASH"] = "after_submit"
        else:
            env["DECISIONS_FIXTURE_DENY_CREDENTIAL_LOOKUP"] = "1"
    elif args[0] == "run":
        if "--progress-jsonl" in args:
            os.write(2, b'{"event":"diagnostic","message":"private fixture stderr"}\n'
                        b'{"event":"live_progress","stage":"private fixture stage"}\n')
        if store.name.endswith("-gated"):
            env["DECISIONS_FIXTURE_GATE_CONCURRENT"] = "1"
        if store.name.endswith("-partial"):
            env["DECISIONS_FIXTURE_STOP_BEFORE_ORDINAL"] = "1"
        if store.name.endswith("interrupt"):
            env["DECISIONS_FIXTURE_CRASH"] = "after_submit"
            assert subprocess.run(command, env=env, timeout=30).returncode == 79
            os.kill(os.getppid(), signal.SIGINT)
            signal.pause()
    os.execve(command[0], command, env)


def observe_gated(child, root, case, preparing=b"Scoring preparing sources", wait_for_send=False):
    lines = b""
    expected = 2 if case.startswith("bulk") else 1
    started = monotonic()
    deadline = started + 15
    # Bound starts have separate waits for forwarding and the first bulk result.
    # Each starts at its prerequisite, so a late startup cannot consume it.
    bound_phase_seconds = 5
    bound_start = root / "starts"
    forwarding = root / "forwarding.jsonl"
    first_execution = None

    def fail(phase, reason):
        status = child.poll()
        outcome = (
            f"R child exited with status {status}"
            if status is not None
            else f"{reason}; R child still running"
        )
        try:
            forwarded = len(forwarding.read_bytes().splitlines())
        except FileNotFoundError:
            forwarded = 0
        progress = lines.count(b"Scoring executing")
        first_event = "none" if first_execution is None else f"{first_execution:.2f}s"
        raise AssertionError(
            f"{case}: {phase}: {outcome} after {monotonic() - started:.2f}s "
            f"(executing events {progress}/{expected}, forwards {forwarded}/{expected}, "
            f"first executing event {first_event}, "
            f"bound start marker {bound_start.is_file()}, "
            f"fixture imported {(root / 'import-origin.txt').is_file()}, "
            f"first release {(root / 'release-1').exists()})"
        )

    def read_progress(phase, timeout):
        nonlocal lines
        if not select.select([child.stderr], [], [], timeout)[0]:
            return False
        chunk = os.read(child.stderr.fileno(), 4096)
        if not chunk or child.poll() is not None:
            fail(phase, "progress stream closed")
        lines += chunk
        return True

    if wait_for_send:
        # R prepares the original and probes the legacy console before the
        # wrapper records its first real start. Bound that setup separately.
        startup_deadline = started + 30
        phase = "waiting for bound start"
        while not bound_start.is_file():
            remaining = startup_deadline - monotonic()
            if remaining <= 0 or child.poll() is not None:
                fail(phase, "deadline expired")
            read_progress(phase, min(0.05, remaining))
        observed_start = monotonic()
        if observed_start >= startup_deadline:
            fail(phase, "deadline expired")
        deadline = observed_start + 15

    while True:
        if b"Scoring executing" in lines:
            if first_execution is None:
                first_execution = monotonic() - started
            if not (root / "release-1").exists():
                if expected == 2 or wait_for_send:
                    if wait_for_send:
                        deadline = monotonic() + bound_phase_seconds
                    while True:
                        remaining = deadline - monotonic()
                        if remaining <= 0 or child.poll() is not None:
                            fail("waiting for fixture forwarding", "deadline expired")
                        if forwarding.exists() and len(forwarding.read_bytes().splitlines()) >= expected:
                            break
                        sleep(min(0.01, remaining))
                (root / "release-1").touch()
                if wait_for_send and expected == 2:
                    deadline = monotonic() + bound_phase_seconds
        if lines.count(b"Scoring executing") >= expected:
            break
        remaining = deadline - monotonic()
        phase = "waiting for execution progress"
        if remaining <= 0 or not read_progress(phase, remaining):
            fail(phase, "deadline expired")
    assert preparing in lines
    if expected == 2:
        assert b"logical tasks completed 12" in lines
        assert not (root / "release-2").exists()
        assert len((root / "forwarding.jsonl").read_bytes().splitlines()) == 2
        assert not (root / "task-scan-after-result").exists()
    (root / "release-2").touch()
    return lines


def run_case(home, script, wrapper, case, stderr):
    interactive = case not in ("scripted", "explicit", "reopen")
    invocation = ["R", "--vanilla", "--interactive", "--no-echo", "--args"] if interactive else [
        "Rscript", "--vanilla", script,
    ]
    with script.open() as source, subprocess.Popen(
        [*invocation, wrapper, case], stdin=source if interactive else subprocess.DEVNULL,
        stdout=subprocess.PIPE, stderr=stderr,
    ) as child:
        try:
            early = (observe_gated(child, home / f"fixture-{case}", case)
                     if case.endswith("-gated") else b"")
            stdout, final_stderr = child.communicate(timeout=35)
            assert child.returncode == 0, (case, stdout, final_stderr)
            marker = (b"Fresh R retained the original unknown outcome" if case == "reopen"
                      else f"{case} checked original scoring outcome".encode())
            assert marker in stdout
            return early + (final_stderr or b"")
        finally:
            if child.poll() is None:
                child.send_signal(signal.SIGINT)
                try:
                    child.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    child.kill()
                    child.wait()


def check_stderr_flags():
    code = r"""
library(rubricLLM)
relay <- rubricLLM:::scoring_progress_display()
stopifnot(relay$is_alive())
cat("Relay running\n")
input <- file("stdin", "r")
stopifnot(identical(readLines(input, n = 1L), "stop"))
close(input)
rubricLLM:::scoring_progress_stop(relay, drain = TRUE)
stopifnot(!relay$is_alive())
rm(relay)
invisible(gc())
cat("Caller stderr still open\n", file = stderr())
"""
    reader, writer = os.pipe()
    try:
        os.set_blocking(writer, False)
        flags = fcntl.fcntl(writer, fcntl.F_GETFL)
        with subprocess.Popen(["Rscript", "--vanilla", "-e", code], stdin=subprocess.PIPE,
                              stdout=subprocess.PIPE, stderr=writer) as child:
            try:
                assert select.select([child.stdout], [], [], 5)[0]
                assert child.stdout.readline() == b"Relay running\n"
                assert fcntl.fcntl(writer, fcntl.F_GETFL) == flags
                child.communicate(b"stop\n", timeout=5)
                assert fcntl.fcntl(writer, fcntl.F_GETFL) == flags
                assert select.select([reader], [], [], 1)[0]
                message = os.read(reader, 4096)
                assert child.returncode == 0 and message == b"Caller stderr still open\n", message
            finally:
                if child.poll() is None:
                    child.kill()
                    child.wait()
    finally:
        os.close(reader)
        os.close(writer)
    print("Relay preserved caller stderr flags during use and after shutdown.", flush=True)


def write_fixture_inputs(git, tree, home):
    sources = "examples/study-native/sources/rubric"
    for path in (f"{sources}/responses_demo.csv", f"{sources}/rubric_12_traits.yaml",
                 f"{sources}/prompts/one_trait_score_only.txt",
                 "tests/fixtures/decisions_parity/run_offline.py",
                 "tests/fixtures/openai_decisions/sitecustomize.py"):
        (home / Path(path).name).write_bytes(subprocess.check_output([*git, "show", f"{tree}:{path}"]))
    with (home / "responses_demo.csv").open(newline="", encoding="utf-8") as fixture:
        rows = csv.DictReader(fixture)
        row, = rows
        with (home / "responses.csv").open("w", newline="", encoding="utf-8") as output:
            writer = csv.DictWriter(output, fieldnames=rows.fieldnames)
            writer.writeheader()
            writer.writerows([row, dict(row, item_id="essay_demo_002")])
    context = (home / "one_trait_score_only.txt").read_text(encoding="utf-8").split("{{ rubric }}")[0]
    (home / "question.txt").write_text(context + "{{ rubric }}\n\n{{ output_instructions }}", encoding="utf-8")


def verify_bound_backend(scripts, wheel, checkout):
    verify = runpy.run_path(str(scripts / "check-installed-backend.py"))["verify_scoped_wheel"]
    git = ["git", "--no-replace-objects", "-C", checkout]
    common_role = "gemini_decisions_results_backend"
    compatibility = json.loads((scripts.parent / "inst/compatibility.json").read_text())
    head = subprocess.check_output([*git, "rev-parse", "HEAD"], text=True).strip()
    role = common_role if head == compatibility[common_role]["commit"] else "bound_decisions_progress_backend"
    pin = verify(scripts, wheel, role)
    commit = pin["commit"]
    ref = commit if subprocess.run([*git, "cat-file", "-e", commit],
                                   stderr=subprocess.DEVNULL).returncode == 0 else "HEAD"
    tree = subprocess.check_output([*git, "rev-parse", f"{ref}^{{tree}}"], text=True).strip()
    assert tree == pin["tree"]
    source_paths = subprocess.check_output(
        [*git, "ls-tree", "-r", "--name-only", tree, "src/judgmentllm"], text=True
    ).splitlines()
    # The accepted tree's hatch wheel configuration excludes these sources.
    package = {p.removeprefix("src/") for p in source_paths
               if "/study/" not in p and p != "src/judgmentllm/keyring.py"}
    with ZipFile(wheel) as archive:
        assert package == {p for p in archive.namelist() if p.startswith("judgmentllm/")}
        for path in sorted(package):
            assert archive.read(path) == subprocess.check_output([*git, "show", f"{tree}:src/{path}"]), path
    print(f"Verified {len(package)} package files against the accepted tree {tree} for {commit}.", flush=True)
    return git, tree


def check_bound(scripts, wheel, home, checkout):
    git, tree = verify_bound_backend(scripts, wheel, checkout)
    write_fixture_inputs(git, tree, home)
    wrapper = home / "judgmentllm-bound"
    wrapper.write_bytes(f"#!{sys.executable} -IB\n".encode() + Path(__file__).read_bytes())
    wrapper.chmod(0o700)
    script = scripts / "check-bound-decisions-progress.R"

    def run(case, stderr=subprocess.PIPE):
        started = monotonic()
        interactive = case.endswith("-gated") or case == "quiet"
        invocation = (["R", "--vanilla", "--interactive", "--no-echo", "--args"] if interactive
                      else ["Rscript", "--vanilla", script])
        with script.open() as source, subprocess.Popen(
            [*invocation, wrapper, case], stdin=source if interactive else subprocess.DEVNULL,
            stdout=subprocess.PIPE, stderr=stderr,
        ) as child:
            try:
                early = (observe_gated(child, home / f"fixture-{case}", case,
                                       preparing=b"Scoring opening the original preparation",
                                       wait_for_send=True)
                         if case.endswith("-gated") else b"")
                # Recovery checks status, three resumes and rejected publication
                # in one R process. Only its outer test deadline needs extra time.
                recovery = case in ("recover-live-lost", "recover-bulk-lost")
                stdout, remaining = child.communicate(timeout=60 if recovery else 45)
                if case == "independent":
                    timing = re.search(rb"^Independent score [0-9]+[.][0-9]{2}s$", stdout, re.M)
                    if timing:
                        print(timing[0].decode(), flush=True)
                assert child.returncode == 0, (case, child.returncode, monotonic() - started)
                assert f"{case} checked original bound scoring outcome".encode() in stdout
                lines = (early + (remaining or b"")).splitlines()
                assert all(line.startswith(b"Scoring ") for line in lines), (case, lines)
                if case.endswith("-gated"):
                    assert any(line.startswith(b"Scoring settled ") for line in lines)
                elif case.startswith("recover-"):
                    assert sum(line.startswith(b"Scoring partial ") for line in lines) == 1
                    assert b"logical tasks completed 12" in lines[-1]
                    assert b"physical submissions unresolved 1" in lines[-1]
                elif case.endswith("-lost"):
                    assert len(lines) == 2 and lines[-1].startswith(b"Scoring executing ")
                else:
                    assert not lines, case
            finally:
                if child.poll() is None:
                    child.kill()
                    child.wait()
        print(f"{case}: installed bound scoring check passed in {monotonic() - started:.2f}s.", flush=True)

    for case in ("live-gated", "bulk-gated", "quiet", "scripted", "independent",
                 "live-lost", "bulk-lost", "recover-live-lost", "recover-bulk-lost", "publish", "reopen"):
        run(case)
    reader, writer = os.pipe()
    os.close(reader)
    try:
        run("dropped", stderr=writer)
    finally:
        os.close(writer)

    for case, expected in {
        "live-gated": ["progress", "quiet"], "bulk-gated": ["progress", "quiet"],
        "quiet": ["quiet"], "scripted": ["quiet"], "independent": ["quiet", "quiet"],
        "live-lost": ["progress", "progress", "quiet", "progress"],
        "bulk-lost": ["progress", "progress", "quiet", "progress"],
        "dropped": ["progress", "quiet"],
    }.items():
        assert (home / f"fixture-{case}" / "starts").read_text().splitlines() == expected
    assert not list(home.rglob("unexpected-credential-lookup"))


def check(scripts, wheel, home, checkout):
    verify = runpy.run_path(str(scripts / "check-installed-backend.py"))["verify_scoped_wheel"]
    pin = verify(scripts, wheel, "scoring_receipt_progress_backend")
    git = ["git", "--no-replace-objects", "-C", checkout]
    commit = pin["commit"]
    assert subprocess.check_output([*git, "rev-parse", f"{commit}^{{tree}}"], text=True).strip() == pin["tree"]
    print(f"Verified JudgmentLLM {commit} wheel {pin['wheel_sha256']}.", flush=True)
    write_fixture_inputs(git, commit, home)

    if legacy := os.environ.get("RUBRICLLM_TEST_SCORING_LEGACY_CONSOLE"):
        (home / "legacy-console.txt").write_text(str(Path(legacy).resolve()), encoding="utf-8")
    wrapper = home / "judgmentllm-progress-current"
    legacy_wrapper = home / "judgmentllm-progress-legacy"
    for path in (wrapper, legacy_wrapper):
        path.write_bytes(f"#!{sys.executable} -IB\n".encode() + Path(__file__).read_bytes())
        path.chmod(0o700)
    script = scripts / "check-scoring-progress.R"
    check_stderr_flags()
    cases = ["live-gated", "bulk-gated", "live-partial", "bulk-partial",
             "quiet", "scripted", "explicit", "legacy", "interrupt", "reopen",
             "stopped-completion", "stopped-interrupt"]
    for case in cases:
        stderr = run_case(home, script, legacy_wrapper if case == "legacy" else wrapper,
                          case, subprocess.PIPE)
        if case in ("quiet", "scripted", "legacy", "reopen") or case.startswith("stopped-"):
            assert not stderr, case
        else:
            lines = stderr.splitlines()
            assert lines and all(line.startswith(b"Scoring ") for line in lines), case
            if case.endswith("-partial"):
                assert any(line.startswith(b"Scoring partial ") for line in lines)
        print(f"{case}: installed R check passed.", flush=True)

    for case in ("closed", "full"):
        reader, writer = os.pipe()
        try:
            if case == "closed":
                os.close(reader)
                reader = None
            else:
                os.set_blocking(writer, False)
                try:
                    while True:
                        os.write(writer, b"x" * 512)
                except BlockingIOError:
                    os.set_blocking(writer, True)
            run_case(home, script, wrapper, case, writer)
        finally:
            if reader is not None:
                os.close(reader)
            os.close(writer)
        print(f"{case}: output sink left the original receipt and exit intact.", flush=True)


if __name__ == "__main__":
    sys.exit(fixture_console())

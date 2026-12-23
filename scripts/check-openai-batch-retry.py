"""Installed rubricLLM retry under the Linux installed-backend harness."""
import hashlib
import json
import os
from pathlib import Path
import runpy
import shlex
import subprocess
import sys


POSTS = [("POST", "/v1/files"), ("POST", "/v1/batches")]
KEY = "synthetic-batch-key"


def fixture_cli(backend, root, console, args):
    sys.path.insert(0, str(backend / "scripts"))
    import openai_batch_fixture as fixture

    class ScoredService(fixture.Service):
        def request(self, request):
            # The synthetic provider builds results from its own uploaded file.
            if request.method == "POST" and request.url.path == "/v1/batches":
                body, _ = self.file(json.loads(request.content)["input_file_id"])
                score = json.dumps({"scores": [
                    {"trait_id": trait, "category_label": self.get("category_label", "low")}
                    for trait in ("01", "02")
                ]})
                with self.connect() as db:
                    db.executemany("INSERT INTO outputs VALUES (?,?)", [
                        (json.loads(row)["custom_id"], score) for row in body.splitlines()
                    ])
            return super().request(request)

    fixture.Service = ScoredService
    os.environ["JUDGMENTLLM_TEST_OPENAI_STUDY"] = "1"
    if (root / "cut").exists():
        cut = (root / "cut").read_text()
        if cut == "after-sixth-create-receipt":
            from judgmentllm.execution.openai_batch import OpenAIBatchSession

            checkpoint = OpenAIBatchSession.checkpoint

            def interrupt(session, stage, identity):
                if (stage == "after_batch_operation_receipt" and
                        ScoredService(root / "service.sqlite").events().count(POSTS[1]) == 6):
                    os._exit(77)
                checkpoint(session, stage, identity)

            OpenAIBatchSession.checkpoint = interrupt
        else:
            os.environ["JUDGMENTLLM_TEST_OPENAI_CUT"] = cut
    sys.argv = [fixture.__file__, "cli", str(root), str(console), *args]
    fixture.main()


def retry_fixture(root, case, backend, console, *, waves=False):
    sys.path.insert(0, str(backend / "scripts"))
    from openai_batch_fixture import Service

    service = Service(root / "service.sqlite")
    launcher = root / "judgmentllm"
    command = shlex.join(map(str, (sys.executable, "-IB", Path(__file__).resolve(),
                                   "cli", backend, root, console)))
    launcher.write_text(
        '#!/bin/sh\n'
        '[ -z "${ANTHROPIC_API_KEY+x}" ] || exit 76\n'
        'case "$1 $2" in\n'
        '  "batch submit"|"batch resume"|"batch collect"|"batch retry")\n'
        '    for arg; do\n'
        '      if [ "$arg" = "--inspect" ] || [ "$arg" = "--help" ]; then\n'
        '        [ -z "${OPENAI_API_KEY+x}" ] || exit 76\n'
        '      fi\n'
        '      case "$arg" in synthetic-*key) exit 76 ;; esac\n'
        '    done ;;\n'
        '  *) [ -z "${OPENAI_API_KEY+x}" ] || exit 76 ;;\n'
        'esac\n'
        f'export HOME={shlex.quote(str(root))} PYTHONDONTWRITEBYTECODE=1\n'
        f'exec {command} "$@"\n', encoding="utf-8",
    )
    launcher.chmod(0o700)
    r_check = Path(__file__).with_suffix(".R").resolve()
    environment = {
        "PATH": f"{root}{os.pathsep}{os.environ['PATH']}", "HOME": str(root), "TMPDIR": str(root),
        "LANG": "C.UTF-8",
        **{name: os.environ[name] for name in ("R_LIBS", "R_LIBS_USER", "R_LIBS_SITE") if name in os.environ},
        "ANTHROPIC_API_KEY": "synthetic-other-provider-key",
    }

    def run(phase, key=KEY):
        env = dict(environment)
        if key is not None:
            env["OPENAI_API_KEY"] = key
        script = r_check.with_name("check-openai-wave-retry.R") if waves else r_check
        subprocess.run(["Rscript", "--vanilla", script, phase, case],
                       check=True, cwd=root, env=env, timeout=120)
        assert not (root / "forbidden-io").exists()

    def posts():
        return [event for event in service.events() if event[0] == "POST"]

    return service, run, posts


def expire(service, index, successes):
    output, _ = service.file(f"file-output_{index}")
    rows = output.splitlines(keepends=True)
    good = b"".join(rows[:successes])
    failed = [json.loads(row)["custom_id"] for row in rows[successes:]]
    errors = b"".join(json.dumps({
        "custom_id": member, "response": None,
        "error": {"code": "batch_expired", "message": "Synthetic expiration"},
    }).encode().ljust(256) + b"\n" for member in failed)
    service.file(f"file-output_{index}", body=good, declared=len(good))
    service.file(f"file-error_{index}", body=errors, declared=len(errors))
    job_id = f"batch_{index}"
    with service.connect() as db:
        job = json.loads(db.execute("SELECT body FROM jobs WHERE id=?", (job_id,)).fetchone()[0])
        job["status"] = "expired"
        db.execute("UPDATE jobs SET body=? WHERE id=?", (json.dumps(job), job_id))
    return failed


def check_case(root, case, backend, console):
    service, run, posts = retry_fixture(root, case, backend, console)
    run("prepare", None)
    assert service.events() == []
    service.set("initial_status", "in_progress")
    run("submit")
    assert posts() == POSTS
    failed = expire(service, 1, successes=1)
    run("original")
    original_ref = root / "store/rubricllm-batch-result-reference.json"
    original_bytes = original_ref.read_bytes()
    before = service.events()
    run("inspect")
    assert service.events() == before
    run("wrong_key", "synthetic-replacement-key")
    assert service.events() == before + [("LOOKUP", "openai")]
    service.set("initial_status", "completed" if case == "sequence" else "in_progress")

    if case == "sequence":
        run("original_after_refusal")
        assert posts() == POSTS and original_ref.read_bytes() == original_bytes
        run("selected_first")
        run("selected_collected")
        assert posts() == POSTS * 2
        before = service.events()
        run("remaining_inspect", None)
        assert service.events() == before
        service.set("initial_status", "in_progress")
        run("remaining_retry")
    elif case == "selected":
        cut = root / "cut"
        cut.write_text("after_openai_retry_attempts")
        run("interrupted")
        cut.unlink()
        assert posts() == POSTS
    else:
        service.set("lose_create_ack", True)
        run("lost")
        assert posts() == POSTS * 2
        service.set("lose_create_ack", False)
        before = service.events()
        run("wrong_key", "synthetic-replacement-key")
        assert service.events() == before + [("LOOKUP", "openai")]
        service.set("incomplete_batch_listing", True)
        run("uncertain")
        assert posts() == POSTS * 2
        service.set("incomplete_batch_listing", False)

    rounds = 3 if case == "sequence" else 2
    if case != "sequence":
        run("recover")
    assert posts() == POSTS * rounds
    first = {row["custom_id"]: row for row in map(json.loads, service.file("file-input_1")[0].splitlines())}
    retry = list(map(json.loads, service.file("file-input_2")[0].splitlines()))
    def exact_members(rows, keys):
        assert len(rows) == len(keys)
        authorized = [first[member] for member in keys]
        for row in rows:
            assert row["custom_id"] not in first
            i = next(i for i, original in enumerate(authorized)
                     if {**original, "custom_id": row["custom_id"]} == row)
            authorized.pop(i)

    exact_members(retry, failed if case == "all" else failed[1:])
    if case == "sequence":
        remaining = list(map(json.loads, service.file("file-input_3")[0].splitlines()))
        exact_members(remaining, failed[:1])
        assert remaining[0]["custom_id"] != retry[0]["custom_id"]
    # A provider job still in progress produces a bound partial audit. A local
    # deadline that expires before receipt verification cannot produce that cut.
    run("pending_collection")
    assert posts() == POSTS * rounds and original_ref.read_bytes() == original_bytes
    with service.connect() as db:
        job_id = f"batch_{rounds}"
        job = json.loads(db.execute("SELECT body FROM jobs WHERE id=?", (job_id,)).fetchone()[0])
        assert job["status"] == "in_progress"
        job["status"] = "completed"
        db.execute("UPDATE jobs SET body=? WHERE id=?", (json.dumps(job), job_id))
    run("collect")
    assert posts() == POSTS * rounds and original_ref.read_bytes() == original_bytes
    before = service.events()
    run("reopen", None)
    assert service.events() == before


def check_wave_case(root, case, backend, console):
    service, run, posts = retry_fixture(root, case, backend, console, waves=True)
    queue_refusal = case == "queue-refusal"
    service.set("original_wave_members", 2)
    service.set("initial_status", "expired")
    run("prepare", None)
    assert service.events() == []
    run("submit")
    assert posts() == POSTS
    failed_first = expire(service, 1, successes=1)
    run("partial_collect")
    before = service.events()
    def snapshot():
        return {
            path.relative_to(root): hashlib.sha256(path.read_bytes()).digest()
            for path in (root / "store").rglob("*") if path.is_file()
        }
    store_before = snapshot()
    run("partial_inspect", None)
    assert service.events() == before and snapshot() == store_before
    run("advance")
    assert posts() == POSTS * 2
    failed_second = expire(service, 2, successes=0)
    run("original_collect")
    original_ref = root / "store/rubricllm-batch-result-reference.json"
    original_bytes = original_ref.read_bytes()
    before = service.events()
    store_before = snapshot()
    run("settled_inspect", None)
    assert service.events() == before and snapshot() == store_before
    run("wrong_key", "synthetic-replacement-key")
    assert service.events() == before + [("LOOKUP", "openai")]
    if not queue_refusal:
        run("oversize")
    assert posts() == POSTS * 2

    service.set("initial_status", "completed")
    service.set("category_label", "high")
    cut = root / "cut"
    cut.write_text("after_openai_retry_attempts", encoding="utf-8")
    run("interrupted")
    cut.unlink()
    run("collect_unaccepted")
    assert posts() == POSTS * 2
    service.set("lose_create_ack", True)
    run("lost")
    service.set("lose_create_ack", False)
    assert posts() == POSTS * 3
    service.set("incomplete_batch_listing", True)
    if queue_refusal:
        before = service.events()
        run("queue_blocked")
        assert service.events() == before + [("LOOKUP", "openai")]
        plans = [json.loads(path.read_bytes()) for path in
                 (root / "store/.rubricllm-openai-retry").glob("selection-*.json")]
        blocked, = (plan for plan in plans if not plan["item_ids"])
        assert len(blocked["request_uids"]) == 2
        (root / "blocked-id.txt").write_text(blocked["retry_id"] + "\n")
    run("uncertain")
    assert posts() == POSTS * 3
    service.set("incomplete_batch_listing", False)
    run("recover")
    assert posts() == POSTS * 3

    # Report a real zero on the selected retry and leave absent usage on
    # the original expired attempts.
    raw, _ = service.file("file-output_3")
    row = json.loads(raw)
    row["response"]["body"]["usage"]["input_tokens_details"]["cached_tokens"] = 0
    raw = json.dumps(row).encode() + b"\n"
    service.file("file-output_3", body=raw, declared=len(raw))
    run("collect_selected")
    if queue_refusal:
        assert posts() == POSTS * 3
        run("retry_other")
        assert posts() == POSTS * 4
        run("collect_other")
        assert posts() == POSTS * 4
        before = service.events()
        store_before = snapshot()
        run("inspect_remaining", None)
        assert service.events() == before and snapshot() == store_before
    run("retry_remaining")
    run("collect_final")
    retry_sizes = (1, 1, 1) if queue_refusal else (1, 2)
    total_jobs = 2 + len(retry_sizes)
    assert posts() == POSTS * total_jobs and original_ref.read_bytes() == original_bytes
    before = service.events()
    store_before = snapshot()
    run("reopen", None)
    assert service.events() == before and snapshot() == store_before

    def members(index):
        return {row["custom_id"]: row for row in map(
            json.loads, service.file(f"file-input_{index}")[0].splitlines()
        )}

    originals = members(1) | members(2)
    failed = set(failed_first + failed_second)
    retried = set()
    retry_keys = set()
    for index, size in enumerate(retry_sizes, 3):
        wave = members(index)
        assert len(wave) == size
        assert not wave.keys() & (originals.keys() | retry_keys)
        retry_keys.update(wave)
        parents = {
            key for key in failed
            if any({**originals[key], "custom_id": member} == row for member, row in wave.items())
        }
        assert len(parents) == len(wave) and not parents & retried
        if queue_refusal and index == 4:
            assert parents == set(failed_first)
        if not queue_refusal and index == 4:
            assert parents & set(failed_first) and parents & set(failed_second)
        retried.update(parents)
    assert retried == failed
    print(f"PASS {case}: {total_jobs} uploads and creates, exact original request bodies "
          "and read-only R inspection", flush=True)


def check_retry_wait(root, service, run, posts):
    fault = root / "cut"
    selections = root / "store/.rubricllm-openai-retry"
    before = service.events()
    run("wait_unsaved")
    assert service.events() == before and not selections.exists()
    fault.write_text("after_openai_retry_attempts", encoding="utf-8")
    run("partition_interrupt")
    fault.unlink()
    assert posts() == POSTS * 3
    (saved_selection,) = selections.glob("selection-*.json")
    selection_bytes = saved_selection.read_bytes()
    before = service.events()
    run("wait_mismatch")
    assert service.events() == before
    run("partition_collect")
    assert posts() == POSTS * 3

    service.set("initial_status", "in_progress")
    fault.write_text("retry_wait_clock", encoding="utf-8")
    run("wait_first")
    fault.unlink()
    assert posts() == POSTS * 4
    expire(service, 4, successes=1)
    run("partition_settle_accepted")
    assert posts() == POSTS * 4

    service.set("initial_status", "completed")
    service.set("lose_create_ack", True)
    run("wait_lost")
    service.set("lose_create_ack", False)
    service.set("incomplete_batch_listing", True)
    run("wait_wrong_key", "synthetic-replacement-key")
    run("wait_lost")
    run("partition_collect")
    assert posts() == POSTS * 5

    service.set("incomplete_batch_listing", False)
    service.set("initial_status", "in_progress")
    fault.write_text("after-sixth-create-receipt", encoding="utf-8")
    run("wait_interrupt")
    fault.unlink()
    assert posts() == POSTS * 6
    fault.write_text("retry_wait_clock", encoding="utf-8")
    run("wait_all_accepted")
    fault.unlink()
    assert posts() == POSTS * 6

    with service.connect() as db:
        db.execute("UPDATE jobs SET body=json_set(body, '$.status', 'completed') WHERE id='batch_6'")
    run("wait_settled")
    run("partition_final")
    run("wait_settled")
    assert posts() == POSTS * 6
    assert list(selections.glob("selection-*.json")) == [saved_selection]
    assert saved_selection.read_bytes() == selection_bytes
    before = service.events()
    run("wait_reopen", None)
    assert service.events() == before


def check_partitioned_case(root, backend, console, *, wait=False):
    service, run, posts = retry_fixture(root, "partitioned", backend, console, waves=True)
    service.set("original_wave_members", 2)
    service.set("initial_status", "expired")
    run("prepare", None)
    assert service.events() == []
    run("submit")
    failed = set(expire(service, 1, successes=1))
    run("partial_collect")
    assert posts() == POSTS
    run("advance")
    failed.update(expire(service, 2, successes=0))
    run("partition_collect")
    assert posts() == POSTS * 2
    run("partition_original_advance")
    failed.update(expire(service, 3, successes=0))
    run("original_collect")
    original_ref = root / "store/rubricllm-batch-result-reference.json"
    original_bytes = original_ref.read_bytes()
    before = service.events()
    run("partition_inspect", None)
    assert service.events() == before
    service.set("category_label", "high")
    if wait:
        check_retry_wait(root, service, run, posts)
    else:
        check_one_step_partition(service, run, posts, root, before)
    assert posts() == POSTS * 6 and original_ref.read_bytes() == original_bytes
    before = service.events()
    run("partition_reopen", None)
    assert service.events() == before

    def members(index):
        return {row["custom_id"]: row for row in map(
            json.loads, service.file(f"file-input_{index}")[0].splitlines()
        )}

    originals = members(1) | members(2) | members(3)
    seen = set(originals)
    for index, size in enumerate((2, 2, 1), 4):
        wave = members(index)
        assert len(wave) == size and not wave.keys() & seen
        seen.update(wave)
        for key, row in wave.items():
            original = next(parent for parent in failed
                            if {**originals[parent], "custom_id": key} == row)
            failed.remove(original)
    assert not failed
    print("PASS partitioned: three bounded follow-ups and exactly six upload/create pairs",
          flush=True)


def check_one_step_partition(service, run, posts, root, before):
    run("partition_wrong_key", "synthetic-replacement-key")
    assert service.events() == before + [("LOOKUP", "openai")]

    service.set("initial_status", "in_progress")
    run("partition_first")
    run("partition_pending")
    run("partition_collect")
    assert posts() == POSTS * 4
    expire(service, 4, successes=1)
    run("partition_settle_accepted")
    assert posts() == POSTS * 4

    service.set("initial_status", "completed")
    service.set("lose_create_ack", True)
    run("partition_lost")
    assert posts() == POSTS * 5, posts()
    service.set("lose_create_ack", False)
    service.set("incomplete_batch_listing", True)
    run("partition_wrong_key", "synthetic-replacement-key")
    run("partition_lost")
    run("partition_collect")
    assert posts() == POSTS * 5
    service.set("incomplete_batch_listing", False)
    run("partition_recover")
    assert posts() == POSTS * 5
    run("partition_settle_accepted")
    assert posts() == POSTS * 5

    fault = root / "cut"
    fault.write_text("after-sixth-create-receipt", encoding="utf-8")
    run("partition_interrupt")
    fault.unlink()
    assert posts() == POSTS * 6
    run("partition_recover_final")
    run("partition_final")


def check(scripts, wheel, home, checkout, verify_scoped_wheel, *, waves=False, partitioned=False, wait=False):
    role = ("openai_retry_wait_backend" if wait else "openai_partitioned_retry_backend" if partitioned else
            "openai_wave_retry_backend" if waves else "ordinary_openai_multi_job_backend")
    pin = verify_scoped_wheel(scripts, wheel, role)
    git = ["git", "--no-replace-objects", "-C", checkout]
    tree = subprocess.check_output([*git, "rev-parse", f"{pin['commit']}^{{tree}}"], text=True).strip()
    if tree != pin["tree"]:
        raise SystemExit("The Responses Batch retry fixture tree differs from the reviewed pin.")
    backend = home / "backend-fixture"
    fixture = backend / "scripts" / "openai_batch_fixture.py"
    fixture.parent.mkdir(parents=True)
    fixture.write_bytes(subprocess.check_output([*git, "show", f"{tree}:scripts/openai_batch_fixture.py"]))
    print(f"Verified JudgmentLLM {pin['commit']} and synthetic fixture tree {tree}.", flush=True)
    console = Path(sys.executable).with_name("judgmentllm")
    if partitioned:
        root = home / "partitioned"
        root.mkdir()
        check_partitioned_case(root, backend, console, wait=wait)
        return
    for case in (("waves", "queue-refusal") if waves else ("selected", "all", "sequence")):
        root = home / case
        root.mkdir()
        if waves:
            check_wave_case(root, case, backend, console)
        else:
            check_case(root, case, backend, console)


def check_expanded_original_gate(backend, expanded, root):
    # Run in the reviewed historical wheel's environment to create a real
    # single-job receipt and settled cut via the existing synthetic fixture.
    guard = Path(__file__).with_name("check-installed-backend.py")
    runpy.run_path(str(guard))["block_sockets"]()
    policy = json.loads((Path(__file__).resolve().parents[1] / "inst/compatibility.json").read_text())
    console = Path(sys.executable).absolute().with_name("judgmentllm")
    for executable, role in [(console, "ordinary_openai_multi_job_backend"),
                             (expanded, "openai_expanded_original_wave_backend")]:
        identity = json.loads(subprocess.check_output([executable, "installed-identity", "--json"]))
        assert identity["data"]["package_payload_sha256"] == policy[role]["package_payload_sha256"]

    root.mkdir()
    service, run, posts = retry_fixture(root, "selected", backend, console)
    run("prepare", None)
    service.set("initial_status", "in_progress")
    run("submit")
    expire(service, 1, successes=1)
    run("original")
    assert posts() == POSTS
    before = service.events()
    run("inspect", None)
    assert service.events() == before

    probe = root / "expanded-judgmentllm"
    calls = root / "expanded-commands"
    probe.write_text(
        "#!/bin/sh\n"
        f"printf '%s\\n' \"$1\" >> {shlex.quote(str(calls))}\n"
        f'exec {shlex.quote(str(expanded))} "$@"\n',
        encoding="utf-8",
    )
    probe.chmod(0o700)
    run("expanded_gate")
    commands = calls.read_text().splitlines()
    assert set(commands) == {"--version", "installed-identity"}, commands
    assert service.events() == before
    assert not (root / "store/.rubricllm-openai-retry").exists()
    print("PASS historical pin inspected its single job; #274 inspection and retry stopped at identity", flush=True)


if __name__ == "__main__":
    if sys.argv[1:2] == ["--expanded-original-gate"]:
        # Arguments: historical backend source, exact #274 console, new scratch directory.
        check_expanded_original_gate(*(Path(arg).resolve() for arg in sys.argv[2:]))
        raise SystemExit(0)
    if sys.argv[1:2] != ["cli"]:
        raise SystemExit("Use check-installed-backend.sh --openai-batch-retry.")
    fixture_cli(*map(Path, sys.argv[2:5]), sys.argv[5:])

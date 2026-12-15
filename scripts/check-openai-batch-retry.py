"""Installed rubricLLM retry under the Linux installed-backend harness."""
import json
import os
from pathlib import Path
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
                    {"trait_id": trait, "category_label": "low"} for trait in ("01", "02")
                ]})
                with self.connect() as db:
                    db.executemany("INSERT INTO outputs VALUES (?,?)", [
                        (json.loads(row)["custom_id"], score) for row in body.splitlines()
                    ])
            return super().request(request)

    fixture.Service = ScoredService
    os.environ["JUDGMENTLLM_TEST_OPENAI_STUDY"] = "1"
    if (root / "cut").exists():
        os.environ["JUDGMENTLLM_TEST_OPENAI_CUT"] = (root / "cut").read_text()
    sys.argv = [fixture.__file__, "cli", str(root), str(console), *args]
    fixture.main()


def check_case(root, case, backend, console):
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
        '  "batch submit"|"batch collect"|"batch retry")\n'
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
        subprocess.run(["Rscript", "--vanilla", r_check, phase, case],
                       check=True, cwd=root, env=env, timeout=120)
        assert not (root / "forbidden-io").exists()

    def posts():
        return [event for event in service.events() if event[0] == "POST"]

    run("prepare", None)
    assert service.events() == []
    service.set("initial_status", "in_progress")
    run("submit")
    assert posts() == POSTS
    output, _ = service.file("file-output_1")
    good, *expired = output.splitlines(keepends=True)
    failed = [json.loads(row)["custom_id"] for row in expired]
    errors = b"".join(json.dumps({
        "custom_id": member, "response": None,
        "error": {"code": "batch_expired", "message": "Synthetic expiration"},
    }).encode().ljust(256) + b"\n" for member in failed)
    service.file("file-output_1", body=good, declared=len(good))
    service.file("file-error_1", body=errors, declared=len(errors))
    with service.connect() as db:
        job = json.loads(db.execute("SELECT body FROM jobs WHERE id='batch_1'").fetchone()[0])
        job["status"] = "expired"
        db.execute("UPDATE jobs SET body=? WHERE id='batch_1'", (json.dumps(job),))
    run("original")
    original_ref = root / "store/rubricllm-batch-result-reference.json"
    original_bytes = original_ref.read_bytes()
    before = service.events()
    run("inspect")
    assert service.events() == before
    run("wrong_key", "synthetic-replacement-key")
    assert service.events() == before + [("LOOKUP", "openai")]
    service.set("initial_status", "completed")

    if case == "sequence":
        run("original_after_refusal")
        assert posts() == POSTS and original_ref.read_bytes() == original_bytes
        run("selected_first")
        run("selected_collected")
        assert posts() == POSTS * 2
        before = service.events()
        run("remaining_inspect", None)
        assert service.events() == before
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
    run("collect")
    assert posts() == POSTS * rounds and original_ref.read_bytes() == original_bytes
    before = service.events()
    run("reopen", None)
    assert service.events() == before


def check(scripts, wheel, home, checkout, verify_scoped_wheel):
    pin = verify_scoped_wheel(scripts, wheel, "ordinary_openai_multi_job_backend")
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
    for case in ("selected", "all", "sequence"):
        root = home / case
        root.mkdir()
        check_case(root, case, backend, console)


if __name__ == "__main__":
    if sys.argv[1:2] != ["cli"]:
        raise SystemExit("Use check-installed-backend.sh --openai-batch-retry.")
    fixture_cli(*map(Path, sys.argv[2:5]), sys.argv[5:])

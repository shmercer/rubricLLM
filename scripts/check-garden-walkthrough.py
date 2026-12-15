"""Run the installed public sections with the reviewed synthetic transport."""
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

scripts = Path(__file__).resolve().parent

def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module

installed = load("installed", scripts / "check-installed-backend.py")
retry = load("retry", scripts / "check-openai-batch-retry.py")
wheel, checkout = map(Path, sys.argv[1:3])
installed.block_sockets()
pin = installed.verify_scoped_wheel(scripts, wheel, "openai_wave_retry_backend")
tree = subprocess.check_output(["git", "-C", str(checkout), "rev-parse",
                                pin["commit"] + "^{tree}"], text=True).strip()
assert tree == pin["tree"]
with tempfile.TemporaryDirectory() as tmp:
    home = Path(tmp)
    backend = home / "backend"
    fixture = backend / "scripts" / "openai_batch_fixture.py"
    fixture.parent.mkdir(parents=True)
    fixture.write_bytes(subprocess.check_output(["git", "-C", str(checkout), "show",
                                                  tree + ":scripts/openai_batch_fixture.py"]))
    for case in ("single", "waves"):
        root = home / case
        root.mkdir()
        service, _, posts = retry.retry_fixture(root, case, backend,
                                                Path(sys.executable).with_name("judgmentllm"), waves=True)
        if case == "waves":
            service.set("original_wave_members", 2)
        service.set("initial_status", "in_progress" if case == "single" else "expired")

        def run(stage, key=True, expect=None):
            env = {"PATH": str(root) + os.pathsep + os.environ["PATH"], "HOME": str(root),
                   "TMPDIR": str(root), "LANG": "C.UTF-8", "GARDEN_CASE": case,
                   **{k: os.environ[k] for k in ("R_LIBS", "R_LIBS_SITE", "R_LIBS_USER") if k in os.environ}}
            if key:
                env["OPENAI_API_KEY"] = retry.KEY
            if expect:
                env["GARDEN_EXPECT"] = expect
            subprocess.run(["Rscript", "--vanilla", str(scripts / "check-garden-walkthrough.R"),
                            stage], cwd=root, env=env, check=True, timeout=120)

        run("setup", False)
        assert list(service.events()) == []
        run("submit")
        run("submit", expect="duplicate")
        assert posts() == retry.POSTS
        reference = root / "garden-batch/rubricllm-batch-result-reference.json"
        if case == "single":
            run("collect", expect="partial")
            run("partial", False)
            run("report", False, expect="unsettled")
            run("select", False, expect="unsettled")
            assert posts() == retry.POSTS
            # Complete the already accepted synthetic job, without a new POST.
            with service.connect() as db:
                job = json.loads(db.execute("SELECT body FROM jobs WHERE id=?", ("batch_1",)).fetchone()[0])
                job["status"] = "completed"
                db.execute("UPDATE jobs SET body=? WHERE id=?", (json.dumps(job), "batch_1"))
            for _ in range(4):
                run("collect")
                if reference.exists():
                    break
            assert reference.exists()
            run("select", False)
            run("retry", False)  # The empty selection must skip safely.
            before = list(service.events())
            run("report", False)
            assert service.events() == before and posts() == retry.POSTS
            print("PASS one original job, no named partial, no retry, offline original reopening", flush=True)
            continue

        retry.expire(service, 1, successes=1)
        run("collect", expect="partial")
        run("partial", False)
        run("report", False, expect="unsettled")
        run("select", False, expect="unsettled")
        assert posts() == retry.POSTS
        run("advance")
        assert posts() == retry.POSTS * 2
        retry.expire(service, 2, successes=0)
        run("collect")
        for _ in range(3):
            if reference.exists():
                break
            run("advance")
            run("collect")
        assert reference.exists()
        assert posts() == retry.POSTS * 2
        before = list(service.events())
        run("report", False)
        assert service.events() == before
        service.set("initial_status", "completed")
        service.set("category_label", "high")
        for attempt in range(3):
            run("select", False)
            if attempt > 0:
                run("combined", False, expect="pending")
            if attempt == 0:
                cut = root / "cut"
                cut.write_text("after_openai_retry_attempts", encoding="utf-8")
                run("retry", expect="interrupted")
                cut.unlink()
                run("combined", False, expect="pending")
                run("collect_retry")  # Recovery has not yet confirmed acceptance.
                assert posts() == retry.POSTS * 2
                plans = list((root / "garden-batch/.rubricllm-openai-retry").glob("selection-*.json"))
                assert len(plans) == 1
                registered = json.loads(plans[0].read_text())["retry_id"]
            run("retry")
            if attempt == 0:
                assert (root / "recovered-retry-id.txt").read_text().strip() == registered
            expected_posts = retry.POSTS * (3 + attempt)
            assert posts() == expected_posts
            run("collect_retry")
            accepted = root / "garden-batch/retry-accepted.rds"
            for _ in range(3):
                if not accepted.exists():
                    break
                run("advance")
                run("collect_retry")
            assert not accepted.exists() and posts() == expected_posts
        before = list(service.events())
        run("report", False)
        run("combined", False)
        assert service.events() == before
        assert not (root / "forbidden-io").exists()
        print("PASS two original jobs, registered retry recovery, three retry jobs, offline reopening", flush=True)

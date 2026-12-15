"""Exercise the installed R retry entry point with the pinned Messages fixture."""

import json
import os
import runpy
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile


def check(scripts, wheel, home, checkout, verify_scoped_wheel):
    pin = verify_scoped_wheel(scripts, wheel, "anthropic_batch_retry_backend")
    git = ["git", "--no-replace-objects", "-C", checkout]
    commit = pin["commit"]

    def source(path):
        return subprocess.check_output([*git, "show", f"{commit}:{path}"])

    tree = subprocess.check_output([*git, "rev-parse", f"{commit}^{{tree}}"], text=True).strip()
    assert tree == pin["tree"]
    with ZipFile(wheel) as archive:
        for name in archive.namelist():
            if name.startswith("judgmentllm/") and not name.endswith("/"):
                assert archive.read(name) == source(f"src/{name}"), name
    print(f"Verified JudgmentLLM {commit} and tree {tree} against the installed wheel.", flush=True)

    fixture = home / "scripts/anthropic_batch_fixture.py"
    bootstrap = home / "tests/fixtures/anthropic_study_batch_cli.py"
    for target in (fixture, bootstrap):
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(source(target.relative_to(home)))
    console = Path(sys.executable).with_name("judgmentllm")
    factory = runpy.run_path(str(fixture))["Service"]

    for case in ("selected", "all", "uncertain", "missing"):
        root = home / case
        root.mkdir(mode=0o700)
        service = factory(root / "service.sqlite")
        launcher = root / "judgmentllm"
        launcher.write_text(f"""#!{sys.executable} -IB
import os
import runpy
import sys
from pathlib import Path
from unittest.mock import patch

os.chdir({str(root)!r})
command = sys.argv[1:3]
retry = command == ["batch", "retry"] and "--inspect" not in sys.argv
remote = "--help" not in sys.argv and (retry or command in (["batch", "submit"], ["batch", "collect"]))
key = os.environ.get("ANTHROPIC_API_KEY")
assert bool(key) == remote
assert "OPENAI_API_KEY" not in os.environ
assert all("synthetic-anthropic" not in arg for arg in sys.argv)
if remote and (retry or command == ["batch", "collect"]):
    assert "--expected-create-proof-sha256" in sys.argv
fault_file = Path("retry-fault")
fault = fault_file.read_text() if remote and retry and fault_file.exists() else ""
if command == ["batch", "create-proof"] or "--inspect" in sys.argv:
    fault = "forbid_ordinary_auth"
mode = "closed"
if remote:
    mode = "ordinary" if key == "synthetic-anthropic-carrier-alpha-key" else "ordinary-replaced"

original_run_path = runpy.run_path

def zero_retry_input(path, *args, **kwargs):
    namespace = original_run_path(path, *args, **kwargs)
    if path == {str(fixture)!r}:
        service = namespace["Service"]

        class ZeroRetryInput(service):
            def result(self, ordinal, model, position, canceled):
                row = super().result(ordinal, model, position, canceled)
                if ordinal == 2 and row["type"] == "succeeded":
                    row["message"]["usage"]["input_tokens"] = 0
                return row

        namespace["Service"] = ZeroRetryInput
    return namespace

sys.argv = [{str(bootstrap)!r}, {str(console)!r}, "wheel", mode, fault, *sys.argv[1:]]
with patch.object(runpy, "run_path", zero_retry_input):
    original_run_path(sys.argv[0], run_name="__main__")
""", encoding="utf-8")
        launcher.chmod(0o700)

        def phase(name, key=None):
            env = dict(os.environ, RUBRICLLM_BACKEND=str(launcher),
                       HOME=str(root), TMPDIR=str(root))
            if key is not None:
                env["ANTHROPIC_API_KEY"] = f"synthetic-anthropic-{key}-key"
            subprocess.run(["Rscript", "--vanilla", scripts / "check-anthropic-batch-retry.R",
                            name, case], check=True, cwd=root, env=env, timeout=120)
            assert not (root / "forbidden-io").exists()

        def posts():
            return [path for method, path in service.events() if method == "POST"]

        key = "carrier-alpha"
        batch = "/v1/messages/batches"
        fault = root / "retry-fault"
        phase("prepare")
        assert not service.events()
        phase("submit", key)
        assert posts() == [batch]
        service.set("expire_original_positions", [0, 1])
        if case == "missing":
            service.set("missing", True)
            phase("incomplete", key)
            assert posts() == [batch]
            continue
        phase("original", key)
        original_ref = root / "store/rubricllm-batch-result-reference.json"
        original_bytes = original_ref.read_bytes()
        original_handle = (root / "store/run-handle.json").read_bytes()
        before = service.events()
        phase("inspect")
        phase("wrong_key", "replacement")
        assert service.events() == before

        if case == "selected":
            fault.write_text("after_anthropic_retry_attempts")
            phase("cut", key)
            fault.unlink()
            phase("pending", key)
            assert service.events() == before
            fault.write_text("after_ordinary_create_binding")
            phase("cut", key)
            fault.unlink()
        elif case == "uncertain":
            fault.write_text("after_batch_forward")
            phase("cut", key)
            fault.unlink()
        else:
            phase("accepted", key)
        assert posts() == [batch, batch]
        original = json.loads(service.body(1))["requests"]
        followup = json.loads(service.body(2))["requests"]
        selected = original[:1] if case == "selected" else original[:2]
        assert [request["params"] for request in followup] == [request["params"] for request in selected]
        assert not {row["custom_id"] for row in original}.intersection(row["custom_id"] for row in followup)

        if case == "uncertain":
            before = service.events()
            phase("pending", key)
            phase("uncertain", key)
            assert service.events() == before
        else:
            phase("combined", key)
            before = service.events()
            phase("reopen")
            phase("slot_used")
            assert service.events() == before
        assert original_ref.read_bytes() == original_bytes
        assert (root / "store/run-handle.json").read_bytes() == original_handle
        assert posts() == [batch, batch]
        for path in (root / "store").rglob("*"):
            if path.is_file():
                assert b"synthetic-anthropic-" not in path.read_bytes(), path

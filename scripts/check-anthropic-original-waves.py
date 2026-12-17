"""Verify installed public R Batch against the existing Anthropic fixture.

Usage: python -B scripts/check-anthropic-original-waves.py SOURCE WHEEL INSTALLED R_LIBRARY
Use the interpreter supplying the prepared wheel's locked dependencies.
"""

import hashlib
import json
import os
from pathlib import Path
import runpy
import subprocess
import sys
from tempfile import TemporaryDirectory
from zipfile import ZipFile


def check_case(root, case, source, installed, library, inputs, service_factory, verified_release):
    root.mkdir()
    service = service_factory(root / "service.sqlite")
    if case != "single":
        service.set("original_wave_requests", 2)
        service.set("first_result", "errored")
    launcher = root / "judgmentllm"
    console = installed / "bin/judgmentllm"
    fixture = source / "scripts/anthropic_batch_fixture.py"
    bootstrap = source / "tests/fixtures/anthropic_study_batch_cli.py"
    launcher.write_text(f"""#!{sys.executable} -IB
import importlib.util
import os
from pathlib import Path
import json
import runpy
import sys
from unittest.mock import patch

sys.path.insert(0, {str(installed)!r})
assert Path(importlib.util.find_spec("judgmentllm").origin).is_relative_to({str(installed)!r})
os.chdir({str(root)!r})
command = sys.argv[1:3]
remote = "--help" not in sys.argv and command in (
    ["batch", "submit"], ["batch", "collect"], ["batch", "resume"])
key = os.environ.get("ANTHROPIC_API_KEY")
assert remote or key is None
assert "OPENAI_API_KEY" not in os.environ
assert all("synthetic-anthropic" not in arg for arg in sys.argv)
mode = "closed" if not key else (
    "ordinary" if key == "synthetic-anthropic-carrier-alpha-key" else "ordinary-replaced")
fault_file = Path("fault")
fault = fault_file.read_text() if remote and fault_file.exists() else ""
if not remote and command != ["batch", "prepare"]:
    fault = "forbid_ordinary_auth"

original_run_path = runpy.run_path

def synthetic_scores(path, *args, **kwargs):
    namespace = original_run_path(path, *args, **kwargs)
    if path == {str(fixture)!r}:
        service = namespace["Service"]

        class ScoresAndUsage(service):
            def result(self, ordinal, model, position, canceled):
                row = super().result(ordinal, model, position, canceled)
                if ordinal == 2 and row["type"] == "succeeded":
                    message = row["message"]
                    message["usage"]["input_tokens"] = 0 if position == 0 else 7
                    labels = ("high", "low") if position == 0 else ("low", "high")
                    scores = [dict(trait_id=trait, category_label=label)
                              for trait, label in zip(("01", "02"), labels)]
                    message["content"][0]["text"] = json.dumps(dict(scores=scores))
                return row

        namespace["Service"] = ScoresAndUsage
    return namespace

sys.argv = [{str(bootstrap)!r}, {str(console)!r}, "development", mode, fault, *sys.argv[1:]]
with patch.object(runpy, "run_path", synthetic_scores):
    original_run_path(sys.argv[0], run_name="__main__")
""", encoding="utf-8")
    launcher.chmod(0o700)
    subprocess.run([launcher, "--version"], check=True, cwd=root,
                   env={"PATH": os.defpath, "HOME": str(root)}, timeout=10)

    def phase(name, key=None, fault=None):
        if fault:
            (root / "fault").write_text(fault)
        environment = {
            "PATH": os.defpath, "LANG": "C.UTF-8", "HOME": str(root),
            "TMPDIR": str(root), "R_LIBS_USER": str(library),
            "R_LIBS_SITE": os.environ.get("R_LIBS_SITE", ""),
            "RUBRICLLM_BACKEND": str(launcher),
            "OPENAI_API_KEY": "synthetic-other-provider",
        }
        if key:
            environment["ANTHROPIC_API_KEY"] = f"synthetic-anthropic-{key}-key"
        try:
            subprocess.run(["Rscript", "--vanilla", inputs, name, case,
                            "retry-supported" if verified_release else "legacy"], check=True,
                           cwd=root, env=environment, timeout=60)
        finally:
            (root / "fault").unlink(missing_ok=True)
        assert not (root / "forbidden-io").exists()

    def posts():
        return [path for method, path in service.events() if method == "POST"]

    key = "carrier-alpha"
    create = "/v1/messages/batches"
    print(f"Running {case}", flush=True)
    phase("prepare")
    if case != "single":
        phase("before_submit", key)
        phase("missing_key")
    assert not service.events()
    phase("submit", key)
    assert posts() == [create]
    if case == "single":
        phase("single_collect", key)
        assert posts() == [create]
        before = service.events()
        phase("single_reopen")
        assert service.events() == before
        return
    if case == "release-held":
        service.set("missing", True)
        phase("release_held", key)
        assert posts() == [create]
        before = service.events()
        phase("release_held_reopen")
        assert service.events() == before
        return
    phase("partial", key)
    assert posts() == [create]
    before = service.events()
    phase("wrong_key", "replacement")
    assert service.events() == before

    if case in ("retained", "capacity", "uncertain"):
        fault = "after_batch_forward" if case == "uncertain" else "after_ordinary_create_binding"
        phase("interrupt", key, fault)
        assert posts() == [create, create]
        before = service.events()
        phase("uncertain_status" if case == "uncertain" else "retained")
        assert service.events() == before
    if case == "uncertain":
        phase("uncertain_again", key)
        assert posts() == [create, create]
        return

    phase("finish", key)
    assert posts() == [create, create]
    before = service.events()
    phase("reopen")
    assert service.events() == before
    phase("replay", key)
    assert posts() == [create, create]
    bodies = [service.body(index) for index in (1, 2)]
    if case == "capacity":
        assert all(4 * 1024**2 < len(body) <= 32 * 1024**2 for body in bodies)
        for ordinal, body in enumerate(bodies, 1):
            print(f"Original job {ordinal}: {len(body)} POST bytes, "
                  f"sha256={hashlib.sha256(body).hexdigest()}", flush=True)
    requests = [request["custom_id"] for body in bodies
                for request in json.loads(body)["requests"]]
    assert len(requests) == len(set(requests)) == 4
    for path in (root / "store").rglob("*"):
        if path.is_file():
            assert b"synthetic-anthropic-" not in path.read_bytes(), path


def main():
    source, wheel, installed, library = (Path(arg).resolve() for arg in sys.argv[1:5])
    inputs = Path(__file__).with_suffix(".R").resolve()
    pin_path = inputs.parents[1] / "inst/compatibility.json"
    policy = json.loads(pin_path.read_text())
    roles = ("anthropic_original_wave_wait_backend", "anthropic_expanded_original_wave_backend",
             "anthropic_large_input_original_wave_backend",
             "anthropic_verified_original_wave_wait_backend")
    digest = hashlib.sha256(wheel.read_bytes()).hexdigest()
    matches = [role for role in roles if policy[role]["wheel_sha256"] == digest]
    assert len(matches) == 1, "Use a pinned Anthropic original-wave wheel"
    role = matches[0]
    pin = policy[role]
    with ZipFile(wheel) as archive:
        for name in archive.namelist():
            if name.startswith("judgmentllm/") and not name.endswith("/"):
                assert archive.read(name) == (source / "src" / name).read_bytes(), name
                assert archive.read(name) == (installed / name).read_bytes(), name
    probe = subprocess.check_output(
        [sys.executable, "-B", installed / "bin/judgmentllm", "installed-identity", "--json"],
        env={"PATH": os.defpath, "PYTHONPATH": str(installed)},
    )
    assert json.loads(probe)["data"]["package_payload_sha256"] == pin["package_payload_sha256"]
    print(f"Verified shared wheel and installed payload {pin['package_payload_sha256']}", flush=True)

    sys.path.insert(0, str(installed))
    factory = runpy.run_path(str(source / "scripts/anthropic_batch_fixture.py"))["Service"]
    if role == "anthropic_large_input_original_wave_backend":
        available = {"capacity"}
        cases = sys.argv[5:] or ["capacity"]
    else:
        available = {"advance", "retained", "uncertain", "single"}
        cases = sys.argv[5:] or ["advance", "retained", "uncertain", "single"]
    verified_release = role == "anthropic_verified_original_wave_wait_backend"
    if verified_release:
        available.add("release-held")
        if not sys.argv[5:]:
            cases.append("release-held")
    assert set(cases) <= available
    runpy.run_path(str(inputs.with_name("check-installed-backend.py")))["block_sockets"]()
    with TemporaryDirectory(prefix="rubric-anthropic-waves-") as scratch:
        for case in cases:
            check_case(Path(scratch) / case, case, source, installed, library, inputs, factory,
                       verified_release)
    print("PASS installed R Anthropic Batch and synthetic transport ledger", flush=True)


if __name__ == "__main__":
    main()

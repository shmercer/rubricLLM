"""Run installed R Batch retry with the pinned JudgmentLLM synthetic service.

Usage: python -B scripts/check-anthropic-wave-retry.py SOURCE WHEEL INSTALLED R_LIBRARY [CASE ...]
For JudgmentLLM #273 use timed-settled timed-uncertain.
For JudgmentLLM #276 use large-retained large-uncertain.
For the transition from #276 to #279, use the large-wait-* cases with
--continuation SOURCE WHEEL INSTALLED for #279.
Use the interpreter supplying the wheel's offline dependencies.
"""

import argparse
import hashlib
import json
import os
from pathlib import Path
import runpy
import subprocess
import sys
from tempfile import TemporaryDirectory
from zipfile import ZipFile


def installed_console(installed):
    target_console = installed / "bin/judgmentllm"
    return target_console if target_console.is_file() else installed.parents[2] / "bin/judgmentllm"


def check_case(root, case, source, installed, library, r_script, factory, continuation=None):
    root.mkdir()
    service = factory(root / "service.sqlite")
    single = case == "single"
    large = case.startswith("large-")
    timed = case.startswith("timed-")
    partitioned = timed or case.startswith("partitioned-")
    n_originals = 3 if partitioned else 1 if single else 2
    if not single:
        service.set("original_wave_requests", 2)
    expired = ({"1": [0, 1], "2": [0, 1], "3": [0]} if partitioned else
               {"1": [0, 1] if case == "retained" else [0], "2": [] if single else [0]})
    if case == "timed-settled":
        expired["6"] = [0]
    service.set("expire_positions_by_job", expired)
    def make_launcher(launcher, source, installed):
        launcher.write_text(f"""#!{sys.executable} -IB
import importlib.util
import json
import os
from pathlib import Path
import runpy
import sys
from unittest.mock import patch

sys.path.insert(0, {str(installed)!r})
assert Path(importlib.util.find_spec("judgmentllm").origin).is_relative_to({str(installed)!r})
os.chdir({str(root)!r})
command = sys.argv[1:3]
remote = "--help" not in sys.argv and "--inspect" not in sys.argv and command in (
    ["batch", "submit"], ["batch", "collect"], ["batch", "resume"], ["batch", "retry"])
key = os.environ.get("ANTHROPIC_API_KEY")
assert (remote and key is not None) or (not remote and key is None)
assert "OPENAI_API_KEY" not in os.environ
assert all("synthetic-anthropic" not in arg for arg in sys.argv)
mode = "closed" if not remote else (
    "ordinary" if key == "synthetic-anthropic-carrier-alpha-key" else "ordinary-replaced")
fault_file = Path("fault")
fault = fault_file.read_text() if remote and fault_file.exists() else ""
if not remote and command != ["batch", "prepare"]:
    fault = "forbid_ordinary_auth"

original_run_path = runpy.run_path

def synthetic_scores(path, *args, **kwargs):
    namespace = original_run_path(path, *args, **kwargs)
    if path == {str(source / "scripts/anthropic_batch_fixture.py")!r}:
        service = namespace["Service"]

        class ScoresAndUsage(service):
            def result(self, ordinal, model, position, canceled):
                row = super().result(ordinal, model, position, canceled)
                if ordinal > {n_originals} and row["type"] == "succeeded":
                    message = row["message"]
                    message["usage"]["input_tokens"] = 0
                    scores = [dict(trait_id="01", category_label="high"),
                              dict(trait_id="02", category_label="low")]
                    message["content"][0]["text"] = json.dumps(dict(scores=scores))
                return row

        namespace["Service"] = ScoresAndUsage
    return namespace

sys.argv = [{str(source / "tests/fixtures/anthropic_study_batch_cli.py")!r},
            {str(installed_console(installed))!r}, "development", mode, fault, *sys.argv[1:]]
with patch.object(runpy, "run_path", synthetic_scores):
    original_run_path(sys.argv[0], run_name="__main__")
""", encoding="utf-8")
        launcher.chmod(0o700)

    launcher = root / "judgmentllm"
    make_launcher(launcher, source, installed)
    wait_launcher = root / "judgmentllm-wait"
    if continuation is not None:
        make_launcher(wait_launcher, *continuation)

    subprocess.run([launcher, "--version"], check=True, cwd=root,
                   env={"PATH": os.defpath, "HOME": str(root)}, timeout=10)

    def phase(name, key=None, fault=None, *, wait=False):
        environment = {
            "PATH": os.defpath, "LANG": "C.UTF-8", "HOME": str(root), "TMPDIR": str(root),
            "R_LIBS_USER": str(library), "R_LIBS_SITE": os.environ.get("R_LIBS_SITE", ""),
            "RUBRICLLM_BACKEND": str(wait_launcher if wait else launcher),
        }
        if key:
            environment["ANTHROPIC_API_KEY"] = f"synthetic-anthropic-{key}-key"
        if fault:
            (root / "fault").write_text(fault)
        try:
            subprocess.run(["Rscript", "--vanilla", r_script, name, case], check=True,
                           cwd=root, env=environment, timeout=90)
        finally:
            (root / "fault").unlink(missing_ok=True)
        assert not (root / "forbidden-io").exists()
        print(f"Checked {case} {name}", flush=True)

    def unchanged(name, key=None, fault=None, *, wait=False):
        before = service.events()
        phase(name, key, fault, wait=wait)
        assert service.events() == before, name

    def posts():
        return [path for method, path in service.events() if method == "POST"]

    key = "carrier-alpha"
    create = "/v1/messages/batches"
    unchanged("prepare")
    phase("submit", key)
    assert posts() == [create]
    if not single:
        phase("pending_original", key)
        assert posts() == [create]
    phase("original", key)
    assert posts() == [create] * n_originals
    original_paths = [root / "store" / name for name in (
        "run-handle.json", "rubricllm-batch-result-reference.json")]
    original_bytes = [path.read_bytes() for path in original_paths]
    if continuation is None or case == "large-wait-retained":
        unchanged("inspect")
        if large:
            unchanged("legacy_no_wait", key)
        if timed:
            unchanged("timed_no_selection", key)
        if continuation is not None:
            unchanged("large_wait_no_selection", key, wait=True)
            unchanged("large_wait_outside_scope", key, wait=True)
        unchanged("wrong_key", "replacement")
        if continuation is not None:
            unchanged("large_wait_no_registered_job", key, wait=True)
    n_retries = 1
    if continuation is not None:
        unchanged("interrupt", key, "after_anthropic_retry_attempts")
        if case == "large-wait-retained":
            unchanged("large_wait_collect_pending", key, wait=True)
            unchanged("large_wait_wrong_selection", key, wait=True)
            unchanged("timed_wrong_key", "replacement", wait=True)
        if case == "large-wait-deadline":
            phase("large_wait_held", key, "expire_at_create_boundary", wait=True)
            assert service.events()[-1] == ("DEADLINE", "create")
            assert posts() == [create] * n_originals
            n_retries = 0
        else:
            fault = "after_batch_forward" if case == "large-wait-uncertain" else "after_ordinary_create_binding"
            phase("timed_interrupt", key, fault, wait=True)
            assert posts() == [create] * (n_originals + 1)
        selection_paths = list((root / "store").rglob("selection-*.json"))
        assert len(selection_paths) == 1
        selection_bytes = selection_paths[0].read_bytes()
        if case == "large-wait-retained":
            service.set("status_by_job", {"3": "in_progress"})
            phase("large_wait_pending", key, "advance_wait_clock", wait=True)
            assert posts() == [create] * (n_originals + 1)
            service.set("status_by_job", {})
            phase("large_wait_settled", key, wait=True)
            phase("combined", key, wait=True)
            unchanged("large_wait_settled", key, wait=True)
        else:
            unchanged("large_wait_held", key, wait=True)
            unchanged("large_wait_collect_pending", key, wait=True)
        assert selection_paths[0].read_bytes() == selection_bytes
    elif timed:
        unchanged("timed_unregistered", key)
        phase("interrupt", key, "after_ordinary_create_binding")
        assert posts() == [create] * 4
        selection_paths = list((root / "store").rglob("selection-*.json"))
        assert len(selection_paths) == 1
        selection_bytes = selection_paths[0].read_bytes()
        unchanged("timed_wrong_key", "replacement")
        unchanged("timed_no_selection", key)
        service.set("status_by_job", {"4": "in_progress"})
        phase("timed_pending_first", key)
        assert posts() == [create] * 4
        service.set("status_by_job", {})
        phase("first_cut", key)
        assert posts() == [create] * 4
        if case == "timed-uncertain":
            phase("timed_interrupt", key, "after_batch_forward")
            assert posts() == [create] * 5
            phase("second_cut", key)
            unchanged("timed_held", key)
            phase("resume_held", key)
            n_retries = 2
        else:
            service.set("status_by_job", {"6": "in_progress"})
            phase("timed_pending_last", key)
            assert posts() == [create] * 6
            phase("timed_pending_last_cut", key)
            assert posts() == [create] * 6
            service.set("status_by_job", {})
            phase("timed_settled", key)
            phase("combined", key)
            unchanged("replay", key)
            n_retries = 3
        assert selection_paths[0].read_bytes() == selection_bytes
    elif partitioned:
        unchanged("legacy_no_wait", key)
        phase("first_retry", key)
        assert posts() == [create] * 4
        unchanged("pending_first", key)
        phase("first_cut", key)
        assert posts() == [create] * 4
        unchanged("stale_selection", key)
        uncertain = case == "partitioned-uncertain"
        fault = "after_batch_forward" if uncertain else "after_ordinary_create_binding"
        phase("interrupt", key, fault)
        assert posts() == [create] * 5
        unchanged("wrong_key", "replacement")
        unchanged("stale_selection", key)
        phase("second_cut", key)
        assert posts() == [create] * 5
        if uncertain:
            unchanged("still_held", key)
            phase("resume_held", key)
            assert posts() == [create] * 5
            n_retries = 2
        else:
            phase("last_retry", key)
            assert posts() == [create] * 6
            phase("combined", key)
            unchanged("replay", key)
            n_retries = 3
    elif case == "retained":
        unchanged("too_large", key)
        unchanged("interrupt", key, "after_anthropic_retry_attempts")
        unchanged("collect_pending_retry", key)
    if not partitioned and continuation is None:
        uncertain = case in ("uncertain", "large-uncertain")
        fault = "after_batch_forward" if uncertain else "after_ordinary_create_binding"
        phase("interrupt", key, fault)
        assert posts() == [create] * (n_originals + 1)
        unchanged("wrong_key", "replacement")
        if uncertain:
            unchanged("unresolved", key)
            unchanged("collect_pending_retry", key)
        else:
            phase("combined", key)
            unchanged("replay", key)
    unchanged("reopen", wait=continuation is not None)

    rows = [json.loads(service.body(index))["requests"]
            for index in range(1, n_originals + n_retries + 1)]
    if partitioned:
        expected = [rows[int(ordinal) - 1][position]["params"]
                    for ordinal, positions in expired.items() if int(ordinal) <= n_originals
                    for position in positions]
        assert [len(job) for job in rows[n_originals:]] == [2, 2, 1][:n_retries]
        assert [row["params"] for job in rows[n_originals:] for row in job] == expected[:2 * n_retries]
    elif large:
        original_sizes = [len(service.body(i)) for i in range(1, n_originals + 1)]
        assert all(4 * 1024**2 < size <= 32 * 1024**2 for size in original_sizes)
        retry_size = len(service.body(n_originals + 1)) if n_retries else 0
        if n_retries:
            assert [row["params"] for row in rows[-1]] == [rows[0][0]["params"]]
            if continuation is not None:
                assert 4 * 1024**2 < retry_size <= 32 * 1024**2
            else:
                assert retry_size < 100_000
        print(f"{case}: original POST bytes {original_sizes}, retry POST bytes {retry_size}", flush=True)
    else:
        expected = [row[0]["params"] for row in rows[:-1]]
        assert [row["params"] for row in rows[-1]] == expected
    ids = [request["custom_id"] for job in rows for request in job]
    assert len(ids) == len(set(ids))
    assert posts() == [create] * (n_originals + n_retries)
    assert [path.read_bytes() for path in original_paths] == original_bytes
    for path in (root / "store").rglob("*"):
        if path.is_file():
            assert b"synthetic-anthropic-" not in path.read_bytes(), path


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("source", "wheel", "installed", "library"):
        parser.add_argument(name, type=Path)
    parser.add_argument("cases", nargs="*")
    parser.add_argument("--continuation", nargs=3, type=Path, metavar=("SOURCE", "WHEEL", "INSTALLED"))
    options = parser.parse_args()
    source, wheel, installed, library = (getattr(options, name).resolve() for name in
                                         ("source", "wheel", "installed", "library"))
    r_script = Path(__file__).with_suffix(".R").resolve()
    policy = json.loads((r_script.parents[1] / "inst/compatibility.json").read_text())
    cases = options.cases or ("retained", "uncertain", "single")
    continuation_cases = {"large-wait-retained", "large-wait-uncertain", "large-wait-deadline"}
    assert bool(options.continuation) == (set(cases) <= continuation_cases)
    families = (
        ({"large-retained", "large-uncertain"}, ("anthropic_large_input_retry_backend",)),
        (continuation_cases, ("anthropic_large_input_retry_backend",)),
        ({"timed-settled", "timed-uncertain"}, ("anthropic_retry_wait_backend",)),
        ({"partitioned-retained", "partitioned-uncertain"},
         ("anthropic_partitioned_retry_backend", "anthropic_verified_original_wave_wait_backend")),
        ({"retained", "uncertain", "single"}, ("anthropic_wave_retry_backend",)),
    )
    roles, = (roles for names, roles in families if set(cases) <= names)
    digest = hashlib.sha256(wheel.read_bytes()).hexdigest()
    pins = [policy[role] for role in roles if policy[role]["wheel_sha256"] == digest]
    assert len(pins) == 1, "Use a pinned Anthropic wave retry wheel for these cases"
    pin = pins[0]
    timed = "anthropic_retry_wait_backend" in roles
    if timed:
        fixtures = {
            "scripts/anthropic_batch_fixture.py": "dc94b857c379c5516c69b9b0b933e1733e4da3a75b4ad87d2d4ca247a5b4bfc7",
            "tests/fixtures/anthropic_study_batch_cli.py": "3cc5c4e828dbb6ec139b8e6f12cb827a0847a0716fe47eb03539286f9363624a",
        }
        for name, expected in fixtures.items():
            assert hashlib.sha256((source / name).read_bytes()).hexdigest() == expected, name
    runpy.run_path(str(r_script.with_name("check-installed-backend.py")))["block_sockets"]()

    def verify_artifact(source, wheel, installed, pin, waiting=False):
        assert hashlib.sha256(wheel.read_bytes()).hexdigest() == pin["wheel_sha256"]
        with ZipFile(wheel) as archive:
            for name in archive.namelist():
                if name.startswith("judgmentllm/") and not name.endswith("/"):
                    assert archive.read(name) == (source / "src" / name).read_bytes(), name
                    assert archive.read(name) == (installed / name).read_bytes(), name
        command = [sys.executable, "-B", installed_console(installed)]
        env = {"PATH": os.defpath, "PYTHONPATH": str(installed)}
        probe = subprocess.check_output([*command, "installed-identity", "--json"], env=env)
        assert json.loads(probe)["data"]["package_payload_sha256"] == pin["package_payload_sha256"]
        if waiting:
            capability = "anthropic-messages-wave-retry-wait-v1"
            assert capability in json.loads(subprocess.check_output([*command, "--capabilities"], env=env))
            print(f"Verified installed capability {capability}", flush=True)
        print(f"Verified wheel, source and installed payload {pin['package_payload_sha256']}", flush=True)

    verify_artifact(source, wheel, installed, pin, waiting=timed)
    continuation = None
    if options.continuation:
        wait_source, wait_wheel, wait_installed = (path.resolve() for path in options.continuation)
        verify_artifact(wait_source, wait_wheel, wait_installed,
                        policy["anthropic_large_input_retry_wait_backend"], waiting=True)
        continuation = (wait_source, wait_installed)
    sys.path.insert(0, str(installed))
    factory = runpy.run_path(str(source / "scripts/anthropic_batch_fixture.py"))["Service"]
    with TemporaryDirectory(prefix="rubric-anthropic-wave-retry-") as scratch:
        for case in cases:
            check_case(Path(scratch) / case, case, source, installed, library, r_script, factory,
                       continuation=continuation)
    print("PASS installed R Anthropic Batch retry and synthetic transport ledger", flush=True)


if __name__ == "__main__":
    main()

"""Check installed rubricLLM V19 collection using the pinned synthetic service.

Run using the installed backend wheel's Python as python -IB SCRIPT SOURCE WHEEL
INSTALLED_R_LIBRARY [DEPENDENCY_LIBRARY ...] on Linux.
"""

import argparse
import json
import os
import runpy
import subprocess
import sys
import tempfile
from pathlib import Path

SCRIPTS = Path(__file__).resolve().parent
ROLE = "gemini_batch_stream_backend"
MODELS = ("gemini-3.5-flash-lite", "gemini-3.8-flash")


def result_file(keys, model):
    rows = []
    for index, key in enumerate(keys):
        scores = [
            {"trait_id": trait, "category_label": label,
             "explanation": f"Synthetic evidence for passage {index}. " * 2700}
            for trait, label in (("01", "01"), ("02", "00"))
        ]
        usage = {"promptTokenCount": 160, "candidatesTokenCount": 1100, "totalTokenCount": 1260}
        if index != 1:
            usage["cachedContentTokenCount"] = 0
        rows.append(json.dumps({"key": key, "response": {
            "modelVersion": model, "usageMetadata": usage,
            "candidates": [{"finishReason": "STOP", "content": {
                "role": "model", "parts": [{"text": json.dumps({"scores": scores})}]
            }}],
        }}))
    return "\n".join(reversed(rows)) + "\n"


def exercise(root, model, previous, fixture, console, env, stop=False):
    fixture_code = runpy.run_path(str(fixture))
    service = fixture_code["Service"](root)
    service.set("model", f"models/{model}")
    service.set("configured_media_chunks", True)
    service.set("configured_media_cut_bytes", 196_608)
    bin_dir = previous["console_wrapper"](root, fixture, console, "current")

    def r(phase, *extra):
        subprocess.run(
            ["Rscript", "--vanilla", SCRIPTS / "check-streamed-gemini-batch.R", root, phase, *extra],
            cwd=root, env={**env, "PATH": f"{bin_dir}:{env['PATH']}"},
            check=True, timeout=90,
        )

    r("prepare", model)
    assert not service.calls()
    r("submit")
    assert (root / "batch-entrypoints.log").read_text().splitlines() == [
        "verify-gemini-preparation", "submit",
    ]
    assert service.calls() == ["start", "finalize", "input", "create"]
    receipt, = (
        path for path in (root / "run").glob("runs/*/batch/operations/*.json")
        if (json.loads(path.read_bytes()).get("remote_id") or "").startswith("batches/")
    )
    original = receipt.read_bytes()
    result = result_file(service.get("keys"), model)
    size = len(result.encode())
    assert 128 * 1024 < size < 8 * 1024**2
    service.set("result", result)
    service.set("result_checksum", "body")
    service.set("configured_cut", "media")
    for _ in range(3):
        r("interrupted", "automatic")
    assert service.calls().count("media") == 3
    pause = service.calls()
    r("paused")
    assert service.calls() == pause
    if stop:
        saved_handle = json.loads((root / "run/run-handle.json").read_bytes())
        subprocess.run([console, "runs", "cancel", "--store", root / "run",
                        "--run", saved_handle["run_id"], "--json"],
                       cwd=root, env=env, capture_output=True, check=True, timeout=30)
        r("denied", "stop")
        assert service.calls() == pause
        print("A local stop refused the explicit download before any provider read.", flush=True)
        return
    r("denied", "credential")
    assert service.calls() == pause
    r("budget")
    assert service.calls().count("media") == 3
    r("interrupted", "explicit")
    assert service.calls().count("media") == 4
    paused_again = service.calls()
    r("paused")
    assert service.calls() == paused_again
    service.set("configured_cut", None)
    r("recover")
    final = service.calls()
    assert final.count("media") == 5
    assert final.count("create") == final.count("finalize") == 1
    assert receipt.read_bytes() == original
    snapshot = previous["snapshot"](root / "run")
    r("reopen")
    assert previous["snapshot"](root / "run") == snapshot and service.calls() == final
    assert (root / "original-cut.txt").read_bytes() != (root / "final-cut.txt").read_bytes()
    print(f"{model}: {size} streamed bytes, four interruptions, five downloads, one create",
          flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("wheel", type=Path)
    parser.add_argument("libraries", type=Path, nargs="+")
    args = parser.parse_args()
    checks = runpy.run_path(str(SCRIPTS / "check-installed-backend.py"))
    checks["block_sockets"](allow_unix=True)
    previous = runpy.run_path(str(SCRIPTS / "check-ordinary-gemini-batch.py"))
    pin = checks["verify_scoped_wheel"](SCRIPTS, args.wheel, ROLE)
    fixture = previous["verify_source"](args.source.resolve(), args.wheel, pin)
    console = Path(sys.executable).with_name("judgmentllm")
    with tempfile.TemporaryDirectory(prefix="rubric-gemini-v19-") as base:
        home = Path(base)
        env = {
            "PATH": "/usr/bin:/bin", "LANG": "C.UTF-8", "HOME": str(home),
            "R_LIBS_USER": os.pathsep.join(str(path.resolve()) for path in args.libraries),
            "R_ENVIRON": "/dev/null", "R_ENVIRON_USER": "/dev/null",
            "R_PROFILE": "/dev/null", "R_PROFILE_USER": "/dev/null",
            "PYTHONDONTWRITEBYTECODE": "1",
        }
        for model in MODELS:
            root = home / model
            root.mkdir()
            exercise(root, model, previous, fixture, console, env)
        stop_root = home / "local-stop"
        stop_root.mkdir()
        exercise(stop_root, MODELS[0], previous, fixture, console, env, stop=True)


if __name__ == "__main__":
    main()

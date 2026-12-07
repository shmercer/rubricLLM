"""Test-only startup probe in the same Python process as the installed console."""

import hashlib
import json
import os
import sys
from importlib.util import find_spec
from pathlib import Path


def verify_startup(expected):
    if os.environ.get("HOME") != expected["home"] or str(Path.home()) != expected["home"]:
        raise ValueError("The console did not receive the isolated test HOME.")
    # CPython can otherwise add the script directory after sitecustomize runs,
    # changing the import path between the probe and console dispatch.
    if not sys.flags.safe_path:
        raise ValueError("The console did not enable Python's safe path.")
    if not sys.dont_write_bytecode:
        raise ValueError("The console did not disable bytecode writes.")
    if sys.executable != expected["python"] or sys.argv[0] != expected["console"]:
        raise ValueError("The console started with a different executable or interpreter.")
    if hashlib.sha256(Path(sys.argv[0]).read_bytes()).hexdigest() != expected["launcher_sha256"]:
        raise ValueError("The console launcher differs from the verified file.")
    spec = find_spec("judgmentllm")
    if spec is None or spec.origin is None or Path(spec.origin).resolve() != Path(expected["origin"]):
        raise ValueError("The console does not resolve the verified JudgmentLLM package.")


def verify_live_handoff(probe):
    marker = probe / "live-handoff"
    if sys.argv[1:2] not in (["run"], ["resume"], ["runs"]) or not marker.exists():
        return
    route = marker.read_text(encoding="utf-8").strip()
    sentinel = "synthetic-live-child-only"
    expected = sentinel if route == "openai" and sys.argv[1] in {"run", "resume"} else None
    if (os.environ.get("OPENAI_API_KEY") != expected or "GEMINI_API_KEY" in os.environ
            or any("synthetic-live-" in arg for arg in sys.argv[1:])):
        raise ValueError("The live command did not receive only the scoped credentials.")


def verify_batch_handoff(probe):
    marker = probe / "credential-handoff"
    if not marker.exists():
        return
    action = marker.read_text(encoding="utf-8").strip()
    args = sys.argv[1:]
    if action == "refresh":
        remote = args[:2] == ["batch", "status"] and "--refresh" in args
    else:
        remote = args[:2] == ["batch", action] and "--help" not in args
    sentinel = "synthetic-openai-handoff-r1-12"
    other_keys = {"ANTHROPIC_API_KEY", "GOOGLE_API_KEY", "GEMINI_API_KEY",
                  "JUDGMENTLLM_VERTEX_API_KEY", "TOGETHER_API_KEY", "TYPESAFE_API_KEY"}
    if (os.environ.get("OPENAI_API_KEY") != (sentinel if remote else None)
            or other_keys.intersection(os.environ)
            or any(sentinel in arg or "synthetic-gemini-alias-r1-12" in arg for arg in args)):
        raise ValueError("The Batch command did not receive only the scoped credentials.")
    observed = action if remote else None
    if action == "collect" and args == ["batch", "collect", "--help"]:
        observed = "help"
    if action == "collect" and args[:2] == ["batch", "status"] and "--refresh" not in args:
        observed = "status"
    if observed is not None:
        with (probe / "credential-launches").open("a", encoding="utf-8") as output:
            output.write(f"{observed}\n")


if __name__ == "sitecustomize":
    probe = Path(__file__).resolve().parent
    try:
        expected = json.loads((probe / "expected.json").read_text(encoding="utf-8"))
        wait_expected = probe / "expected-wait.json"
        if sys.argv[0] != expected["console"] and wait_expected.is_file():
            expected = json.loads(wait_expected.read_text(encoding="utf-8"))
        verify_startup(expected)
        verify_live_handoff(probe)
        verify_batch_handoff(probe)
        with (probe / "launches").open("a", encoding="utf-8") as output:
            output.write("verified\n")
    # Python can continue after ordinary sitecustomize exceptions.
    except Exception as error:  # noqa: BLE001
        print(f"JudgmentLLM console startup check failed: {error}", file=sys.stderr, flush=True)
        os._exit(1)

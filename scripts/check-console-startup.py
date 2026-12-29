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
    args = sys.argv[1:]
    if args[:1] == ["run"] and len(args) > 1 and args[-2:] != ["--json", "--scoring-receipt"]:
        if (probe / "scoring-receipt").exists():
            raise ValueError("The scoring launch did not request the typed receipt.")
    local_probe = (probe / "scoring-receipt").exists() and args in (
        ["--version"], ["--capabilities"], ["installed-identity", "--json"],
        ["installed-identity", "--managed", "--json"]
    )
    if not marker.exists() and not local_probe:
        return
    route = marker.read_text(encoding="utf-8").strip() if marker.exists() else None
    expected = None
    if route == "openai" and args[:1] in (["run"], ["resume"]):
        expected = "synthetic-live-child-only"
    if route == "configured-openai" and args[:1] == ["run"]:
        expected = "synthetic-live-parent"
    other_keys = {"ANTHROPIC_API_KEY", "GOOGLE_API_KEY", "GEMINI_API_KEY",
                  "JUDGMENTLLM_VERTEX_API_KEY", "TOGETHER_API_KEY", "TYPESAFE_API_KEY"}
    if (os.environ.get("OPENAI_API_KEY") != expected or other_keys.intersection(os.environ)
            or any("synthetic-live-" in arg for arg in args)):
        raise ValueError("The live command did not receive only the scoped credentials.")


def collect_launch(args):
    if args == ["batch", "collect", "--help"]:
        return "help"
    # The credential fixture passes only the run and store selectors.
    if args[2:6:2] == ["--run", "--store"]:
        if args[:2] == ["batch", "collect"] and args[6:] == ["--wait", "--json"]:
            return "collect"
        if args[:2] == ["batch", "status"] and args[6:] == ["--json"]:
            return "status"
    return None


def verify_batch_handoff(probe):
    marker = probe / "credential-handoff"
    if not marker.exists():
        return
    action = marker.read_text(encoding="utf-8").strip()
    args = sys.argv[1:]
    unexpected = False
    if action == "collect":
        observed = collect_launch(args)
        remote = observed == "collect"
        unexpected = args[:1] == ["batch"] and observed is None
    elif action == "refresh":
        remote = args[:2] == ["batch", "status"] and "--refresh" in args
        observed = action if remote else None
    else:
        remote = args[:2] == ["batch", action] and "--help" not in args
        observed = action if remote else None
    sentinel = "synthetic-openai-handoff-r1-12"
    other_keys = {"ANTHROPIC_API_KEY", "GOOGLE_API_KEY", "GEMINI_API_KEY",
                  "JUDGMENTLLM_VERTEX_API_KEY", "TOGETHER_API_KEY", "TYPESAFE_API_KEY"}
    invalid_credentials = (
        os.environ.get("OPENAI_API_KEY") != (sentinel if remote else None)
        or bool(other_keys.intersection(os.environ))
        or any(sentinel in arg or "synthetic-gemini-alias-r1-12" in arg for arg in args)
    )
    # Leave a sanitized trace entry so the exact R assertion still fails
    # if the caller swallows the subprocess error.
    if unexpected:
        observed = "unexpected-batch"
    elif action == "collect" and invalid_credentials:
        observed = "invalid-batch-credentials"
    if observed is not None:
        with (probe / "credential-launches").open("a", encoding="utf-8") as output:
            output.write(f"{observed}\n")
    if unexpected:
        raise ValueError("Unexpected Batch launch during collection credential check.")
    if invalid_credentials:
        raise ValueError("The Batch command did not receive only the scoped credentials.")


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
        if (probe / "scoring-receipt").exists():
            args = sys.argv[1:]
            if args == ["--version"]:
                command = "--version"
            elif args == ["--capabilities"]:
                command = "--capabilities"
            elif args == ["installed-identity", "--json"]:
                command = "installed-identity --json"
            elif args == ["installed-identity", "--managed", "--json"]:
                command = "installed-identity --managed --json"
            elif args[:1] == ["run"] and args[-2:] == ["--json", "--scoring-receipt"]:
                command = "run --json --scoring-receipt"
            else:
                command = "other"
            with (probe / "scoring-commands").open("a", encoding="utf-8") as output:
                output.write(f"{command}\n")
        with (probe / "launches").open("a", encoding="utf-8") as output:
            output.write("verified\n")
    # Python can continue after ordinary sitecustomize exceptions.
    except Exception as error:  # noqa: BLE001
        print(f"JudgmentLLM console startup check failed: {error}", file=sys.stderr, flush=True)
        os._exit(1)

# Copied by the installed check beside the pinned backend fixtures.
import json
import os
import subprocess
import sys
from pathlib import Path

home = Path(__file__).resolve().parent
console = Path(sys.executable).with_name("judgmentllm")
args = sys.argv[1:]
start = args[:2] == ["runs", "start"] and "--help" not in args
key = "-".join(("synthetic", "decisions", "key"))
unrelated = "-".join(("r89", "unrelated", "key"))
assert os.environ.get("OPENAI_API_KEY") == (key if start else None)
assert "ANTHROPIC_API_KEY" not in os.environ
assert all(key not in arg and unrelated not in arg for arg in args)
assert sys.stdin is None or not sys.stdin.read(1)

if "--store" not in args:
    os.execve(console, [str(console), *args],
              dict(os.environ, HOME=str(home), PYTHONDONTWRITEBYTECODE="1"))

store = Path(args[args.index("--store") + 1])
root = home / "fixture-runs" / store.name
root.mkdir(parents=True, exist_ok=True)
env = dict(os.environ, HOME=str(home), DECISIONS_FIXTURE_ROOT=str(root))
bootstrap = home / "sitecustomize.py"
if start:
    run_id = args[args.index("--run") + 1]
    seal = args[args.index("--preparation-seal") + 1]
    handle = json.loads((store / "run-handle.json").read_bytes())
    proof = json.loads((store / "preparation-proof.json").read_bytes())
    assert handle["run_id"] == proof["run_id"] == run_id
    assert handle["preparation_identity"] == proof["preparation_identity"]
    assert proof["store"] == str(store) and proof["source_manifest_sha256"] == seal
    assert args == ["runs", "start", "--run", run_id, "--store", str(store),
                    "--preparation-seal", seal, "--json"]
    if not (root / "forwarding.jsonl").exists():
        assert not any("approval" in path.name for path in store.rglob("*"))
        crash = {"recoverable": "after_evidence_commit", "uncertain": "after_submit"}
        env["DECISIONS_FIXTURE_CRASH"] = crash.get(store.name.split("-", 1)[1], "")
    if (root / "distributions.json").exists():
        bootstrap = home / "result-fixture.py"
else:
    env["DECISIONS_FIXTURE_DENY_CREDENTIAL_LOOKUP"] = "1"

result = subprocess.run(
    [sys.executable, "-IB", home / "run_offline.py", bootstrap, console, *args],
    env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=40,
)
assert all(value.encode() not in result.stdout + result.stderr for value in (key, unrelated))
sys.stdout.buffer.write(result.stdout)
sys.stderr.buffer.write(result.stderr)
sys.exit(result.returncode)

"""Run the public R Gemini walkthrough against reviewed installed fixture bytes."""

import hashlib
import json
import os
import runpy
import shlex
import subprocess
import sys
from pathlib import Path


def console_proxy(console, fixtures, root, args):
    operation = tuple(args[:2])
    start = operation == ("runs", "start")
    store = Path(args[args.index("--store") + 1]) if "--store" in args else None
    case = store.parent if store else root
    keys = ("GOOGLE_API_KEY", "GEMINI_API_KEY", "OPENAI_API_KEY")
    sentinel = "SYNTHETIC_CLI_GEMINI_KEY"
    assert [os.environ.get(key) for key in keys] == [sentinel if start else None, None, None]
    assert all(sentinel not in arg for arg in args)
    if start:
        handle = json.loads((store / "run-handle.json").read_bytes())
        proof = json.loads((store / "preparation-proof.json").read_bytes())
        assert handle["run_id"] == proof["run_id"] == args[args.index("--run") + 1]
        assert handle["preparation_identity"] == proof["preparation_identity"]
        assert proof["source_manifest_sha256"] == args[args.index("--preparation-seal") + 1]
        assert "--progress-jsonl" not in args

    scenario = {
        "live-invalid": "handoff-filtered",
        "bulk_live-rejected": "context",
    }.get(case.name, "clean")
    # Inject faults at the reviewed SDK/receipt test seam.
    fault = ""
    if case.name == "bulk_live-uncertain":
        fault = "forward"
    if case.name == "live-recovered" and not (case / "forwards").exists():
        fault = "after_evidence_receipt"
    env = dict(os.environ, PYTHONDONTWRITEBYTECODE="1", GOOGLE_GENAI_HTTP_CLIENT="httpx",
               JLLM_GEMINI_DECISIONS_ROOT=str(case), JLLM_GEMINI_DECISIONS_FAULT=fault,
               JLLM_GEMINI_DECISIONS_SCENARIO=scenario,
               JLLM_GEMINI_DECISIONS_DENY_CREDENTIAL_LOOKUP="0" if start else "1")
    parity = fixtures / "decisions_parity"
    hook = fixtures / "gemini_decisions" / "sitecustomize.py"
    if case.name.endswith(("-grouped", "-independent")):
        hook = parity / "bootstrap.py"
        env.update(DECISIONS_PARITY_PROVIDER="gemini",
                   DECISIONS_PARITY_STUDY_PROBABILITIES=(root / "distributions.json").read_text())
    with (case / "commands").open("a") as log:
        log.write(" ".join(operation if args[0] in {"runs", "results"} else args[:1]) + "\n")
    os.chdir(case)
    if hook.parent == parity:
        command = [parity / "run_offline.py", hook, console, *args]
    else:
        load_fixture = (
            "import runpy, sys; hook = sys.argv.pop(1); sys.argv.pop(0); "
            "runpy.run_path(hook); runpy.run_path(sys.argv[0], run_name='__main__')"
        )
        command = ["-c", load_fixture, hook, console, *args]
    os.execve(sys.executable, [sys.executable, "-IB", *command], env)


def main(console, wheel, backend_source, r_library, root):
    scripts = Path(__file__).resolve().parent
    pin = json.loads((r_library / "rubricLLM/compatibility.json").read_bytes())[
        "gemini_decisions_results_backend"
    ]
    with wheel.open("rb") as stream:
        assert hashlib.file_digest(stream, "sha256").hexdigest() == pin["wheel_sha256"]
    git = ["git", "--no-replace-objects", "-C", str(backend_source)]
    assert subprocess.check_output([*git, "rev-parse", "HEAD^{tree}"], text=True).strip() == pin["tree"]
    root.mkdir()
    home = root / "home"
    home.mkdir()
    env = dict(HOME=str(home), TMPDIR=str(root), PATH="/usr/local/bin:/usr/bin:/bin",
               LANG="C.UTF-8", R_LIBS=str(r_library), PYTHONDONTWRITEBYTECODE="1")
    # R dependencies are installed separately from the candidate package.
    if "R_LIBS_USER" in os.environ:
        env["R_LIBS_USER"] = os.environ["R_LIBS_USER"]
    runpy.run_path(str(scripts / "check-installed-backend.py"))["block_sockets"](allow_unix=True)
    identity = subprocess.check_output([console, "installed-identity", "--json"], env=env)
    assert json.loads(identity)["data"]["package_payload_sha256"] == pin["package_payload_sha256"]
    study = root / "study"
    paths = [
        "examples/study-native/sources/rubric/responses_demo.csv",
        "examples/study-native/sources/rubric/rubric_12_traits.yaml",
        "examples/study-native/sources/rubric/prompts/one_trait_score_only.txt",
        "tests/fixtures/decisions_parity/bootstrap.py",
        "tests/fixtures/decisions_parity/run_offline.py",
        "tests/fixtures/gemini_decisions/sitecustomize.py",
    ]
    for path in paths:
        target = study / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(subprocess.check_output([*git, "show", f"{pin['tree']}:{path}"]))
    original_sources = {
        "responses_demo.csv": "cac5194f4e5d0c7bce83c920e04561d500ccc84a985b05ff5330a790d692e038",
        "rubric_12_traits.yaml": "ba14a2fbdf515fbba806ed484cbb0c7295f93cc656da3c78706b023ccc4b4d63",
        "prompts/one_trait_score_only.txt": "ac1499b2b47ad2aaf635078d68b763546ec10ef5f96cab6b5a5837f97e24ab61",
    }
    for name, digest in original_sources.items():
        source = study / "examples/study-native/sources/rubric" / name
        assert hashlib.sha256(source.read_bytes()).hexdigest() == digest, name
    proxy = root / "judgmentllm"
    cmd = [sys.executable, "-IB", str(Path(__file__).resolve()), "proxy",
           str(console), str(study / "tests/fixtures"), str(root)]
    proxy.write_text(f'#!/bin/sh\nexec {shlex.join(cmd)} "$@"\n')
    proxy.chmod(0o700)
    env["RUBRICLLM_BACKEND"] = str(proxy)
    for phase in ("score", "recover", "publish", "reopen"):
        subprocess.run(["Rscript", "--vanilla", scripts / "check-bound-gemini-decisions.R",
                        root, study / "examples/study-native", phase],
                       env=env, cwd=root, stdin=subprocess.DEVNULL, check=True, timeout=240)
    assert not list(root.rglob("unexpected-credential-lookup"))
    for path in root.rglob("*"):
        if path.is_file():
            assert b"SYNTHETIC_CLI_GEMINI_KEY" not in path.read_bytes() or path.suffix == ".py"
            assert b"r89-unrelated-key" not in path.read_bytes()


if __name__ == "__main__":
    if sys.argv[1] == "proxy":
        console_proxy(*(Path(arg) for arg in sys.argv[2:5]), sys.argv[5:])
    else:
        main(*(Path(arg).resolve() for arg in sys.argv[1:]))

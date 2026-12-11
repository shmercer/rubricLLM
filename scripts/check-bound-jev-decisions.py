"""Check public installed R on one verified Decisions console, with synthetic SDK replies."""

import json
import os
import runpy
import shlex
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile


JEV_KEY = "SYNTHETIC_CLI_JEV_KEY"
GEMINI_KEY = "SYNTHETIC_CLI_GEMINI_KEY"
OTHER_KEY = "r89-unrelated-synthetic-key"


def proxy(console, fixtures, root, args):
    if "--store" not in args:
        os.execv(console, [console, *args])
    store = Path(args[args.index("--store") + 1])
    case = store.parent
    if case.parent != root:
        os.execv(console, [console, *args])

    route = case.name.split("-")[0]
    start = args[:2] == ["runs", "start"]
    expected = (JEV_KEY if start and route == "jev" else None,
                GEMINI_KEY if start and route == "gemini" else None, None, None, None)
    keys = ("TYPESAFE_API_KEY", "GOOGLE_API_KEY", "GEMINI_API_KEY", "OPENAI_API_KEY", "ANTHROPIC_API_KEY")
    assert tuple(os.environ.get(key) for key in keys) == expected
    assert not any(key in arg for arg in args for key in (JEV_KEY, GEMINI_KEY, OTHER_KEY))
    if start:
        handle = json.loads((store / "run-handle.json").read_bytes())
        proof = json.loads((store / "preparation-proof.json").read_bytes())
        assert handle["run_id"] == proof["run_id"] == args[args.index("--run") + 1]
        assert proof["store"] == str(store)
        assert handle["preparation_identity"] == proof["preparation_identity"]
        assert proof["source_manifest_sha256"] == args[args.index("--preparation-seal") + 1]
        assert ("--progress-jsonl" in args) == (case.name == "openai-progress")
    env = dict(os.environ, PYTHONDONTWRITEBYTECODE="1")
    if route == "jev":
        fault = ""
        if case.name == "jev-uncertain":
            if args[:2] == ["runs", "prepare"]:
                fault = "after_preparation_seal"
            if start and not (case / "forwards").exists():
                fault = "forward"
        if case.name == "jev-partial" and start and not (case / "forwards").exists():
            fault = "after_evidence_receipt"
        scenario = {"jev-partial": "filtered_score_precision", "jev-rejection": "rejection"}
        env.update(JLLM_TYPESAFE_FIXTURE_ROOT=str(case), JLLM_TYPESAFE_FIXTURE_FAULT=fault,
                   JLLM_TYPESAFE_FIXTURE_RESPONSE="bound_" + scenario.get(case.name, "score_precision"),
                   JLLM_TYPESAFE_FIXTURE_DENY_CREDENTIALS="0" if start else "1")
        hook = fixtures / "typesafe_decisions/sitecustomize.py"
    elif route == "gemini":
        env.update(GOOGLE_GENAI_HTTP_CLIENT="httpx", JLLM_GEMINI_DECISIONS_ROOT=str(case),
                   JLLM_GEMINI_DECISIONS_FAULT="", JLLM_GEMINI_DECISIONS_SCENARIO="clean",
                   JLLM_GEMINI_DECISIONS_DENY_CREDENTIAL_LOOKUP="0" if start else "1")
        hook = fixtures / "gemini_decisions/sitecustomize.py"
    else:
        assert route == "openai"
        env.update(DECISIONS_FIXTURE_ROOT=str(case), DECISIONS_FIXTURE_OFFLINE_AUTH="1",
                   DECISIONS_FIXTURE_DENY_CREDENTIAL_LOOKUP="0" if start else "1")
        hook = fixtures / "openai_decisions/sitecustomize.py"
    # Run the exact upstream SDK fixture, then enter the verified installed console.
    boot = ("import runpy, sys; hook = sys.argv.pop(1); sys.argv.pop(0); "
            "runpy.run_path(hook); runpy.run_path(sys.argv[0], run_name='__main__')")
    os.execve(sys.executable, [sys.executable, "-IB", "-c", boot, hook, console, *args], env)


def main(wheel, backend_source, r_library, root):
    scripts = Path(__file__).resolve().parent
    pin = json.loads((r_library / "rubricLLM/compatibility.json").read_bytes())[
        "jev_decisions_results_backend"
    ]
    git = ["git", "--no-replace-objects", "-C", str(backend_source)]
    assert subprocess.check_output([*git, "rev-parse", "HEAD^{tree}"], text=True).strip() == pin["tree"]
    root.mkdir(mode=0o700)
    home = root / "home"
    home.mkdir()
    env = dict(HOME=str(home), TMPDIR=str(root), PATH="/usr/local/bin:/usr/bin:/bin",
               LANG="C.UTF-8", R_LIBS=str(r_library), PYTHONDONTWRITEBYTECODE="1")
    if "R_LIBS_USER" in os.environ:
        env["R_LIBS_USER"] = os.environ["R_LIBS_USER"]
    runpy.run_path(str(scripts / "check-installed-backend.py"))["block_sockets"](allow_unix=True)
    verify = runpy.run_path(str(scripts / "check-scoring-contract.py"))["verify_wheel"]
    _, _, _, (console, _), _ = verify(wheel, pin, check_console=True)
    with ZipFile(wheel) as archive:
        packaged = [path for path in archive.namelist() if path.startswith("judgmentllm/")
                    and not path.endswith("/")]
        for path in packaged:
            assert archive.read(path) == subprocess.check_output([*git, "show", f"{pin['tree']}:src/{path}"])
    identity = subprocess.check_output([console, "installed-identity", "--json"], env=env)
    assert json.loads(identity)["data"]["package_payload_sha256"] == pin["package_payload_sha256"]
    print(f"Exact accepted tree matched {len(packaged)} packaged files and the installed payload.", flush=True)
    tree = root / "fixtures"
    input_root = "examples/study-native/sources/rubric"
    source_paths = ("responses_demo.csv", "rubric_12_traits.yaml", "prompts/one_trait_score_only.txt")
    fixture_paths = [f"tests/fixtures/{route}_decisions/sitecustomize.py"
                     for route in ("typesafe", "gemini", "openai")]
    for path in [*(f"{input_root}/{p}" for p in source_paths), *fixture_paths]:
        target = tree / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(subprocess.check_output([*git, "show", f"{pin['tree']}:{path}"]))
    launcher = root / "judgmentllm"
    cmd = [sys.executable, "-IB", str(Path(__file__).resolve()), "proxy",
           str(console), str(tree / "tests/fixtures"), str(root)]
    launcher.write_text(f'#!/bin/sh\nexec {shlex.join(cmd)} "$@"\n')
    launcher.chmod(0o700)
    env["RUBRICLLM_BACKEND"] = str(launcher)
    for phase in ("score", "recover", "publish", "reopen"):
        subprocess.run(["Rscript", "--vanilla", scripts / "check-bound-jev-decisions.R",
                        root, tree / "examples/study-native", phase], env=env, cwd=root,
                       stdin=subprocess.DEVNULL, check=True, timeout=360)
    assert not list(root.rglob("unexpected-credential-lookup"))
    for path in root.rglob("*"):
        # The extracted SDK fixture source declares its own synthetic key.
        if path.is_file() and not path.is_relative_to(tree):
            assert all(key.encode() not in path.read_bytes() for key in (JEV_KEY, GEMINI_KEY, OTHER_KEY)), path


if __name__ == "__main__":
    if sys.argv[1] == "proxy":
        proxy(*(Path(arg) for arg in sys.argv[2:5]), sys.argv[5:])
    else:
        main(*(Path(arg).resolve() for arg in sys.argv[1:]))

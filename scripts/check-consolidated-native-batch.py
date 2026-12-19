"""Exercise public installed R with the merged backend's socket-blocked fixtures.

Run with Python able to import the shared wheel plus its offline dependencies.
Arguments: backend source, wheel, installed R library, empty scratch directory.
"""
import hashlib
import json
import os
from pathlib import Path
import runpy
import shlex
import subprocess
import sys

SCRIPT = Path(__file__).resolve()
R_SCRIPT = SCRIPT.with_suffix(".R")
PIN_PATH = SCRIPT.parent.parent / "inst" / "compatibility.json"
PIN = json.loads(PIN_PATH.read_text())["consolidated_native_batch_backend"]
KEYS = {
    "openai": ("OPENAI_API_KEY", "synthetic-batch-key"),
    "anthropic": ("ANTHROPIC_API_KEY", "synthetic-anthropic-original"),
    "gemini": ("GOOGLE_API_KEY", "synthetic-gemini-developer-original"),
}
POST_OPENAI = ("POST", "/v1/batches")
POST_ANTHROPIC = ("POST", "/v1/messages/batches")


def fixture_scope(source, provider, root, args):
    sys.path.insert(0, str(source / "scripts"))
    import judgmentllm.cli as cli

    if provider == "openai":
        import openai_batch_fixture as fixture

        class ScoredService(fixture.Service):
            def request(self, request):
                if request.method == "POST" and request.url.path == "/v1/batches":
                    body, _ = self.file(json.loads(request.content)["input_file_id"])
                    score = json.dumps({"scores": [
                        {"trait_id": trait, "category_label": label,
                         "explanation": "This phrase supports the score."}
                        for trait, label in (("01", "top"), ("02", "001"))
                    ]})
                    with self.connect() as db:
                        db.executemany("INSERT INTO outputs VALUES (?,?)", [
                            (json.loads(row)["custom_id"], score) for row in body.splitlines()
                        ])
                return super().request(request)

        fixture.Service = ScoredService
        os.environ["JUDGMENTLLM_TEST_OPENAI_STUDY"] = "1"
        if (root / "cut").exists():
            os.environ["JUDGMENTLLM_TEST_OPENAI_CUT"] = (root / "cut").read_text()
        console = os.environ["RUBRIC_TEST_INSTALLED_CONSOLE"]
        sys.argv = [fixture.__file__, "cli", str(root), console, *args]
        fixture.main()
    elif provider == "anthropic":
        import anthropic_batch_fixture as fixture
        if (root / "cut").exists():
            from judgmentllm.execution.anthropic_batch import AnthropicBatchSession

            checkpoint = AnthropicBatchSession.checkpoint

            def interrupt(session, stage, identity):
                if stage == "after_batch_operation_receipt":
                    os._exit(77)
                checkpoint(session, stage, identity)

            AnthropicBatchSession.checkpoint = interrupt
        sys.argv = [fixture.__file__, "ordinary-cli", str(root), "-", *args]
        fixture.main()
    else:
        import gemini_batch_fixture as fixture
        class MixedService(fixture.Service):
            def results(self, slot=0):
                rows = [json.loads(line) for line in super().results(slot).splitlines()]
                if slot == 1:
                    for row in rows:
                        if row.get("status", {}).get("code") == 13:
                            row["status"]["code"] = 14
                return b"".join(json.dumps(row).encode() + b"\n" for row in rows)

        service = MixedService(root)
        with fixture.installed(service, developer_wire=True, configured=True):
            sys.argv = ["judgmentllm", *args]
            cli.app()


def acceptance(source, library, root, provider, case, console):
    split = case == "split"
    for key, _ in KEYS.values():
        os.environ.pop(key, None)
    sys.path.insert(0, str(source / "scripts"))
    root.mkdir(mode=0o700, parents=True)
    launcher = root / "judgmentllm"
    command = shlex.join(map(str, (sys.executable, "-B", SCRIPT, "cli", source, provider, root)))
    launcher.write_text(
        "#!/bin/sh\n"
        f"export HOME={shlex.quote(str(root))} PYTHONDONTWRITEBYTECODE=1\n"
        f"export PYTHONPATH={shlex.quote(os.environ.get('PYTHONPATH', ''))}\n"
        f"export RUBRIC_TEST_INSTALLED_CONSOLE={shlex.quote(str(console))}\n"
        f'exec {command} "$@"\n'
    )
    launcher.chmod(0o700)

    if provider == "openai":
        from openai_batch_fixture import Service
        service = Service(root / "service.sqlite")
        from importlib.util import spec_from_file_location, module_from_spec
        spec = spec_from_file_location("older_retry_fixture", SCRIPT.with_name("check-openai-batch-retry.py"))
        helper = module_from_spec(spec)
        spec.loader.exec_module(helper)
        creates = lambda: service.events().count(POST_OPENAI)
        sends = lambda: sum(method == "POST" for method, _ in service.events())
    elif provider == "anthropic":
        from anthropic_batch_fixture import Service
        service = Service(root / "service.sqlite")
        if split:
            service.set("first_result", "server_error")
            service.set("expire_positions_by_job", {"1": [1], "2": [0]})
        service.set("message_override", json.dumps({"scores": [
            {"trait_id": trait, "category_label": "middle", "explanation": "A supporting phrase."}
            for trait in ("01", "02")
        ]}))
        creates = lambda: service.events().count(POST_ANTHROPIC)
        sends = creates
    else:
        from gemini_batch_fixture import Service
        service = Service(root)
        service.set("study_prepare", True)
        service.set("model", "models/gemini-3.5-flash-lite")
        service.set("shards", 2 if split else 1)
        service.set("study_pure_success", not split)
        service.set("study_explanation_size", 1)
        creates = lambda: service.calls().count("create")
        sends = lambda: sum(service.calls().count(stage) for stage in ("start", "finalize", "create"))

    def r(phase, remote=False):
        env = {key: os.environ[key] for key in ("PATH", "R_LIBS_USER", "R_LIBS_SITE") if key in os.environ}
        dependency_libraries = os.environ.get("R_LIBS")
        libraries = (str(library), dependency_libraries) if dependency_libraries else (str(library),)
        env.update(PATH=f"{root}:{env['PATH']}", R_LIBS=os.pathsep.join(libraries), HOME=str(root),
                   LANG="C.UTF-8")
        if remote:
            key, value = KEYS[provider]
            env[key] = value
        subprocess.run(["Rscript", "--vanilla", R_SCRIPT, provider, phase, root.name],
                       cwd=root, env=env, check=True, timeout=120)

    r("prepare")
    assert sends() == 0
    if case == "uncertain":
        service.set("configured_cut", "lost_create")
        r("submit_interrupted", remote=True)
        service.set("configured_cut", None)
        before = sends()
        r("uncertain", remote=True)
        assert creates() == 1 and sends() == before
        return
    if case == "failed-job":
        service.set("study_terminal_state", "BATCH_STATE_FAILED")
        r("submit", remote=True)
        r("failed_job", remote=True)
        assert creates() == 1
        return
    if split and provider in ("openai", "gemini"):
        if provider == "openai":
            (root / "cut").write_text("create_receipt")
        else:
            service.set("configured_cut", "create")
        r("submit_interrupted", remote=True)
        if provider == "openai":
            (root / "cut").unlink()
        else:
            service.set("configured_cut", None)
        assert creates() == 1
    else:
        r("submit", remote=True)
    if split:
        if provider == "openai":
            helper.expire(service, 1, successes=0)
        before = sends()
        r("partial", remote=True)
        assert creates() == 1 and sends() == before
        r("partial_reopen")
        assert sends() == before
    r("settle", remote=True)
    assert creates() == (2 if split else 1)
    before = sends()
    r("original_reopen")
    assert sends() == before
    if split and provider != "gemini":
        if provider == "anthropic":
            (root / "cut").write_text("interrupt after retry create receipt")
            r("retry_interrupt", remote=True)
            (root / "cut").unlink()
        else:
            r("retry_start", remote=True)
        assert creates() == 3
        if provider == "openai":
            before = service.events()
            r("retry_pending")
            assert service.events() == before
        r("retry_wait", remote=True)
        r("cumulative", remote=True)
        r("combined_reopen")
        assert creates() == (4 if provider == "anthropic" else 3)
    assert not (root / "forbidden-io").exists()


def main(source, wheel, library, scratch):
    import judgmentllm
    assert hashlib.sha256(wheel.read_bytes()).hexdigest() == PIN["wheel_sha256"]
    command = ["git", "-C", source, "rev-parse"]
    assert subprocess.check_output([*command, "HEAD"], text=True).strip() == PIN["commit"]
    assert subprocess.check_output([*command, "HEAD^{tree}"], text=True).strip() == PIN["tree"]
    console = Path(judgmentllm.__file__).resolve().parents[1] / "bin" / "judgmentllm"
    if not console.is_file():
        console = Path(sys.executable).with_name("judgmentllm")
    identity = json.loads(subprocess.check_output([console, "installed-identity", "--json"]))["data"]
    assert identity["package_payload_sha256"] == PIN["package_payload_sha256"]
    print("Verified common wheel and installed payload", flush=True)
    runpy.run_path(str(SCRIPT.with_name("check-installed-backend.py")))["block_sockets"](allow_unix=True)
    scratch.mkdir(parents=True, exist_ok=True)
    cases = [(provider, case) for provider in KEYS for case in ("one", "split")]
    cases.extend(("gemini", case) for case in ("uncertain", "failed-job"))
    if os.getenv("RUBRIC_CASE"):
        cases = [(provider, case) for provider, case in cases
                 if f"{provider}/{case}" == os.environ["RUBRIC_CASE"]]
        assert cases
    for provider, case in cases:
        acceptance(source, library, scratch / provider / case, provider, case, console)


if __name__ == "__main__":
    if sys.argv[1] == "cli":
        _, source, provider, root, *args = sys.argv[1:]
        fixture_scope(Path(source), provider, Path(root), args)
    else:
        main(*(Path(arg).resolve() for arg in sys.argv[1:]))

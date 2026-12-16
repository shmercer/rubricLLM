"""Check the installed R retry limits with the #264 CLI serializer and synthetic rows."""

import json
import os
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory


def fixture_console():
    from judgmentllm import batch_cli
    from judgmentllm.cli import app
    from judgmentllm.execution.anthropic_batch_retry import (
        AnthropicBatchRetryRequestV1,
        AnthropicBatchRetrySelectionV1,
    )
    from judgmentllm.lifecycle_models import LifecycleError

    def inspect(run, *, store, bundle_id, **unused):
        shape = json.loads((Path(store) / "shape.json").read_text())
        count = shape["count"]
        rows = tuple(
            AnthropicBatchRetryRequestV1(
                request_uid=("x" * 8192 if shape["oversize"] and i == 1 else f"request-{i:064x}"),
                task_ids=(f"task-{i:064x}", f"task-{i + count:064x}"),
                original_attempt_id=f"attempt-{i:064x}",
                member_key=f"{i:064x}",
                reason="verified_expiration",
            )
            for i in range(1, count + 1)
        )
        return AnthropicBatchRetrySelectionV1(
            run_id=run,
            bundle_id=bundle_id,
            audit_manifest_sha256="a" * 64,
            source_manifest_sha256=shape["manifest"],
            create_proof_sha256="c" * 64,
            requests=rows,
        )

    def dispatch(run, *, store, bundle_id, retry_id, request_uids, **unused):
        with (Path(store) / "dispatch.jsonl").open("a", encoding="utf-8") as ledger:
            print(json.dumps([retry_id, request_uids]), file=ledger)
        raise LifecycleError("validation", "Synthetic capacity check ends before remote work")

    batch_cli._is_anthropic_retry = lambda *args: True
    batch_cli.inspect_anthropic_batch_retry = inspect
    batch_cli.retry_anthropic_batch = dispatch
    app()


def main():
    installed, library = (Path(path).resolve() for path in sys.argv[1:3])
    script = Path(__file__).resolve()
    with TemporaryDirectory(prefix="anthropic-retry-capacity-") as scratch:
        root = Path(scratch)
        launcher = root / "judgmentllm"
        launcher.write_text(
            f"#!{sys.executable} -IB\n"
            "import importlib.util\n"
            "from pathlib import Path\n"
            "import runpy\n"
            "import sys\n"
            f"sys.path.insert(0, {str(installed)!r})\n"
            f"assert Path(importlib.util.find_spec('judgmentllm').origin).is_relative_to({str(installed)!r})\n"
            f"runpy.run_path({str(script)!r})['fixture_console']()\n",
            encoding="utf-8",
        )
        launcher.chmod(0o700)
        environment = {
            "HOME": scratch,
            "TMPDIR": scratch,
            "PATH": os.defpath,
            "LANG": "C.UTF-8",
            "R_LIBS_USER": str(library),
            "R_LIBS_SITE": os.environ.get("R_LIBS_SITE", ""),
        }
        subprocess.run(
            ["Rscript", "--vanilla", script.with_suffix(".R"), root, launcher],
            env=environment,
            check=True,
        )


if __name__ == "__main__":
    main()

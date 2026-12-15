"""Run the installed public R acceptance against the reviewed JudgmentLLM fixture.

Usage:
  /path/to/isolated/python scripts/check-openai-original-waves.py \
    /path/to/exact/backend/source /path/to/isolated/R-library /path/to/batch-cases.R

Optional case names: automatic, automatic_recovery, hold, uncertain_wait,
single_wave, recover, lost, upload, single. The last four also run on #247.

Uses the sibling installed judgmentllm console and the existing backend
fixture transport, with IP sockets forbidden. All run stores stay in /tmp.
"""

import hashlib
import json
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import sys
from tempfile import TemporaryDirectory


FIXTURE_KEY = "synthetic-batch-key"
POSTS = [("POST", "/v1/files"), ("POST", "/v1/batches")]


def write_launcher(path, python, fixture, root, console, single_wave):
    command = shlex.join(map(str, [python, fixture, "cli", root, console]))
    wave_prepare = (
        'if [ "$1 $2" = "batch prepare" ]; then\n'
        '  set -- "$@" --max-job-requests 2\n'
        'fi\n'
        if single_wave else ""
    )
    path.write_text(
        '#!/bin/sh\n'
        '[ -z "${ANTHROPIC_API_KEY+x}" ] || exit 76\n'
        'case "$1 $2" in\n'
        '  "batch status"|"batch prepare"|"results provenance")\n'
        '    [ -z "${OPENAI_API_KEY+x}" ] || exit 76 ;;\n'
        'esac\n'
        'export JUDGMENTLLM_TEST_OPENAI_STUDY=1 PYTHONDONTWRITEBYTECODE=1\n'
        f'export HOME={shlex.quote(str(root))}\n'
        f'if [ -f {shlex.quote(str(root / "cut"))} ]; then\n'
        f'  IFS= read -r JUDGMENTLLM_TEST_OPENAI_CUT < {shlex.quote(str(root / "cut"))}\n'
        '  export JUDGMENTLLM_TEST_OPENAI_CUT\n'
        'fi\n'
        + wave_prepare
        + f'exec {command} "$@"\n',
        encoding="utf-8",
    )
    path.chmod(0o700)


def check_case(root, case, wheel_python, fixture, library, inputs, rscript, helpers):
    from judgmentllm.config import load_run_spec

    directory = root / case
    binary = directory / "bin"
    binary.mkdir(parents=True)
    service = helpers.Service(directory / "service.sqlite")
    service.set("original_wave_members", 2)
    console = wheel_python.with_name("judgmentllm")
    write_launcher(binary / "judgmentllm", wheel_python, fixture, directory, console,
                   single_wave=case == "single_wave")
    r_check = Path(__file__).with_suffix(".R").resolve()
    environment = {
        "PATH": str(binary) + os.pathsep + os.defpath,
        "HOME": str(directory),
        "TMPDIR": str(directory),
        "LANG": "C.UTF-8",
        "R_LIBS_USER": str(library),
        "R_LIBS_SITE": os.environ.get("R_LIBS_SITE", ""),
        "OPENAI_PROJECT_ID": "synthetic-project-must-be-omitted",
        "OPENAI_ORG_ID": "synthetic-org-must-be-omitted",
        "ANTHROPIC_API_KEY": "synthetic-other-provider-must-be-omitted",
    }

    def run(phase, key=FIXTURE_KEY):
        env = dict(environment)
        if key is not None:
            env["OPENAI_API_KEY"] = key
        subprocess.run(
            [rscript, "--vanilla", r_check, phase, inputs],
            check=True, cwd=directory, env=env, timeout=90,
        )
        assert not (directory / "forbidden-io").exists()

    def posts():
        return [event for event in service.events() if event[0] == "POST"]

    run("single_prepare" if case in ("single", "single_wave") else "prepare", None)
    assert service.events() == []
    store = directory / "store"
    run_id = json.loads((store / "run-handle.json").read_bytes())["run_id"]
    service.configure(store, load_run_spec(store / "scoring.json"), run_id=run_id)
    if case == "single_wave":
        run("single_wave")
        assert posts() == POSTS
        before = service.events()
        run("single_reopen", None)
        assert service.events() == before
        return
    if case == "single":
        run("single")
        assert posts() == POSTS
        before = service.events()
        run("single_reopen", None)
        assert service.events() == before
        return

    cut = directory / "cut"
    if case == "upload":
        cut.write_text("after_batch_operation_receipt\n", encoding="utf-8")
        run("upload_interrupted")
        cut.unlink()
        assert posts() == POSTS[:1], posts()
        before = service.events()
        run("upload_retained", None)
        assert service.events() == before
        run("upload_resume")
        assert posts() == POSTS
        return

    if case.startswith("automatic"):
        run("advance_before_submit")
        assert service.events() == []
    run("submit")
    assert posts() == POSTS
    if case == "hold":
        raw, _ = service.file("file-output_1")
        row = raw.splitlines(keepends=True)[0]
        service.file("file-output_1", body=row, declared=len(row))
        run("advance_holds")
        run("advance_holds")
        assert posts() == POSTS
        return
    run("partial")
    assert posts() == POSTS
    if case in ("lost", "uncertain_wait"):
        service.set("lose_create_ack", True)
        run("uncertain" if case == "lost" else "advance_uncertain")
        service.set("lose_create_ack", False)
        run("uncertain_again" if case == "lost" else "advance_uncertain")
        assert posts() == POSTS * 2
        return

    before = service.events()
    run("wrong_advance" if case.startswith("automatic") else "wrong_resume",
        "synthetic-replacement-key")
    assert service.events() == before + [("LOOKUP", "openai")]
    if case != "automatic":
        cut.write_text("create-receipt\n", encoding="utf-8")
        run("advance_interrupted" if case == "automatic_recovery" else "interrupted")
        cut.unlink()
        assert posts() == POSTS * 2
        before = service.events()
        run("retained", None)
        assert service.events() == before
    if case.startswith("automatic"):
        run("advance_finish")
    else:
        run("wrong_collect", "synthetic-replacement-key")
        assert service.events() == before + [("LOOKUP", "openai")]
        run("recover")
    assert posts() == POSTS * 2
    before = service.events()
    run("reopen", None)
    assert service.events() == before
    digests = (directory / "original-input-digests.txt").read_text().splitlines()
    with service.connect() as database:
        uploaded = database.execute("SELECT body FROM files WHERE purpose='batch' ORDER BY id")
        assert [hashlib.sha256(row[0]).hexdigest() for row in uploaded] == digests


def main():
    backend, library, inputs = map(lambda value: Path(value).resolve(), sys.argv[1:4])
    all_cases = ("automatic", "automatic_recovery", "hold", "uncertain_wait", "single_wave",
                 "recover", "lost", "upload", "single")
    cases = sys.argv[4:] or all_cases
    if not set(cases).issubset(all_cases):
        raise SystemExit(f"Choose from: {', '.join(all_cases)}.")
    # Keep the installed venv's interpreter path rather than resolving its symlink.
    wheel_python = Path(sys.executable).absolute()
    rscript = shutil.which("Rscript")
    assert rscript and wheel_python.with_name("judgmentllm").is_file()
    with TemporaryDirectory(prefix="rubric-openai-waves-", dir="/tmp") as scratch:
        root = Path(scratch)
        source = (backend / "scripts/openai_batch_fixture.py").read_text(encoding="utf-8")
        # Reuse the fixture verbatim except for its hard-wired test run ID.
        old = '*, padding: Any = 0)'
        assert source.count(old) == 1
        source = source.replace(old, '*, padding: Any = 0, run_id: str = "001")')
        source = source.replace('repo.get_task("001", task)', 'repo.get_task(run_id, task)')
        source = source.replace('repo.attempt_task_ids("001", attempt)', 'repo.attempt_task_ids(run_id, attempt)')
        fixture = root / "openai_batch_fixture.py"
        fixture.write_text(source, encoding="utf-8")
        sys.path.insert(0, str(root))
        import openai_batch_fixture

        for case in cases:
            check_case(root, case, wheel_python, fixture, library, inputs, rscript, openai_batch_fixture)
        print("PASS synthetic transport ledger, credential isolation and offline named reopening")


if __name__ == "__main__":
    main()

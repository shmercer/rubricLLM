"""Run the 513-request installed R witness in a socket-blocked process.

Arguments: protected backend fixture, installed R library, new scratch directory.
Run under the verified #274 wheel's Python with bytecode writes disabled.
"""

import hashlib
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys

from judgmentllm import plan_batch_jobs


PAYLOAD_SHA256 = "08462e25394267dc96d3a382f6a07d2e2b33247d3461d440e0bbd5fb4d759656"
POSTS = [("POST", "/v1/files"), ("POST", "/v1/batches")]


def main():
    fixture, library, root = (Path(arg).resolve() for arg in sys.argv[1:])
    # Fail closed unless the launcher's OS-level socket filter is inherited.
    subprocess.run([sys.executable, "-IB", "-c", """
import errno
import socket
for family in (socket.AF_INET, socket.AF_INET6):
    try:
        connection = socket.socket(family)
    except OSError as error:
        assert error.errno == errno.EPERM
    else:
        connection.close()
        raise SystemExit("Socket isolation required.")
"""], check=True)
    console = Path(sys.executable).absolute().with_name("judgmentllm")
    identity = json.loads(subprocess.check_output([console, "installed-identity", "--json"]))
    assert identity["data"]["package_payload_sha256"] == PAYLOAD_SHA256
    print("Installed payload", PAYLOAD_SHA256, flush=True)

    sys.path.insert(0, str(fixture.parent))
    from openai_batch_fixture import Service

    assert fixture.name == "openai_batch_fixture.py"
    root.mkdir()
    binary = root / "bin"
    binary.mkdir()
    launcher = binary / "judgmentllm"
    command = shlex.join(map(str, (sys.executable, "-IB", fixture, "cli", root, console)))
    launcher.write_text("#!/bin/sh\nexport JUDGMENTLLM_TEST_OPENAI_STUDY=1\n"
                        f'exec {command} "$@"\n')
    launcher.chmod(0o700)
    r_script = Path(__file__).with_suffix(".R").resolve()
    env = {
        "HOME": str(root), "TMPDIR": str(root), "LANG": "C.UTF-8",
        "PATH": f"{binary}{os.pathsep}{os.defpath}",
        "R_LIBS": os.pathsep.join(filter(None, (str(library), os.getenv("R_LIBS")))),
        "R_LIBS_USER": str(library), "WITNESS_R_LIBRARY": str(library),
    }
    service = Service(root / "service.sqlite")

    def run(phase, authenticated=False):
        phase_env = {**env, **({"OPENAI_API_KEY": "synthetic-batch-key"} if authenticated else {})}
        subprocess.run(["Rscript", "--vanilla", r_script, phase], env=phase_env,
                       cwd=root, timeout=180, check=True)
        assert not (root / "forbidden-io").exists()

    def posts():
        return [event for event in service.events() if event[0] == "POST"]

    def complete_output_file():
        # The fixture emits an empty optional error file. Match a successful
        # provider job with only a result file in the simulated GET response.
        with service.connect() as db:
            db.execute("UPDATE jobs SET body=json_set(body, '$.error_file_id', NULL)")

    run("prepare")
    assert service.events() == []
    run_id, seal = (root / "preparation.txt").read_text().splitlines()
    plan = plan_batch_jobs(run_id, store=root / "store", schema_version=2)
    assert plan.source_manifest_sha256 == seal
    assert [len(job.members) for job in plan.jobs] == [512, 1]
    members = [member for job in plan.jobs for member in job.members]
    assert len({member.member_key for member in members}) == 513
    output = (root / "output.json").read_text()
    with service.connect() as db:
        db.executemany("INSERT INTO outputs VALUES (?,?)",
                       [(member.member_key, output) for member in members])
    print(f"Seal {seal} for {run_id}: 512 + 1 planned physical requests", flush=True)

    run("submit", authenticated=True)
    complete_output_file()
    assert posts() == POSTS
    before = service.events()
    run("recover")
    assert service.events() == before
    run("partial", authenticated=True)
    assert posts() == POSTS
    print("Exactly one upload and create through receipt reopening and ordinary collect-only",
          flush=True)

    run("advance", authenticated=True)
    complete_output_file()
    assert posts() == POSTS * 2
    run("finish", authenticated=True)
    before = service.events()
    run("reopen")
    assert service.events() == before
    assert posts() == POSTS * 2
    for index, job in enumerate(plan.jobs, 1):
        body, length = service.file(f"file-input_{index}")
        rows = body.splitlines(keepends=True)
        assert length == job.input_bytes == len(body)
        assert len(rows) == len(job.members)
        for row, member in zip(rows, job.members):
            assert hashlib.sha256(row).hexdigest() == member.row_sha256
            request = json.loads(row)
            assert request["custom_id"] == member.member_key
            schema = request["body"]["text"]["format"]["schema"]
            assert list(schema["properties"]) == schema["required"] == ["scores", "explanations"]
    print("Exactly two uploads and two creates, with unique rows matching the sealed jobs")
    for cut in ("partial-cut", "final-cut"):
        print(cut, (root / f"{cut}.txt").read_text().strip())


if __name__ == "__main__":
    main()

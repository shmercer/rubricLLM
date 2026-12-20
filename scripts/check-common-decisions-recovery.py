"""Interrupt ordinary public R scoring after the synthetic run seals."""

import json
import os
from pathlib import Path
import runpy
import shlex
import signal
import subprocess
import sys
import time


def pause_backend(console, marker, phase, args):
    if phase == "pre-seal" and args[:2] == ["runs", "prepare"]:
        Path(marker).touch()
        time.sleep(30)
        raise RuntimeError("The synthetic preparation timeout did not arrive.")
    if phase not in ("result", "uncertain") or args[:2] != ["runs", "start"]:
        os.execv(console, [console, *args])
    from judgmentllm.cli import app
    from judgmentllm.execution.session import ExecutionSession

    checkpoint = ExecutionSession.checkpoint

    def pause(session, stage, identity=""):
        checkpoint(session, stage, identity)
        if phase == "uncertain" and stage == "after_submitting":
            Path(marker).touch()
            os._exit(77)
        if phase == "result" and stage == "after_result":
            Path(marker).touch()
            time.sleep(30)
            raise RuntimeError("The synthetic interruption did not arrive.")

    ExecutionSession.checkpoint = pause
    sys.argv = [console, *args]
    app()


def main(console, library, project):
    scripts = Path(__file__).resolve().parent
    runpy.run_path(str(scripts / "check-installed-backend.py"))["block_sockets"]()
    pin = json.loads((scripts.parent / "inst/compatibility.json").read_text())[
        "consolidated_native_batch_backend"
    ]
    identity = subprocess.check_output([console, "installed-identity", "--json"], text=True)
    assert json.loads(identity)["data"]["package_payload_sha256"] == pin["package_payload_sha256"]
    project.mkdir(mode=0o700)
    env = {key: os.environ[key] for key in ("HOME", "PATH", "LANG", "R_LIBS_USER") if key in os.environ}
    marker = project / "first-result"
    wrapper = project / "interrupt-console"
    command = shlex.join(map(str, (console.parent / "python", "-IB", Path(__file__).resolve(),
                                    "--pause", console, marker, "result")))
    wrapper.write_text(f'#!/bin/sh\nexec {command} "$@"\n')
    wrapper.chmod(0o700)
    env.update(R_LIBS=str(library), RUBRICLLM_BACKEND=str(wrapper))
    r = ["Rscript", "--vanilla", scripts / "check-common-decisions-recovery.R", project]
    with subprocess.Popen([*r, "interrupt"], env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE) as worker:
        try:
            deadline = time.monotonic() + 20
            while worker.poll() is None and time.monotonic() < deadline:
                if marker.is_file():
                    worker.send_signal(signal.SIGINT)
                    output, errors = worker.communicate(timeout=15)
                    if worker.returncode != 130 or output:
                        raise RuntimeError(errors.decode() or "R returned before interruption.")
                    break
                time.sleep(0.05)
            else:
                if worker.poll() is not None:
                    _, errors = worker.communicate()
                    raise RuntimeError(errors.decode() or "R exited before the sealed interruption point.")
                raise RuntimeError("Synthetic R call did not reach the sealed interruption point.")
        finally:
            if worker.poll() is None:
                worker.kill()
    env["RUBRICLLM_BACKEND"] = str(console)
    subprocess.run([*r, "restart"], env=env, check=True, timeout=100)
    marker = project / "before-prepare"
    command = shlex.join(map(str, (console.parent / "python", "-IB", Path(__file__).resolve(),
                                    "--pause", console, marker, "pre-seal")))
    wrapper.write_text(f'#!/bin/sh\nexec {command} "$@"\n')
    subprocess.run([*r, "pre-seal", wrapper, marker], env=env, check=True, timeout=55)
    marker = project / "uncertain-send"
    command = shlex.join(map(str, (console.parent / "python", "-IB", Path(__file__).resolve(),
                                    "--pause", console, marker, "uncertain")))
    wrapper.write_text(f'#!/bin/sh\nexec {command} "$@"\n')
    subprocess.run([*r, "uncertain", wrapper, marker], env=env, check=True, timeout=80)


if __name__ == "__main__":
    if sys.argv[1] == "--pause":
        pause_backend(sys.argv[2], sys.argv[3], sys.argv[4], sys.argv[5:])
    else:
        main(*(Path(arg).resolve() for arg in sys.argv[1:]))

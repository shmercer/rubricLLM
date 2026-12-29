"""Linux CI only. Own one disposable Decisions check and all its descendants."""

import hashlib
import os
import runpy
import signal
import subprocess
import sys
import sysconfig
from ctypes import CDLL
from pathlib import Path
from time import monotonic, sleep


def drain_children():
    # This single-threaded subreaper has no other work. A processx worker
    # can outlive R in a separate session. Reap each newly adopted generation.
    children = Path("/proc/thread-self/children")
    started = monotonic()
    leaked = False
    while True:
        try:
            if os.waitpid(-1, os.WNOHANG)[0]:
                continue
        except ChildProcessError:  # ECHILD, including adopted descendants
            return leaked
        elapsed = monotonic() - started
        if elapsed > 5:
            raise RuntimeError("Could not verify Decisions worker shutdown.")
        leaked = True
        for pid in children.read_text().split():
            # Only our direct children. Do not reap between enumeration and
            # signalling, so even an exiting child's PID stays reserved.
            fd = os.pidfd_open(int(pid))
            try:
                signal.pidfd_send_signal(fd, signal.SIGTERM if elapsed < 1 else signal.SIGKILL)
            except ProcessLookupError:
                pass
            finally:
                os.close(fd)
        sleep(0.025)


def supervise(home, check):
    PR_SET_CHILD_SUBREAPER = 36
    if CDLL(None).prctl(PR_SET_CHILD_SUBREAPER, 1, 0, 0, 0):
        raise RuntimeError("Could not supervise Decisions workers.")
    try:
        check()
    finally:
        leaked = drain_children()
        (home / ".reaped").touch(exist_ok=False)
    if leaked:
        raise RuntimeError("Decisions check left workers running.")


def bytecode(site):
    result = {}
    for path in site.rglob("*.pyc"):
        data = path.read_bytes()
        if int.from_bytes(data[4:8], "little") != 3:
            raise RuntimeError("Expected checked-hash bytecode.")
        result[path] = hashlib.sha256(data).digest()
    if not result:
        raise RuntimeError("No Decisions bytecode compiled.")
    return result


def check():
    started = monotonic()
    scripts = Path(__file__).resolve().parent
    driver = scripts / "check-installed-backend.py"
    api = runpy.run_path(str(driver))
    api["block_sockets"]()
    wheel, mode, checkout = sys.argv[1:]
    role = {
        "--ordinary-grouped-openai-decisions": "openai_decisions_results_backend",
        "--bound-decisions-progress": "gemini_decisions_results_backend",
    }[mode]
    build = Path.home().parent / role
    site = Path(sysconfig.get_path("purelib"))
    if (Path(sys.prefix) != build / "venv" or site.resolve() != site
            or not site.is_relative_to(build / "venv") or not sys.dont_write_bytecode
            or any(p.is_symlink() or p.suffix == ".pyc" for p in site.rglob("*"))):
        raise RuntimeError("Expected the fresh CI Decisions environment.")
    pin = api["verify_scoped_wheel"](scripts, Path(wheel), role)
    head = subprocess.check_output(
        ["git", "--no-replace-objects", "-C", checkout, "rev-parse", "HEAD", "HEAD^{tree}"],
        text=True,
    ).splitlines()
    if head != [pin["commit"], pin["tree"]] or Path(wheel) != build / "wheel" / pin["wheel"]:
        raise RuntimeError("Expected the pinned Decisions checkout and wheel.")
    subprocess.run([sys.executable, "-IB", "-m", "compileall", "-qq", "-f",
                    "--invalidation-mode", "checked-hash", site], check=True, timeout=30)
    compiled = bytecode(site)
    print(f"Decisions checked-hash setup {monotonic() - started:.2f}s", flush=True)

    # The normal driver repeats wheel, console and checkout verification.
    subprocess.run([sys.executable, "-IB", driver, *sys.argv[1:]], check=True)
    if bytecode(site) != compiled:
        raise RuntimeError("Decisions bytecode changed during verification.")


if __name__ == "__main__":
    supervise(Path.home(), check)

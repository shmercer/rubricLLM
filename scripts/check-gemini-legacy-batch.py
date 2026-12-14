"""Exercise historical Gemini routes with their exact installed wheels, offline.

Run under the historical named wheel's isolated Python:
  python script GENERAL_WHEEL GENERAL_CONSOLE NAMED_WHEEL NAMED_CONSOLE \
    NAMED_FIXTURE R_LIBRARY [DEPENDENCY_LIBRARY ...]
"""
import hashlib
import os
import runpy
import subprocess
import sys
import tempfile
from pathlib import Path

args = list(map(lambda value: Path(value).resolve(), sys.argv[1:]))
general_wheel, general_console, named_wheel, named_console, fixture = args[:5]
r_libraries = os.pathsep.join(map(str, args[5:]))
scripts = Path(__file__).resolve().parent
checks = runpy.run_path(str(scripts / 'check-installed-backend.py'))
checks['block_sockets'](allow_unix=True)
for wheel, digest in (
    (general_wheel, '78396f54dc1e8791e1eea51b269672e779b762c2ab3c1ba3e2bf572214b4e35b'),
    (named_wheel, 'cce6759a4c453616818de7936e769443b1e4856b29735aae10dd6e6cdc8b30d9'),
):
    assert hashlib.sha256(wheel.read_bytes()).hexdigest() == digest
# Check the installed executable's package bytes against the exact wheel,
# not merely its shared version string or the wheel file supplied above.
verify_installed = r"""
import pathlib, sys, zipfile
import judgmentllm
root = pathlib.Path(judgmentllm.__file__).resolve().parent.parent
with zipfile.ZipFile(sys.argv[1]) as wheel:
    members = {n for n in wheel.namelist() if n.startswith('judgmentllm/') and not n.endswith('/')}
    disk = {p.relative_to(root).as_posix() for p in (root / 'judgmentllm').rglob('*')
            if p.is_file() and '__pycache__' not in p.parts and p.suffix != '.pyc'}
    assert members == disk
    assert all((root / n).read_bytes() == wheel.read(n) for n in members)
"""
for wheel, console in ((general_wheel, general_console), (named_wheel, named_console)):
    subprocess.run([str(console.parent / 'python'), '-B', '-c', verify_installed, str(wheel)],
                   env={'PATH': '/usr/bin:/bin', 'HOME': '/tmp', 'PYTHONDONTWRITEBYTECODE': '1'},
                   check=True, timeout=30)
os.environ.clear()
os.environ.update(PATH='/usr/bin:/bin', LANG='C.UTF-8', PYTHONDONTWRITEBYTECODE='1',
                  R_LIBS_USER=r_libraries, R_ENVIRON='/dev/null', R_ENVIRON_USER='/dev/null',
                  R_PROFILE='/dev/null', R_PROFILE_USER='/dev/null')
with tempfile.TemporaryDirectory(prefix='rubric-gemini-legacy-') as directory:
    home = Path(directory)
    os.environ['HOME'] = str(home)
    subprocess.run(['Rscript', '--vanilla', '-e',
        "library(rubricLLM); a <- commandArgs(TRUE); source(a[[1L]]); "
        "check_batch_scoring(a[[2L]], 'prepare')",
        str(scripts / 'check-batch-scoring.R'), str(general_console)], check=True, timeout=120)
    subprocess.run(['Rscript', '--vanilla', str(scripts / 'check-gemini-legacy-batch.R'),
                    str(home), str(general_console)], check=True, timeout=120)
    original = subprocess.check_output
    def fixture_read(arguments, *args, **kwargs):
        if list(arguments)[-1] == 'review-tree:scripts/gemini_batch_fixture.py':
            return fixture.read_bytes()
        return original(arguments, *args, **kwargs)
    subprocess.check_output = fixture_read
    try:
        checks['check_saved_gemini_audit'](scripts, home, named_console, ['git'], 'review-tree')
    finally:
        subprocess.check_output = original
    print('Historical Gemini preparation and V4 audit verified with original wheels.', flush=True)

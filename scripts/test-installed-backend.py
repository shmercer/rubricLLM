"""Focused tests for the Linux integration harness, using synthetic metadata."""

import base64
import hashlib
import json
import os
import runpy
import shutil
import subprocess
import sys
import tempfile
import unittest
from importlib.machinery import ModuleSpec
from importlib.metadata import PathDistribution
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

SCRIPTS = Path(__file__).resolve().parent
verify_console = runpy.run_path(SCRIPTS / "check-scoring-contract.py")["verify_console"]
verify_startup = runpy.run_path(SCRIPTS / "check-console-startup.py")["verify_startup"]
observe_gated = runpy.run_path(SCRIPTS / "check-scoring-progress.py")["observe_gated"]


class ConsoleLauncherTest(unittest.TestCase):
    def setUp(self):
        prefix = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.console = prefix / "bin" / "judgmentllm"
        self.console.parent.mkdir()
        self.python = self.console.with_name("python")
        self.metadata = prefix / "site" / "judgmentllm.dist-info"
        self.metadata.mkdir(parents=True)
        self.distribution = PathDistribution(self.metadata)
        self.enterContext(patch.object(sys, "prefix", str(prefix)))
        self.enterContext(patch.object(sys, "executable", str(self.python)))
        self.script = f"""#!{self.python}
# -*- coding: utf-8 -*-
import sys
from synthetic_cli import entry
if __name__ == "__main__":
    if sys.argv[0].endswith("-script.pyw"):
        sys.argv[0] = sys.argv[0][:-11]
    elif sys.argv[0].endswith(".exe"):
        sys.argv[0] = sys.argv[0][:-4]
    sys.exit(entry())
"""

    def record(self, content):
        self.console.write_text(content, encoding="utf-8")
        self.console.chmod(0o700)
        data = self.console.read_bytes()
        digest = base64.urlsafe_b64encode(hashlib.sha256(data).digest()).decode().rstrip("=")
        (self.metadata / "RECORD").write_text(f"../bin/judgmentllm,sha256={digest},{len(data)}\n")

    def verify(self):
        # Only inspect the synthetic launcher. The test never runs it.
        return verify_console(self.distribution, "synthetic_cli:entry")

    def test_accepts_recorded_console_for_the_selected_interpreter_and_entry_point(self):
        self.record(self.script)
        console, digest = self.verify()
        self.assertEqual(console, self.console)
        self.assertEqual(digest, hashlib.sha256(self.script.encode()).hexdigest())

    def test_requires_a_record_for_the_console(self):
        self.record(self.script)
        (self.metadata / "RECORD").write_text("")
        with self.assertRaisesRegex(SystemExit, "recorded"):
            self.verify()

    def test_rejects_a_record_digest_mismatch(self):
        self.record(self.script)
        self.console.write_text(self.script.replace("utf-8", "UTF-8"), encoding="utf-8")
        with self.assertRaisesRegex(SystemExit, "does not match.*RECORD"):
            self.verify()

    def test_checks_interpreter_and_entry_point_even_with_matching_record(self):
        for changed in (self.script.replace(str(self.python), str(self.python.with_name("python3"))),
                        self.script.replace("synthetic_cli", "alternate_cli")):
            with self.subTest(changed=changed.splitlines()[0]):
                self.record(changed)
                with self.assertRaisesRegex(SystemExit, "selected interpreter.*declared entry point"):
                    self.verify()


class ConsoleStartupTest(unittest.TestCase):
    def setUp(self):
        home = self.enterContext(tempfile.TemporaryDirectory())
        console = Path(home) / "synthetic-console"
        content = b"synthetic console fixture\n"
        console.write_bytes(content)
        self.expected = {
            "home": home,
            "python": sys.executable,
            "console": str(console),
            "launcher_sha256": hashlib.sha256(content).hexdigest(),
            "origin": str(Path(home) / "synthetic-package" / "__init__.py"),
        }
        self.enterContext(patch.dict(os.environ, {"HOME": home}, clear=True))
        self.enterContext(patch.object(sys, "argv", [self.expected["console"]]))
        spec = ModuleSpec("judgmentllm", loader=None, origin=self.expected["origin"])
        self.enterContext(patch.dict(verify_startup.__globals__, {"find_spec": lambda _: spec}))

    def test_accepts_expected_home_and_console_identity(self):
        verify_startup(self.expected)

    def test_rejects_missing_and_different_home(self):
        for environment in ({}, {"HOME": self.expected["home"] + "/other"}):
            with (self.subTest(environment=environment),
                  patch.dict(os.environ, environment, clear=True),
                  self.assertRaisesRegex(ValueError, "isolated test HOME")):
                verify_startup(self.expected)

    def test_rejects_a_different_console_or_interpreter(self):
        for field in ("console", "python"):
            with (self.subTest(field=field),
                  self.assertRaisesRegex(ValueError, "different executable or interpreter")):
                verify_startup(dict(self.expected, **{field: self.expected[field] + "-other"}))

    def test_rejects_a_different_package_origin(self):
        with self.assertRaisesRegex(ValueError, "verified JudgmentLLM package"):
            verify_startup(dict(self.expected, origin=self.expected["origin"] + "-other"))

    def test_rejects_changed_console_bytes_at_startup(self):
        Path(self.expected["console"]).write_bytes(b"different synthetic console fixture\n")
        with self.assertRaisesRegex(ValueError, "launcher differs"):
            verify_startup(self.expected)

    def test_python_startup_stops_before_dispatch_on_missing_isolation(self):
        probe = Path(self.expected["home"]) / "probe"
        probe.mkdir()
        shutil.copyfile(SCRIPTS / "check-console-startup.py", probe / "sitecustomize.py")
        (probe / "expected.json").write_text(json.dumps(self.expected), encoding="utf-8")
        for extra, message in (({}, "isolated test HOME"),
                               ({"HOME": self.expected["home"]}, "Python's safe path")):
            with self.subTest(message=message):
                result = subprocess.run(
                    [sys.executable, "-Bs", "-c", "print('synthetic dispatch')"],
                    env={"PYTHONPATH": str(probe), **extra}, capture_output=True, text=True, check=False,
                )
                self.assertEqual(result.returncode, 1)
                self.assertIn(message, result.stderr)
                self.assertEqual(result.stdout, "")
                self.assertFalse((probe / "launches").exists())


class DecisionsSupervisorTest(unittest.TestCase):
    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory()))

    def supervise(self, body):
        # Only a new, single-purpose interpreter may adopt and signal workers.
        before = """
import runpy, subprocess, sys
from pathlib import Path
supervise = runpy.run_path(sys.argv[1])["supervise"]
home = Path.cwd()
def check():
"""
        program = before + body + "\nsupervise(home, check)\n"
        return subprocess.run(
            [sys.executable, "-IB", "-c", program, SCRIPTS / "ci-decisions.py"],
            cwd=self.root, timeout=10, capture_output=True, text=True,
        )

    def test_clean_exit(self):
        result = self.supervise('    subprocess.run([sys.executable, "-IB", "-c", "pass"], check=True)')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue((self.root / ".reaped").is_file())

    def test_timeout_reaps_detached_delayed_writer(self):
        (self.root / "worker.py").write_text("""
import os, signal, time
from pathlib import Path
assert os.getsid(0) == os.getpid()
signal.signal(signal.SIGTERM, signal.SIG_IGN)
Path("ready").touch()
time.sleep(3)
Path("late").touch()
""")
        (self.root / "parent.py").write_text("""
import subprocess, sys
subprocess.run([sys.executable, "-IB", "worker.py"], start_new_session=True, check=True)
""")
        result = self.supervise(
            '    subprocess.run([sys.executable, "-IB", "parent.py"], timeout=1, check=True)'
        )
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("TimeoutExpired", result.stderr)
        self.assertTrue((self.root / "ready").is_file())
        self.assertTrue((self.root / ".reaped").is_file())
        self.assertFalse((self.root / "late").exists())

    def test_leftover_worker_fails_otherwise_successful_driver(self):
        result = self.supervise(
            '    subprocess.Popen([sys.executable, "-IB", "-c", "import time; time.sleep(3)"],'
            ' start_new_session=True)'
        )
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("left workers running", result.stderr)
        self.assertTrue((self.root / ".reaped").is_file())

    def test_missing_teardown_proof_preserves_scratch_and_blocks_reuse(self):
        # Simulate launcher exit without ever completing supervision.
        (self.root / "bin").mkdir()
        for name in ("python", "judgmentllm"):
            (self.root / "bin" / name).symlink_to("/usr/bin/true")
        wheel = self.root / "fixture.whl"
        wheel.touch()
        scratch = self.root / "rubricllm-decisions-active"
        for attempt in range(2):
            result = subprocess.run(
                ["bash", SCRIPTS / "check-installed-backend.sh", wheel, self.root,
                 "--bound-decisions-progress", self.root],
                env={"PATH": os.defpath, "RUNNER_TEMP": str(self.root), "RUBRICLLM_CI_DECISIONS": "1"},
                capture_output=True, timeout=5,
            )
            self.assertNotEqual(result.returncode, 0)
            self.assertTrue(scratch.is_dir())
            if attempt == 0:
                self.assertIn(b"Unverified Decisions teardown", result.stderr)
                (scratch / "retained").touch(exist_ok=False)
        self.assertTrue((scratch / "retained").exists())


class GatedProgressObserverTest(unittest.TestCase):
    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.now = 0
        self.start_at = 17
        self.forward_at = 19.25
        self.result_at = 20
        self.events = [
            (16, b"Scoring opening the original preparation\n"),
            (17.95, b"Scoring executing\n"),
            (self.result_at, b"Scoring executing. Local counts (logical tasks completed 12).\n"),
        ]
        self.child = SimpleNamespace(poll=lambda: None, stderr=SimpleNamespace(fileno=lambda: 0))
        self.enterContext(patch.dict(observe_gated.__globals__, {
            "monotonic": lambda: self.now,
            "sleep": self.advance,
            "select": SimpleNamespace(select=self.select),
            "os": SimpleNamespace(read=self.read),
        }))

    def advance(self, delay):
        self.now += delay
        if self.start_at is not None and self.now >= self.start_at:
            (self.root / "starts").write_text("progress\n")
            self.start_at = None
        if self.forward_at is not None and self.now >= self.forward_at:
            self.assertFalse((self.root / "release-1").exists())
            self.assertFalse((self.root / "release-2").exists())
            (self.root / "forwarding.jsonl").write_bytes(b'{"request":1}\n{"request":2}\n')
            self.forward_at = None

    def select(self, readers, _writers, _errors, timeout):
        if self.events and self.events[0][0] <= self.now + timeout:
            self.advance(self.events[0][0] - self.now)
            return readers, [], []
        self.advance(timeout)
        return [], [], []

    def read(self, _fd, _size):
        timestamp, line = self.events.pop(0)
        if timestamp == self.result_at:
            self.assertTrue((self.root / "release-1").exists())
            self.assertFalse((self.root / "release-2").exists())
        return line

    def observe(self):
        return observe_gated(self.child, self.root, "bulk-gated",
                             preparing=b"Scoring opening the original preparation", wait_for_send=True)

    def test_slow_startup_still_waits_for_both_forwards_and_first_result(self):
        self.assertIn(b"logical tasks completed 12", self.observe())
        self.assertEqual(self.now, self.result_at)
        self.assertTrue((self.root / "release-2").exists())

    def test_missing_bound_start_keeps_both_gates_closed(self):
        self.start_at = self.forward_at = None
        del self.events[1:]
        with self.assertRaisesRegex(AssertionError, "waiting for bound start.*bound start marker False"):
            self.observe()
        self.assertEqual(self.now, 30)
        self.assertFalse((self.root / "release-1").exists())
        self.assertFalse((self.root / "release-2").exists())

    def test_missing_initial_progress_keeps_both_gates_closed_after_start(self):
        self.forward_at = None
        del self.events[1:]
        with self.assertRaisesRegex(AssertionError, "waiting for execution progress.*bound start marker True"):
            self.observe()
        self.assertAlmostEqual(self.now, 32, delta=0.051)
        self.assertFalse((self.root / "release-1").exists())
        self.assertFalse((self.root / "release-2").exists())

    def test_delayed_observer_wakeup_cannot_admit_a_late_bound_start(self):
        self.start_at = 31
        self.forward_at = None

        def delayed_select(*_args):
            self.advance(31)
            return [], [], []

        with patch.dict(observe_gated.__globals__, {"select": SimpleNamespace(select=delayed_select)}):
            with self.assertRaisesRegex(AssertionError, "waiting for bound start.*bound start marker True"):
                self.observe()
        self.assertFalse((self.root / "release-1").exists())
        self.assertFalse((self.root / "release-2").exists())

    def test_missing_forward_keeps_both_gates_closed(self):
        self.forward_at = None
        (self.root / "forwarding.jsonl").write_bytes(b'{"request":1}\n')
        with self.assertRaisesRegex(AssertionError, "waiting for fixture forwarding.*forwards 1/2"):
            self.observe()
        self.assertAlmostEqual(self.now, 22.95)
        self.assertFalse((self.root / "release-1").exists())
        self.assertFalse((self.root / "release-2").exists())

    def test_missing_first_result_keeps_second_gate_closed(self):
        self.events.pop()
        with self.assertRaisesRegex(AssertionError, "waiting for execution progress.*forwards 2/2"):
            self.observe()
        self.assertAlmostEqual(self.now, 24.25, delta=0.011)
        self.assertTrue((self.root / "release-1").exists())
        self.assertFalse((self.root / "release-2").exists())


if __name__ == "__main__":
    unittest.main()

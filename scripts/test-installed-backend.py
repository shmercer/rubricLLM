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
from unittest.mock import patch

SCRIPTS = Path(__file__).resolve().parent
verify_console = runpy.run_path(SCRIPTS / "check-scoring-contract.py")["verify_console"]
verify_startup = runpy.run_path(SCRIPTS / "check-console-startup.py")["verify_startup"]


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


if __name__ == "__main__":
    unittest.main()

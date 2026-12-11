#!/usr/bin/env python3
"""Check the installed wheel's public RunSpec models and CLI help offline."""

import argparse
import base64
import csv
import hashlib
import io
import json
import os
import py_compile
import re
import subprocess
import sys
import tempfile
from importlib.metadata import distribution
from importlib.util import cache_from_source, find_spec
from pathlib import Path
from zipfile import ZipFile

ROOT = Path(__file__).resolve().parents[1]
COMMANDS = (
    "", "validate", "plan", "templates", "templates list", "templates init", "templates preview",
    "auth", "auth status", "auth verify", "providers", "providers models", "run", "resume",
    "runs", "runs list", "runs status", "runs resume", "runs cancel",
    "batch", "batch prepare", "batch submit", "batch status", "batch collect",
    "batch resume", "batch cancel", "results", "results export", "results provenance",
)
CLI_ENTRY = """\
import sys
from importlib.metadata import EntryPoint
from importlib.util import find_spec
from pathlib import Path

origin, target = sys.argv[1:3]
installed = find_spec("judgmentllm")
if installed is None or Path(installed.origin).resolve() != Path(origin):
    raise SystemExit("CLI interpreter does not resolve the verified JudgmentLLM installation.")
sys.argv = ["judgmentllm", *sys.argv[3:]]
raise SystemExit(EntryPoint("judgmentllm", target, "console_scripts").load()())
"""


def verify_console(installed, target):
    python = Path(sys.executable)
    console = python.with_name("judgmentllm")
    prefix = Path(sys.prefix).resolve()
    if (sys.prefix == sys.base_prefix or console.parent.parent.resolve() != prefix
            or not Path(installed.locate_file("")).resolve().is_relative_to(prefix)):
        raise SystemExit("The verified distribution and console must share the selected virtual environment.")

    records = [
        path for path in installed.files or ()
        if path.name == console.name and Path(os.path.abspath(path.locate())) == console
    ]
    if len(records) != 1 or console.is_symlink() or not console.is_file() or not os.access(console, os.X_OK):
        raise SystemExit("The console must be a regular executable recorded by the verified distribution.")
    record = records[0]
    content = console.read_bytes()
    launcher_hash = hashlib.sha256(content)
    digest = base64.urlsafe_b64encode(launcher_hash.digest()).decode().rstrip("=")
    if (record.size != len(content) or not record.hash
            or (record.hash.mode, record.hash.value) != ("sha256", digest)):
        raise SystemExit("The console does not match the installed distribution's RECORD.")

    # uv uses a shell trampoline when the interpreter path exceeds its
    # shebang limit. Accept only the exact exec to this verified interpreter.
    # Check the entire launcher against the entry point in the verified wheel.
    module, _, function = target.partition(":")
    body = f"""# -*- coding: utf-8 -*-
import sys
from {module} import {function}
if __name__ == "__main__":
    if sys.argv[0].endswith("-script.pyw"):
        sys.argv[0] = sys.argv[0][:-11]
    elif sys.argv[0].endswith(".exe"):
        sys.argv[0] = sys.argv[0][:-4]
    sys.exit({function}())
"""
    interpreter = os.fsencode(python)
    direct = b"#!" + interpreter + b"\n"
    trampoline = (b"#!/bin/sh\n'''exec' '" + interpreter + b"' \"$0\" \"$@\"\n' '''\n"
                  if b"'" not in interpreter and b"\n" not in interpreter else None)
    if not any(content == header + body.encode() for header in (direct, trampoline) if header):
        raise SystemExit("The console must use the selected interpreter and the wheel's declared entry point.")
    return console, launcher_hash.hexdigest()


def verify_wheel(wheel, pin, check_console=False):
    contents = wheel.read_bytes()
    digest = hashlib.sha256(contents).hexdigest()
    if digest != pin["wheel_sha256"]:
        raise SystemExit(f"Local wheel SHA-256 mismatch: expected {pin['wheel_sha256']}, got {digest}.")

    installed = distribution(pin["name"])
    package = Path(installed.locate_file("judgmentllm"))
    package_dir = package.parent.resolve() / package.name
    if package.resolve() != package_dir:
        raise SystemExit("The installed JudgmentLLM package directory is not canonical.")
    origin = (package / "__init__.py").resolve()
    spec = find_spec("judgmentllm")
    if spec is None or spec.origin is None or Path(spec.origin).resolve() != origin:
        raise SystemExit("Python does not resolve JudgmentLLM from its installed distribution.")

    python_files = []
    with ZipFile(io.BytesIO(contents)) as archive:
        files = [item.filename for item in archive.infolist() if not item.is_dir()]
        package_files = {name for name in files if name.startswith("judgmentllm/")}
        installed_files = {file.relative_to(package.parent).as_posix()
                           for file in package.rglob("*") if file.is_file()
                           and "__pycache__" not in file.relative_to(package).parts}
        unexpected = installed_files - package_files
        if unexpected:
            raise SystemExit(f"Unexpected installed JudgmentLLM files: {', '.join(sorted(unexpected))}.")
        for name in files:
            if name.endswith(".dist-info/RECORD"):
                continue  # Installers replace this wheel file.
            path = Path(installed.locate_file(name))
            if name in package_files and name.endswith(".py"):
                path = path.resolve()
                if (not path.is_relative_to(package_dir)
                        or path != package_dir / Path(name).relative_to("judgmentllm")):
                    raise SystemExit(f"Installed JudgmentLLM source is outside its canonical wheel path: {name}.")
                python_files.append(path)
            if not path.is_file() or path.read_bytes() != archive.read(name):
                raise SystemExit(f"Installed JudgmentLLM file differs from the wheel: {name}.")

    entry, = (point for point in installed.entry_points
              if point.group == "console_scripts" and point.name == "judgmentllm")
    console_identity = verify_console(installed, entry.value) if check_console else None
    print(f"Verified wheel SHA-256 {digest} and {len(package_files)} installed package files.")
    return digest, origin, entry.value, console_identity, python_files


def cli(origin, target, *args):
    # Typer's TERMINAL_WIDTH overrides COLUMNS when rendering Rich help.
    # Keep long options such as --poll-interval-seconds visible in the snapshot.
    env = dict(os.environ, TERM="dumb", TERMINAL_WIDTH="160", COLUMNS="160", LINES="25", NO_COLOR="1",
               TTY_COMPATIBLE="0", TTY_INTERACTIVE="0")
    return subprocess.check_output(
        [sys.executable, "-IB", "-X", f"pycache_prefix={sys.pycache_prefix}", "-X", "utf8",
         "-c", CLI_ENTRY, str(origin), target, *args],
        env=env, text=True, encoding="utf-8",
    )


def field_paths(schema, node, prefix=""):
    """Track RunSpec controls. Reuse separate document contracts for rubric/CJ."""
    if "$ref" in node:
        yield from field_paths(schema, schema["$defs"][node["$ref"].split("/")[-1]], prefix)
    for key, value in node.get("properties", {}).items():
        path = f"{prefix}.{key}" if prefix else key
        yield path
        if path not in {"rubric", "criteria", "pairs", "pair_presentations"}:
            yield from field_paths(schema, value, path)
    for union in ("anyOf", "oneOf"):
        for branch in node.get(union, []):
            yield from field_paths(schema, branch, prefix)
    if "items" in node:
        yield from field_paths(schema, node["items"], f"{prefix}[]")


def fingerprint(value):
    canonical = json.dumps(value, sort_keys=True, separators=(",", ":"), ensure_ascii=True)
    return hashlib.sha256(canonical.encode("ascii")).hexdigest()


def verify_cache_inventory(cache, approved_files):
    if cache.is_symlink() or not cache.is_dir():
        raise SystemExit("The private bytecode cache is not a regular directory.")
    expected = {Path(name): "file" for name in approved_files}
    for file in tuple(expected):
        expected.update((parent, "directory") for parent in file.parents if parent != Path("."))
    actual = {}
    for entry in cache.rglob("*"):
        kind = None
        if not entry.is_symlink():
            kind = "directory" if entry.is_dir() else "file" if entry.is_file() else None
        actual[entry.relative_to(cache)] = kind
    if actual != expected:
        raise SystemExit("The private bytecode cache differs from the approved wheel inventory.")


def check_contract(wheel, console_check=None, pin_name="backend"):
    pin = json.loads((ROOT / "inst/compatibility.json").read_text())[pin_name]
    digest, origin, target, console_identity, python_files = verify_wheel(
        wheel, pin, check_console=console_check is not None
    )
    if console_check is not None:
        cache = console_check.resolve() / "cache"
        cache.mkdir()
        sys.pycache_prefix = str(cache)
        cache_files = []
        for source in python_files:
            target_file = Path(cache_from_source(str(source)))
            cache_files.append(target_file.relative_to(cache).as_posix())
            py_compile.compile(str(source), cfile=str(target_file), doraise=True,
                               invalidation_mode=py_compile.PycInvalidationMode.CHECKED_HASH)
        console, launcher_digest = console_identity
        verify_cache_inventory(cache, cache_files)
        expected = {
            "python": sys.executable, "console": str(console), "launcher_sha256": launcher_digest,
            "origin": str(origin), "home": os.environ["HOME"], "cache_files": sorted(cache_files),
        }
        (console_check / "expected.json").write_text(json.dumps(expected), encoding="utf-8")
        print("Verified the R console launcher against the distribution RECORD, interpreter and entry point.")

    if cli(origin, target, "--version").strip() != f"judgmentllm {pin['version']}":
        raise SystemExit("Use the reviewed installed JudgmentLLM wheel.")
    if pin_name == "scoring_receipt_backend":
        if "--scoring-receipt" not in cli(origin, target, "run", "--help"):
            raise SystemExit("The reviewed console is missing the public scoring receipt option.")
        print(f"Verified scoring receipt {pin['commit']} wheel {digest}.", flush=True)
        return

    from judgmentllm.config import RunSpecV3, RunSpecV4

    schemas = {str(i): model.model_json_schema()
               for i, model in ((3, RunSpecV3), (4, RunSpecV4))}
    with (ROOT / "inst/scoring-coverage.tsv").open(encoding="utf-8") as source:
        rows = list(csv.DictReader(source, delimiter="\t"))
    for version, schema in schemas.items():
        actual = set(field_paths(schema, schema))
        reviewed = {row["field"] for row in rows if version in row["schema"].split(",")}
        if actual != reviewed:
            raise SystemExit(f"V{version} field drift. Missing: {sorted(actual - reviewed)}. "
                             f"Stale: {sorted(reviewed - actual)}.")

    help_hashes = {command or "<root>": fingerprint(re.sub(
        r"\s+", " ", cli(origin, target, *command.split(), "--help")).strip())
        for command in COMMANDS}
    actual = {
        "inventory_version": 1,
        "backend": {"version": pin["version"], "commit": pin["commit"], "wheel_sha256": digest},
        "run_spec_schema_sha256": {key: fingerprint(schema) for key, schema in schemas.items()},
        "cli_help_sha256": help_hashes,
    }
    expected = json.loads((ROOT / "inst/scoring-contract.json").read_text(encoding="utf-8"))
    if actual != expected:
        drift = [f"{group}.{key}" for group in ("run_spec_schema_sha256", "cli_help_sha256")
                 for key in sorted(actual[group].keys() | expected.get(group, {}).keys())
                 if actual[group].get(key) != expected.get(group, {}).get(key)]
        print(json.dumps(actual, indent=2))
        raise SystemExit("Review scoring contract changes: " + (", ".join(drift) or "pin/version"))
    print("Pinned V3/V4 public field inventory, schema and CLI fingerprints match.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("wheel", type=Path, help="Local reviewed JudgmentLLM wheel")
    parser.add_argument("--console-check", type=Path, help="Write the verified console startup expectations here")
    parser.add_argument("--pin", choices=("backend", "scoring_receipt_backend"), default="backend")
    args = parser.parse_args()
    # Start with a clean cache before verifying the installed wheel sources.
    with tempfile.TemporaryDirectory() as cache:
        sys.pycache_prefix = cache
        sys.dont_write_bytecode = True
        check_contract(args.wheel, args.console_check, args.pin)

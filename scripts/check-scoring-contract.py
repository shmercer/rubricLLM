#!/usr/bin/env python3
"""Check the installed wheel's public RunSpec models and CLI help offline."""

import argparse
import csv
import hashlib
import io
import json
import os
import re
import subprocess
import sys
import tempfile
from importlib.metadata import distribution
from importlib.util import find_spec
from pathlib import Path
from zipfile import ZipFile


ROOT = Path(__file__).resolve().parents[1]
COMMANDS = (
    "", "validate", "plan", "templates list", "templates preview",
    "auth", "run", "runs", "runs resume", "batch", "batch prepare",
    "batch submit", "batch status", "batch collect", "batch resume", "batch cancel",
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


def verify_wheel(wheel, pin):
    contents = wheel.read_bytes()
    digest = hashlib.sha256(contents).hexdigest()
    if digest != pin["wheel_sha256"]:
        raise SystemExit(f"Local wheel SHA-256 mismatch: expected {pin['wheel_sha256']}, got {digest}.")

    installed = distribution(pin["name"])
    package = Path(installed.locate_file("judgmentllm"))
    origin = (package / "__init__.py").resolve()
    spec = find_spec("judgmentllm")
    if spec is None or spec.origin is None or Path(spec.origin).resolve() != origin:
        raise SystemExit("Python does not resolve JudgmentLLM from its installed distribution.")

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
            if not path.is_file() or path.read_bytes() != archive.read(name):
                raise SystemExit(f"Installed JudgmentLLM file differs from the wheel: {name}.")

    entry, = (point for point in installed.entry_points
              if point.group == "console_scripts" and point.name == "judgmentllm")
    print(f"Verified wheel SHA-256 {digest} and {len(package_files)} installed package files.")
    return digest, origin, entry.value


def cli(origin, target, *args):
    # Typer's TERMINAL_WIDTH overrides COLUMNS when rendering Rich help.
    env = dict(os.environ, TERM="dumb", TERMINAL_WIDTH="80", COLUMNS="80", LINES="25", NO_COLOR="1",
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
        if path not in {"rubric", "criteria", "pairs", "pair_presentations", "exemplars"}:
            yield from field_paths(schema, value, path)
        if path == "exemplars" and "metadata" in schema["$defs"]["Exemplar"]["properties"]:
            yield "exemplars[].metadata"
    for union in ("anyOf", "oneOf"):
        for branch in node.get(union, []):
            yield from field_paths(schema, branch, prefix)
    if "items" in node:
        yield from field_paths(schema, node["items"], f"{prefix}[]")


def fingerprint(value):
    canonical = json.dumps(value, sort_keys=True, separators=(",", ":"), ensure_ascii=True)
    return hashlib.sha256(canonical.encode("ascii")).hexdigest()


def check_contract(wheel):
    pin = json.loads((ROOT / "inst/compatibility.json").read_text())["backend"]
    digest, origin, target = verify_wheel(wheel, pin)
    from judgmentllm.config import RunSpecV3, RunSpecV4

    if cli(origin, target, "--version").strip() != f"judgmentllm {pin['version']}":
        raise SystemExit("Use the reviewed installed JudgmentLLM wheel.")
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
    args = parser.parse_args()
    # Load the compared wheel sources in both processes, even if the installed
    # environment already contains compiled bytecode.
    with tempfile.TemporaryDirectory() as cache:
        sys.pycache_prefix = cache
        sys.dont_write_bytecode = True
        check_contract(args.wheel)

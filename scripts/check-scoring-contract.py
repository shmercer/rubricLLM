#!/usr/bin/env python3
"""Check the installed wheel's public RunSpec models and CLI help offline."""

import csv
import hashlib
import json
import re
import subprocess
import sys
from pathlib import Path

from judgmentllm.config import RunSpecV3, RunSpecV4


ROOT = Path(__file__).resolve().parents[1]
COMMANDS = (
    "", "validate", "plan", "templates list", "templates preview",
    "auth", "run", "runs", "runs resume", "batch", "batch prepare",
    "batch submit", "batch status", "batch collect", "batch resume", "batch cancel",
)


def cli(executable, *args):
    return subprocess.check_output([executable, *args], text=True, encoding="utf-8")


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


def main():
    executable = Path(sys.executable).parent / "judgmentllm"
    pin = json.loads((ROOT / "inst/compatibility.json").read_text())["backend"]
    if cli(str(executable), "--version").strip() != f"judgmentllm {pin['version']}":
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

    # Ignore line wrapping, but retain public option spellings, bounds and defaults.
    help_hashes = {command or "<root>": fingerprint(re.sub(
        r"\s+", " ", cli(str(executable), *command.split(), "--help")).strip())
        for command in COMMANDS}
    actual = {
        "inventory_version": 1,
        "backend": {key: pin[key] for key in ("version", "commit", "wheel_sha256")},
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
    main()

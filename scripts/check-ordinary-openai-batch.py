"""Run installed public R against the pinned OpenAI synthetic transport."""

import hashlib
import json
import runpy
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile


def check(scripts, wheel, home, checkout, verify_scoped_wheel, *, settled=False):
    role = "settled_direct_batch_backend" if settled else "ordinary_openai_batch_backend"
    pin = verify_scoped_wheel(scripts, wheel, role)
    git = ["git", "--no-replace-objects", "-C", checkout]
    ref = pin["commit"] if settled else "HEAD"
    tree = subprocess.check_output([*git, "rev-parse", f"{ref}^{{tree}}"], text=True).strip()
    if tree != pin["tree"]:
        raise SystemExit("The Responses Batch fixture tree does not match the reviewed pin.")

    def source(path):
        return subprocess.check_output([*git, "show", f"{tree}:{path}"])

    console = Path(sys.executable).with_name("judgmentllm")
    identity = json.loads(subprocess.check_output([console, "installed-identity", "--json"]))
    assert identity["data"]["package_payload_sha256"] == pin["package_payload_sha256"]
    with ZipFile(wheel) as archive:
        package = [entry for entry in archive.namelist()
                   if entry.startswith("judgmentllm/") and not entry.endswith("/")]
        assert all(archive.read(name) == source(f"src/{name}") for name in package)
    print(f"Verified merged {pin['commit']} tree {tree} and installed payload.", flush=True)

    fixture = home / "openai_batch_fixture.py"
    fixture.write_bytes(source("scripts/openai_batch_fixture.py"))
    study = home / "study"
    for name in ("responses_demo.csv", "rubric_12_traits.yaml", "prompts/all_12_score_explanation.txt",
                 "prompts/one_trait_score_explanation.txt"):
        target = study / "sources" / "rubric" / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(source(f"examples/study-native/sources/rubric/{name}"))
    service_factory = runpy.run_path(str(fixture))["Service"]

    for case, model, order in (
        ("luna", "gpt-6-luna", "explanations_first"),
        ("terra", "gpt-6.1-terra", "scores_first"),
        ("changed-output", "gpt-6.1-terra", "scores_first"),
        ("unresolved", "gpt-6.1-terra", "scores_first"),
    ):
        if settled and case in {"changed-output", "unresolved"}:
            continue
        save_reference = settled and case == "terra"
        root = home / case
        root.mkdir(mode=0o700)
        service = service_factory(root / "service.sqlite")
        wrapper = root / "judgmentllm-fixture"
        wrapper.write_text(f"""#!{sys.executable} -IB
import os
import runpy
import sys
from pathlib import Path

args = sys.argv[1:]
command = args[:2]
remote = "--help" not in args and command in (["batch", "submit"], ["batch", "collect"])
assert ("OPENAI_API_KEY" in os.environ) == remote
assert "ANTHROPIC_API_KEY" not in os.environ
assert not any("synthetic-batch-key" in value for value in args)
assert "--openai-study-seal" not in args
if remote:
    with Path({str(root / "credentialed-commands")!r}).open("a", encoding="utf-8") as ledger:
        print(" ".join(command), file=ledger)
if remote and command == ["batch", "collect"]:
    flag = "--expected-create-proof-sha256"
    assert flag in args and len(args[args.index(flag) + 1]) == 64
if command in (["batch", "submit"], ["batch", "collect"], ["batch", "create-proof"]) and "--help" not in args:
    os.environ["JUDGMENTLLM_TEST_OPENAI_STUDY"] = "1"
    if command == ["batch", "submit"] and {case!r} == "luna":
        os.environ["JUDGMENTLLM_TEST_OPENAI_CUT"] = "create_receipt"
    sys.argv = [{str(fixture)!r}, "cli", {str(root)!r}, {str(console)!r}, *args]
    runpy.run_path(sys.argv[0], run_name="__main__")
else:
    os.execv({str(console)!r}, [{str(console)!r}, *args])
""", encoding="utf-8")
        wrapper.chmod(0o700)

        def r_check(script, *args):
            subprocess.run(["Rscript", "--vanilla", scripts / script, wrapper, *args],
                           stdin=subprocess.DEVNULL, check=True, timeout=120)
            assert not (root / "forbidden-io").exists()

        def phase(name, *args):
            r_check("check-ordinary-openai-batch.R", root, name, *args)

        def commands():
            return (root / "credentialed-commands").read_text().splitlines()

        r_check("check-openai-direct-batch.R", study, root, model, order, wrapper, "prepare", "ordinary")
        prepared = json.loads((root / "prepared.json").read_bytes())
        assert len(prepared["outputs"]) == 1 and service.events() == []
        if case == "changed-output":
            phase("changed-output")
            assert service.events() == [] and not (root / "credentialed-commands").exists()
            print("Editing native output to text was refused before any submission claim or provider I/O.",
                  flush=True)
            continue
        with service.connect() as ledger:
            ledger.executemany("INSERT INTO outputs VALUES (?,?)", (
                (key, json.dumps(output, ensure_ascii=False))
                for key, output in prepared["outputs"].items()
            ))
        if case == "unresolved":
            service.set("lose_create_ack", True)
        if case == "terra":
            phase("submit-bounds")
            assert service.events() == [] and not (root / "credentialed-commands").exists()
            print("Both invalid submission bounds left the original run prepared, with no claim or provider I/O.",
                  flush=True)
        phase("submit")
        first = [("LOOKUP", "openai"), ("POST", "/v1/files"), ("POST", "/v1/batches")]
        assert service.events() == first and commands() == ["batch submit"]
        with service.connect() as ledger:
            ((upload,),) = ledger.execute("SELECT body FROM files WHERE purpose='batch'").fetchall()
        assert upload == Path(prepared["input_path"]).read_bytes()
        service.set("comparative_read_only", True)
        if case == "terra":
            phase("mismatch")
            assert service.events() == first and commands() == ["batch submit"]
            print("Mismatched same-store receipt blocked before credentialed dispatch.", flush=True)
        phase("collect", *(["settled"] if save_reference else []))
        if case == "unresolved":
            assert service.events() == first and commands() == ["batch submit"]
        else:
            # Publish a deliberate cut in the test harness. R only reads the named cut.
            events = service.events()
            reads = [path for method, path in events if method == "GET"]
            assert "/v1/batches/batch_1" in reads and any(path.startswith("/v1/files/") for path in reads)
            publication = json.loads(subprocess.check_output([
                console, "results", "provenance", "--run", prepared["run_id"],
                "--store", root / "store", "--json",
            ]))
            bundle_id = publication["data"]["manifest"]["bundle_id"]
            phase("audit", bundle_id)
            if save_reference:
                phase("settled-audit", bundle_id)
            assert service.events() == events and commands() == ["batch submit", "batch collect", "batch collect"]
        assert [path for method, path in service.events() if method == "POST"] == ["/v1/files", "/v1/batches"]
        for path in (root / "store").rglob("*"):
            if path.is_file():
                data = path.read_bytes()
                assert not any(key in data or hashlib.sha256(key).hexdigest().encode() in data
                               for key in (b"synthetic-batch-key", b"synthetic-unrelated"))
        print(f"{case}: one upload and create, exact prepared upload SHA-256 {hashlib.sha256(upload).hexdigest()}.",
              flush=True)

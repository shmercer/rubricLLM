"""Exercise installed public R against the exact wheel and upstream offline transport."""

import hashlib
import json
import runpy
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile


def check(scripts, wheel, home, checkout, verify_scoped_wheel, *,
          both_models=False, audit_only=False, settled=False, coverage=False):
    role = "ordinary_anthropic_batch_backend" if both_models else "ordinary_sonnet_batch_backend"
    if settled:
        role = "settled_direct_batch_backend"
    if coverage:
        role = "rubric_batch_schedule_backend"
    pin = verify_scoped_wheel(scripts, wheel, role)
    git = ["git", "--no-replace-objects", "-C", checkout]
    ref = pin["commit"] if settled or coverage else "HEAD"

    def source(path):
        return subprocess.check_output([*git, "show", f"{ref}:{path}"])

    tree = subprocess.check_output([*git, "rev-parse", f"{ref}^{{tree}}"], text=True).strip()
    if tree != pin["tree"]:
        raise SystemExit("The Messages Batch fixture tree does not match the reviewed pin.")
    with ZipFile(wheel) as archive:
        for name in archive.namelist():
            if name.startswith("judgmentllm/") and not name.endswith("/"):
                if archive.read(name) != source(f"src/{name}"):
                    raise SystemExit(f"Wheel file differs from the reviewed tree: {name}")
    print(f"Verified merged {pin['commit']} tree {tree} against the wheel payload.", flush=True)

    study = Path("examples/study-native")
    fixture = Path("scripts/anthropic_batch_fixture.py")
    bootstrap = Path("tests/fixtures/anthropic_study_batch_cli.py")
    paths = (
        fixture, bootstrap, study / "native-previews.jsonl.gz.base64",
        *(study / "sources/rubric" / path for path in (
            "responses_demo.csv", "rubric_12_traits.yaml",
            "prompts/all_12_score_explanation.txt", "prompts/all_12_score_only.txt",
            "prompts/one_trait_score_only.txt", "prompts/one_trait_score_explanation.txt",
        )),
    )
    for path in paths:
        target = home / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(source(path))

    console = Path(sys.executable).with_name("judgmentllm")
    identity = json.loads(subprocess.check_output([console, "installed-identity", "--json"]))
    assert identity["data"]["package_payload_sha256"] == pin["package_payload_sha256"]
    service_factory = runpy.run_path(str(home / fixture))["Service"]
    def store_hashes(root):
        return {
            file.relative_to(root): hashlib.sha256(file.read_bytes()).digest()
            for file in (root / "store").rglob("*") if file.is_file()
        }

    cases = {"haiku": ""} if both_models or settled else {}
    cases.update({"grouped": "after_ordinary_create_binding", "independent": "", "unknown": "lost_ack"})
    if settled:
        cases = {case: cases[case] for case in ("haiku", "grouped")}
    if audit_only:
        cases = {"haiku" if both_models else "independent": ""}
    for case, fault in cases.items():
        root = home / case
        root.mkdir(mode=0o700)
        service = service_factory(root / "service.sqlite")
        wrapper = root / "judgmentllm-fixture"
        wrapper.write_text(f"""#!{sys.executable} -IB
import os
import runpy
import sys
from pathlib import Path

os.chdir({str(root)!r})
command = sys.argv[1:3]
remote = "--help" not in sys.argv and (
    command in (["batch", "submit"], ["batch", "collect"]) or
    (command == ["batch", "status"] and "--refresh" in sys.argv))
assert "OPENAI_API_KEY" not in os.environ
assert ("ANTHROPIC_API_KEY" in os.environ) == remote
assert all("synthetic-anthropic" not in arg for arg in sys.argv)
mode = "ordinary" if remote else "closed"
fault = ""
if remote:
    with open("credentialed-commands", "a", encoding="utf-8") as ledger:
        print(" ".join(command), file=ledger)
if command == ["batch", "submit"]:
    fault = {fault!r}
if command == ["batch", "create-proof"]:
    fault = "forbid_ordinary_auth"
if remote and command == ["batch", "collect"]:
    flag = "--expected-create-proof-sha256"
    assert flag in sys.argv and len(sys.argv[sys.argv.index(flag) + 1]) == 64
    if Path("inject-session-drift").exists():
        if {case == "haiku"!r}:
            sys.argv[sys.argv.index(flag) + 1] = "0" * 64
            fault = "forbid_ordinary_auth"
        else:
            fault = "drift_unprojected_receipt"
sys.argv = [{str(home / bootstrap)!r}, {str(console)!r}, "wheel", mode, fault, *sys.argv[1:]]
runpy.run_path(sys.argv[0], run_name="__main__")
""", encoding="utf-8")
        wrapper.chmod(0o700)
        wrong = root / "same-version-legacy-console"
        legacy = json.loads((scripts.parent / "inst/compatibility.json").read_text())[
            "named_batch_audit_backend"
        ]
        wrong.write_text(f"""#!{sys.executable} -IB
import json
import subprocess
import sys

assert sys.argv[1:] in (["--version"], ["installed-identity", "--json"])
output = subprocess.check_output([{str(console)!r}, *sys.argv[1:]])
if sys.argv[1:] == ["--version"]:
    sys.stdout.buffer.write(output)
else:
    identity = json.loads(output)
    identity["data"]["package_payload_sha256"] = {legacy['package_payload_sha256']!r}
    print(json.dumps(identity))
""", encoding="utf-8")
        wrong.chmod(0o700)

        def phase(name, *args):
            # Preparation checks the grouped and independent fixture configurations.
            timeout = 300 if name in {"prepare", "prepare-audit"} else 180
            subprocess.run([
                "Rscript", "--vanilla", scripts / "check-ordinary-sonnet-batch.R",
                wrapper, home / study, root, name, wrong, *args,
            ], stdin=subprocess.DEVNULL, check=True, timeout=timeout)
            assert not (root / "forbidden-io").exists()

        phase("prepare-audit" if audit_only or settled else "prepare")
        assert service.events() == []
        service.set("message_override", (root / "assessment.json").read_text(encoding="utf-8"))
        phase("submit")
        batch = "/v1/messages/batches"
        assert service.events() == [("POST", batch)]
        body = service.body()
        assert body == (root / "sealed-request.json").read_bytes()
        model = "Haiku" if case == "haiku" else "Sonnet"
        if case in {"independent", "haiku"}:
            before = store_hashes(root)
            calls = (root / "credentialed-commands").read_bytes()
            phase("audit-binding")
            assert store_hashes(root) == before
            assert (root / "credentialed-commands").read_bytes() == calls
            assert service.events() == [("POST", batch)]
            print(f"{model}: audit binding check made no credentialed launch or transport call.", flush=True)
        if audit_only:
            continue
        if case in {"independent", "haiku"}:
            before = store_hashes(root)
            calls = (root / "credentialed-commands").read_bytes()
            phase("mismatch")
            assert store_hashes(root) == before
            assert (root / "credentialed-commands").read_bytes() == calls
            assert service.events() == [("POST", batch)]
            print(f"{model}: saved receipt, job or proof mismatches refused before credentialed dispatch.",
                  flush=True)
        if case in {"grouped", "haiku"}:
            drift = root / "inject-session-drift"
            drift.touch()
            try:
                phase("drift")
            finally:
                drift.unlink()
            if case == "grouped":
                assert (root / "drift-create-proof-job").read_text(encoding="utf-8") == "collect"
            assert service.events() == [("POST", batch)]
            if case == "grouped":
                print("Sonnet: owned-session receipt drift refused before SDK, credential lookup and reads.",
                      flush=True)
            else:
                print("Haiku: injected wrong proof flag refused before SDK, credential lookup and reads.",
                      flush=True)
        if settled and case == "haiku":
            receipt = json.loads((root / "store/run-handle.json").read_bytes())["batch"]["create_receipt"]
            job = f"{batch}/{receipt['remote_id']}"
            service.set("status", "in_progress")
            phase("pending-wait")
            # The progress update and local status reads add no provider poll.
            assert service.events() == [("POST", batch), ("GET", job)]
            phase("interrupt-wait")
            assert service.events() == [("POST", batch), ("GET", job), ("GET", job)]
            service.set("status", "ended")
        phase("collect", *(["settled"] if settled else []))
        if settled:
            events = service.events()
            commands = (root / "credentialed-commands").read_bytes()
            phase("settled-audit", (root / "explicit-after.txt").read_text().strip(),
                  *(["coverage"] if coverage else []))
            assert service.events() == events
            assert (root / "credentialed-commands").read_bytes() == commands
        saved = json.loads((root / "store/run-handle.json").read_bytes())["batch"]
        if case == "unknown":
            assert saved.get("create_receipt") is None
            assert service.events() == [("POST", batch)]
            assert (root / "credentialed-commands").read_text().splitlines() == ["batch submit"]
        else:
            job = f"{batch}/{saved['create_receipt']['remote_id']}"
            reads = [path for method, path in service.events() if method == "GET"]
            assert set(reads) == {job, f"{job}/results"}
        assert [path for method, path in service.events() if method == "POST"] == [batch]
        sentinels = (b"synthetic-anthropic-carrier-alpha-key", b"synthetic-sonnet-unrelated",
                     b"synthetic-replaced-key")
        for path in (root / "store").rglob("*"):
            if path.is_file():
                data = path.read_bytes()
                assert not any(key in data or hashlib.sha256(key).hexdigest().encode() in data
                               for key in sentinels)
        print(f"{model} {case}: one POST, exact sealed bytes {hashlib.sha256(body).hexdigest()}.", flush=True)

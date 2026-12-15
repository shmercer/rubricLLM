"""Check public installed R against the guarded Gemini Developer Batch fixture.

Run under the proof wheel's Python as python -IB SCRIPT SOURCE WHEEL
PREVIOUS_CONFIGURED_CONSOLE HISTORICAL_AUDIT_CONSOLE BASE_R_LIBRARY R_LIBRARY
[DEPENDENCY_LIBRARY ...].
"""
import argparse
import base64
import hashlib
import json
import os
import runpy
import shlex
import subprocess
import sys
import tempfile
from pathlib import Path
from zipfile import ZipFile


ROLE = "gemini_batch_preparation_proof_backend"
PREVIOUS = "ordinary_gemini_batch_backend"
LEGACY = "ordinary_gemini_batch_legacy_backend"
LITE = "gemini-3.5-flash-lite"
FLASH = "gemini-3.8-flash"
SCRIPTS = Path(__file__).resolve().parent


def verify_source(source, wheel, pin):
    git = ["git", "--no-replace-objects", "-C", source]
    commit, tree = subprocess.check_output(
        [*git, "show", "-s", "--format=%H %T", "HEAD"], text=True
    ).split()
    assert (commit, tree) == (pin["commit"], pin["tree"])
    fixture = "scripts/gemini_batch_fixture.py"
    assert (source / fixture).read_bytes() == subprocess.check_output([*git, "show", f"HEAD:{fixture}"])
    prefix = "src/judgmentllm/"
    files = subprocess.check_output(
        [*git, "ls-tree", "-r", "--name-only", "HEAD", prefix], text=True
    ).splitlines()
    expected = {
        file.removeprefix("src/") for file in files
        if not file.startswith(prefix + "study/") and file != prefix + "keyring.py"
    }
    with ZipFile(wheel) as archive:
        packaged = {name for name in archive.namelist() if name.startswith("judgmentllm/")}
        assert packaged == expected
        for name in sorted(packaged):
            assert archive.read(name) == subprocess.check_output([*git, "show", f"HEAD:src/{name}"])
    return source / fixture


def console_wrapper(root, fixture, console, label):
    directory = root / label
    directory.mkdir()
    wrapper = directory / "judgmentllm"
    command = [
        str(console.with_name("python")), "-IB", str(fixture),
        "configured-cli", str(root), str(console),
    ]
    if label == "current":
        command = [*command[:2], str(Path(__file__).resolve()), "--console-probe", *command[2:]]
    wrapper.write_text("#!/bin/sh\nexec " + shlex.join(command) + ' "$@"\n', encoding="utf-8")
    wrapper.chmod(0o755)
    return directory


def assessment(traits, order, explanations):
    scores = [{"trait_id": trait, "category_label": "01" if trait == "01" else "00"}
              for trait in traits]
    if not explanations:
        return {"scores": scores}
    rationales = [{"trait_id": trait, "text": f"Synthetic rationale for {trait}"}
                  for trait in reversed(traits)]
    if order == "together":
        return {"scores": [dict(row, explanation=f"Synthetic rationale for {row['trait_id']}")
                           for row in scores]}
    # Exercise reversed provider property order and trait-id joins.
    if order == "scores_first":
        return {"explanations": rationales, "scores": scores}
    return {"scores": scores, "explanations": rationales}


def snapshot(store):
    return {path.relative_to(store): hashlib.sha256(path.read_bytes()).hexdigest()
            if path.is_file() else None for path in store.rglob("*")}


def replace_generation(path):
    before = path.stat()
    replacement = path.with_name(path.name + ".replacement")
    replacement.write_bytes(path.read_bytes())
    os.utime(replacement, ns=(before.st_atime_ns, before.st_mtime_ns))
    replacement.replace(path)
    assert path.stat().st_ino != before.st_ino


def console_probe(fixture, mode, directory, console, *args):
    root = Path(directory)
    command = [sys.executable, "-IB", fixture, mode, directory, console, *args]
    if args[:2] not in (("batch", "verify-gemini-preparation"), ("batch", "submit")):
        os.execv(sys.executable, command)
    with (root / "batch-entrypoints.log").open("a", encoding="utf-8") as log:
        log.write(args[1] + "\n")
    if args[1] == "submit":
        assert (root / "run/.batch-submit-attempted").is_dir()
        if (root / "swap-on-submit").exists():
            replace_generation(root / "items.jsonl")
        os.execv(sys.executable, command)

    assert not any(name in os.environ for name in ("GOOGLE_API_KEY", "GEMINI_API_KEY", "OPENAI_API_KEY"))
    assert not (root / "run/.batch-submit-attempted").exists()
    control = root / "proof-probe.json"
    probe = json.loads(control.read_bytes()) if control.exists() else {}
    if "replace" in probe:
        # Swap the retained snapshot after its bytes have been verified.
        from judgmentllm.preparation.freezing import FileGenerationWitnesses

        require_unchanged = FileGenerationWitnesses.require_unchanged

        def swap_verified_copy(self):
            replace_generation(Path(probe["replace"]))
            (root / "generation-replaced").touch()
            require_unchanged(self)

        FileGenerationWitnesses.require_unchanged = swap_verified_copy
        sys.argv = [console, *args]
        runpy.run_path(console, run_name="__main__")
        return
    if "field" in probe:
        completed = subprocess.run([console, *args], check=True, capture_output=True, timeout=20)
        envelope = json.loads(completed.stdout)
        record = envelope["data"] if probe["in_data"] else envelope
        record[probe["field"]] = probe["value"]
        print(json.dumps(envelope))
        if "exit" in probe:
            raise SystemExit(probe["exit"])
        return
    os.execv(console, [console, *args])


def check_preclaim(root, service, r):
    control = root / "proof-probe.json"
    claim = root / "run/.batch-submit-attempted"
    ledger = root / "batch-entrypoints.log"
    def refuse(action):
        before = snapshot(root / "run")
        calls = ledger.read_text().splitlines()
        r("submit-compatibility", action)
        assert ledger.read_text().splitlines() == calls + ["verify-gemini-preparation"]
        assert not claim.exists() and snapshot(root / "run") == before
        assert service.calls() == [] and service.get("configured_dispatches") is None

    original = root / "items.jsonl"
    if root.name.startswith("fresh-after-"):
        if root.name == "fresh-after-original-edit":
            edited = original.read_bytes().replace(b"Synthetic", b"synthetic")
            assert edited != original.read_bytes()
            original.write_bytes(edited)
        else:
            path = original if root.name == "fresh-after-original-replacement" else root / "run/scoring.json"
            replace_generation(path)
        refuse("proof-refuses")
        # The rejected store stays unclaimed. A fresh preparation gets its own seal.
        (root / "run").rename(root / "rejected")
        print(f"{root.name}: changed preparation refused before claim or CLI submit", flush=True)
        return

    manifest, = (root / "run").glob("runs/*/manifest.json")
    sources = json.loads(manifest.read_bytes())["sources"]
    retained = next(source["snapshot"]["relative_path"] for source in sources
                    if source["original_location"] == str(original))
    staged = manifest.parent / retained

    for field, value, in_data in [
        ("run_id", "other", False), ("run_id", None, False),
        ("schema_version", 2, False), ("preparation_proof_version", 2, True),
        ("store", str(root), True), ("config", str(original), True),
        ("source_manifest_sha256", "0" * 64, True),
    ]:
        control.write_text(json.dumps(dict(field=field, value=value, in_data=in_data)),
                           encoding="utf-8")
        refuse("protocol-refuses")
    control.write_text(json.dumps(dict(field="schema_version", value=1, in_data=False, exit=1)),
                       encoding="utf-8")
    refuse("protocol-refuses")
    control.unlink()

    retained_bytes = staged.read_bytes()
    changed = retained_bytes.replace(b"Synthetic", b"synthetic")
    assert changed != retained_bytes
    staged.write_bytes(changed)
    refuse("proof-refuses")
    staged.write_bytes(retained_bytes)
    control.write_text(json.dumps({"replace": str(staged)}), encoding="utf-8")
    refuse("proof-refuses")
    assert (root / "generation-replaced").exists() and staged.read_bytes() == retained_bytes
    control.unlink()

    print(f"{root.name}: mismatched proofs and changed staged bytes or generation refused", flush=True)


def verify_wire(root, service, effort, order, explanations, groups):
    audit_members = json.loads((root / "verified-members.json").read_bytes())
    previews = json.loads((root / "previews.json").read_bytes())
    keys = service.get("keys")
    assert len(audit_members) == len(previews) == len(keys) == len(groups)
    # Use the verified cut's hashed prepared artifacts and the independent
    # fixture's digest of the actual upload-finalize body.
    run_roots = list((root / "run/runs").iterdir())
    assert len(run_roots) == 1
    prepared, upload = {}, []
    for row in audit_members:
        member = row["preparation"]
        prepared[member["position"]] = member
    for position, (key, prompt, traits) in enumerate(zip(keys, previews, groups, strict=True)):
        member = prepared[position]
        payload = member["payload"]
        raw = (run_roots[0] / payload["relative_path"]).read_bytes()
        assert hashlib.sha256(raw).hexdigest() == payload["sha256"]
        assert hashlib.sha256(prompt.encode()).hexdigest() == member["prompt"]["sha256"]
        body = json.loads(raw)
        assert body["contents"] == [{"role": "user", "parts": [{"text": prompt}]}]
        generation = body["generationConfig"]
        fields = {"candidateCount", "maxOutputTokens", "responseMimeType", "responseJsonSchema"}
        if effort:
            fields.add("thinkingConfig")
            assert generation["thinkingConfig"] == {"thinkingLevel": effort.upper()}
        assert set(generation) == fields and generation["maxOutputTokens"] == 128
        assert generation["responseMimeType"] == "application/json"
        schema = generation["responseJsonSchema"]
        root_fields = {
            "together": ["scores"], "scores_first": ["scores", "explanations"],
            "explanations_first": ["explanations", "scores"],
        }[order]
        assert list(schema["properties"]) == schema["required"] == schema["propertyOrdering"] == root_fields
        scores = schema["properties"]["scores"]
        assert scores["minItems"] == scores["maxItems"] == len(traits)
        fields = ["trait_id", "category_label"]
        if explanations and order == "together":
            fields.append("explanation")
        for trait, branch in zip(traits, scores["items"]["anyOf"], strict=True):
            assert list(branch["properties"]) == branch["required"] == branch["propertyOrdering"] == fields
            assert branch["properties"]["trait_id"]["enum"] == [trait]
            assert branch["properties"]["category_label"]["enum"] == ["00", "01"]
        if order != "together":
            first, second = root_fields
            assert f'Include "{first}" before "{second}".' in prompt
            separate = schema["properties"]["explanations"]
            assert separate["minItems"] == separate["maxItems"] == len(traits)
            assert separate["items"]["propertyOrdering"] == ["trait_id", "text"]
            assert separate["items"]["properties"]["trait_id"]["enum"] == traits
        upload.append(b'{"key":"' + key.encode() + b'","request":' + raw + b"}\n")
    sha256 = hashlib.sha256(b"".join(upload)).hexdigest()
    assert base64.b64decode(service.get("digest")).decode() == sha256
    return sha256


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("wheel", type=Path)
    parser.add_argument("previous", type=Path)
    parser.add_argument("historical", type=Path)
    parser.add_argument("base_library", type=Path)
    parser.add_argument("libraries", type=Path, nargs="+")
    parser.add_argument("--previous-role", choices=(PREVIOUS, LEGACY), default=PREVIOUS)
    parser.add_argument("--case", action="append", help="Run only the named case. Repeat for multiple cases.")
    args = parser.parse_args()
    source, wheel, previous, historical, base_library, *libraries = (
        path.absolute() for path in
        (args.source, args.wheel, args.previous, args.historical, args.base_library, *args.libraries)
    )
    previous_role = args.previous_role
    cases = [
        ("omitted-lite", LITE, "independent", "", "together", False, "", ROLE, ROLE),
        ("retained-flash", FLASH, "grouped", "", "together", False, "", previous_role, previous_role),
        ("upgrade-after-create", LITE, "independent", "", "together", False, "create", previous_role, ROLE),
        ("lost-create", FLASH, "grouped", "", "together", False, "lost_create", ROLE, ROLE),
        ("explicit-lite-default", LITE, "independent", "minimal", "scores_first", True, "", ROLE, ROLE),
        ("explicit-flash-default", FLASH, "grouped", "medium", "explanations_first", True, "", ROLE, ROLE),
        ("order-only", FLASH, "grouped", "", "scores_first", True, "", ROLE, ROLE),
        ("flash-together", FLASH, "grouped", "high", "together", True, "", ROLE, ROLE),
        ("fresh-after-original-edit", LITE, "independent", "", "together", False, "", ROLE, ROLE),
        ("fresh-after-original-replacement", LITE, "independent", "", "together", False, "", ROLE, ROLE),
        ("fresh-after-staged-config-replacement", LITE, "independent", "", "together", False, "", ROLE, ROLE),
        ("changed-after-proof", LITE, "independent", "", "together", False, "", ROLE, ROLE),
    ]
    if args.case:
        if set(args.case) - {case[0] for case in cases}:
            parser.error("Unknown Gemini case.")
        cases = [case for case in cases if case[0] in args.case]

    checks = runpy.run_path(str(SCRIPTS / "check-installed-backend.py"))
    checks["block_sockets"](allow_unix=True)
    pin = checks["verify_scoped_wheel"](SCRIPTS, wheel, ROLE)
    fixture = verify_source(source, wheel, pin)
    console = Path(sys.executable).with_name("judgmentllm")
    sys.path.insert(0, str(source))
    from scripts.gemini_batch_fixture import Service

    with tempfile.TemporaryDirectory(prefix="rubric-gemini-r-") as directory:
        home = Path(directory)
        env = {
            "PATH": "/usr/bin:/bin", "LANG": "C.UTF-8", "HOME": str(home),
            "R_LIBS_USER": os.pathsep.join(map(str, libraries)),
            "R_ENVIRON": "/dev/null", "R_ENVIRON_USER": "/dev/null",
            "R_PROFILE": "/dev/null", "R_PROFILE_USER": "/dev/null",
            "PYTHONDONTWRITEBYTECODE": "1",
        }
        for name, model, grouping, effort, order, explanations, cut, origin, collected_by in cases:
            print(f"Checking {name} ({model}, {order}, {effort or 'omitted'})", flush=True)
            root = home / name
            root.mkdir()
            service = Service(root)
            service.set("model", f"models/{model}")
            service.set("configured_cut", cut or None)
            consoles = {ROLE: console_wrapper(root, fixture, console, "current"),
                        previous_role: console_wrapper(root, fixture, previous, "previous")}

            def r(phase, *args, role=ROLE, base=False):
                r_libraries = [base_library, *libraries[1:]] if base else libraries
                subprocess.run([
                    "Rscript", "--vanilla", SCRIPTS / f"check-ordinary-gemini-{phase}.R",
                    root, *map(str, args),
                ], cwd=root, env={**env, "PATH": f"{consoles[role]}:{env['PATH']}",
                                   "R_LIBS_USER": os.pathsep.join(map(str, r_libraries))},
                    check=True, timeout=120)

            flag = "yes" if explanations else "no"
            old_console_guard = name in ("flash-together", "order-only", "omitted-lite")
            fresh = name.startswith("fresh-after-")
            preclaim = name == "omitted-lite" or fresh
            owner_check = name == "changed-after-proof"
            first_args = (model, grouping, effort, order, flag, cut, origin)
            r("first", *first_args, "guard" if old_console_guard or preclaim or owner_check else "submit",
              role=origin, base=origin == previous_role)
            if old_console_guard:
                assert service.calls() == [] and service.get("configured_dispatches") is None
                original = snapshot(root / "run")
                r("submit-compatibility", "reject", role=previous_role)
                assert snapshot(root / "run") == original
                assert service.calls() == [] and service.get("configured_dispatches") is None
                print(f"{name}: {previous_role} refused before claim or SDK dispatch", flush=True)
                if not preclaim:
                    r("submit-compatibility", "submit")
            if preclaim:
                check_preclaim(root, service, r)
                if fresh:
                    r("first", *first_args, "fresh")
                    rejected = json.loads((root / "rejected/run-handle.json").read_bytes())
                    prepared = json.loads((root / "run/run-handle.json").read_bytes())
                    assert rejected["run_id"] != prepared["run_id"]
                r("submit-compatibility", "submit")
            if owner_check:
                (root / "swap-on-submit").touch()
                r("submit-compatibility", "owned-refuses")
                assert (root / "batch-entrypoints.log").read_text().splitlines()[-2:] == [
                    "verify-gemini-preparation", "submit",
                ]
                assert service.calls() == [] and service.get("configured_dispatches") is None
                print(f"{name}: submit rejected the new generation after claiming, with no SDK dispatch",
                      flush=True)
                continue
            service.set("configured_cut", None)
            before = service.calls()
            assert before == ["start", "finalize", "input", "create"]
            if cut == "lost_create":
                r("lost")
                assert service.calls() == before
                print(f"{name}: uncertain create stayed unresolved", flush=True)
                continue

            receipts = (root / "run").glob("runs/*/batch/operations/*.json")
            receipt, = (path for path in receipts
                        if (json.loads(path.read_bytes()).get("remote_id") or "").startswith("batches/"))
            receipt_bytes = receipt.read_bytes()
            groups = [["01", "02"]] if grouping == "grouped" else [["01"], ["02"]]
            keys = service.get("keys")
            output = []
            for key, traits in zip(keys, groups, strict=True):
                output.append({"key": key, "response": {
                    "candidates": [{"finishReason": "STOP", "content": {"role": "model", "parts": [
                        {"text": json.dumps(assessment(traits, order, explanations))}
                    ]}}],
                    "modelVersion": model, "usageMetadata": {
                        "promptTokenCount": 7, "candidatesTokenCount": 3, "totalTokenCount": 10,
                    }}})
            service.set("result", "".join(json.dumps(row) + "\n" for row in reversed(output)))
            r("wrong", role=collected_by)
            assert service.calls() == before
            r("collect", role=collected_by)
            assert service.calls().count("create") == 1 and receipt.read_bytes() == receipt_bytes
            after_collect = service.calls()
            store = snapshot(root / "run")
            r("reopen", historical, len(groups), flag, "yes" if name == "retained-flash" else "no")
            if collected_by == previous_role:
                r("reopen", historical, len(groups), flag, "no", role=previous_role)
            assert snapshot(root / "run") == store and service.calls() == after_collect
            upload = verify_wire(root, service, effort, order, explanations, groups)
            print(f"{name}: {len(groups)} members, original receipt, named cut, "
                  f"upload SHA-256 {upload}", flush=True)


if __name__ == "__main__":
    if sys.argv[1:2] == ["--console-probe"]:
        console_probe(*sys.argv[2:])
    else:
        main()

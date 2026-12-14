"""Check public installed R against the guarded Gemini Developer Batch fixture.

Run under the #246 wheel's Python as python -IB SCRIPT SOURCE WHEEL
PREVIOUS_CONFIGURED_CONSOLE HISTORICAL_AUDIT_CONSOLE R_LIBRARY [DEPENDENCY_LIBRARY ...].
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


ROLE = "ordinary_gemini_batch_backend"
PREVIOUS = "ordinary_gemini_batch_legacy_backend"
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
    wrapper.write_text("#!/bin/sh\nexec " + shlex.join([
        str(console.with_name("python")), "-IB", str(fixture),
        "configured-cli", str(root), str(console),
    ]) + ' "$@"\n', encoding="utf-8")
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
    parser.add_argument("libraries", type=Path, nargs="+")
    parser.add_argument("--case", action="append", help="Run only the named case. Repeat for multiple cases.")
    args = parser.parse_args()
    source, wheel, previous, historical, *libraries = (
        path.absolute() for path in (args.source, args.wheel, args.previous, args.historical, *args.libraries)
    )
    cases = [
        ("omitted-lite", LITE, "independent", "", "together", False, "", ROLE, ROLE),
        ("retained-flash", FLASH, "grouped", "", "together", False, "", PREVIOUS, PREVIOUS),
        ("upgrade-after-create", LITE, "independent", "", "together", False, "create", PREVIOUS, ROLE),
        ("lost-create", FLASH, "grouped", "", "together", False, "lost_create", ROLE, ROLE),
        ("explicit-lite-default", LITE, "independent", "minimal", "scores_first", True, "", ROLE, ROLE),
        ("explicit-flash-default", FLASH, "grouped", "medium", "explanations_first", True, "", ROLE, ROLE),
        ("order-only", FLASH, "grouped", "", "scores_first", True, "", ROLE, ROLE),
        ("flash-together", FLASH, "grouped", "high", "together", True, "", ROLE, ROLE),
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
                        PREVIOUS: console_wrapper(root, fixture, previous, "previous")}

            def r(phase, *args, role=ROLE):
                subprocess.run([
                    "Rscript", "--vanilla", SCRIPTS / f"check-ordinary-gemini-{phase}.R",
                    root, *map(str, args),
                ], cwd=root, env={**env, "PATH": f"{consoles[role]}:{env['PATH']}"},
                    check=True, timeout=120)

            flag = "yes" if explanations else "no"
            guard = name in ("flash-together", "order-only")
            r("first", model, grouping, effort, order, flag, cut, origin,
              "guard" if guard else "submit", role=origin)
            if guard:
                assert service.calls() == [] and service.get("configured_dispatches") is None
                original = snapshot(root / "run")
                r("submit-compatibility", "reject", role=PREVIOUS)
                assert snapshot(root / "run") == original
                assert service.calls() == [] and service.get("configured_dispatches") is None
                r("submit-compatibility", "submit")
                print(f"{name}: #244 refused before claim or SDK dispatch; "
                      "#246 submitted the same store", flush=True)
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
            if collected_by == PREVIOUS:
                r("reopen", historical, len(groups), flag, "no", role=PREVIOUS)
            assert snapshot(root / "run") == store and service.calls() == after_collect
            upload = verify_wire(root, service, effort, order, explanations, groups)
            print(f"{name}: {len(groups)} members, original receipt, named cut, "
                  f"upload SHA-256 {upload}", flush=True)


if __name__ == "__main__":
    main()

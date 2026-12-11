"""Return the synthetic study distribution for each requested question."""

import json
import os
import runpy
from pathlib import Path

import httpx2

fixture = runpy.run_path(Path(__file__).with_name("sitecustomize.py"))
forbidden = fixture["forbidden"]
mock_transport = fixture["mock_transport"]
original_respond = fixture["respond"]
root = Path(os.environ["DECISIONS_FIXTURE_ROOT"])
distributions = json.loads((root / "distributions.json").read_bytes())


def respond(request):
    original = original_respond(request)
    reply = original.json()
    answers = reply["answers"]
    assert len(answers) in (1, len(distributions)) and len(distributions) == 12
    assert len({answer["name"] for answer in answers}) == len(answers)
    for answer in answers:
        assert answer["type"] == "score"
        distribution = distributions[answer["name"]]
        assert {level["label"] for level in answer["probabilities"]} == set(distribution)
        for level in answer["probabilities"]:
            level["probability"] = distribution[level["label"]]
        answer["score"] = sum(
            level["value"] * level["probability"] for level in answer["probabilities"]
        )
    # Deliberately break positional correspondence with the outbound questions.
    if root.name.endswith("-permuted"):
        reply["answers"] = answers[5:] + answers[:5]
    return httpx2.Response(original.status_code, json=reply)


# The pinned transport factory resolves respond in the original fixture's
# globals. Keep its socket guards, usage, forwarding log and crash hooks.
original_respond.__globals__["respond"] = respond

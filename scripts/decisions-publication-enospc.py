"""Run the installed CLI with ENOSPC injected at Decisions receipt publication."""

import errno
import sys
from unittest.mock import patch

from judgmentllm.cli import app
from judgmentllm.persistence.artifacts import ArtifactStore


def fail_receipt(self, identity, relative_path):
    if relative_path == "handoff.json":
        raise OSError(errno.ENOSPC, "injected Decisions publication shortage")
    return publish_reference(self, identity, relative_path)


if __name__ == "__main__":
    if sys.argv[1:3] == ["results", "publish-decisions"]:
        publish_reference = ArtifactStore.publish_reference
        with patch.object(ArtifactStore, "publish_reference", fail_receipt):
            app()
    else:
        app()

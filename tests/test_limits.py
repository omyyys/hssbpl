from pathlib import Path
import subprocess

import pytest


@pytest.mark.interpreter
def test_execution_limits():
    subprocess.run(
        ["runghc", "-isrc", "tests/Limits.hs"],
        cwd=Path(__file__).resolve().parents[1],
        check=True, timeout=15,
    )


@pytest.mark.interpreter
def test_recording_runtime():
    subprocess.run(
        ["runghc", "-isrc", "tests/Runtime.hs"],
        cwd=Path(__file__).resolve().parents[1],
        check=True, timeout=15,
    )

from pathlib import Path

import pytest


@pytest.mark.interpreter
@pytest.mark.parametrize("flag", ["--unsafe", "-r", "--run"])
def test_incompatible_flags(run_sbpl, flag):
    source = Path(__file__).parent / "shared" / "empty.sbpl"
    result = run_sbpl(source, "interpreter", flag)
    assert result.returncode == 1, result.stderr
    assert b"cannot be combined" in result.stderr

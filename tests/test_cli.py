from pathlib import Path

import pytest


@pytest.mark.interpreter
@pytest.mark.parametrize("flag", ["--unsafe", "-r", "--run"])
def test_incompatible_flags(run_sbpl, flag):
    source = Path(__file__).parent / "shared" / "empty.sbpl"
    result = run_sbpl(source, "interpreter", flag)
    assert result.returncode == 1, result.stderr
    assert b"cannot be combined" in result.stderr


@pytest.mark.interpreter
def test_interpreter_note(compiler, tmp_path):
    import subprocess
    (tmp_path / "demo.sbpl").write_text("2 print\n")
    result = subprocess.run([compiler, "--interpret", "demo.sbpl"],
                            cwd=tmp_path, capture_output=True, check=True, timeout=10)
    assert result.stdout == (b"hssbpl: demo.sbpl: checking types\n"
                             b"hssbpl: demo.sbpl: running in interpreter mode\n2\n")

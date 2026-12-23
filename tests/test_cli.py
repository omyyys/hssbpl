from pathlib import Path
import subprocess

import pytest


@pytest.mark.native
def test_output_paths(compiler, tmp_path):
    source = tmp_path / "demo.v1.sbpl"
    source.write_text("42 print\n")
    build = tmp_path / "build.dir"
    build.mkdir()
    output = build / "my program.bin"

    def run(*args):
        result = subprocess.run([compiler, "-s", "-r", *args], cwd=tmp_path,
                                capture_output=True, check=True, timeout=10)
        assert result.stdout == b"42\n"

    run("-o", "custom", source.name)
    assert set(tmp_path.iterdir()) == {source, build, tmp_path / "custom", tmp_path / "custom.asm"}

    run(source.name, "--output", output, "--no-asm")
    assert list(build.iterdir()) == [output]

    run(source)
    assert source.with_suffix("").is_file()
    assert source.with_suffix(".asm").is_file()


@pytest.mark.native
@pytest.mark.parametrize("args, message", [
    (["-o"], b"requires an output filename"),
    (["--output", "--run"], b"requires an output filename"),
    (["-o", "one", "--output", "two"], b"more than once"),
    (["--interpret", "-o", "demo"], b"cannot be combined"),
    (["-o", "./demo.sbpl"], b"overwrite the input"),
])
def test_invalid_output(compiler, tmp_path, args, message):
    source = tmp_path / "demo.sbpl"
    source.write_text("2 print\n")
    result = subprocess.run([compiler, source.name, *args], cwd=tmp_path,
                            capture_output=True, timeout=10)
    assert result.returncode == 1
    assert message in result.stderr
    assert list(tmp_path.iterdir()) == [source]
    assert source.read_text() == "2 print\n"


@pytest.mark.interpreter
@pytest.mark.parametrize("flag", ["--unsafe", "-r", "--run"])
def test_incompatible_flags(run_sbpl, flag):
    source = Path(__file__).parent / "shared" / "empty.sbpl"
    result = run_sbpl(source, "interpreter", flag)
    assert result.returncode == 1, result.stderr
    assert b"cannot be combined" in result.stderr


@pytest.mark.interpreter
def test_interpreter_note(compiler, tmp_path):
    (tmp_path / "demo.sbpl").write_text("2 print\n")
    result = subprocess.run([compiler, "--interpret", "demo.sbpl"],
                            cwd=tmp_path, capture_output=True, check=True, timeout=10)
    assert result.stdout == (b"hssbpl: demo.sbpl: checking types\n"
                             b"hssbpl: demo.sbpl: running in interpreter mode\n2\n")


@pytest.mark.native
@pytest.mark.parametrize("name", ["struct_layout", "struct_pointers"])
def test_unsafe_structs(run_sbpl, name):
    source = Path(__file__).parent / "shared" / (name + ".sbpl")
    result = run_sbpl(source, "native", "--unsafe")
    assert result.returncode == 0, result.stderr
    assert result.stdout == source.with_suffix(".txt").read_bytes()


@pytest.mark.native
def test_unsafe_skips_field_type_check(tmp_path, run_sbpl):
    source = tmp_path / "unchecked.sbpl"
    source.write_text("struct Byte in value char end\nvar b Byte\n"
                      "b Byte.value 65 !!\nb Byte.value ?? int64 print\n")
    result = run_sbpl(source, "native", "--unsafe")
    assert result.returncode == 0, result.stderr
    assert result.stdout == b"65\n"

def test_diagnostic(error_case, run_sbpl):
    source, backend = error_case
    diagnostic = source.with_suffix(".err").read_bytes().rstrip(b"\n")
    assert diagnostic, f"Empty diagnostic for {source}"

    result = run_sbpl(source, backend)
    assert result.returncode == 1, result.stderr
    expected = source.name.encode() + b":" + diagnostic
    first_line = result.stderr.partition(b"\n")[0]
    assert first_line in (expected, b"hssbpl: " + expected)

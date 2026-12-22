import os
from pathlib import Path
import subprocess

import pytest

TESTS = Path(__file__).resolve().parent
ROOT = TESTS.parent


def pytest_addoption(parser):
    parser.addoption("--update-golden", action="store_true",
                     help="Refresh expected stdout from each fixture's trusted backend")


def cases(folder, *backends):
    directory = TESTS / folder
    if not directory.is_dir():
        raise pytest.UsageError(f"Missing fixture directory: {directory}")
    suffix = ".err" if folder.startswith("errors/") else ".txt"
    for expected in directory.glob(f"*{suffix}"):
        if not expected.with_suffix(".sbpl").is_file():
            raise pytest.UsageError(f"Missing source for {expected}")

    for source in sorted(directory.glob("*.sbpl")):
        for backend in backends:
            yield pytest.param((source, backend), id=f"{backend}-{source.stem}",
                               marks=getattr(pytest.mark, backend))


def pytest_generate_tests(metafunc):
    if "execution_case" not in metafunc.fixturenames:
        return
    # A shared update checks both backends in one test before writing once.
    shared = ("native",) if metafunc.config.getoption("--update-golden") else ("native", "interpreter")
    metafunc.parametrize("execution_case", [
        *cases("shared", *shared),
        *cases("native", "native"),
        *cases("interpreter", "interpreter"),
    ])


@pytest.fixture(params=[
    *cases("errors/typecheck", "native", "interpreter"),
    *cases("errors/runtime", "interpreter"),
])
def error_case(request):
    return request.param


@pytest.fixture(scope="session")
def compiler(tmp_path_factory):
    build = tmp_path_factory.mktemp("compiler")
    binary = build / "hssbpl"
    (build / "std").symlink_to(ROOT / "std", target_is_directory=True)
    subprocess.run(
        ["ghc", "--make", "src/Main.hs", "-isrc", "-outputdir", build, "-o", binary],
        cwd=ROOT, check=True, timeout=120,
    )
    return binary


@pytest.fixture
def run_sbpl(tmp_path, compiler):
    def run(source, backend, *flags):
        work = tmp_path / backend
        work.mkdir()
        local = work / source.name
        local.write_bytes(source.read_bytes())
        command = [compiler, "--silent", *flags]
        options = dict(cwd=work, capture_output=True, timeout=10)

        if backend == "interpreter":
            result = subprocess.run(
                [*command, "--interpret", local.name],
                env=dict(os.environ, PATH=""), **options,
            )
            assert list(work.iterdir()) == [local]
            return result

        compiled = subprocess.run([*command, local.name], **options)
        if compiled.returncode or compiled.stderr:
            return compiled
        return subprocess.run([local.with_suffix("")], **options)

    return run

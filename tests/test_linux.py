import os
import select
import subprocess

import pytest


@pytest.fixture(params=[
    pytest.param("native", marks=pytest.mark.native),
    pytest.param("interpreter", marks=pytest.mark.interpreter),
])
def guest(request, compiler, tmp_path):
    def start(source, *arguments):
        path = tmp_path / "guest.sbpl"
        path.write_text('include "stdio.sbpl"\n' + source + '\n')
        env = {"EXAMPLE": "controlled"}
        if request.param == "native":
            subprocess.run([compiler, "--silent", path.name], check=True,
                           cwd=tmp_path, timeout=10)
            cmd = ["./guest", *arguments]
        else:
            cmd = [compiler, "--silent", "--interpret", path.name, "--", *arguments]
        return subprocess.Popen(cmd, cwd=tmp_path, env=env, stdin=subprocess.PIPE,
                                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                start_new_session=True)
    return start


def check(proc, expected, stdin=b"", stderr=b"", code=0):
    try:
        out, err = proc.communicate(stdin, timeout=10)
    except subprocess.TimeoutExpired:
        os.killpg(proc.pid, 9)
        proc.wait()
        raise
    assert (out, err, proc.returncode) == (expected, stderr, code)


def test_inputs(guest):
    check(guest("""
        argc print
        argv ?? strlen 0 > print
        argv 1 + ?? puts
        argv 2 + ?? puts
        argv 3 + ?? strlen print
        argv argc + ?? NULL = print
        envp ?? puts
        envp 1 + ?? NULL = print
    """, "-arg", "two words", ""), b"4\n1\n-arg\ntwo words\n0\n1\nEXAMPLE=controlled\n1\n")


def test_files(guest, tmp_path):
    (tmp_path / "roundtrip").write_bytes(b"old bytes here")
    check(guest(r"""
        "absent" fopenr print
        "roundtrip" fopenw let fd
        fd "x\0y" 3 sys_write print
        3 fd __syscall1__ print
        "roundtrip" fopenr let input
        declare buf char 8
        input buf 1 sys_read print
        input buf 1 + 7 sys_read print
        input buf 8 sys_read print
        1 buf 3 sys_write print
        -1 buf 1 sys_read print
        1 NULL 1 sys_write print
        0 NULL 0 sys_read print
    """), b"-2\n3\n0\n1\n2\n0\nx\0y3\n-9\n-14\n0\n")
    assert (tmp_path / "roundtrip").read_bytes() == b"x\0y"


def test_interactive(guest):
    proc = guest("""
        "prompt> " prints
        declare buf char 10
        0 buf 10 sys_read print
        buf puts
        0 buf 10 sys_read print
    """)
    try:
        assert select.select([proc.stdout], [], [], 5)[0]
        assert os.read(proc.stdout.fileno(), 8) == b"prompt> "
        check(proc, b"3\nabc\n0\n", stdin=b"abc")
    finally:
        if proc.poll() is None:
            os.killpg(proc.pid, 9)
            proc.wait()


def test_exit(guest):
    check(guest("""
        func finish : in
            while 1 do
                if 1 then "error" eputs 23 exit end
            end
        end
        41 print "ready" puts finish 99 print
    """), b"41\nready\n", stderr=b"error\n", code=23)


def test_process(guest, tmp_path):
    script = tmp_path / "fixture"
    script.write_text("#!/bin/sh\nprintf '%s' \"$EXAMPLE\"\nexit 7\n")
    script.chmod(0o700)
    check(guest("""
        var x int64
        x 42 !!
        "fork-file" fopenw let fd
        sys_fork let pid
        if pid 0 = then
            x 5 !!
            fd "A" 1 sys_write drop
            "./missing" argv envp sys_execve print
            "./fixture" argv envp sys_execve drop
            99 exit
        end
        var stat int64
        stat 0 !!
        pid stat 0 NULL sys_wait4 pid = print
        stat ?? print
        x ?? print
        fd "B" 1 sys_write drop
        "exit 3" system print
    """), b"-2\ncontrolled1\n1792\n42\n768\n")
    assert (tmp_path / "fork-file").read_bytes() == b"AB"


def test_time(guest):
    check(guest("""
        var now int64
        now sys_time now ?? = print
        time 0 > print
        var ts Timespec
        ts Timespec.tv_sec 0 !!
        ts Timespec.tv_nsec 1000000 !!
        ts NULL sys_nanosleep print
        ts Timespec.tv_nsec -1 !!
        ts NULL sys_nanosleep print
    """), b"1\n1\n0\n-22\n")


def test_relative_include(guest, tmp_path):
    sub = tmp_path / "sub"
    sub.mkdir()
    (sub / "entry.sbpl").write_text('include "value.sbpl"\n')
    (sub / "value.sbpl").write_text('func answer : int64 in 42 end\n')
    check(guest('include "sub/entry.sbpl"\ninclude "sub/value.sbpl"\nanswer print'), b"42\n")


def test_exec_replaces_guest(guest, tmp_path):
    script = tmp_path / "replacement"
    script.write_text("#!/bin/sh\nprintf 'ok'\nexit 12\n")
    script.chmod(0o700)
    check(guest("""
        7 print
        "./replacement" argv envp sys_execve print
        9 exit
    """), b"7\nok", code=12)


def test_open_and_close(guest, tmp_path):
    (tmp_path / "file").write_bytes(b"x")
    check(guest("""
        2 "file" 0 0 __syscall3__ let fd
        var buf char
        fd buf 1 sys_read print
        buf ?? putchar
        3 fd __syscall1__ print
        3 fd __syscall1__ print
    """), b"1\nx0\n-9\n")


def test_struct_include(guest, tmp_path):
    (tmp_path / "point.sbpl").write_text("struct Point in x int64 y int64 end\n")
    check(guest("""
        var p Point
        include "point.sbpl"
        include "point.sbpl"
        p Point.y 42 !!
        p Point.y ?? print
    """), b"42\n")

"""Exercise the plugin in a real debugger with each Acton code generator."""

import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


def session(lldb, plugin, program, commands, *, before=(), error=None):
    args = [lldb, "-x", "-b"]
    for command in before:
        args += ["-o", command]
    args += ["-o", f'plugin load "{plugin}"']
    for command in commands:
        args += ["-o", command]
    run = subprocess.run(args + [program], stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                         timeout=90, text=True)
    if error is not None:
        if run.returncode == 0 or error not in run.stdout:
            raise AssertionError(run.stdout)
    elif run.returncode or "error:" in run.stdout or "Traceback (" in run.stdout:
        raise AssertionError(run.stdout)
    return run.stdout


def check(lldb, plugin, program, backend):
    output = session(lldb, plugin, program, [
        "acton break debugger.Worker.work",
        "acton break debugger.observe",
        "acton break --raise",
        "run --rts-wthreads=1",
        "acton locals --args-only",
        "continue",
        "bt",
        "acton locals",
        "acton workers",
        "acton actor",
        "acton actor --root",
        "frame variable nums",
        "p nums",
        "acton print nums[-1]",
        "acton print ratios[0]",
        "acton print pair[1]",
        "acton print nested[1][0]",
        "up",
        "acton actor self",
        "acton print self",
        "acton print self.items[0]",
        "acton print std",
        "down",
        "acton print nums[0]",
        "frame select 1",
        f'command script import "{plugin.with_suffix(".py")}"',
        f'plugin load "{plugin}"',
        "acton outgoing self",
        "continue",
        "acton locals",
        "bt",
        "up",
        "acton demangle",
        "bt 2",
        "down",
        "frame info",
        "up 2",
        "down 2",
        "frame info",
        "frame select 1",
        "type category disable ActonNative",
        "bt 2",
        "type category enable ActonNative",
        "acton bt --show-original --no-arg-values",
        # Also check the status and captured output returned to debugger clients.
        'script r=lldb.SBCommandReturnObject(); lldb.debugger.GetCommandInterpreter().HandleCommand("bt", r); '
        'assert r.Succeeded() and "debugger.fail" in r.GetOutput()',
        "continue",
    ])
    for expected in [
        "n: int = 7", "#0 debugger.observe(nums=[7, -2, 37]", "#1 debugger.Worker.work(",
        "nums: list = [7, -2, 37]", "ratios: list = [1.5, 0.25, 1.0000000000000002]",
        'words: list = ["hello", "world"]', 'pair: tuple = (42, "ok")',
        'counts: dict = {"kept": 3}', r'name: str = "hi\x00\nλ"', r'data: bytes = b"a\x00b"',
        "flag: bool = True", "missing: int = None", "big: bigint = -18446744073709551617",
        "nested: list = [[7, -2, 37], [1, 2, 3]]", "waiter debugger.main #", "outgoing 0x",
        "nums[-1] = 37", "ratios[0] = 1.5", 'pair[1] = "ok"', "nested[1][0] = 1",
        "total: int = 42", "self.items[0] = 1", r'std = "hi\x00\nλ"', "$outgoing 0x",
        "nums[0] = 7", "debugger.fail(", "exited with status = 0",
        'RAISE(e=ValueError("fixture exception"))',
        "env: Env = <Env at ", "debugger.main #",
    ]:
        if expected not in output:
            raise AssertionError(f"Missing {expected!r} in LLDB output\n{output}")
    for pattern in [
        r"unique: set = \{(1, 4|4, 1)\}",
        r"\* Worker \d+ +debugger.Worker #",
        r"mailbox (0x[0-9a-f]+) to debugger.Worker.*waiting for \1 to debugger.Worker",
        r"\) nums = 0x[0-9a-f]+ \[7, -2, 37\]",
        r"\(lldb\) p nums\n[^\n]*\[7, -2, 37\]",
        r"\(lldb\) acton demangle\ndebugger\.fail\n",
        r"\* #\d+ debugger\.fail\(",
        r"\(lldb\) down\nframe #0:.*\(lldb\) down 2\nframe #0:",
        r"\(lldb\) frame select 1\nframe #1:",
        r"\(lldb\) type category disable ActonNative\n\(lldb\) bt 2\n.*frame #1:",
    ]:
        if not re.search(pattern, output, re.DOTALL):
            raise AssertionError(f"Missing {pattern!r} in LLDB output\n{output}")

    session(lldb, plugin, program, ["acton locals"], error="stop the process")
    session(lldb, plugin, program, ["acton break debugger.not_here"], error="no locations")
    for before, after in [(["command alias up version"], []), ([], ["command alias up version"])]:
        custom = session(lldb, plugin, program, [*after, "up"], before=before)
        if "lldb" not in custom.split("(lldb) up\n")[-1].lower():
            raise AssertionError(custom)
    stop = ["acton break debugger.observe", "run --rts-wthreads=1"]
    session(lldb, plugin, program, stop + ["acton print nums[3]"], error="index out of range")
    session(lldb, plugin, program, stop + ["acton actor nums"], error="is not an actor")
    if backend == "c":
        lines = session(lldb, plugin, program, ["b debugger.act:5", "run", "bt"])
        if "at debugger.act:5" not in lines:
            raise AssertionError(lines)


def main(lldb, compiler, plugin):
    for backend in ("zig", "c"):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "debugger.act"
            shutil.copyfile(Path(__file__).with_name(src.name), src)
            flags = ["--c-codegen"] if backend == "c" else []
            subprocess.run([compiler, src, "--tempdir", Path(tmp) / "build", "--no-progress",
                            "--color", "never", *flags], check=True)
            check(lldb, Path(plugin).resolve(), src.with_suffix(""), backend)
            print(f"LLDB with {backend} code generation passed")


if __name__ == "__main__":
    main(*sys.argv[1:])

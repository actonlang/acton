#!/usr/bin/env bash
# The line map exercises the real Acton DWARF code without requiring actonc.
set -euo pipefail

bin=$1/bin
zig=$3
"$bin/acton-lldb" --version | grep -F "lldb version $2"
"$bin/lldb-dap" --version
check=$(mktemp -d "$PWD/check.XXXXXXXX")
trap 'rm -rf "$check"' EXIT
cd "$check"
cat > probe.act <<'EOF'
def observe(input: int) -> int:
    total = input + 35
    return total
EOF
cat > probe.zig <<'EOF'
export fn observe(input: i64) i64 {
    const total = input +% 35;
    return total;
}
EOF
printf 'probe.act\n1:1\n2:5\n3:5\n3:5\n' > probe.zig.lines
echo 'extern long long observe(long long);
int main(void) { return observe(7) != 42; }' > runner.c
target=native
if [[ $1 == *-macos ]]; then
    target=${1##*/acton-lldb-}.15.0-none
fi
"$zig" build-obj probe.zig -target "$target" -fllvm -O Debug -fPIC -femit-bin=probe.o
cc -g runner.c probe.o -o probe

# -x excludes the user's init files. No plugin load command should be needed.
"$bin/acton-lldb" -x -b ./probe \
    -o 'acton demangle probeQ_observe' \
    -o 'image lookup -v -n observe' \
    -o 'settings set target.disable-aslr false' \
    -o 'breakpoint set --file probe.act --line 3' \
    -o run -o 'frame variable' -o continue | tee session.log
grep -Fx 'probe.observe' session.log
grep -E 'CompileUnit: .*language = "acton"' session.log
grep -E 'frame #0: .*probe\.act:3' session.log
grep -F 'input = 7' session.log
grep -F 'total = 42' session.log
grep -F 'exited with status = 0' session.log

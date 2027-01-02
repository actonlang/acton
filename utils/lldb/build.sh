#!/usr/bin/env bash
# Standalone host build. The Acton Makefile exports its own Zig compiler.
unset CC CXX ZIG_LOCAL_CACHE_DIR ZIG_GLOBAL_CACHE_DIR
set -euo pipefail
export LC_ALL=C

recipe=$(cd "$(dirname "$0")" && pwd)
llvm=23.1.4
revision=7a941dfb2877a0b8cf30323fefa85ad019e0b0f5
bootstrap="bootstrap-f75dae3db0b1f2c903214085df3817d605024f1a42fc7b71ea7ca04f747d99d3"
zig_version=0.18.0-dev.1240+acton.12

case "$(uname -s)-$(uname -m)" in
    Darwin-arm64)  target=aarch64-macos ;;
    Darwin-x86_64) target=x86_64-macos ;;
    Linux-aarch64) target=aarch64-linux; sdk_arch=ARM64 ;;
    Linux-x86_64)  target=x86_64-linux; sdk_arch=X64 ;;
    *) echo "Unsupported LLDB host" >&2; exit 1 ;;
esac
package=acton-lldb-$target
# Keep the CMake tree across local plugin edits. Only the final archive
# needs a new key when C++ sources change.
digest() {
    (cd "$recipe" && shasum -a 256 "$@") | shasum -a 256 | cut -d' ' -f1
}
inputs=(build.sh llvm.patch SHA256SUMS)
key=$package-$(cd "$recipe" && digest "${inputs[@]}" package.sh CMakeLists.txt *.cpp *.h)
case ${1:-} in
    --key) echo "$key"; exit 0 ;;
    --test|'') ;;
    *) echo "Usage: $0 [--key | --test]" >&2; exit 1 ;;
esac

root=${ACTON_LLDB_DIR:-$recipe/../../.build/acton-lldb}
mkdir -p "$root"
root=$(cd "$root" && pwd)
cache=$root/packages/$key
work=$root/work/$target-$(digest "${inputs[@]}")
mkdir -p "$cache" "$work" "$root/downloads"
cd "$work"

fetch() {
    local repo=$1 tag=$2 file=$3
    (
        cd "$root/downloads"
        if [[ ! -f "$file" ]]; then
            curl --fail --location --retry 3 -o "$file.part" \
                "https://github.com/$repo/releases/download/${tag//+/%2B}/${file//+/%2B}"
            awk -v file="$file" '$2 == file { print $1 "  " file ".part" }' "$recipe/SHA256SUMS" | shasum -a 256 -c -
            mv "$file.part" "$file"
        else
            awk -v file="$file" '$2 == file' "$recipe/SHA256SUMS" | shasum -a 256 -c -
        fi
    )
}

# A fixed compiler supplies the macOS libc++ archive and the line-map fixture.
if [[ ${1:-} == --test || ( $target == *-macos && ! -f $cache/SHA256SUMS ) ]]; then
    if [[ ! -x zig/zig ]]; then
        zig_archive=zig-$target-$zig_version.tar.xz
        fetch actonlang/zig "acton-$zig_version" "$zig_archive"
        mkdir -p zig
        tar -xf "$root/downloads/$zig_archive" --strip-components=1 -C zig
    fi
    test "$(zig/zig version)" = "$zig_version"
fi

if [[ ! -f "$cache/SHA256SUMS" ]]; then
    if [[ ! -d llvm-src/.git ]]; then
        git clone --depth 1 --sparse --filter=blob:none --branch "llvmorg-$llvm" \
            https://github.com/llvm/llvm-project.git llvm-src
    fi
    test "$(git -C llvm-src rev-parse HEAD)" = "$revision"
    if [[ ! -f llvm-src/.git/acton-patched ]]; then
        git -C llvm-src sparse-checkout set lldb cmake llvm/cmake llvm/utils/TableGen clang/cmake
        git -C llvm-src apply "$recipe/llvm.patch"
        touch llvm-src/.git/acton-patched
    fi

    if [[ ! -d sdk ]]; then
        sdk_dir=$(mktemp -d "$work/sdk.XXXXXXXX")
        if [[ $target == *-macos ]]; then
            fetch actonlang/zig "$bootstrap" "$target-none.tar.zst"
            tar -xf "$root/downloads/$target-none.tar.zst" -C "$sdk_dir"
        else
            # zig-bootstrap targets musl. Use the matching glibc SDK on Ubuntu.
            archive="LLVM-$llvm-Linux-$sdk_arch.tar.zst"
            fetch llvm/llvm-project "llvmorg-$llvm" "$archive"
            zstd --long=31 -dc "$root/downloads/$archive" | tar -xf - --strip-components=1 -C "$sdk_dir" \
                --exclude='*/bin/lldb*' --exclude='*/lib/liblldb*' \
                --exclude='*/bin/mlir*' --exclude='*/bin/flang*' --exclude='*/bin/bbc'
        fi
        mv "$sdk_dir" sdk
    fi
    # shellcheck source=package.sh
    source "$recipe/package.sh"
else
    echo "Using cached $key"
fi

(cd "$cache" && shasum -a 256 "$package.tar.xz" | diff -u SHA256SUMS -)
mkdir -p "$root/install/$key"
tar -xf "$cache/$package.tar.xz" -C "$root/install/$key"
prefix=$root/install/$key/$package
ln -sfn "$prefix/bin" "$root/bin"
echo "Debugger: $root/bin/acton-lldb"
if [[ ${1:-} == --test ]]; then
    bash "$recipe/smoke.sh" "$prefix" "$llvm" "$work/zig/zig"
fi

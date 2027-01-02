# shellcheck shell=bash
# Sourced by build.sh in the work directory with llvm-src and sdk prepared.
tools=(lldb lldb-dap lldb-argdumper)
if [[ $target == *-macos ]]; then
    # zig-bootstrap ships the TableGen libraries but no llvm-tblgen. LLDB
    # only needs its option parser backend. LLDB builds its own lldb-tblgen.
    tbl="llvm-src/llvm/utils/TableGen"
    c++ -arch "$(uname -m)" -std=c++17 -DNDEBUG -fno-rtti -fno-exceptions \
        -Isdk/include -I"$tbl" "$tbl/llvm-tblgen.cpp" "$tbl/OptionParserEmitter.cpp" \
        -Lsdk/lib -lLLVMTableGenBasic -lLLVMTableGenCommon -lLLVMTableGen \
        -lLLVMSupport -lLLVMDemangle -lz -lzstd -o llvm-opt-tblgen

    # Resolve newer libc++ symbols in the bootstrap libraries after linking
    # Apple's libc++. Use a private Zig cache to locate that one archive.
    export ZIG_GLOBAL_CACHE_DIR="$PWD/zig-cache"
    echo 'int main() { return 0; }' > runtime.cc
    zig/zig c++ -target "$target.15.0-none" -O2 runtime.cc -o runtime
    libcxx=("$ZIG_GLOBAL_CACHE_DIR"/o/*/libc++.a)
    test "${#libcxx[@]}" = 1
    test -f "${libcxx[0]}"
    options=(
        -DCMAKE_OSX_DEPLOYMENT_TARGET=15.0 -DCMAKE_OSX_ARCHITECTURES="$(uname -m)"
        "-DCMAKE_IGNORE_PREFIX_PATH=/opt/homebrew;/usr/local"
        -DCMAKE_MAKE_PROGRAM="$(command -v ninja)"
        -DLLVM_TABLEGEN_EXE="$PWD/llvm-opt-tblgen"
        -DCMAKE_CXX_STANDARD_LIBRARIES="-lc++ ${libcxx[0]}"
        -DLLDB_USE_SYSTEM_DEBUGSERVER=ON -DLLDB_BUILD_FRAMEWORK=OFF
        -DLLDB_ENABLE_LZMA=OFF
        -DCMAKE_INSTALL_RPATH="@loader_path/../lib" -DCMAKE_INSTALL_NAME_DIR="@rpath"
    )
else
    tools+=(lldb-server)
    options=(
        -DCMAKE_C_COMPILER="$PWD/sdk/bin/clang" -DCMAKE_CXX_COMPILER="$PWD/sdk/bin/clang++"
        -DLLVM_USE_LINKER=lld -DLLVM_PARALLEL_LINK_JOBS=1
        -DCMAKE_INSTALL_RPATH="\$ORIGIN/../lib"
    )
fi

cmake -S llvm-src/lldb -B build -G Ninja \
    -DACTON_LLDB_SOURCE_DIR="$recipe" \
    -DCMAKE_BUILD_TYPE=Release -DCMAKE_PREFIX_PATH="$PWD/sdk" \
    -DLLVM_DIR="$PWD/sdk/lib/cmake/llvm" -DClang_DIR="$PWD/sdk/lib/cmake/clang" \
    -DLLDB_INCLUDE_TESTS=OFF -DLLDB_ENABLE_PYTHON=OFF -DLLDB_ENABLE_LUA=OFF \
    -DLLDB_ENABLE_TREESITTER=OFF -DCMAKE_BUILD_WITH_INSTALL_RPATH=ON \
    -DCMAKE_INSTALL_PREFIX="$PWD/prefix" "${options[@]}"
ninja -C build -j "${JOBS:-4}" "${tools[@]}"

stage=$(mktemp -d "$PWD/stage.XXXXXXXX")
trap 'rm -rf "$stage"' EXIT
prefix=$stage/$package
for component in liblldb "${tools[@]}"; do
    cmake --install build --component "$component" --prefix "$prefix"
done
mv "$prefix/bin/lldb" "$prefix/bin/acton-lldb"
mkdir -p "$prefix/lib/clang/${llvm%%.*}"
cp -R "sdk/lib/clang/${llvm%%.*}/include" "$prefix/lib/clang/${llvm%%.*}/"
for project in lldb llvm clang; do
    mkdir -p "$prefix/licenses/$project"
    cp "llvm-src/$project/LICENSE.TXT" "$prefix/licenses/$project/"
done
if [[ $target == *-macos ]]; then
    cp -R sdk/licenses/zlib sdk/licenses/zstd "$prefix/licenses/"
    mkdir -p "$prefix/licenses/libcxx"
    cp zig/lib/libcxx/LICENSE.TXT "$prefix/licenses/libcxx/"
    for file in "$prefix"/bin/* "$prefix/lib/liblldb.$llvm.dylib"; do
        strip -x "$file"
        codesign --force -s - "$file"
        codesign --verify "$file"
        if otool -L "$file" | grep -E '/opt/homebrew/|/usr/local/|/sdk/'; then
            echo "Unexpected dependency in $file" >&2
            exit 1
        fi
    done
else
    # LLVM's CMake targets link the Ubuntu zstd archive statically.
    mkdir -p "$prefix/licenses/zstd"
    cp /usr/share/doc/libzstd-dev/copyright "$prefix/licenses/zstd/"
    strip --strip-unneeded "$prefix"/bin/* "$prefix/lib/liblldb.so.$llvm"
fi
COPYFILE_DISABLE=1 tar -cf - -C "$stage" "$package" | xz -T3 -4 > "$cache/$package.tar.xz.part"
mv "$cache/$package.tar.xz.part" "$cache/$package.tar.xz"
(cd "$cache" && shasum -a 256 "$package.tar.xz" > SHA256SUMS)

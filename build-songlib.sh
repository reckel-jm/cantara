#!/usr/bin/env bash
#
# Builds the cantara-songlib (Rust) and puts it where the Pascal build expects
# it. Has to run once before Cantara or its tests are compiled:
#
#   ./build-songlib.sh [<cpu>-<os>]
#
# The target is written the way Free Pascal does, e.g. x86_64-linux,
# aarch64-linux, x86_64-darwin or x86_64-win64. Without it the one the
# installed compiler builds for is taken.
#
# Linux and macOS link the library statically, so nothing has to be installed
# along with the program. Windows gets a DLL, which has to be next to the
# program: Free Pascal's own linker does not cope with Rust's static libraries
# there.

set -euo pipefail

cd "$(dirname "$0")"

if ! command -v cargo > /dev/null; then
    echo "cargo was not found. Cantara needs Rust to build, see https://rustup.rs" >&2
    exit 1
fi
if [ ! -f src/cantara-songlib/Cargo.toml ]; then
    echo "src/cantara-songlib is empty. Run: git submodule update --init" >&2
    exit 1
fi

if [ $# -gt 0 ]; then
    target="$1"
elif command -v fpc > /dev/null; then
    target="$(fpc -iTP)-$(fpc -iTO)"
else
    case "$(uname -s)" in
        Linux)  target="$(uname -m)-linux" ;;
        Darwin) target="$(uname -m | sed s/arm64/aarch64/)-darwin" ;;
        *)      target="x86_64-win64" ;;
    esac
fi

crate_type=staticlib
library=libcantara_songlib.a
rust_target=
case "$target" in
    # Built with whatever toolchain the distribution has for this machine.
    *-linux)       ;;
    *-darwin)      rust_target="${target%-darwin}-apple-darwin" ;;
    x86_64-win64)
        rust_target=x86_64-pc-windows-msvc
        crate_type=cdylib
        library=cantara_songlib.dll
        # Without this the DLL would need the Visual C++ runtime installed.
        export RUSTFLAGS="${RUSTFLAGS:-} -C target-feature=+crt-static"
        ;;
    *)
        echo "Unknown target: $target" >&2
        exit 1
        ;;
esac

if [ -n "$rust_target" ] && command -v rustup > /dev/null; then
    rustup target add "$rust_target"
fi

if [[ "$target" == *-linux ]]; then
    # Assembler parts of the crates would make the stack executable otherwise.
    export CFLAGS="${CFLAGS:-} -Wa,--noexecstack"
fi

(
    cd src/cantara-songlib
    cargo rustc --locked --profile capi --no-default-features --lib \
        --crate-type "$crate_type" ${rust_target:+--target "$rust_target"}
)

built="${CARGO_TARGET_DIR:-src/cantara-songlib/target}/${rust_target:+$rust_target/}capi/$library"

if [ "$crate_type" = cdylib ]; then
    cp "$built" src/
else
    mkdir -p "src/native/$target"
    cp "$built" "src/native/$target/"
fi

if [[ "$target" == *-linux ]]; then
    # Rust needs libgcc_s, which every Qt program loads anyway. The linker does
    # not find it by itself, because Free Pascal calls it without GCC's paths.
    ln -sf "$(realpath "$("${CC:-cc}" -print-file-name=libgcc_s.so.1)")" \
        "src/native/$target/libgcc_s.so"
fi

echo "Built the cantara-songlib for $target"

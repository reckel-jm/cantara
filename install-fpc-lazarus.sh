#!/usr/bin/env bash
#
# Installs the Free Pascal Compiler and builds lazbuild from the Lazarus sources,
# so that every build of Cantara (CI, Snap) uses the same, current versions.
#
# The official Lazarus packages still bundle FPC 3.2.2 and are not available for
# every platform (e.g. Linux arm64), so FPC is installed from its own release and
# lazbuild is compiled from the source archive of Lazarus.
#
# Usage: ./install-fpc-lazarus.sh [<install directory>]
#
# Supported are Linux (x86_64, aarch64), macOS and Windows (Git Bash). The script
# prints the directories which have to be added to PATH and, on GitHub Actions,
# adds them to $GITHUB_PATH itself.

set -euo pipefail

FPC_VERSION="3.2.4"
LAZARUS_VERSION="4.8"
LAZARUS_ARCHIVE_VERSION="4.8-0"

SF="https://downloads.sourceforge.net/project"
LAZARUS_SOURCE_DIR="$SF/lazarus/Lazarus%20Zip%20_%20GZip/Lazarus%20${LAZARUS_VERSION}"

PREFIX="${1:-$HOME/fpc-lazarus}"
mkdir -p "$PREFIX"
PREFIX="$(cd "$PREFIX" && pwd)"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

download() {
    echo "Downloading $1"
    curl --fail --silent --show-error --location --retry 5 --retry-delay 5 -o "$2" "$1"
}

case "$(uname -s)" in
    Linux*)
        case "$(uname -m)" in
            x86_64)        ARCH=x86_64 ;;
            aarch64|arm64) ARCH=aarch64 ;;
            *) echo "Unsupported architecture: $(uname -m)"; exit 1 ;;
        esac
        NAME="fpc-${FPC_VERSION}.${ARCH}-linux"
        download "$SF/freepascal/Linux/${FPC_VERSION}/${NAME}.tar" "$WORK/fpc.tar"
        tar -xf "$WORK/fpc.tar" -C "$WORK"
        # Without the documentation and the demos, the installer only asks for the
        # prefix, the textmode IDE and the substitution of the version in fpc.cfg.
        rm -f "$WORK/$NAME/doc-pdf.tar.gz" "$WORK/$NAME/demo.tar.gz"
        (cd "$WORK/$NAME" && printf '%s\nn\nn\nn\nn\n' "$PREFIX/fpc" | ./install.sh)
        FPC_BIN="$PREFIX/fpc/bin"
        # Otherwise the Makefile of Lazarus may pick up the units of another FPC.
        export FPCDIR="$PREFIX/fpc/lib/fpc/$FPC_VERSION"
        # samplecfg writes fpc.cfg to /etc as root and to ~/.fpc.cfg otherwise.
        LAZARUS_ARCHIVE="lazarus-${LAZARUS_ARCHIVE_VERSION}.tar.gz"
        MAKE=make
        MAKE_ARGS=()
        COMPILER="$FPC_BIN/fpc"
        ;;
    Darwin*)
        download "$SF/freepascal/Mac%20OS%20X/${FPC_VERSION}/fpc-${FPC_VERSION}.intelarm64-macosx.dmg" "$WORK/fpc.dmg"
        hdiutil attach -nobrowse -mountpoint "$WORK/dmg" "$WORK/fpc.dmg"
        sudo installer -pkg "$(find "$WORK/dmg" -maxdepth 1 -name '*.pkg' | head -1)" -target /
        hdiutil detach "$WORK/dmg"
        FPC_BIN="/usr/local/bin"
        LAZARUS_ARCHIVE="lazarus-${LAZARUS_ARCHIVE_VERSION}.tar.gz"
        MAKE=make
        MAKE_ARGS=()
        # Cantara is built for x86_64, which runs on Intel Macs and, with Rosetta,
        # on Apple silicon. The package contains the compilers for both.
        COMPILER="/usr/local/lib/fpc/$FPC_VERSION/ppcx64"
        ;;
    MINGW*|MSYS*|CYGWIN*)
        # There is no native Win64 release of FPC 3.2.4. This installer contains the
        # i386 compiler and the cross compiler to x86_64-win64, which lazbuild is
        # built with. Projects are then compiled with --cpu=x86_64 --os=win64.
        download "$SF/freepascal/Win32/${FPC_VERSION}/fpc-${FPC_VERSION}.win32.and.win64.exe" "$WORK/fpc-setup.exe"
        WINPREFIX="$(cygpath -w "$PREFIX/fpc")"
        "$WORK/fpc-setup.exe" //VERYSILENT //SUPPRESSMSGBOXES //NORESTART //SP- "//DIR=$WINPREFIX"
        FPC_BIN="$PREFIX/fpc/bin/i386-win32"
        export FPCDIR="$PREFIX/fpc"
        LAZARUS_ARCHIVE="lazarus-${LAZARUS_ARCHIVE_VERSION}.zip"
        MAKE="$FPC_BIN/make.exe"
        MAKE_ARGS=(CPU_TARGET=x86_64 OS_TARGET=win64 "PP=$FPC_BIN/ppcrossx64.exe")
        COMPILER="$FPC_BIN/ppcrossx64.exe"
        ;;
    *)
        echo "Unsupported operating system: $(uname -s)"; exit 1 ;;
esac

export PATH="$FPC_BIN:$PATH"
echo "Installed FPC $(fpc -iV)"

# The Makefiles of Lazarus only accept an FPCDIR containing an "rtl" directory, as
# in the FPC sources, and otherwise fall back to /usr/lib/fpc or C:\pp. The units
# are taken from $FPCDIR/units, so an empty directory is enough.
if [ -n "${FPCDIR:-}" ]; then
    mkdir -p "$FPCDIR/rtl"
fi

# Build lazbuild. It finds the LCL and the packages relative to its own location.
download "$LAZARUS_SOURCE_DIR/$LAZARUS_ARCHIVE" "$WORK/$LAZARUS_ARCHIVE"
rm -rf "$PREFIX/lazarus"
case "$LAZARUS_ARCHIVE" in
    *.zip) unzip -q "$WORK/$LAZARUS_ARCHIVE" -d "$PREFIX" ;;
    *)     tar -xzf "$WORK/$LAZARUS_ARCHIVE" -C "$PREFIX" ;;
esac
# The Bash 3.2 of macOS treats an empty array as unbound without this notation.
"$MAKE" -C "$PREFIX/lazarus" lazbuild ${MAKE_ARGS[@]+"${MAKE_ARGS[@]}"}
export PATH="$PREFIX/lazarus:$PATH"
echo "Built lazbuild $(lazbuild --version | tail -1)"

# lazbuild does not find the Lazarus directory by itself, but stores it together
# with the compiler in its configuration (~/.lazarus), which later calls use. On
# Windows, the compiler is the one for x86_64-win64, so that is the default target.
lazbuild --lazarusdir="$PREFIX/lazarus" --compiler="$COMPILER" \
    "$PREFIX/lazarus/components/lazutils/lazutils.lpk"

if [ -n "${GITHUB_PATH:-}" ]; then
    for directory in "$FPC_BIN" "$PREFIX/lazarus"; do
        # The other steps run in PowerShell, which does not know paths like /d/a.
        if command -v cygpath > /dev/null; then
            directory="$(cygpath -w "$directory")"
        fi
        echo "$directory" >> "$GITHUB_PATH"
    done
fi

echo
echo "Add these directories to PATH:"
echo "  $FPC_BIN"
echo "  $PREFIX/lazarus"

#!/usr/bin/env bash
# Build an hw that carries its C libraries: secp256k1, zlib and GMP.
#
#   scripts/static-build.sh              hw goes to dist-static/
#   scripts/static-build.sh DIRECTORY    hw goes to DIRECTORY
#
# The hw of `stack install` loads these three libraries when it starts, so
# the computer that runs it must have each one, in the same major version.
# The hw of this script has them inside. It needs only the C library of the
# system (glibc), so one file is all an offline computer needs.
#
# glibc stays outside on purpose. An hw that carries glibc too still loads
# the shared glibc, of the very version it was built with, to find the
# address of a server (getaddrinfo), so it would fail on another system.
# The hw of this script runs where glibc is at least as new as the one of
# the computer that built it: the last line the script prints names that
# version. Build on an old system for an hw that runs on many.
#
# How: the linker takes the first libNAME.so or libNAME.a of its search
# path, one directory after the other. The script makes a directory that
# holds the three static archives alone. The flag static-c-libraries of
# package.yaml puts it first on that path, for the link of hw alone. An
# option for the linker itself (ld-options) cannot do it: GHC puts such an
# option last on the command line, after the directory of the shared
# libraries.
#
# The build has a work folder of its own, .stack-work-static, so it leaves
# the other builds as they are. Each run compiles all of hw, in a few
# minutes, and removes the folder when it ends. A build that kept the
# folder would not link hw again after an update of an archive alone,
# which is the reason to build again: stack and GHC do not look at the
# archives to tell whether hw is up to date.
#
# The archives come with the development packages. On Debian or Ubuntu:
#   sudo apt install libsecp256k1-dev zlib1g-dev libgmp-dev
#
# Environment:
#   CC  the C compiler that finds the archives (default: cc)
set -euo pipefail

HW=$(cd "$(dirname "$0")/.." && pwd)
CC=${CC:-cc}
# The work folder, and in it the directory of the archives, which
# package.yaml names too
WORK_DIR=.stack-work-static
ARCHIVES=$HW/$WORK_DIR/c-archives

# The C libraries that go into hw
LIBRARIES=(secp256k1 z gmp)

# The shared libraries that hw may still load: the parts of glibc. Before
# glibc 2.34, threads and a few others were libraries of their own.
GLIBC_PARTS='^(libc|libm|libpthread|librt|libdl|libutil)\.so\.|^ld-linux'

if [[ $# -gt 1 ]]; then
  echo "Usage: $0 [DIRECTORY]" >&2
  exit 2
fi
# Read from the directory of the caller, before the script leaves it
OUT=$(realpath -m "${1:-$HW/dist-static}")

# The folder of a run that was killed goes first
cd "$HW"
rm -rf "$WORK_DIR"
trap 'rm -rf "$HW/$WORK_DIR"' EXIT
mkdir -p "$ARCHIVES"
for library in "${LIBRARIES[@]}"; do
  # A compiler that has no such file prints the name alone
  archive=$("$CC" -print-file-name="lib$library.a")
  if [[ $archive != /* ]]; then
    echo "No lib$library.a on the library path of $CC." >&2
    echo "On Debian or Ubuntu: sudo apt install libsecp256k1-dev zlib1g-dev libgmp-dev" >&2
    exit 1
  fi
  archive=$(realpath "$archive")
  echo "lib$library: $archive"
  ln -s "$archive" "$ARCHIVES/"
done

mkdir -p "$OUT"
stack --work-dir "$WORK_DIR" build haskoin-wallet:exe:hw \
  --flag haskoin-wallet:static-c-libraries \
  --copy-bins --local-bin-path "$OUT"

# A library that another build of GHC or of a package asks for would stay
# shared without a word: read what the new hw loads, and fail on any other.
shared=$(objdump -p "$OUT/hw" | awk '$1 == "NEEDED" { print $2 }')
foreign=$(grep -vE "$GLIBC_PARTS" <<<"$shared" || true)
if [[ -n $foreign ]]; then
  echo "$OUT/hw still loads a library that is not part of glibc:" >&2
  echo "$foreign" >&2
  exit 1
fi

glibc=$(objdump -T "$OUT/hw" | grep -oE 'GLIBC_[0-9.]+' | sort -uV | tail -1)
echo "Built $OUT/hw: it runs on Linux with glibc ${glibc#GLIBC_} or later, and needs no other library."

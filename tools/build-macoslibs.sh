#!/bin/sh
# Build the static GMP/CLN/GiNaC bundles that configure downloads on macOS
# (finitization-macoslibs releases) for arm64 and x86_64.
#
# Usage: tools/build-macoslibs.sh [workdir]
#
# Builds on an Apple Silicon or Intel Mac with the Xcode command line tools.
# x86_64 is cross-compiled with clang -arch x86_64 when run on arm64.
# All objects target macOS 12.0. (r-universe R-oldrel builds use 11.0, CRAN
# macOS release builds use a newer target.) Linked with a target >= 12.0
# they give no "built for newer macOS version" warnings.
#
# Output: <workdir>/finitization-{arm64,x86_64}-gmp+cln+ginac-static.zip,
# laid out as macos/<arch>/{include,lib,lib/pkgconfig}.
set -eu

GMP_VERSION=6.3.0
CLN_VERSION=1.3.7
GINAC_VERSION=1.8.10
MACOS_MIN=12.0

GMP_URL="https://gmplib.org/download/gmp/gmp-$GMP_VERSION.tar.xz"
CLN_URL="https://deb.debian.org/debian/pool/main/c/cln/cln_$CLN_VERSION.orig.tar.bz2"
GINAC_URL="https://www.ginac.de/ginac-$GINAC_VERSION.tar.bz2"

WORK=${1:-$PWD/macoslibs-build}
mkdir -p "$WORK/src"
WORK=$(CDPATH= cd -- "$WORK" && pwd)
JOBS=$(sysctl -n hw.ncpu 2>/dev/null || echo 4)
HOST_ARCH=$(uname -m)

fetch () {  # url local-name
  f="$WORK/src/$2"
  [ -f "$f" ] || curl -fsSL -o "$f" "$1"
}
# ginac.de keeps only the latest CLN; 1.3.7 (the CRAN recipes' version) comes from Debian.
fetch "$GMP_URL" "gmp-$GMP_VERSION.tar.xz"
fetch "$CLN_URL" "cln-$CLN_VERSION.tar.bz2"
fetch "$GINAC_URL" "ginac-$GINAC_VERSION.tar.bz2"

build_arch () {
  arch=$1
  case "$arch" in
    arm64)  triple=aarch64-apple-darwin20 ;;
    x86_64) triple=x86_64-apple-darwin20 ;;
  esac
  prefix="$WORK/stage/$arch/macos/$arch"
  bdir="$WORK/build/$arch"
  rm -rf "$prefix" "$bdir"
  mkdir -p "$prefix" "$bdir"

  export MACOSX_DEPLOYMENT_TARGET=$MACOS_MIN
  export CC="clang -arch $arch -mmacosx-version-min=$MACOS_MIN"
  export CXX="clang++ -arch $arch -mmacosx-version-min=$MACOS_MIN"
  export CFLAGS="-O2 -fPIC"
  export CXXFLAGS="-O2 -fPIC -std=gnu++17"
  export CPPFLAGS="-I$prefix/include"
  export LDFLAGS="-L$prefix/lib"
  export PKG_CONFIG_PATH="$prefix/lib/pkgconfig"
  export PKG_CONFIG_LIBDIR="$prefix/lib/pkgconfig"
  # Configure runs test programs (CLN derives its integer parameters from them),
  # so a real cross build fails. On Apple Silicon, x86_64 programs run under
  # Rosetta 2: tell configure the build is native x86_64 instead.
  cross=""
  if [ "$arch" != "$HOST_ARCH" ]; then
    if [ "$arch" = x86_64 ] && arch -x86_64 /usr/bin/true 2>/dev/null; then
      cross="--host=$triple --build=$triple"
    else
      echo "Cannot run $arch programs on this $HOST_ARCH Mac (for x86_64: install Rosetta 2)." >&2
      exit 1
    fi
  fi

  # GMP: generic C build for portability (no CPU-specific assembly), with C++ off.
  (cd "$bdir" && tar xf "$WORK/src/gmp-$GMP_VERSION.tar.xz" && cd "gmp-$GMP_VERSION" &&
    ./configure --prefix="$prefix" --enable-static --disable-shared \
      --disable-assembly --with-pic $cross &&
    make -j"$JOBS" && make install) > "$WORK/gmp-$arch.log" 2>&1

  (cd "$bdir" && tar xf "$WORK/src/cln-$CLN_VERSION.tar.bz2" && cd "cln-$CLN_VERSION" &&
    ./configure --prefix="$prefix" --enable-static --disable-shared \
      --with-gmp="$prefix" --with-pic $cross &&
    make -j"$JOBS" && make install) > "$WORK/cln-$arch.log" 2>&1

  (cd "$bdir" && tar xf "$WORK/src/ginac-$GINAC_VERSION.tar.bz2" && cd "ginac-$GINAC_VERSION" &&
    ./configure --prefix="$prefix" --enable-static --disable-shared \
      --disable-rpath --with-pic $cross \
      CLN_CFLAGS="-I$prefix/include" CLN_LIBS="-L$prefix/lib -lcln -lgmp" &&
    make -j"$JOBS" -C ginac && make -C ginac install) > "$WORK/ginac-$arch.log" 2>&1
  # GiNaC's pkg-config file and headers (ginsh and docs are not needed).
  mkdir -p "$prefix/lib/pkgconfig"
  cp "$bdir/ginac-$GINAC_VERSION/ginac.pc" "$prefix/lib/pkgconfig/"

  # Keep only what configure uses.
  rm -rf "$prefix/share" "$prefix/bin" "$prefix"/lib/*.la

  # Check: single architecture, and every object targets macOS $MACOS_MIN.
  for lib in gmp cln ginac; do
    a="$prefix/lib/lib$lib.a"
    lipo -info "$a" | grep -q "architecture: $arch" || { echo "wrong arch: $a" >&2; exit 1; }
    tmp=$(mktemp -d)
    (cd "$tmp" && ar x "$a" && for o in *.o; do
       otool -l "$o" | awk '/LC_BUILD_VERSION/{b=1} b&&/minos/{print $2; exit}'
     done) | sort -u > "$tmp.minos"
    [ "$(cat "$tmp.minos")" = "$MACOS_MIN" ] || {
      echo "lib$lib.a ($arch): minos $(tr '\n' ' ' < "$tmp.minos")" >&2; exit 1; }
    rm -rf "$tmp" "$tmp.minos"
  done

  zip="$WORK/finitization-$arch-gmp+cln+ginac-static.zip"
  rm -f "$zip"
  (cd "$WORK/stage/$arch" && zip -qr -X "$zip" macos)
  echo "built $zip"
}

for arch in arm64 x86_64; do build_arch "$arch"; done

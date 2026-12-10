#!/usr/bin/env bash
# ---------------------------------------------------------------------------
# build-winlibs.sh -- build static GMP, CLN and GiNaC for the finitization
# R package on Windows, and pack them in the layout that configure.win expects.
#
# Most users do not need this script: when pkg-config cannot find the three
# libraries, configure.win downloads a prebuilt bundle from
#   https://github.com/bogdanoancea/finitization-winlibs/releases
# This script documents how such a bundle is built, so that it can be
# reproduced, updated to newer library versions, or installed into the
# toolchain itself (then configure.win finds the libraries via pkg-config).
#
# Usage (from an MSYS2 shell of Rtools, e.g. the "Rtools45 Bash" shortcut or
# C:\rtools45\usr\bin\bash.exe, or a stand-alone MSYS2 UCRT64 shell):
#
#   bash tools/build-winlibs.sh                # build and pack a bundle
#   INSTALL_TO_TOOLCHAIN=1 bash tools/build-winlibs.sh   # also install
#
# Requirements: the Rtools (or MSYS2) gcc toolchain, make, m4, curl, tar,
# bzip2/xz, zip (or PowerShell), and python3 (needed by the GiNaC build).
# In a stand-alone MSYS2 UCRT64 shell these can be installed with
#   pacman -S --needed make m4 curl tar bzip2 xz zip python \
#                      mingw-w64-ucrt-x86_64-toolchain mingw-w64-ucrt-x86_64-pkgconf
#
# The build takes roughly 15-40 minutes, most of it for GiNaC.
# ---------------------------------------------------------------------------
set -euo pipefail

GMP_VERSION="${GMP_VERSION:-6.3.0}"
CLN_VERSION="${CLN_VERSION:-1.3.7}"
GINAC_VERSION="${GINAC_VERSION:-1.8.9}"
JOBS="${JOBS:-$(nproc 2>/dev/null || echo 2)}"

# ---- toolchain: ucrt64 (preferred), mingw64, or static.posix (Rtools) -----
if   [ -x /ucrt64/bin/gcc ];                          then TOOLCHAIN=ucrt64;       TC_PREFIX=/ucrt64
elif [ -x /x86_64-w64-mingw32.static.posix/bin/gcc ]; then TOOLCHAIN=static.posix; TC_PREFIX=/x86_64-w64-mingw32.static.posix
elif [ -x /mingw64/bin/gcc ];                         then TOOLCHAIN=mingw64;      TC_PREFIX=/mingw64
else echo "No MinGW gcc found under /ucrt64, /x86_64-w64-mingw32.static.posix or /mingw64." >&2; exit 1
fi
TOOLCHAIN="${FORCE_TOOLCHAIN:-$TOOLCHAIN}"
export PATH="${TC_PREFIX}/bin:/usr/bin:${PATH}"
echo "Toolchain: ${TOOLCHAIN} (${TC_PREFIX}); gcc $(gcc -dumpversion)"

ROOT="$(pwd)/winlibs-build"
SRC="${ROOT}/src"
STAGE="${ROOT}/stage/windows/${TOOLCHAIN}"     # layout read by configure.win
mkdir -p "${SRC}" "${STAGE}"

export CFLAGS="-O2"
export CXXFLAGS="-O2 -std=gnu++17"
export PKG_CONFIG_PATH="${STAGE}/lib/pkgconfig"
COMMON=(--prefix="${STAGE}" --enable-static --disable-shared --host=x86_64-w64-mingw32 --build=x86_64-w64-mingw32)

fetch () {  # url file
  [ -f "${SRC}/$2" ] || curl -fL --retry 3 -o "${SRC}/$2" "$1"
  ( cd "${SRC}" && sha256sum "$2" | tee -a "${ROOT}/SHA256SUMS.txt" )
}

# ---- GMP -------------------------------------------------------------------
fetch "https://gmplib.org/download/gmp/gmp-${GMP_VERSION}.tar.xz" "gmp-${GMP_VERSION}.tar.xz"
rm -rf "${SRC}/gmp-${GMP_VERSION}"; tar -C "${SRC}" -xf "${SRC}/gmp-${GMP_VERSION}.tar.xz"
( cd "${SRC}/gmp-${GMP_VERSION}" && ./configure "${COMMON[@]}" --enable-cxx && make -j"${JOBS}" && make check -j"${JOBS}" && make install )

# ---- CLN -------------------------------------------------------------------
fetch "https://www.ginac.de/CLN/cln-${CLN_VERSION}.tar.bz2" "cln-${CLN_VERSION}.tar.bz2"
rm -rf "${SRC}/cln-${CLN_VERSION}"; tar -C "${SRC}" -xf "${SRC}/cln-${CLN_VERSION}.tar.bz2"
( cd "${SRC}/cln-${CLN_VERSION}" && \
  ./configure "${COMMON[@]}" --with-gmp="${STAGE}" CPPFLAGS="-I${STAGE}/include" LDFLAGS="-L${STAGE}/lib" && \
  make -j"${JOBS}" && make install )

# ---- GiNaC -----------------------------------------------------------------
fetch "https://www.ginac.de/ginac-${GINAC_VERSION}.tar.bz2" "ginac-${GINAC_VERSION}.tar.bz2"
rm -rf "${SRC}/ginac-${GINAC_VERSION}"; tar -C "${SRC}" -xf "${SRC}/ginac-${GINAC_VERSION}.tar.bz2"
( cd "${SRC}/ginac-${GINAC_VERSION}" && \
  ./configure "${COMMON[@]}" --disable-rpath CPPFLAGS="-I${STAGE}/include" LDFLAGS="-L${STAGE}/lib" && \
  make -C ginac -j"${JOBS}" && make -C ginac install && \
  { make install-pkgconfigDATA 2>/dev/null || install -m 644 ginac.pc "${STAGE}/lib/pkgconfig/"; } )

# ---- check and pack ----------------------------------------------------------
for f in libgmp.a libcln.a libginac.a; do
  [ -f "${STAGE}/lib/${f}" ] || { echo "Missing ${STAGE}/lib/${f}" >&2; exit 1; }
done
cat > "${STAGE}/VERSIONS.txt" <<EOV
gmp ${GMP_VERSION}
cln ${CLN_VERSION}
ginac ${GINAC_VERSION}
toolchain ${TOOLCHAIN}, gcc $(gcc -dumpversion)
built $(date -u +%Y-%m-%dT%H:%MZ)
EOV
BUNDLE="finitization-${TOOLCHAIN}-gmp+cln+ginac-static.zip"
rm -f "${ROOT}/${BUNDLE}"
if command -v zip >/dev/null 2>&1; then
  ( cd "${ROOT}/stage" && zip -qr "${ROOT}/${BUNDLE}" "windows/${TOOLCHAIN}/include" "windows/${TOOLCHAIN}/lib" "windows/${TOOLCHAIN}/VERSIONS.txt" )
else
  powershell -NoProfile -Command "Compress-Archive -Path '$(cygpath -w "${ROOT}/stage/windows")' -DestinationPath '$(cygpath -w "${ROOT}/${BUNDLE}")' -Force"
fi
echo "Bundle: ${ROOT}/${BUNDLE}"

# ---- optional: install into the toolchain, so pkg-config finds the libraries
if [ "${INSTALL_TO_TOOLCHAIN:-0}" = "1" ]; then
  cp -r "${STAGE}/include/." "${TC_PREFIX}/include/"
  cp -r "${STAGE}/lib/."     "${TC_PREFIX}/lib/"
  sed -i "s|^prefix=.*|prefix=${TC_PREFIX}|" "${TC_PREFIX}"/lib/pkgconfig/{gmp,cln,ginac}.pc 2>/dev/null || true
  echo "Installed into ${TC_PREFIX}; configure.win will now find the libraries via pkg-config."
fi

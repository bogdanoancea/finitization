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
#   FORCE_TOOLCHAIN=static.posix bash tools/build-winlibs.sh   # pick toolchain
#   BUILD_GMP=1 bash tools/build-winlibs.sh    # build GMP instead of using Rtools'
#
# On Windows ARM64 (Rtools45 for aarch64, C:\rtools45-aarch64) the script uses the
# clang toolchain under /aarch64-w64-mingw32.static.posix and packs
# finitization-aarch64-gmp+cln+ginac-static.zip (FORCE_TOOLCHAIN=aarch64).
#
# The toolchain is chosen in the same order as configure.win (ucrt64,
# static.posix, mingw64), so the bundle matches what configure.win downloads.
#
# Requirements: the Rtools (or MSYS2) gcc toolchain, make, m4, curl, tar,
# bzip2/xz, zip (or PowerShell), and Python 3 (needed by the GiNaC build; the
# script finds an MSYS2 or Windows Python, or installs MSYS2's with pacman).
# In a stand-alone MSYS2 UCRT64 shell these can be installed with
#   pacman -S --needed make m4 curl tar bzip2 xz zip python \
#                      mingw-w64-ucrt-x86_64-toolchain mingw-w64-ucrt-x86_64-pkgconf
#
# The build takes roughly 15-40 minutes, most of it for GiNaC.
# ---------------------------------------------------------------------------
set -euo pipefail

GMP_VERSION="${GMP_VERSION:-6.3.0}"
CLN_VERSION="${CLN_VERSION:-1.3.7}"
GINAC_VERSION="${GINAC_VERSION:-1.8.10}"   # ginac.de keeps only the latest release
JOBS="${JOBS:-$(nproc 2>/dev/null || echo 2)}"

# ---- toolchain: ucrt64 (preferred), mingw64, or static.posix (Rtools) -----
# Windows ARM64 (Rtools for aarch64): clang toolchain, no gcc.
if   [ -x /aarch64-w64-mingw32.static.posix/bin/clang ] && \
     [ ! -x /x86_64-w64-mingw32.static.posix/bin/gcc ]; then TOOLCHAIN=aarch64;    TC_PREFIX=/aarch64-w64-mingw32.static.posix
elif [ -x /ucrt64/bin/gcc ];                          then TOOLCHAIN=ucrt64;       TC_PREFIX=/ucrt64
elif [ -x /x86_64-w64-mingw32.static.posix/bin/gcc ]; then TOOLCHAIN=static.posix; TC_PREFIX=/x86_64-w64-mingw32.static.posix
elif [ -x /mingw64/bin/gcc ];                         then TOOLCHAIN=mingw64;      TC_PREFIX=/mingw64
else echo "No MinGW gcc found under /ucrt64, /x86_64-w64-mingw32.static.posix or /mingw64." >&2; exit 1
fi
# FORCE_TOOLCHAIN=static.posix|ucrt64|mingw64 overrides the choice above.
case "${FORCE_TOOLCHAIN:-}" in
  "") : ;;
  ucrt64)       TOOLCHAIN=ucrt64;       TC_PREFIX=/ucrt64 ;;
  mingw64)      TOOLCHAIN=mingw64;      TC_PREFIX=/mingw64 ;;
  static.posix) TOOLCHAIN=static.posix; TC_PREFIX=/x86_64-w64-mingw32.static.posix ;;
  aarch64)      TOOLCHAIN=aarch64;      TC_PREFIX=/aarch64-w64-mingw32.static.posix ;;
  *) echo "Unknown FORCE_TOOLCHAIN=${FORCE_TOOLCHAIN}" >&2; exit 1 ;;
esac

# Same environment as configure.win: MinGW mode, chosen toolchain first in PATH.
export MSYSTEM=UCRT64
export MSYS2_PATH_TYPE=inherit
export PATH="${TC_PREFIX}/bin:/usr/bin:${PATH}"
unset CPATH C_INCLUDE_PATH CPLUS_INCLUDE_PATH LIBRARY_PATH CPPFLAGS LDFLAGS

# Use the toolchain's compilers explicitly (configure would otherwise look for
# x86_64-w64-mingw32-gcc first, which Rtools does not have).
if [ "${TOOLCHAIN}" = "aarch64" ]; then
  HOST_TRIPLET=aarch64-w64-mingw32
  export CC="${TC_PREFIX}/bin/clang"
  export CXX="${TC_PREFIX}/bin/clang++"
  # llvm-mingw ships the LLVM binutils; fall back to the GNU names if present.
  for t in AR:ar RANLIB:ranlib NM:nm; do
    v=${t%%:*}; n=${t#*:}
    if [ -x "${TC_PREFIX}/bin/llvm-${n}" ]; then export "${v}=${TC_PREFIX}/bin/llvm-${n}"
    else export "${v}=${TC_PREFIX}/bin/${n}"; fi
  done
  # libtool needs a linker it can name; Rtools has no plain "ld" for aarch64,
  # only the target-prefixed wrapper around lld (or ld.lld itself).
  for l in "${TC_PREFIX}/bin/aarch64-w64-mingw32.static.posix-ld" "${TC_PREFIX}/bin/ld.lld" "${TC_PREFIX}/bin/ld.lld.exe"; do
    if [ -e "${l}" ]; then export LD="${l}"; break; fi
  done
  echo "LD: ${LD:-<none>}"
else
  HOST_TRIPLET=x86_64-w64-mingw32
  export CC="${TC_PREFIX}/bin/gcc"
  export CXX="${TC_PREFIX}/bin/g++"
  export AR="${TC_PREFIX}/bin/ar"
  export RANLIB="${TC_PREFIX}/bin/ranlib"
  export NM="${TC_PREFIX}/bin/nm"
fi
echo "Toolchain: ${TOOLCHAIN} (${TC_PREFIX})"
echo "CC:  ${CC} ($("${CC}" -dumpversion 2>&1))"
echo "CXX: ${CXX} ($("${CXX}" -dumpversion 2>&1))"
echo "uname: $(uname -s)   MSYSTEM: ${MSYSTEM}"

# Sanity check: can the compilers build and run a program?
TESTDIR="$(mktemp -d)"
printf 'int main(void){return 0;}\n' > "${TESTDIR}/t.c"
printf '#include <string>\nint main(){std::string s("x");return (int)s.size()-1;}\n' > "${TESTDIR}/t.cpp"
if ! "${CC}" "${TESTDIR}/t.c" -o "${TESTDIR}/t_c.exe" || ! "${TESTDIR}/t_c.exe"; then
  echo "ERROR: ${CC} cannot build or run a C program. Try FORCE_TOOLCHAIN=static.posix (or ucrt64)." >&2; exit 1
fi
if ! "${CXX}" "${TESTDIR}/t.cpp" -o "${TESTDIR}/t_cpp.exe" || ! "${TESTDIR}/t_cpp.exe"; then
  echo "ERROR: ${CXX} cannot build or run a C++ program. Try FORCE_TOOLCHAIN=static.posix (or ucrt64)." >&2; exit 1
fi
rm -rf "${TESTDIR}"
echo "Compiler check passed."

# ---- Python (needed only to build GiNaC) --------------------------------------
# Looks for PYTHON (if set), then python3/python in the MSYS2/Rtools PATH, then a
# Windows installation (py launcher or the usual install folders). If none works
# and pacman is available, installs MSYS2's python (skip with AUTO_INSTALL_PYTHON=0).
py_works () { [ -n "$1" ] && "$1" -c 'import sys; sys.exit(0 if sys.version_info[0] == 3 else 1)' >/dev/null 2>&1; }
find_python () {
  local c
  for c in "${PYTHON:-}" "$(command -v python3 2>/dev/null)" "$(command -v python 2>/dev/null)" \
           "${TC_PREFIX}/bin/python3.exe" /usr/bin/python3 /usr/bin/python; do
    if py_works "$c"; then echo "$c"; return 0; fi
  done
  if command -v py >/dev/null 2>&1; then
    c="$(py -3 -c 'import sys; print(sys.executable)' 2>/dev/null | tr -d '\r')"
    [ -n "$c" ] && command -v cygpath >/dev/null 2>&1 && c="$(cygpath -u "$c")"
    if py_works "$c"; then echo "$c"; return 0; fi
  fi
  for c in /c/Users/*/AppData/Local/Programs/Python/Python3*/python.exe \
           "/c/Program Files/Python3"*/python.exe /c/Python3*/python.exe; do
    if py_works "$c"; then echo "$c"; return 0; fi
  done
  return 1
}
if ! PYTHON="$(find_python)"; then
  if [ "${AUTO_INSTALL_PYTHON:-1}" = "1" ] && command -v pacman >/dev/null 2>&1; then
    echo "Python 3 not found; installing MSYS2's python with pacman (needed only to build GiNaC)."
    pacman -S --needed --noconfirm python || pacman -Sy --needed --noconfirm python
    hash -r
  fi
  if ! PYTHON="$(find_python)"; then
    echo "ERROR: GiNaC needs Python 3 to build, and none was found." >&2
    echo "Install it (in this shell: pacman -S python, or from python.org)," >&2
    echo "or point the script to it: PYTHON=/c/path/to/python.exe bash tools/build-winlibs.sh" >&2
    exit 1
  fi
fi
export PYTHON
export PATH="$(dirname "${PYTHON}"):${PATH}"
echo "Python: ${PYTHON} ($("${PYTHON}" --version 2>&1))"

ROOT="$(pwd)/winlibs-build"
SRC="${ROOT}/src"
STAGE="${ROOT}/stage/windows/${TOOLCHAIN}"     # layout read by configure.win
mkdir -p "${SRC}" "${STAGE}"

export CFLAGS="-O2"
export CXXFLAGS="-O2 -std=gnu++17"
export PKG_CONFIG_PATH="${STAGE}/lib/pkgconfig"
COMMON=(--prefix="${STAGE}" --enable-static --disable-shared --host="${HOST_TRIPLET}" --build="${HOST_TRIPLET}")
# GMP and CLN have no assembly for aarch64-w64-mingw32 (Windows ARM64 ABI); use C.
GMP_EXTRA=(); CLN_CPPFLAGS=""
if [ "${TOOLCHAIN}" = "aarch64" ]; then GMP_EXTRA=(--disable-assembly); CLN_CPPFLAGS="-DNO_ASM"; fi

# On failure, show the end of the config.log of the step that failed.
CURRENT=""
on_error () {
  echo "" >&2
  echo "==== build failed in: ${CURRENT:-setup} ====" >&2
  if [ -n "${CURRENT}" ] && [ -f "${SRC}/${CURRENT}/config.log" ]; then
    echo "---- last 40 lines of ${SRC}/${CURRENT}/config.log ----" >&2
    tail -n 40 "${SRC}/${CURRENT}/config.log" >&2
  fi
}
trap on_error ERR

fetch () {  # file url [fallback-url ...]
  local file="$1"; shift
  if [ ! -f "${SRC}/${file}" ]; then
    local ok=0 u
    for u in "$@"; do
      echo "Downloading ${u}"
      if curl -fL --retry 3 -o "${SRC}/${file}.part" "${u}"; then ok=1; break; fi
      echo "  not available, trying the next source"
    done
    [ "${ok}" = 1 ] || { echo "ERROR: could not download ${file}" >&2; rm -f "${SRC}/${file}.part"; return 1; }
    mv "${SRC}/${file}.part" "${SRC}/${file}"
  fi
  ( cd "${SRC}" && sha256sum "${file}" | tee -a "${ROOT}/SHA256SUMS.txt" )
}

# ---- GMP -------------------------------------------------------------------
# Rtools already ships a static GMP in its toolchain; use it unless
# BUILD_GMP=1 is set (or the toolchain has none).
if [ "${BUILD_GMP:-0}" != "1" ] && [ -f "${TC_PREFIX}/lib/libgmp.a" ] && [ -f "${TC_PREFIX}/include/gmp.h" ]; then
  echo "Using the toolchain's GMP: ${TC_PREFIX}/lib/libgmp.a"
  mkdir -p "${STAGE}/lib/pkgconfig" "${STAGE}/include"
  cp "${TC_PREFIX}/include/gmp.h" "${STAGE}/include/"
  [ -f "${TC_PREFIX}/include/gmpxx.h" ] && cp "${TC_PREFIX}/include/gmpxx.h" "${STAGE}/include/"
  cp "${TC_PREFIX}/lib/libgmp.a" "${STAGE}/lib/"
  [ -f "${TC_PREFIX}/lib/libgmpxx.a" ] && cp "${TC_PREFIX}/lib/libgmpxx.a" "${STAGE}/lib/"
  GMP_VERSION="$(sed -n 's/^#define __GNU_MP_VERSION[ \t]*\([0-9]*\).*/\1/p' "${STAGE}/include/gmp.h").$(sed -n 's/^#define __GNU_MP_VERSION_MINOR[ \t]*\([0-9]*\).*/\1/p' "${STAGE}/include/gmp.h").$(sed -n 's/^#define __GNU_MP_VERSION_PATCHLEVEL[ \t]*\([0-9]*\).*/\1/p' "${STAGE}/include/gmp.h")"
  cat > "${STAGE}/lib/pkgconfig/gmp.pc" <<EOP
prefix=${STAGE}
libdir=\${prefix}/lib
includedir=\${prefix}/include
Name: GNU MP
Description: GNU Multiple Precision Arithmetic Library
Version: ${GMP_VERSION}
Cflags: -I\${includedir}
Libs: -L\${libdir} -lgmp
EOP
else
  CURRENT="gmp-${GMP_VERSION}"
  fetch "gmp-${GMP_VERSION}.tar.xz" "https://gmplib.org/download/gmp/gmp-${GMP_VERSION}.tar.xz" "https://ftp.gnu.org/gnu/gmp/gmp-${GMP_VERSION}.tar.xz"
  rm -rf "${SRC}/gmp-${GMP_VERSION}"; tar -C "${SRC}" -xf "${SRC}/gmp-${GMP_VERSION}.tar.xz"
  ( cd "${SRC}/gmp-${GMP_VERSION}" && ./configure "${COMMON[@]}" "${GMP_EXTRA[@]}" --enable-cxx && make -j"${JOBS}" && make check -j"${JOBS}" && make install )
fi

# ---- CLN -------------------------------------------------------------------
CURRENT="cln-${CLN_VERSION}"
if [ "${REBUILD:-0}" != "1" ] && [ -f "${STAGE}/lib/libcln.a" ] && [ -f "${STAGE}/lib/pkgconfig/cln.pc" ]; then
  echo "CLN already built in ${STAGE}; skipping (set REBUILD=1 to rebuild)."
else
fetch "cln-${CLN_VERSION}.tar.bz2" "https://www.ginac.de/CLN/cln-${CLN_VERSION}.tar.bz2" "https://deb.debian.org/debian/pool/main/c/cln/cln_${CLN_VERSION}.orig.tar.bz2"
rm -rf "${SRC}/cln-${CLN_VERSION}"; tar -C "${SRC}" -xf "${SRC}/cln-${CLN_VERSION}.tar.bz2"
( cd "${SRC}/cln-${CLN_VERSION}" && \
  ./configure "${COMMON[@]}" --with-gmp="${STAGE}" CPPFLAGS="-I${STAGE}/include ${CLN_CPPFLAGS}" LDFLAGS="-L${STAGE}/lib" && \
  make -j"${JOBS}" && make install )
fi

# ---- GiNaC -----------------------------------------------------------------
# On aarch64 the Rtools pkgconf does not find the staged cln.pc; pass CLN directly.
GINAC_CLN=()
if [ "${TOOLCHAIN}" = "aarch64" ]; then
  GINAC_CLN=(CLN_CFLAGS="-I${STAGE}/include" CLN_LIBS="-L${STAGE}/lib -lcln -lgmp")
fi
CURRENT="ginac-${GINAC_VERSION}"
fetch "ginac-${GINAC_VERSION}.tar.bz2" "https://www.ginac.de/ginac-${GINAC_VERSION}.tar.bz2" "https://deb.debian.org/debian/pool/main/g/ginac/ginac_${GINAC_VERSION}.orig.tar.bz2"
rm -rf "${SRC}/ginac-${GINAC_VERSION}"; tar -C "${SRC}" -xf "${SRC}/ginac-${GINAC_VERSION}.tar.bz2"
( cd "${SRC}/ginac-${GINAC_VERSION}" && \
  ./configure "${COMMON[@]}" --disable-rpath PYTHON="${PYTHON}" "${GINAC_CLN[@]}" CPPFLAGS="-I${STAGE}/include" LDFLAGS="-L${STAGE}/lib" && \
  make -C ginac -j"${JOBS}" && make -C ginac install && \
  { make install-pkgconfigDATA 2>/dev/null || install -m 644 ginac.pc "${STAGE}/lib/pkgconfig/"; } )

# ---- check and pack ----------------------------------------------------------
CURRENT=""
for f in libgmp.a libcln.a libginac.a; do
  [ -f "${STAGE}/lib/${f}" ] || { echo "Missing ${STAGE}/lib/${f}" >&2; exit 1; }
done
cat > "${STAGE}/VERSIONS.txt" <<EOV
gmp ${GMP_VERSION}
cln ${CLN_VERSION}
ginac ${GINAC_VERSION}
toolchain ${TOOLCHAIN}, $(basename "${CC}") $("${CC}" -dumpversion)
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

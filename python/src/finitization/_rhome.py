"""Locate R when neither R_HOME is set nor ``R`` is on the PATH.

rpy2 finds R through the R_HOME environment variable, then through an ``R``
executable on the PATH (and, on Windows, the registry). Programs started from
a desktop launcher, such as MATLAB opened from the macOS Dock, often do not
inherit the shell PATH, so rpy2 fails with "Unable to determine R_HOME" even
though R is installed. This module looks in the standard installation places
and sets R_HOME before rpy2 is imported. It never overrides an R_HOME that is
already set, nor an ``R`` that is on the PATH.
"""

from __future__ import annotations

import glob
import os
import shutil
import subprocess
import sys

# R executables in common install locations (Homebrew, CRAN installers,
# Linux packages, conda). Asking the executable for its home is the most
# reliable way to get R_HOME for installs whose layout we do not hard-code.
_R_EXECUTABLES = [
    "/usr/local/bin/R",
    "/opt/homebrew/bin/R",
    "/Library/Frameworks/R.framework/Resources/bin/R",
    "/usr/bin/R",
    "/usr/lib/R/bin/R",
    "/usr/lib64/R/bin/R",
    "/opt/local/bin/R",
]

# R_HOME directories to try when no executable could be run.
_R_HOMES = [
    "/Library/Frameworks/R.framework/Resources",   # CRAN installer, macOS
    "/usr/lib/R",                                  # Debian/Ubuntu
    "/usr/lib64/R",                                # Fedora/RHEL
    "/usr/local/lib/R",
]


def _is_r_home(path: str) -> bool:
    if not path or not os.path.isdir(path):
        return False
    return (os.path.isdir(os.path.join(path, "lib"))
            or os.path.isfile(os.path.join(path, "bin", "R"))
            or os.path.isfile(os.path.join(path, "bin", "R.exe"))
            or os.path.isdir(os.path.join(path, "bin", "x64")))


def _rhome_from_exe(exe: str):
    try:
        out = subprocess.run([exe, "RHOME"], capture_output=True, text=True,
                             timeout=30, check=True).stdout.strip()
    except Exception:
        return None
    home = out.splitlines()[-1].strip() if out else ""
    return home if _is_r_home(home) else None


def _windows_candidates():
    """Newest R under the usual Program Files folders."""
    roots = [os.environ.get(v) for v in ("ProgramFiles", "ProgramW6432",
                                          "LOCALAPPDATA")]
    homes = []
    for root in filter(None, roots):
        for sub in ("R", os.path.join("Programs", "R")):
            homes += glob.glob(os.path.join(root, sub, "R-*"))

    def key(path):
        ver = os.path.basename(path)[2:]
        return [int(p) if p.isdigit() else 0 for p in ver.split(".")]

    return sorted(homes, key=key, reverse=True)


def find_r_home():
    """Return a plausible R_HOME, or None if R cannot be found."""
    exe = shutil.which("R")
    if exe:
        home = _rhome_from_exe(exe)
        if home:
            return home
    if sys.platform == "win32":
        try:                # same lookup rpy2 does, preferred to guessing
            from rpy2.situation import r_home_from_registry
            home = r_home_from_registry()
        except Exception:
            home = None
        if home and _is_r_home(home):
            return home
        for home in _windows_candidates():
            if _is_r_home(home):
                return home
        return None
    for exe in _R_EXECUTABLES:
        if os.path.isfile(exe) and os.access(exe, os.X_OK):
            home = _rhome_from_exe(exe)
            if home:
                return home
    for home in _R_HOMES + sorted(glob.glob("/opt/R/*/lib/R"), reverse=True):
        if _is_r_home(home):
            return home
    return None


def ensure_r_home() -> None:
    """Set R_HOME from the standard locations if rpy2 would not find R."""
    if os.environ.get("R_HOME"):
        return
    if shutil.which("R"):
        return              # rpy2 will ask this R for its home
    home = find_r_home()
    if home:
        os.environ["R_HOME"] = home

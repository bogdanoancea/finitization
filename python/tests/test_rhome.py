"""R must be found when it is not on the PATH (e.g. MATLAB started from the
macOS Dock, which does not inherit the shell PATH)."""

import os
import shutil
import subprocess
import sys

import pytest

from finitization import _rhome

NO_R_PATH = os.pathsep.join(p for p in ("/usr/bin", "/bin")
                            if os.path.isdir(p))


def test_find_r_home_returns_valid_home():
    home = _rhome.find_r_home()
    assert home is not None and _rhome._is_r_home(home)


def test_existing_r_home_is_kept(monkeypatch):
    monkeypatch.setenv("R_HOME", "/somewhere/else")
    _rhome.ensure_r_home()
    assert os.environ["R_HOME"] == "/somewhere/else"


@pytest.mark.skipif(sys.platform == "win32", reason="POSIX PATH layout")
def test_package_works_without_r_on_path():
    env = {k: v for k, v in os.environ.items() if k != "R_HOME"}
    env["PATH"] = NO_R_PATH
    if shutil.which("R", path=NO_R_PATH):
        pytest.skip("R is in a system directory, nothing to test")
    code = ("import os, finitization as fin; "
            "print(fin.r_version()); print(os.environ['R_HOME'])")
    out = subprocess.run([sys.executable, "-c", code], env=env,
                         capture_output=True, text=True, timeout=120)
    assert out.returncode == 0, out.stderr
    version, home = out.stdout.strip().splitlines()[-2:]
    assert version.replace(".", "").isdigit()
    assert _rhome._is_r_home(home)

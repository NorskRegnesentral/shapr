"""Tests for pyshapr and shapr version compatibility checks."""

import subprocess
import sys
import tomllib
from importlib.resources import files
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock

import pytest

import pyshapr
from pyshapr import _rutils

PYTHON_ROOT = Path(__file__).resolve().parents[2]


@pytest.mark.parametrize("installed_version", ["1.0.5", "1.1.0", "1.1.0.9001"])
def test_old_shapr_stops_explain_before_estimation(monkeypatch, installed_version):
    """An unsupported backend reports an upgrade error, not a missing package."""
    from rpy2.robjects import packages

    monkeypatch.setattr(pyshapr, "_r_ready", False)
    backend = SimpleNamespace(__version__=installed_version)
    monkeypatch.setattr(packages, "importr", Mock(return_value=backend))

    for scope in ("local", "global"):
        with pytest.raises(_rutils.ShaprVersionError) as error:
            pyshapr.explain("model", scope=scope)

        assert "requires shapr >= 1.1.1" in str(error.value)
        assert f"shapr {installed_version} is installed" in str(error.value)
        assert "install.packages('shapr')" in str(error.value)


@pytest.mark.parametrize("installed_version", ["1.1.1", "1.1.1-9000", "1.1.10", "1.2.0"])
def test_supported_shapr_loads(installed_version):
    """Accept the minimum version and newer releases and development builds."""
    _rutils._check_shapr_version(SimpleNamespace(__version__=installed_version))


def test_compatibility_policy_is_available_as_package_data():
    """The installed package exposes the policy used by runtime checks."""
    policy_resource = files("pyshapr").joinpath("compatibility.toml")

    with policy_resource.open("rb") as policy_file:
        policy = tomllib.load(policy_file)

    assert policy["shapr"]["minimum_supported"] == _rutils.MINIMUM_SHAPR_VERSION


def test_compatibility_policy_is_in_distribution_configuration():
    """Wheel and source distribution configuration include the policy."""
    with (PYTHON_ROOT / "pyproject.toml").open("rb") as pyproject_file:
        pyproject = tomllib.load(pyproject_file)

    package_data = pyproject["tool"]["setuptools"]["package-data"]["pyshapr"]
    manifest = (PYTHON_ROOT / "MANIFEST.in").read_text(encoding="utf-8")

    assert "compatibility.toml" in package_data
    assert "recursive-include src/pyshapr *.toml" in manifest


def test_readme_compatibility_table_is_current():
    """The committed README table matches the packaged compatibility policy."""
    result = subprocess.run(
        [sys.executable, "scripts/update_compatibility_table.py", "--check"],
        cwd=PYTHON_ROOT,
        check=False,
        capture_output=True,
        text=True,
    )

    assert result.returncode == 0, result.stderr


def test_sage_requires_supported_shapr_capability():
    """SAGE fails before an old backend can silently return local SHAP values."""
    setup = Mock()
    setup.formals.return_value = SimpleNamespace(names=["x_train", "x_explain", "..."])
    shapr_package = SimpleNamespace(__version__=_rutils.MINIMUM_SHAPR_VERSION, setup=setup)

    _rutils._check_shapr_feature_support(shapr_package, scope="local")

    with pytest.raises(_rutils.ShaprVersionError, match="does not support SAGE"):
        _rutils._check_shapr_feature_support(shapr_package, scope="global")


@pytest.mark.parametrize("scope", ["local", "global"])
def test_supported_shapr_capability_accepts_all_scopes(scope):
    """A SAGE-capable backend accepts local and global explanations."""
    setup = Mock()
    setup.formals.return_value = SimpleNamespace(names=["x_train", "scope", "..."])
    shapr_package = SimpleNamespace(__version__="development", setup=setup)

    _rutils._check_shapr_feature_support(shapr_package, scope=scope)


def test_importr_ignores_other_package_versions():
    """The shapr minimum does not apply to other R packages."""
    imported_package = SimpleNamespace(__version__="1.0.0")
    importr = Mock(return_value=imported_package)
    robjects = SimpleNamespace(r=lambda expression: [])

    assert _rutils._importr("utils", robjects, importr) is imported_package


def test_calling_explain_initializes_r(monkeypatch):
    """Calling the public explain proxy initializes R and delegates the call."""
    explain_impl = Mock()
    ensure_r_ready = Mock()
    monkeypatch.setattr(pyshapr, "_explain_impl", explain_impl)
    monkeypatch.setattr(pyshapr, "ensure_r_ready", ensure_r_ready)

    pyshapr.explain("model", scope="local")

    ensure_r_ready.assert_called_once_with()
    explain_impl.assert_called_once_with("model", scope="local")


def test_importing_explain_does_not_initialize_r(monkeypatch):
    """Importing the public explain proxy remains independent of R."""
    ensure_r_ready = Mock()
    monkeypatch.setattr(pyshapr, "ensure_r_ready", ensure_r_ready)

    from pyshapr import explain

    assert explain is pyshapr.explain
    ensure_r_ready.assert_not_called()

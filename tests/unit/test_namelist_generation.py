#!/usr/bin/env python3
"""Unit tests for the namelist generation module."""

import os
import re
from pathlib import Path
from unittest.mock import patch

import f90nml
import pytest
import tomli
import tomlkit

from tactus.config_parser import ConfigParserDefaults, ParsedConfig
from tactus.namelist import (
    InvalidNamelistTargetError,
    NamelistGenerator,
    NamelistIntegrator,
    _resolve_namelist_path,
)
from tactus.tasks.canari import canari_iprsa, canari_namelists, snow_analysis


@pytest.fixture
def config_platform():
    """Set the platform specific configuration."""
    return tomli.loads(
        """
        [boundaries]
            bdmodel = "ifs"
        [general]
            case = "test_case"
            os_macros = ["USER", "HOME", "PWD"]
            cnmexp = "HARM"
            bdint = "PT3H"
            cycle = "CY46h1"
            accept_static_namelists = false
        [general.times]
            basetime = "2000-01-01T00:00:00Z"
            validtime = "2000-01-02T00:00:00Z"
            list = ["2000-01-01T00:00:00Z"]
        [platform]
            foo = "bar"
        [system]
            hei = "hopp"
        [domain]
            name = "DEMO_100_2500m"
            nimax = 89
            njmax = 109
            ilone = 11
            ilate = 11
            gridtype = "linear"
            tstep = 72
        [macros.select.default]
            gen_macros = ["boundaries.bdmodel"]
            group_macros = ["platform", "system"]
            os_macros = ["USER", "HOME", "PWD"]
        """
    )


@pytest.fixture
def parsed_config(config_platform):
    return ParsedConfig(
        config_platform, json_schema=ConfigParserDefaults.MAIN_CONFIG_JSON_SCHEMA
    )


@pytest.fixture(params=["pgd", "prep", "forecast"])
def _nlgen_surfex(parsed_config, tmp_directory, request):
    """Test namelist generation for surfex."""
    nam_type = request.param
    nlgen = NamelistGenerator(parsed_config, "surfex")
    output_file = f"{tmp_directory}/EXSEG1.nam"
    if os.path.exists(output_file):
        os.remove(output_file)
    nlgen.load(nam_type)
    nlres = nlgen.assemble_namelist(nam_type)
    assert int(nlres["NAM_IO_OFFLINE"]["NHALO"]) == 0
    if nam_type == "pgd":
        assert int(nlres["NAM_CONF_PROJ_GRID"]["NIMAX"]) == 89


class TestNamelistGenerator:
    """Test NamelistGenerator."""

    def test_nlgen_master(self, parsed_config, tmp_directory):
        """Test namelist generation for master."""
        config_patch = tomlkit.parse(
            """
        [namelist_update.master.all_targets]
            namct0 = { bar = "foo" }
        [namelist_update.master.forecast]
            namct0 = { foo = "bar" }
        """
        )
        config = parsed_config.copy(update=config_patch)
        nlgen = NamelistGenerator(config, "master")
        output_file = f"{tmp_directory}/fort.4"
        nlgen.generate_namelist("forecast", output_file)
        assert os.path.exists(output_file)
        nl = NamelistIntegrator(config).ftn2dict(output_file)
        assert nl["NAMCT0"]["FOO"] == "bar"
        assert nl["NAMCT0"]["BAR"] == "foo"

    def test_nlgen_master_from_static(self, parsed_config, tmp_directory):

        # Create the static namelist
        config_patch = tomlkit.parse(
            """
        [general]
            accept_static_namelists = false
        [namelist_update.master.forecast.namct0]
            larome = false
        """
        )
        config = parsed_config.copy(update=config_patch)
        nlgen = NamelistGenerator(config, "master")
        output_file = f"{tmp_directory}/namelist_master_forecast"
        nlgen.generate_namelist("forecast", output_file)

        # Create the new namelist from the static namelist
        # and modify larome
        config_patch = tomlkit.parse(
            f"""
        [general]
            accept_static_namelists = true
        [namelist_update.master.forecast.namct0]
            larome = true
        [system]
          namelists = "{tmp_directory}"
        """
        )
        config = parsed_config.copy(update=config_patch)
        nlgen = NamelistGenerator(config, "master")
        output_file = f"{tmp_directory}/output_from_static_namelist"
        nlgen.generate_namelist("forecast", output_file)
        nl = NamelistIntegrator(config).ftn2dict(output_file)
        assert nl["NAMCT0"]["LAROME"]

    @pytest.mark.usefixtures("_nlgen_surfex")
    def test_nlgen_surfex(self):
        """Test namelist generation for surfex."""

    def test_nlgen_invalid_target(self, parsed_config, tmp_directory):
        """Test namelist generation for non-existing target."""
        nlgen = NamelistGenerator(parsed_config, "master")
        output_file = f"{tmp_directory}/fort.4"
        with pytest.raises(InvalidNamelistTargetError):
            nlgen.generate_namelist("analysis", output_file)

    def test_nlgen_timesteps(self, tmp_directory, default_config):
        # basic config file from config.toml
        task_config = default_config

        # modify time intervals
        config_patch = tomlkit.parse(
            """
        [general.output_settings]
            history = ["PT0H:PT4H:PT2H", "PT4H:PT6H:PT1H"]
            fullpos = "PT1H"
        """
        )
        task_config = task_config.copy(update=config_patch)

        # generate and write namelist
        nlgen = NamelistGenerator(task_config, "master")
        output_file = f"{tmp_directory}/fort.4"
        if os.path.exists(output_file):
            os.remove(output_file)
        nlgen.generate_namelist("forecast", output_file)

        # Check if output exists and is as expected
        assert os.path.exists(output_file)
        nl = NamelistIntegrator(task_config).ftn2dict(output_file)

        assert nl["NAMCT0"]["NHISTS"] == [5, 0, 96, 192, 240, 288]
        assert nl["NAMCT0"]["NPOSTS"] == [7, 0, 48, 96, 144, 192, 240, 288]


class TestResolveNamelistPath:
    """Tests for _resolve_namelist_path."""

    def test_returns_config_path_when_found(self, tmp_path):
        """ConfigPaths.path_from_subpath succeeds — its result is returned directly."""
        expected = tmp_path / "namelists" / "master.yml"
        expected.parent.mkdir(parents=True)
        expected.touch()

        with patch(
            "tactus.namelist.ConfigPaths.path_from_subpath", return_value=expected
        ):
            result = _resolve_namelist_path("master.yml")

        assert result == expected

    def test_raises_file_not_found_when_config_raises(self, tmp_path):
        """RuntimeError from ConfigPaths is turned into a FileNotFoundError.

        The fallback lookup (for ``assemble_master.yml``) is only used to build
        a helpful diagnostic message listing available assemble files; it does
        not change the fact that the original path could not be resolved.
        """
        search_path = tmp_path / "namelists" / "assemble_master.yml"
        search_path.parent.mkdir(parents=True)
        search_path.touch()

        with (
            patch(
                "tactus.namelist.ConfigPaths.path_from_subpath",
                side_effect=[RuntimeError("not found"), search_path],
            ),
            pytest.raises(FileNotFoundError),
        ):
            _resolve_namelist_path("namelists/master.yml")

    def test_accepts_path_object_as_input(self, tmp_path):
        """A Path object is accepted in addition to a plain string."""
        expected = tmp_path / "x.yml"
        expected.touch()

        with patch(
            "tactus.namelist.ConfigPaths.path_from_subpath", return_value=expected
        ):
            result = _resolve_namelist_path(Path("x.yml"))

        assert result == expected

    def test_propagates_error_when_fallback_search_also_fails(self):
        """RuntimeError from the diagnostic assemble_master.yml lookup is not swallowed."""
        with (
            patch(
                "tactus.namelist.ConfigPaths.path_from_subpath",
                side_effect=RuntimeError("not found"),
            ),
            pytest.raises(RuntimeError),
        ):
            _resolve_namelist_path("nonexistent.yml")


@pytest.mark.parametrize("surfex", [True, False])
def test_canari_namelists(default_config, tmp_path, monkeypatch, surfex):
    """With SURFEX CANARI runs the SURFEX OI, without it the ISBA analysis (LAEICS)."""
    monkeypatch.chdir(tmp_path)
    config = default_config.copy(update={"general": {"surfex": surfex}})

    canari_namelists(config, ext_sst=False, surfex=surfex)

    # f90nml cannot read the whole fort.4 back (YFAL and then YFAL%NBITS in NAMFA)
    block = re.search(
        r"&nactex\b.*?^\s*/", Path("fort.4").read_text(), re.I | re.M | re.S
    )
    nactex = f90nml.reads(block.group(0))["NACTEX"]
    assert nactex["LAEICS_SX"] is surfex
    assert nactex["LAEICS"] is not surfex
    assert Path("EXSEG1.nam").exists() is surfex


@pytest.mark.parametrize(("csc", "spectral_q"), [("AROME", False), ("ALARO", True)])
def test_canari_namelists_humidity(
    default_config, tmp_path, monkeypatch, csc, spectral_q
):
    """CANARI reads the specific humidity as the forecast of the CSC writes it."""
    monkeypatch.chdir(tmp_path)
    config = default_config.copy(update={"general": {"csc": csc}})

    canari_namelists(config)

    block = re.search(
        r"&namgfl\b.*?^\s*/", Path("fort.4").read_text(), re.I | re.M | re.S
    )
    yq_nl = f90nml.reads(block.group(0))["NAMGFL"]["YQ_NL"]
    assert yq_nl["LSP"] is spectral_q
    assert yq_nl["LGP"] is not spectral_q


@pytest.mark.parametrize("ext_sst", [True, False])
def test_canari_namelists_ext_sst(default_config, tmp_path, monkeypatch, ext_sst):
    """With the external SST CANARI replaces the SST by it (RCLISST=1)."""
    monkeypatch.chdir(tmp_path)

    canari_namelists(default_config, ext_sst=ext_sst)

    block = re.search(
        r"&nactex\b.*?^\s*/", Path("fort.4").read_text(), re.I | re.M | re.S
    )
    nactex = f90nml.reads(block.group(0))["NACTEX"]
    assert nactex.get("LECSST", False) is ext_sst
    assert nactex["RCLISST"] == (1.0 if ext_sst else 0.05)


@pytest.mark.parametrize(("csc", "soda"), [("AROME", False), ("HARMONIE_AROME", True)])
def test_canari_namelists_soda(default_config, tmp_path, monkeypatch, csc, soda):
    """HARMONIE-AROME analyses the .sfx with SODA, AROME with oi_control."""
    monkeypatch.chdir(tmp_path)
    config = default_config.copy(update={"general": {"csc": csc}})

    canari_namelists(config)

    block = re.search(
        r"&nactex\b.*?^\s*/", Path("fort.4").read_text(), re.I | re.M | re.S
    )
    nactex = f90nml.reads(block.group(0))["NACTEX"]
    assert nactex.get("LL_SODA", False) is soda
    assert nactex["LAEICS_SX"] is not soda
    assert nactex["LAEICS"] is False
    nam_assim = f90nml.read("EXSEG1.nam")["NAM_ASSIM"]
    assert nam_assim.get("LASSIM", False) is soda
    assert nam_assim["LRELCLIMSNOW"] is False
    if soda:
        assert nam_assim["CASSIM_SEA"] == "INPUT"
        assert nam_assim["LEXTRAP_SEA"] is False


@pytest.mark.parametrize(
    ("basetime", "snow", "reset"),
    [
        ("2025-02-09T06:00:00Z", True, False),
        ("2025-02-09T03:00:00Z", False, False),
        ("2025-09-01T06:00:00Z", True, True),
    ],
)
def test_canari_namelists_snow(
    default_config, tmp_path, monkeypatch, basetime, snow, reset
):
    """CANARI and SODA analyse the snow only at da.surface.snow_analysis_times."""
    monkeypatch.chdir(tmp_path)
    config = default_config.copy(
        update={
            "general": {"csc": "HARMONIE_AROME", "times": {"basetime": basetime}},
            "da": {"surface": {"snow_analysis_times": ["PT6H"]}},
        }
    )
    assert snow_analysis(config) is snow

    canari_namelists(config, snow=snow_analysis(config))

    block = re.search(
        r"&nactex\b.*?^\s*/", Path("fort.4").read_text(), re.I | re.M | re.S
    )
    assert f90nml.reads(block.group(0))["NACTEX"]["LAESNM"] is snow
    nam_assim = f90nml.read("EXSEG1.nam")["NAM_ASSIM"]
    assert nam_assim["LAESNM"] is snow
    assert nam_assim.get("LSDPSMIN", False) is snow
    assert nam_assim.get("LSDPSINI", False) is reset
    assert nam_assim["LRELCLIMSNOW"] is False


def test_canari_iprsa_snow():
    """The snow analysis (NASN, column 8) has the predictors of HARMONIE: 80, 92."""
    nvnumax = 284
    iprsa = canari_iprsa()
    assert iprsa[7 * nvnumax : 7 * nvnumax + 3] == [80, 92, 2147483647]
    assert iprsa[4 * nvnumax] == 39


def test_snow_analysis_default(default_config):
    """Without da.surface.snow_analysis_times there is no snow analysis."""
    config = default_config.copy(
        update={"general": {"times": {"basetime": "2025-02-09T06:00:00Z"}}}
    )
    assert snow_analysis(config) is False


if __name__ == "__main__":
    pytest.main()

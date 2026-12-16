"""Tests for the IAL-data fetching task, suite and fetch-data command."""

import argparse
import os
import sys
from pathlib import Path

import pytest

from tactus.argparse_wrapper import get_args_parser
from tactus.commands_functions import create_fetch_data_exp
from tactus.config_parser import ConfigParserDefaults, ParsedConfig
from tactus.tasks.fetch_data import IALDataFetch
from tactus.toolbox import Platform

# Captured at collection, before test_tasks.py mocks execute for the session
_ORIGINAL_EXECUTE = IALDataFetch.execute

# ---------------------------------------------------------------------------
# fetch-data command
# ---------------------------------------------------------------------------


def test_fetch_data_parser_defaults():
    """Check default arguments for the fetch-data subcommand."""
    parser = get_args_parser()
    args = parser.parse_args(["fetch-data"])

    assert args.run_command is create_fetch_data_exp
    assert args.data_dir is None
    assert args.ial_data_version is None
    assert args.ial_data_repo is None
    assert args.dvc_targets is None
    assert args.output_file is None
    assert args.start_suite is True
    assert args.case is None


def test_fetch_data_parser_accepts_expected_options():
    """Check explicitly provided fetch-data command options."""
    parser = get_args_parser()
    args = parser.parse_args([
        "fetch-data",
        "--data-dir",
        "/some/dir",
        "--ial-data-version",
        "v1.0",
        "--ial-data-repo",
        "foo",
        "--target",
        "data/ncdir",
        "--target",
        "data/rrtm",
        "-o",
        "fetch.toml",
        "--case-name",
        "my_fetch",
        "-d",
        "-k",
        "-e",
    ])

    assert args.data_dir == "/some/dir"
    assert args.ial_data_version == "v1.0"
    assert args.ial_data_repo == "foo"
    assert args.dvc_targets == ["data/ncdir", "data/rrtm"]
    assert args.output_file == "fetch.toml"
    assert args.case == "my_fetch"
    assert args.start_suite is False
    assert args.keep_def_file is True
    assert args.expand_config is True


@pytest.fixture
def captured_create_exp(monkeypatch):
    """Replace create_exp and capture its arguments."""
    captured = {}

    def fake_create_exp(args, config):
        captured["args"] = args
        captured["config"] = config

    monkeypatch.setattr("tactus.commands_functions.create_exp", fake_create_exp)
    return captured


def test_create_fetch_data_exp_sets_config_and_modifications(
    default_config, captured_create_exp, tmp_path, monkeypatch
):
    """Check command line arguments end up in the fetch_data config section."""
    monkeypatch.chdir(tmp_path)
    parser = get_args_parser()
    args = parser.parse_args([
        "fetch-data",
        "--data-dir",
        "relative/dir",
        "--ial-data-version",
        "v1.0",
        "--ial-data-repo",
        "foo",
        "--target",
        "data/ncdir",
    ])

    create_fetch_data_exp(args, default_config)

    config = captured_create_exp["config"]
    assert config["fetch_data.ial_data_dir"] == str((tmp_path / "relative/dir").resolve())
    assert config["fetch_data.ial_data_git_version"] == "v1.0"
    assert config["fetch_data.ial_data_git_repo"] == "foo"
    assert list(config["fetch_data.dvc_targets"]) == ["data/ncdir"]
    assert args.config_mods == [
        "tactus/data/config_files/modifications/@HOST@.toml",
        "tactus/data/config_files/modifications/fetch_data_suite.toml",
    ]


def test_create_fetch_data_exp_keeps_macros_and_defaults(
    default_config, captured_create_exp
):
    """Check macros in --data-dir are kept and other values default to the config."""
    parser = get_args_parser()
    args = parser.parse_args(["fetch-data", "--data-dir", "@SCRATCH@/IAL-data"])

    create_fetch_data_exp(args, default_config)

    config = captured_create_exp["config"]
    # Macros are not resolved by the command, but by the task
    assert config["fetch_data.ial_data_dir"] == "@SCRATCH@/IAL-data"
    assert (
        config["fetch_data.ial_data_git_version"]
        == default_config["fetch_data.ial_data_git_version"]
    )
    assert (
        config["fetch_data.ial_data_git_repo"]
        == default_config["fetch_data.ial_data_git_repo"]
    )


def test_command_namespace_without_optional_arguments(
    default_config, captured_create_exp
):
    """Check a minimal Namespace (as used by other callers) is accepted."""
    args = argparse.Namespace(
        data_dir=None, ial_data_version=None, ial_data_repo=None, dvc_targets=None
    )
    create_fetch_data_exp(args, default_config)
    assert (
        captured_create_exp["config"]["fetch_data.ial_data_dir"] == "@CASEDIR@/IAL-data"
    )


# ---------------------------------------------------------------------------
# IALDataFetch task
# ---------------------------------------------------------------------------


@pytest.fixture
def fetch_task(default_config, tmp_path):
    """Return a factory creating an IALDataFetch task."""

    def _create(**fetch_data):
        settings = {
            "ial_data_dir": str(tmp_path / "IAL-data"),
            "ial_data_git_repo": "git@example.com:foo/IAL-data.git",
            "ial_data_git_version": "v1.0",
        }
        settings.update(fetch_data)
        config = default_config.copy(
            update={
                "fetch_data": settings,
                "system": {"wrk": str(tmp_path / "wrk")},
                "platform": {"unix_group": ""},
            }
        )
        return IALDataFetch(config)

    return _create


def test_task_clones_when_dir_does_not_exist(fetch_task, tmp_path):
    task = fetch_task()
    data_dir = tmp_path / "IAL-data"

    assert task.git_commands() == [
        f"git clone git@example.com:foo/IAL-data.git {data_dir}",
        f"cd {data_dir}; git checkout v1.0",
        f"cd {data_dir}; "
        "if git symbolic-ref -q HEAD > /dev/null; then git pull --ff-only; fi",
    ]
    assert task.dvc_command() == f"cd {data_dir}; {task.dvc_bin} pull"


def test_task_updates_existing_clone(fetch_task, tmp_path):
    (tmp_path / "IAL-data" / ".git").mkdir(parents=True)
    task = fetch_task()

    cmds = task.git_commands()
    assert cmds[0] == f"cd {tmp_path / 'IAL-data'}; git fetch --tags origin"
    assert not any("git clone" in cmd for cmd in cmds)


def test_task_refuses_non_empty_non_git_dir(fetch_task, tmp_path):
    (tmp_path / "IAL-data").mkdir()
    (tmp_path / "IAL-data" / "something").touch()
    task = fetch_task()

    with pytest.raises(RuntimeError, match="is not a git repository"):
        task.git_commands()


def test_task_dvc_targets_and_jobs(fetch_task, tmp_path):
    task = fetch_task(dvc_targets=["data/ncdir", "data/rrtm/@CYCLE@"], dvc_jobs=4)
    cycle = task.platform.substitute("@CYCLE@")

    assert task.dvc_command() == (
        f"cd {tmp_path / 'IAL-data'}; {task.dvc_bin} pull --jobs 4 --recursive "
        f"data/ncdir data/rrtm/{cycle}"
    )


def test_task_execute_runs_git_then_dvc(fetch_task, monkeypatch):
    task = fetch_task()
    ran = []
    monkeypatch.setattr(
        "tactus.tasks.fetch_data.BatchJob.run", lambda _self, cmd: ran.append(cmd)
    )

    _ORIGINAL_EXECUTE(task)

    assert ran == [*task.git_commands(), task.dvc_config_command(), task.dvc_command()]


def test_task_keeps_dvc_state_in_clone(fetch_task, tmp_path):
    data_dir = tmp_path / "IAL-data"
    assert fetch_task().dvc_config_command() == (
        f"cd {data_dir}; {fetch_task().dvc_bin} config --local "
        f"core.site_cache_dir {data_dir}/.dvc/tmp/site_cache"
    )


def test_task_uses_dvc_installed_with_tactus(fetch_task):
    assert fetch_task().dvc_bin == os.path.join(os.path.dirname(sys.executable), "dvc")


# ---------------------------------------------------------------------------
# fetch_data.toml modification
# ---------------------------------------------------------------------------


def test_fetch_data_modification_sets_static_data(default_config):
    """Check fetch_data.toml makes static_data point to the fetched data."""
    mod_file = (
        Path(__file__).parents[2]
        / "tactus/data/config_files/modifications/fetch_data.toml"
    )
    mod = ParsedConfig.from_file(mod_file, json_schema={})
    config = default_config.copy(
        update={"fetch_data": {"ial_data_dir": "/some/IAL-data"}}
    )
    config = config.copy(update=mod)

    assert config["suite_control.fetch_data"] is True
    assert Platform(config).substitute("@STATIC_DATA@") == "/some/IAL-data/data"


def test_atos_static_data_follows_ial_data_layout():
    """Check the ATOS static data paths point to the IAL-data layout.

    Data not yet in IAL-data stay on the tactus static data, also when
    static_data points to a fetched clone.
    """
    config = ParsedConfig.from_file(
        ConfigParserDefaults.PACKAGE_CONFIG_PATH,
        json_schema=ConfigParserDefaults.MAIN_CONFIG_JSON_SCHEMA,
        host="atos_bologna",
    )
    config = config.copy(
        update={
            "platform": {"static_data": "@IAL_DATA_DIR@/data"},
            "fetch_data": {"ial_data_dir": "/some/IAL-data"},
        }
    )
    platform = Platform(config)

    ial_data = "/some/IAL-data/data"
    assert platform.substitute("@RRTM_DIR@") == f"{ial_data}/rrtm/bin"
    assert platform.substitute("@NCDIR@") == f"{ial_data}/rrtm/nc"
    assert platform.substitute("@RTTOV_COEFDIR@") == f"{ial_data}/rtcoef/rttov/"
    assert platform.substitute("@ECLIPSE_DATA_DIR@") == f"{ial_data}/sun_moon"
    assert (
        platform.substitute("@ECOCLIMAP_BIN_DIR@")
        == f"{ial_data}/surfex/ecoclimap_covers"
    )
    assert platform.substitute("@PHYSIODATA@") == "/ec/project/accord/IAL-physiodata/data"
    for macro in ["@BATOR_DIR@", "@CLIMATE_FIELDS_MIR@", "@WINDFARM_PATH@"]:
        assert platform.substitute(macro).startswith("/ec/project/accord/tactus/")


def test_climate_fields_mir_defaults_to_static_data():
    """Check climate_fields_mir defaults to the static data of the host."""
    config = ParsedConfig.from_file(
        ConfigParserDefaults.PACKAGE_CONFIG_PATH,
        json_schema=ConfigParserDefaults.MAIN_CONFIG_JSON_SCHEMA,
        host="lumi",
    )
    platform = Platform(config)

    assert platform.substitute("@CLIMATE_FIELDS_MIR@") == platform.substitute(
        "@STATIC_DATA@/climate_fields_mir"
    )
    assert platform.substitute(config["mars.i7u4.gg_oro_source"]).startswith(
        platform.substitute("@CLIMATE_FIELDS_MIR@/")
    )


@pytest.mark.parametrize(
    ("host", "expected"),
    [
        ("atos_bologna", "/ec/project/accord/tactus/climate/ECOCLIMAP-SG-ML"),
        ("lumi", "@PHYSIODATA@/ECOCLIMAP-SG-ML"),
    ],
)
def test_ecoclimapsgml_data_path(host, expected):
    """Check use_ecoclimapsgml.toml reads ECOCLIMAP-SG-ML from the host path."""
    config = ParsedConfig.from_file(
        ConfigParserDefaults.PACKAGE_CONFIG_PATH,
        json_schema=ConfigParserDefaults.MAIN_CONFIG_JSON_SCHEMA,
        host=host,
    )
    mod_file = (
        Path(__file__).parents[2]
        / "tactus/data/config_files/modifications/pgd/use_ecoclimapsgml.toml"
    )
    config = config.copy(update=ParsedConfig.from_file(mod_file, json_schema={}))
    platform = Platform(config)

    assert platform.substitute("@ECOSG_DATA_PATH@") == platform.substitute(expected)

#!/usr/bin/env python3
"""Smoke tests."""

import itertools
import os
import shutil
from contextlib import redirect_stderr, redirect_stdout, suppress
from io import StringIO
from unittest import mock

import pytest

from tactus import GeneralConstants
from tactus.__main__ import main
from tactus.argparse_wrapper import get_args_parser
from tactus.config_parser import (
    ConfigFileValidationError,
    ConfigParserDefaults,
    ParsedConfig,
)
from tactus.host_actions import HostNotFoundError
from tactus.submission import NoSchedulerSubmission, TaskSettings
from tactus.toolbox import Platform


@pytest.fixture(name="config_path", scope="module")
def fixture_config_path(tmp_path_factory: pytest.TempPathFactory):
    main_configs_test_dir = tmp_path_factory.getbasetemp() / "config_files"
    main_configs_test_dir.mkdir(exist_ok=True)
    shutil.copy(ConfigParserDefaults.PACKAGE_CONFIG_PATH, main_configs_test_dir)

    config_includes_test_dir = (
        main_configs_test_dir / ConfigParserDefaults.PACKAGE_INCLUDE_DIR.name
    )
    shutil.rmtree(config_includes_test_dir, ignore_errors=True)
    shutil.copytree(ConfigParserDefaults.PACKAGE_INCLUDE_DIR, config_includes_test_dir)

    return main_configs_test_dir / ConfigParserDefaults.PACKAGE_CONFIG_PATH.name


@pytest.fixture(scope="module")
def _module_mockers(
    module_mocker, default_config, config_path, tmp_path_factory: pytest.TempPathFactory
):
    # Patching ConfigParserDefaults.CONFIG_PATH so tests use the generated config
    module_mocker.patch(
        "tactus.config_parser.ConfigParserDefaults.__class__.__setattr__",
        new=type.__setattr__,
    )
    module_mocker.patch(
        "tactus.config_parser.ConfigParserDefaults.CONFIG_PATH", new=config_path
    )

    original_no_scheduler_submission_submit_method = NoSchedulerSubmission.submit
    original_submission_task_settings_parse_job = TaskSettings.parse_job
    original_platform_evaluate_function = Platform.evaluate

    def new_default_config(*args, **kwargs):
        return default_config

    module_mocker.patch(
        "tactus.config_parser.ParsedConfig.from_file", new=new_default_config
    )

    def new_no_scheduler_submission_submit_method(*args, **kwargs):
        """Wrap the original method to catch ."""
        with suppress(RuntimeError):
            original_no_scheduler_submission_submit_method(*args, **kwargs)

    def new_submission_task_settings_parse_job(self, **kwargs):
        kwargs["task_job"] = tmp_path_factory.getbasetemp() / "task_job.txt"
        with suppress(RuntimeError):
            original_submission_task_settings_parse_job(self, **kwargs)

    def new_platform_evaluate_function(self, *args, **kwargs):
        with suppress(TypeError):
            original_platform_evaluate_function(self, *args, **kwargs)

    module_mocker.patch(
        "tactus.submission.NoSchedulerSubmission.submit",
        new=new_no_scheduler_submission_submit_method,
    )
    module_mocker.patch("tactus.scheduler.ecflow")
    module_mocker.patch(
        "tactus.toolbox.Platform.evaluate", new=new_platform_evaluate_function
    )

    def _make_ecflow_node(path="/mock"):
        node = mock.MagicMock()
        node.get_abs_node_path.return_value = path
        node.add_family.side_effect = lambda n: _make_ecflow_node(f"{path}/{n}")
        node.add_task.side_effect = lambda n: _make_ecflow_node(f"{path}/{n}")
        return node

    ecflow_base_mock = module_mocker.patch("tactus.suites.base.ecflow")
    defs_mock = mock.MagicMock()
    defs_mock.add_suite.side_effect = lambda n: _make_ecflow_node(f"/{n}")
    ecflow_base_mock.Defs.return_value = defs_mock
    module_mocker.patch(
        "tactus.submission.TaskSettings.parse_job",
        new=new_submission_task_settings_parse_job,
    )
    module_mocker.patch("shutil.chown")


def test_package_executable_is_in_path():
    assert shutil.which(GeneralConstants.PACKAGE_NAME)


@pytest.mark.parametrize("argv", [[], None])
def test_cannot_run_without_arguments(argv):
    with redirect_stderr(StringIO()), pytest.raises(SystemExit, match="2"):
        main(argv)


@pytest.mark.usefixtures("_module_mockers")
def test_correct_config_is_in_use(config_path, mocker):
    mocker.patch("sys.exit")
    args = get_args_parser().parse_args(["run"])
    assert config_path.is_file()
    assert args.config_file == config_path


@pytest.mark.usefixtures("_module_mockers")
class TestMainShowCommands:
    def test_show_config_command(self):
        with redirect_stdout(StringIO()):
            main(["show", "config"])
            main([
                "show",
                "config",
                "--config-file",
                ConfigParserDefaults.PACKAGE_CONFIG_PATH.as_posix(),
                "-e",
            ])

    def test_show_config_schema_command(self):
        with redirect_stdout(StringIO()):
            main(["show", "config-schema"])

    def test_show_config_command_stretched_time(self):
        """Test again, mocking time.time so the total elapsed time is greater than 60s."""

        def fake_time():
            for new in itertools.count():
                yield 100 * new

        with (
            mock.patch("time.time", mock.MagicMock(side_effect=fake_time())),
            redirect_stdout(StringIO()),
        ):
            main(["show", "config"])

    def test_show_namelist_command(self, tmp_path_factory):
        output_file = f"{tmp_path_factory.getbasetemp().as_posix()}/fort.4"
        main(["show", "namelist", "-t", "surfex", "-n", "forecast", "-o", output_file])


@pytest.mark.usefixtures("_module_mockers")
def test_run_task_command(default_config, tmp_path):
    main([
        "run",
        "--task",
        "Forecast",
        "--template",
        str(GeneralConstants.PACKAGE_DIRECTORY / "tactus/templates/stand_alone.py"),
        "--job",
        f"{tmp_path.as_posix()}/forecast.job",
        "-o",
        f"{tmp_path.as_posix()}/forecast.log",
        "--create-only",
    ])


@pytest.mark.usefixtures("_module_mockers")
def test_remove_command(tmp_path):
    main([
        "remove",
        "unexisting_file",
    ])


@pytest.mark.usefixtures("_module_mockers")
def test_start_suite_command():
    os.environ["TACTUS_HOST"] = "atos_bologna"
    with suppress(FileNotFoundError, HostNotFoundError, ConfigFileValidationError):
        main([
            "start",
            "suite",
            "--config-file",
            ConfigParserDefaults.PACKAGE_CONFIG_PATH.as_posix(),
        ])
    del os.environ["TACTUS_HOST"]


@pytest.mark.usefixtures("_module_mockers")
def test_replace_node_command():
    os.environ["TACTUS_HOST"] = "atos_bologna"
    with suppress(FileNotFoundError, HostNotFoundError, ConfigFileValidationError):
        main(["replace", "--ecf-node", "/"])
    del os.environ["TACTUS_HOST"]


@pytest.mark.usefixtures("_module_mockers")
def test_case_command(tmp_path):
    output_file = f"{tmp_path.as_posix()}/case_config.toml"
    os.environ["TACTUS_HOST"] = "atos_bologna"
    with suppress(FileNotFoundError, HostNotFoundError, ConfigFileValidationError):
        main([
            "case",
            "--config-file",
            ConfigParserDefaults.PACKAGE_CONFIG_PATH.as_posix(),
            "--output",
            output_file,
            "--case-name",
            "smoke_test_case",
            "-e",
        ])
    del os.environ["TACTUS_HOST"]


def test_case_command_missing_config_file_errors():
    """`tactus case` should error out when --config-file is not provided."""
    stderr = StringIO()
    with redirect_stderr(stderr), pytest.raises(SystemExit, match="2"):
        main(["case"])
    assert "--config-file" in stderr.getvalue()


def test_register_plugin_from_command_line(tmp_directory):
    """Test registering a plugin from the command line."""
    plugin_name = "extension_cmd"
    plugin_path = f"{tmp_directory}/"
    output_file = f"{tmp_directory}/case_config_plugin_from_cmd_line.toml"

    main([
        "case",
        "--config-file",
        ConfigParserDefaults.PACKAGE_CONFIG_PATH.as_posix(),
        "--output",
        output_file,
        "--case-name",
        "plugin_test_case",
        "--plugin-path",
        plugin_path,
        "--plugin-name",
        plugin_name,
    ])

    print(output_file)
    with open(output_file, "r") as f:
        config_content = f.read()
        print(config_content)

    config_plg = ParsedConfig.from_file(
        output_file, json_schema={}
    )
    print("general", config_plg["general"])
    print("general.plugin_registry", config_plg["general.plugin_registry"])
    assert config_plg["general.plugin_registry.plugins"] == {plugin_name: plugin_path}


@pytest.mark.usefixtures("_module_mockers")
def test_doc_config_command():
    with redirect_stdout(StringIO()):
        main(["doc", "config"])


def test_integrate_namelists_command():
    args = [
        "namelist",
        "integrate",
        "--namelist",
        "tactus/data/namelists/unit_testing/nl_master_base",
        "--output",
        os.devnull,
    ]
    main(args)


@pytest.mark.usefixtures("_module_mockers")
def test_convert_namelists_command(tmp_path):
    output_yml = f"{tmp_path.as_posix()}/nl_master_base.49t2.yml"

    args = [
        "namelist",
        "convert",
        "--namelist",
        "tactus/data/namelists/unit_testing/nl_master_base.yml",
        "--output",
        output_yml,
        "--from-cycle",
        "CY48t2",
        "--to-cycle",
        "CY49t2",
        "--format",
        "yaml",
    ]
    main(args)


@pytest.mark.usefixtures("_module_mockers")
def test_format_namelists_command(tmp_path):
    output_yml = f"{tmp_path.as_posix()}/nl_master_base.format.yml"

    args = [
        "namelist",
        "format",
        "--namelist",
        "tactus/data/namelists/unit_testing/nl_master_base.yml",
        "--output",
        output_yml,
        "--format",
        "yaml",
    ]
    main(args)

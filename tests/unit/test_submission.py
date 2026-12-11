#!/usr/bin/env python3
"""Unit tests for the config file parsing module."""

import subprocess
from contextlib import suppress
from pathlib import Path

import pytest
import tomlkit

from tactus.config_parser import ConfigParserDefaults, ParsedConfig
from tactus.derived_variables import derived_variables, set_times
from tactus.submission import NoSchedulerSubmission, ProcessorLayout, TaskSettings


@pytest.fixture
def minimal_raw_config():
    return tomlkit.parse(
        """
        [general]
            times.list = ["2000-01-01T00:00:00Z"]
        [system]
            wrk = "/tmp/@YYYY@@MM@@DD@_@HH@"
        """
    )


@pytest.fixture
def raw_config_with_task(minimal_raw_config):
    rtn = minimal_raw_config.copy()
    rtn.update({"task": {}})
    return rtn


@pytest.fixture
def parsed_config_with_task(raw_config_with_task):
    return ParsedConfig(
        raw_config_with_task, json_schema=ConfigParserDefaults.MAIN_CONFIG_JSON_SCHEMA
    )


@pytest.fixture
def _module_mockers(module_mocker):
    # Patching ConfigParserDefaults.CONFIG_PATH so tests use the generated config
    original_submission_task_settings_parse_job = TaskSettings.parse_job

    def new_submission_task_settings_parse_job(self, **kwargs):
        with suppress(RuntimeError):
            original_submission_task_settings_parse_job(self, **kwargs)

    module_mocker.patch(
        "tactus.submission.TaskSettings.parse_job",
        new=new_submission_task_settings_parse_job,
    )


@pytest.mark.usefixtures("_module_mockers")
class TestSubmission:
    def test_config_can_be_instantiated(self, parsed_config_with_task):
        assert isinstance(parsed_config_with_task, ParsedConfig)

    def test_submit(self, default_config, tmp_directory):
        config = default_config.copy(
            update={
                "submission": {
                    "default_submit_type": "pytest",
                    "types": {"pytest": {"SCHOST": "localhost", "WRAPPER": ""}},
                },
                "troika": {
                    "config_file": str(
                        ConfigParserDefaults.CONFIG_DIRECTORY / "troika.yml"
                    )
                },
            }
        )
        tmp = tmp_directory
        config = config.copy(update={"platform": {"scratch": tmp, "unix_group": ""}})
        config = config.copy(update=set_times(config))
        task = "UnitTest"
        template_job = "tactus/templates/stand_alone.py"
        task_job = Path(tmp, f"{task}.job")
        output = Path(tmp, f"{task}.log")
        task_job_create_only = Path(tmp, f"{task}_create_only.job")
        output_create_only = Path(tmp, f"{task}_create_only.log")

        assert config["submission.default_submit_type"] == "pytest"
        background = TaskSettings(config)
        sub = NoSchedulerSubmission(background)
        sub.submit(task, config, template_job, task_job, output)
        sub.submit(
            task,
            config,
            template_job,
            task_job_create_only,
            output_create_only,
            create_only=True,
        )
        assert task_job.is_file()
        assert output.is_file()
        assert task_job_create_only.is_file()
        assert not output_create_only.is_file()

    def test_get_env_file_info(self, default_config):
        arg = "/path/to/env/file"
        config = default_config.copy(
            update={
                "submission": {
                    "default_submit_type": "unittest",
                    "types": {
                        "unittest": {"ENV_FILE": {"env_file_path": arg}},
                    },
                }
            }
        )
        task = TaskSettings(config)

        settings = task.get_task_settings("unittest")

        assert settings["ENV_FILE"]["env_file_path"] == arg

    def test_get_batch_info(self, default_config):
        arg = "#SBATCH UNITTEST"
        argname = "job-name=@TASK_NAME@"
        config = default_config.copy(
            update={
                "submission": {
                    "default_submit_type": "unittest",
                    "types": {
                        "unittest": {"BATCH": {"TEST": arg, "NAME": argname}},
                    },
                }
            }
        )
        task = TaskSettings(config)

        settings = task.get_task_settings("unittest")

        assert settings["BATCH"]["TEST"] == arg
        assert settings["BATCH"]["NAME"] == "job-name=unittest"

    def test_get_batch_info_exception(self, default_config):
        arg = "#SBATCH UNITTEST"
        config = default_config.copy(
            update={
                "submission": {
                    "default_submit_type": "unittest",
                    "types": {
                        "unittest": {
                            "tasks": ["unittest"],
                            "BATCH": {"TEST_INCLUDED": arg, "TEST": "NOT USED"},
                        },
                    },
                    "task_exceptions": {"unittest": {"BATCH": {"TEST": arg}}},
                }
            }
        )
        task = TaskSettings(config)
        settings = task.get_task_settings("unittest", key="BATCH")
        assert settings["TEST"] == arg
        assert settings["TEST"] != "NOT USED"
        assert settings["TEST_INCLUDED"] == arg

    def test_cannot_submit_non_existing_task(self, default_config, tmp_directory):
        config = default_config.copy()
        task = "not_existing"
        tmp = tmp_directory
        template_job = "tactus/templates/stand_alone.py"
        task_job = Path(tmp, f"{task}.job")
        output = Path(tmp, f"{task}.log")

        background = TaskSettings(config)
        sub = NoSchedulerSubmission(background)
        with pytest.raises(NotImplementedError, match=f"Task {task} not implemented"):
            sub.submit(task, config, template_job, task_job, output)

    def test_wrapper_and_nproc(self, default_config):
        config = default_config.copy(
            update={
                "submission": {
                    "default_submit_type": "unittest",
                    "types": {
                        "unittest": {"WRAPPER": "@NPROC@", "NPROC": 2, "NPROCX": 1},
                    },
                }
            }
        )
        config = config.copy(update=set_times(config))
        task = TaskSettings(config)
        settings = task.get_task_settings("unittest")
        processor_layout = ProcessorLayout(settings)
        update = derived_variables(config, processor_layout=processor_layout)
        assert update["submission"]["task"]["wrapper"] == "2"
        assert update["namelist"]["nproc"] == 2
        assert update["namelist"]["nprocx"] == 1
        assert update["namelist"]["nprocy"] is None
        config = config.copy(update=update)
        assert config["submission.task.wrapper"] == "2"
        assert config["namelist.nproc"] == 2
        assert config["namelist.nprocx"] == 1
        with pytest.raises(KeyError, match="'nprocy'"):
            config["namelist.nprocy"]

    def test_empty_wrapper_and_nproc(self, default_config):
        config = default_config.copy(
            update={
                "submission": {
                    "default_submit_type": "unittest",
                    "types": {
                        "unittest": {"NPROC": 2, "NPROCX": 1},
                    },
                }
            }
        )
        config = config.copy(update=set_times(config))
        task = TaskSettings(config)
        settings = task.get_task_settings("unittest")
        processor_layout = ProcessorLayout(settings)
        update = derived_variables(config, processor_layout=processor_layout)
        config = config.copy(update=update)
        with pytest.raises(KeyError, match="'wrapper'"):
            config["submission.task.wrapper"]
        assert config["namelist.nproc"] == 2
        with pytest.raises(KeyError, match="'nprocy'"):
            config["namelist.nprocy"]


@pytest.mark.parametrize("exists", [True, False])
def test_job_stops_without_env_file(default_config, tmp_path, exists):
    """The job sources the environment file, and stops if it is missing."""
    env_file = tmp_path / "env.sh"
    if exists:
        env_file.write_text("export FROM_ENV_FILE=yes\n")
    config = default_config.copy(
        update={
            "submission": {
                "default_submit_type": "unittest",
                "types": {"unittest": {"ENV_FILE": {"env_file_path": str(env_file)}}},
            },
            "platform": {"unix_group": ""},
        }
    )
    task_job = tmp_path / "UnitTest.job"
    TaskSettings(config).parse_job(
        task="UnitTest",
        config=config,
        input_template_job="tactus/templates/stand_alone.py",
        task_job=task_job,
        scheduler=None,
    )
    lines = [line for line in task_job.read_text().splitlines() if str(env_file) in line]
    assert len(lines) == 2
    script = "\n".join([*lines, "echo $FROM_ENV_FILE"])
    result = subprocess.run(
        ["/bin/bash", "-c", script], capture_output=True, text=True, check=False
    )
    if exists:
        assert result.returncode == 0
        assert result.stdout.strip() == "yes"
    else:
        assert result.returncode == 1
        assert f"Environment file {env_file} not found" in result.stderr

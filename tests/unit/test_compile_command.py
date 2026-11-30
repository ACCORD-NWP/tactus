"""Tests for the tactus compile command."""

import argparse
from pathlib import Path

from tactus.argparse_wrapper import get_args_parser
from tactus.commands_functions import create_compile_exp
from tactus.tasks.compilation import TactusBundleBuild


def test_compile_parser_defaults():
    """Check default arguments for the compile subcommand."""
    parser = get_args_parser()
    args = parser.parse_args(["compile"])

    assert args.run_command is create_compile_exp
    assert args.output_file is None
    assert args.start_suite is True
    assert args.case is None
    assert args.ial_tag is None
    assert args.ial_repo is None


def test_compile_parser_accepts_expected_options():
    """Check explicitly provided compile command options."""
    parser = get_args_parser()
    args = parser.parse_args([
        "compile",
        "--ial-tag",
        "CY50T2",
        "--ial-repo",
        "foo",
        "--output",
        "compile_config.toml",
        "--case-name",
        "my_compile_case",
        "--keep-def-file",
        "--expand-config",
    ])

    assert args.ial_tag == "CY50T2"
    assert args.ial_repo == "foo"
    assert args.output_file == "compile_config.toml"
    assert args.case == "my_compile_case"
    assert args.start_suite is True
    assert args.keep_def_file is True
    assert args.expand_config is True


def test_compile_parser_short_options():
    """Check short aliases for compile command options."""
    parser = get_args_parser()
    args = parser.parse_args([
        "compile",
        "-o",
        "compile_config.toml",
    ])

    assert args.output_file == "compile_config.toml"
    assert args.start_suite is True


def test_create_compile_exp_sets_ial_tag_and_forced_modifications(
    default_config, monkeypatch
):
    """Check compile command prepares config and modification files before creating case."""
    captured = {}

    def fake_create_exp(args, config):
        captured["args"] = args
        captured["config"] = config

    monkeypatch.setattr("tactus.commands_functions.create_exp", fake_create_exp)

    args = argparse.Namespace(
        ial_repo="foo",
        ial_tag="feature/test-branch",
        config_mods=["user_supplied_modification.toml"],
        output_file=None,
        start_suite=False,
        case=None,
        keep_def_file=False,
        expand_config=False,
        compiler=None,
    )

    create_compile_exp(args, default_config)

    assert captured["args"] is args
    assert captured["config"]["compile.ial_git_version"] == "feature/test-branch"

    assert args.config_mods == [
        "tactus/data/config_files/modifications/@HOST@.toml",
        "tactus/data/config_files/modifications/compile_suite.toml",
        "tactus/data/config_files/modifications/compile_@HOST@.toml",
    ]


def test_create_compile_exp_uses_default_ial_tag_from_config(default_config, monkeypatch):
    """Check compile command uses the config default IAL tag when none is provided."""
    config = default_config.copy(update={"compile": {"ial_git_version": "foo"}})

    captured = {}

    def fake_create_exp(args, config):
        captured["args"] = args
        captured["config"] = config

    monkeypatch.setattr("tactus.commands_functions.create_exp", fake_create_exp)

    parser = get_args_parser()
    args = parser.parse_args(["compile"])

    create_compile_exp(args, config)

    assert captured["config"]["compile.ial_git_version"] == "foo"


def _make_bundle_build_task(bundle_dir, arch, compiler="intel"):
    """Build a TactusBundleBuild instance without running its __init__."""
    task = TactusBundleBuild.__new__(TactusBundleBuild)
    task.bundle_dir = str(bundle_dir)
    task.arch = arch
    task.compiler = compiler
    return task


def test_get_install_subpath_without_default_symlink(tmp_path):
    """Check subpath is empty when no `default` symlink exists under arch dir."""
    task = _make_bundle_build_task(tmp_path, "intel/myarch")

    assert task.get_install_subpath() == Path("myarch")


def test_get_install_subpath_invalid_compiler(tmp_path):
    """Check subpath is empty when no `default` symlink exists under arch dir."""
    task = _make_bundle_build_task(tmp_path, "myarch")

    assert task.get_install_subpath() is None


def test_get_install_subpath_resolves_default_symlink(tmp_path):
    """Check subpath is derived from the resolved `default` symlink target."""
    arch_dir = tmp_path / "source" / "arch" / "myarch"
    build_target = arch_dir / "gnu" / "opt"
    build_target.mkdir(parents=True)
    (arch_dir / "default").symlink_to(build_target, target_is_directory=True)

    task = _make_bundle_build_task(tmp_path, "myarch/default", "gnu")

    assert task.get_install_subpath() == Path("opt")


def _run_bundle_build(tmp_path, monkeypatch, relative_rpaths_flag):
    """Run TactusBundleBuild.execute with a mocked BatchJob and return the command."""
    task = _make_bundle_build_task(tmp_path, "intel/myarch")
    task.config = {"compile.install": False}
    task.skip_build = False
    task.local_install_dir = str(tmp_path / "install" / "prec")
    task.install_dir = task.local_install_dir
    task.exp_builddir = str(tmp_path / "build" / "prec")
    task.ecbundle_bin = "ecbundle"
    task.ninja_arg = ""
    task.forecast_only_flag = ""
    task.rebuild_args = ""
    task.prec_arg = ""
    task.relative_rpaths_flag = relative_rpaths_flag

    ran = []
    monkeypatch.setattr(
        "tactus.tasks.compilation.BatchJob.run", lambda _self, cmd: ran.append(cmd)
    )
    task.execute()

    assert len(ran) == 1
    return ran[0]


def test_bundle_build_with_relative_rpaths(tmp_path, monkeypatch):
    """Check the relative RPATHs cmake option is passed to ecbundle when enabled."""
    cmd = _run_bundle_build(tmp_path, monkeypatch, ' --cmake="ENABLE_RELATIVE_RPATHS=ON"')

    assert '--cmake="ENABLE_RELATIVE_RPATHS=ON"' in cmd


def test_bundle_build_without_relative_rpaths(tmp_path, monkeypatch):
    """Check the relative RPATHs cmake option is not passed by default."""
    cmd = _run_bundle_build(tmp_path, monkeypatch, "")

    assert "ENABLE_RELATIVE_RPATHS" not in cmd


def test_bundle_build_reads_relative_rpaths_from_config(default_config, tmp_path):
    """Check `compile.relative_rpaths` sets the relative RPATHs flag."""
    for enabled, expected in [
        (True, ' --cmake="ENABLE_RELATIVE_RPATHS=ON"'),
        (False, ""),
    ]:
        config = default_config.copy(
            update={"compile": {"dir": str(tmp_path), "relative_rpaths": enabled}}
        )
        task = TactusBundleBuild(config)

        assert task.relative_rpaths_flag == expected

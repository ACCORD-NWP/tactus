#!/usr/bin/env python3
"""Implement the package's commands."""

import argparse
import contextlib
import datetime
import os
import subprocess
import sys
from functools import partial
from pathlib import Path
from typing import List, Optional

import yaml
from toml_formatter.formatter import FormattedToml
from troika.connections.ssh import SSHConnection

from . import GeneralConstants
from .cleaning import CleanTactus
from .config_parser import BasicConfig, ConfigParserDefaults, ConfigPaths, ParsedConfig
from .derived_variables import check_fullpos_namelist, derived_variables, set_times
from .eps.eps_setup import EPSConfig, get_member_config
from .experiment import case_setup
from .general_utils import ial_compile_modifs, sanitize_case_name
from .host_actions import TactusHost, set_tactus_home
from .logs import logger
from .namelist import (
    NamelistComparator,
    NamelistConverter,
    NamelistGenerator,
    NamelistIntegrator,
)
from .scheduler import EcflowServer
from .submission import NoSchedulerSubmission, TaskSettings
from .suites.discover_suite import get_suite
from .tasks.discover_task import create_task_index
from .toolbox import Platform


def ssh_cmd(host, user, cmd):
    """SSH to remote server and execute basic commands.

    Args:
        host: Host name or server IP address
        user: Username (string) to login to server with
        cmd: Command to be executed

    Returns:
        Message to notify if failed and why or successfully completed.
    """
    try:
        ssh_command = f'ssh {user}@{host} "{cmd}"'
        subprocess.run(ssh_command, shell=True, check=True)
        logger.info("SSH command executed succesfully.")
        return True
    except subprocess.CalledProcessError as e:
        logger.info(f"Error executing SSH command: {e}")
        return False
    except Exception as e:  # noqa
        logger.info(f"Error: {e}")
        return False


class RunTaskNamespace(argparse.Namespace):
    """Namespace for the 'run' command."""

    task: str
    tactus_home: str
    task_job: Path
    output: Path
    template_job: Path
    troika: str
    members: Optional[List[int]] = None


def run_task(args: RunTaskNamespace, config: ParsedConfig):
    """Implement the 'run' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    logger.info("Prepare {}...", args.task)

    tactus_home = set_tactus_home(config, args.tactus_home)

    cwd = Path.cwd()

    # note: Path.cwd() is already resolved, so no need to resolve in this case
    task_job = (
        cwd / Path(f"{args.task}.job") if not args.task_job else args.task_job.resolve()
    )
    output = cwd / Path(f"{args.task}.log") if not args.output else args.output.resolve()
    template_job = args.template_job.resolve()

    config = config.copy(update={"platform": {"tactus_home": tactus_home}})
    config = config.copy(update=set_times(config))

    submission_defs = TaskSettings(config)
    sub = NoSchedulerSubmission(submission_defs)

    if not args.create_only:
        create_task_index(config)

    sub.submit(
        task=args.task,
        config=config,
        template_job=template_job,
        task_job=task_job,
        output=output,
        troika=args.troika,
        create_only=args.create_only,
    )

    msg = "created"
    if not args.create_only:
        msg += " and submitted"
    logger.info("Task {} {}.", args.task, msg)


def create_exp(args, config):
    """Implement the 'case' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    known_hosts_file = args.host_file
    if known_hosts_file is None:
        known_hosts_file = ConfigPaths.path_from_subpath("known_hosts.yml")

    host = TactusHost(known_hosts_file=known_hosts_file).detect_tactus_host()
    output_file = args.output_file
    case = args.case
    mod_files = args.config_mods

    if mod_files is None:
        mod_files = []
    output_file = case_setup(
        config,
        output_file,
        mod_files,
        case=case,
        host=host,
        expand_config=args.expand_config,
        # Only the 'case' command defines the plugin arguments
        plugin_path=getattr(args, "plugin_path", None),
        plugin_name=getattr(args, "plugin_name", None),
    )

    if args.start_suite:
        config = ParsedConfig.from_file(
            output_file, json_schema=ConfigParserDefaults.MAIN_CONFIG_JSON_SCHEMA
        )
        args.start_command = None
        args.config_file = output_file
        args.def_file = ""
        start_suite(args, config)


def create_compile_exp(args, config):
    """Implement the 'compile' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    if args.ial_tag is None:
        args.ial_tag = config["compile.ial_git_version"]
    platform = Platform(config)
    ial_tag_case = sanitize_case_name(platform.substitute(args.ial_tag))
    config = config.copy(
        update=ial_compile_modifs(
            ial_tag=args.ial_tag,
            ial_repo=args.ial_repo,
            compiler=getattr(args, "compiler", None),
            ial_tag_case=ial_tag_case,
        )
    )

    args.config_mods = [
        "tactus/data/config_files/modifications/@HOST@.toml",
        "tactus/data/config_files/modifications/compile_suite.toml",
        "tactus/data/config_files/modifications/compile_@HOST@.toml",
    ]

    create_exp(args, config)


def create_fetch_data_exp(args, config):
    """Implement the 'fetch-data' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    fetch_data = {}
    if args.data_dir is not None:
        data_dir = args.data_dir
        # Make plain paths absolute, as the task runs in its own work directory
        if "@" not in data_dir:
            data_dir = str(Path(data_dir).expanduser().resolve())
        fetch_data["ial_data_dir"] = data_dir
    if args.ial_data_version is not None:
        fetch_data["ial_data_git_version"] = args.ial_data_version
    if args.ial_data_repo is not None:
        fetch_data["ial_data_git_repo"] = args.ial_data_repo
    if args.dvc_targets:
        fetch_data["dvc_targets"] = args.dvc_targets
    if fetch_data:
        config = config.copy(update={"fetch_data": fetch_data})

    args.config_mods = [
        "tactus/data/config_files/modifications/@HOST@.toml",
        "tactus/data/config_files/modifications/fetch_data_suite.toml",
    ]

    create_exp(args, config)


def start_suite(args, config):
    """Implement the 'start suite' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    Raises:
        SystemExit: If error occurs while transferring files.
    """
    if "eps" in config:
        EPSConfig(**config.get_as_dict("eps"))

    tactus_home = set_tactus_home(config, args.tactus_home)
    config = config.copy(update={"platform": {"tactus_home": tactus_home}})
    config = config.copy(update=set_times(config))
    platform = Platform(config)
    ecfvars = {
        key: platform.substitute(val) for key, val in config["scheduler.ecfvars"].items()
    }
    update = {"scheduler": {"ecfvars": ecfvars}}
    config = config.copy(update=update)

    logger.info("Starting suite...")
    logger.info("Config file: {}", args.config_file)
    logger.info("Ecflow settings: ")

    # Assign Ecfvars
    joboutdir = config["scheduler.ecfvars.ecf_jobout"]
    ecf_files = config["scheduler.ecfvars.ecf_files"]
    ecf_files_remotely = config["scheduler.ecfvars.ecf_files_remotely"]
    ecf_home = config["scheduler.ecfvars.ecf_home"]
    ecf_host = config["scheduler.ecfvars.ecf_host"]
    ecf_port = config["scheduler.ecfvars.ecf_port"]
    ecf_user = config["scheduler.ecfvars.ecf_user"]
    ecf_remoteuser = config["scheduler.ecfvars.ecf_remoteuser"]

    suite_def = config.get("suite_control.suite_definition", "TactusSuiteDefinition")

    logger.info("ecf_host: {}", ecf_host)
    logger.info("ecf_jobout: {}", joboutdir)
    logger.info("ecf_files: {}", ecf_files)
    logger.info("ecf_files_remotely: {}", ecf_files_remotely)
    logger.info("ecf_home: {}", ecf_home)
    logger.info("ecf_user: {}", ecf_user)
    logger.info("ecf_remoteuser: {}", ecf_remoteuser)
    logger.info("suite definition: {}", suite_def)

    os.environ["ECF_HOST"] = ecf_host
    os.environ["ECF_PORT"] = str(ecf_port)
    if ecf_user:
        os.environ["ECF_USER"] = ecf_user

    server = EcflowServer(config, start_command=args.start_command)

    suite_name = config["general.case"]
    suite_name = Platform(config).substitute(suite_name)
    ecf_files_local = ecf_files

    # Evaluate and update ecf_tactus_home
    ecf_tactus_home = str(
        Platform(config).evaluate(
            config["scheduler.ecfvars.ecf_tactus_home"], object_="tactus.os_utils"
        )
    )
    update = {"scheduler": {"ecfvars": {"ecf_tactus_home": ecf_tactus_home}}}
    config = config.copy(update=update)

    # Get the troika config file - in case defined in ecfvars, use that to allow
    # for scheduler specific troika config file
    troika_config_file = Platform(config).substitute(
        config.get("scheduler.ecfvars.troika.config_file", config["troika.config_file"])
    )
    if ecf_home != joboutdir:
        remote_troika_config_file = os.path.join(
            ecf_files_remotely, suite_name, os.path.basename(troika_config_file)
        )
    else:
        remote_troika_config_file = troika_config_file

    config = config.copy(
        update={
            "general": {"case": suite_name},
            "troika": {"config_file": remote_troika_config_file},
        }
    )

    server = EcflowServer(config, start_command=args.start_command)
    if not args.def_file:
        defs = get_suite(suite_def, config)
        def_file = f"{suite_name}.def"
        defs.save_as_defs(def_file)
    else:
        def_file = args.def_file
        if os.path.exists(def_file):
            args.keep_def_file = True
        else:
            defs = get_suite(suite_def, config)
            defs.save_as_defs(def_file)
        logger.info("Start suite from: {}", def_file)

    # Clean, then copy troika and containers
    srv = f"{ecf_remoteuser}@{ecf_host}"
    src = f"{ecf_files_local}/{suite_name}"
    dst = f"{srv}:{ecf_files_remotely}/"

    if ecf_files_local != ecf_files_remotely:
        logger.info("--- SSL protocol for remote Ecflow server detected ---")
        logger.info("--- Copying job files to remote server ---")
        logger.info("Copy ecflow files from : {} to: {}", src, dst)

        # Clean command
        del_cmd = f"rm -rf {ecf_files_remotely}/{suite_name}"

        # Copy command
        copy_cmd = [
            "rsync",
            "-az",
            src,
            dst,
        ]

        # Try cleaning and copying commands. If it fails, then stop with message
        if ssh_cmd(ecf_host, ecf_remoteuser, del_cmd):
            logger.info("SSH command successful.")
        else:
            logger.info("Failed to execute SSH command.")

        try:
            subprocess.run(copy_cmd, check=True)
            logger.info("Files transferred successfully.")
        except subprocess.CalledProcessError as e:
            logger.info(f"Error occurred: {e}")
            raise SystemExit("Copying ecf files to ecflow server FAILED.") from e

        # Read and parse the troika config file
        cfg = {"host": ecf_host}
        ssh = SSHConnection(cfg, ecf_remoteuser)

        temp_troika_config_file = f"parsed_{os.path.basename(troika_config_file)}"
        with open(troika_config_file, "rb") as infile:
            troika_input = yaml.safe_load(infile)
        troika_output = platform.sub_str_dict(troika_input)
        with open(temp_troika_config_file, mode="w", encoding="utf8") as outfile:
            yaml.dump(troika_output, outfile, encoding="utf-8")

        # Use ssh for single files (troika)
        try:
            ssh.sendfile(temp_troika_config_file, remote_troika_config_file)
            logger.info("Troika file transferred successfully.")
        except subprocess.CalledProcessError as e:
            logger.info(f"Error occurred transferring Troika: {e}")
            raise SystemExit(f"Copying {temp_troika_config_file} FAILED.") from e
        logger.info("--- File copying to Ecflow server DONE ---")

    create_task_index(config)
    server.start_suite(suite_name, def_file)
    logger.info("Done with suite.")

    if not args.keep_def_file:
        os.remove(def_file)


#########################################
# Code related to the "show *" commands #
#########################################
def doc_config(args, config: ParsedConfig):
    """Implement the 'doc_config' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    now = datetime.datetime.now().isoformat(timespec="seconds")
    sys.stdout.write(f"""The following section was automatically generated running
        `tactus doc config` on {now}.\n\n""")
    sys.stdout.write(config.json_schema.get_markdown_doc() + "\n")


def show_config(args, config):
    """Implement the 'show_config' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    logger.info("Printing requested configs...")

    pyproject_toml = GeneralConstants.PACKAGE_DIRECTORY.parent / "pyproject.toml"

    pkg_configs = (
        BasicConfig.from_file(pyproject_toml)
        if os.path.isfile(pyproject_toml)
        else BasicConfig({})
    )

    toml_formatting_function = partial(
        FormattedToml.from_string,
        formatter_options=pkg_configs.get("tool.toml-formatter", {}),
    )

    if args.expand_config:
        tactus_home = set_tactus_home(config)
        config = config.copy(update={"platform": {"tactus_home": tactus_home}})
        config = config.expand_macros(True)

    try:
        dumps = config.dumps(
            section=args.section,
            style=args.format,
            toml_formatting_function=toml_formatting_function,
        )
    except KeyError:
        logger.error('Error retrieving config data for config section "{}"', args.section)
    else:
        sys.stdout.write(str(dumps) + "\n")


def show_config_schema(args, config):
    """Implement the `show config-schema` command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    logger.info("Printing JSON schema used in the validation of the configs...")
    sys.stdout.write(str(config.json_schema) + "\n")


def show_host(args, config):
    """Implement the `show host` command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    tactus_host = TactusHost()
    logger.info(
        "Current host: {}, hostname: {}",
        tactus_host.detect_tactus_host(),
        tactus_host.hostname,
    )
    logger.info("Known hosts (host, recognition method):")
    for host, pattern in tactus_host.known_hosts.items():
        logger.info("{:>16}   {}", host, pattern)


def remove_cases(args, config):  # ARG001
    """Remove output from cases."""
    if len(args.config_files) == 0:
        logger.info("No files no removal")
        return False

    # Fetch the remove config
    cleaning_config = config.get_as_dict("remove")
    defaults = cleaning_config.get("defaults")
    cleaning_config.pop("defaults")

    # Loop over all given config files
    for filename in args.config_files:
        if not os.path.isfile(filename):
            logger.warning("Cannot find {}", filename)
            continue

        logger.info("Read config from: {}", filename)
        case_config = ParsedConfig.from_file(filename, json_schema={})
        case_config = case_config.copy(update=set_times(case_config))
        case_config = case_config.copy(update={"remove": cleaning_config})
        platform = Platform(case_config)

        # Loop over the different section in the remove config
        for section, original_settings in cleaning_config.items():
            settings = dict(original_settings)
            if section != "main" and not case_config.get(
                f"impact.{section}.active", False
            ):
                continue

            logger.info("Remove for section:{}", section)

            suite_name = settings.get("suite_name")
            remove_from_scheduler = settings.get("remove_from_scheduler", False)
            remove_not_completed_suites = (
                settings.get("remove_not_completed_suites", False) or args.force_remove
            )

            if suite_name is not None:
                suite_name = platform.substitute(suite_name)

                server = EcflowServer(case_config)
                server.ecf_client.sync_local()

                this_suite = None
                for suite in server.ecf_client.get_defs().suites:
                    if suite.name() == suite_name:
                        this_suite = suite
                        break

                if not remove_not_completed_suites:
                    if this_suite is None:
                        logger.warning("No suite found for {}", suite_name)
                        continue
                    if not server.suite_is_complete(this_suite):
                        logger.info(
                            "Suite is not completed, do not remove anything from {}.",
                            suite_name,
                        )
                        continue

            for key in (
                "suite_name",
                "remove_from_scheduler",
                "remove_not_completed_suites",
            ):
                with contextlib.suppress(KeyError):
                    settings.pop(key)

            cleaner = CleanTactus(case_config, defaults)
            dry_run = not args.execute_removal
            cleaner.prep_cleaning(settings, dry_run=dry_run)
            cleaner.clean()
            if suite_name is not None and remove_from_scheduler:
                if dry_run:
                    logger.info(" would have removed suite {}", suite_name)
                    for directory in server.get_ecf_vars(this_suite):
                        if os.path.isdir(directory):
                            logger.info(
                                " would have removed ecflow directory {}", directory
                            )

                else:
                    try:
                        server.remove_suites([suite_name], check_if_complete=False)
                    except (ModuleNotFoundError, UnboundLocalError):
                        logger.warning(
                            "ecflow or config not found, suite {} not removed",
                            suite_name,
                        )
            if dry_run:
                logger.info(
                    "\n\nRerun with '--execute-removal' to do the actual removal\n"
                )

    return True


#########################################
#########################################


def show_namelist(args, config):
    """Implement the 'show_namelist' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    tactus_home = set_tactus_home(config, args.tactus_home)
    config = config.copy(update={"platform": {"tactus_home": tactus_home}})
    config = config.copy(update=set_times(config))
    config = config.copy(update=derived_variables(config))
    config = get_member_config(config, member=args.member)

    nlgen = NamelistGenerator(
        config, args.namelist_type, substitute=args.substitute, abort_gracefully=True
    )
    nlgen.load(args.namelist)

    if "forecast" in args.namelist and args.namelist_type == "master":
        nlgen = check_fullpos_namelist(config, nlgen)
    nlres = nlgen.assemble_namelist(args.namelist)
    if args.namelist_name is not None:
        namelist_name = args.namelist_name
    else:
        namelist_name = (
            f"namelist_{args.namelist_type}_{args.namelist}.mbr{args.member:03d}"
        )
    nlgen.write_namelist(nlres, namelist_name)
    logger.info("Printing namelist in use to file {}", namelist_name)


def show_paths(args, config):
    """Implement the 'show_paths' command."""
    tactus_host = TactusHost()
    ConfigPaths.print(args.config_file, tactus_host.detect_tactus_host())


def namelist_integrate(args, config):
    """Implement the 'namelist integrate' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    Raises:
        SystemExit   # noqa: DAR401

    """
    logger.info("Integrating namelist(s) ...")

    nlcomp = NamelistComparator(config)
    nlint = NamelistIntegrator(config)
    # Read all input namelist files and convert to yaml dicts
    nml_in = {}
    nltags = []
    for nlfile in args.namelist:
        nlpath = Path(nlfile)
        ltag = nlpath.name.replace(".", "_")
        nltags.append(ltag)
        msg = f"Reading {nlfile}"
        logger.info(msg)
        nml_in[ltag] = nlint.ftn2dict(nlpath)

    # Start with empty output namelist set
    nml = {}
    if args.tag:
        tag = args.tag
        if tag in nltags:
            # Use given tag as base for comparisons, then
            nml[tag] = nml_in[tag]
    else:
        tag = "00_common"
    if args.yaml:
        if not args.tag:
            raise SystemExit(
                "With -y given, you must also specify with -t which tag to use as basis!"
            )
        # Read yaml to use as basis for comparisons
        nml = NamelistIntegrator.yml2dict(Path(args.yaml))
        if tag not in nml:
            raise SystemExit(f"Tag {tag} was not found in input yaml file {args.yaml}!")

        if tag in nltags:
            raise SystemExit(f"Tag {tag} found in both yaml and namelist input, abort!")
    elif not nml:
        # Construct basis as intersection of all input files
        for ltag in nltags:
            if not nml:
                nml[tag] = nml_in[ltag]
            elif ltag != tag:
                nml[tag] = nlcomp.compare_dicts(nml[tag], nml_in[ltag], "intersection")

    # Now, whether yaml input or not, nml[tag] should contain the common settings
    # Loop over input namelists to produce diffs
    for ltag in nltags:
        if ltag != tag:
            nml[ltag] = nlcomp.compare_dicts(nml[tag], nml_in[ltag], "diff")

    # Write output yaml
    NamelistIntegrator.dict2yml(nml, Path(args.output))


def namelist_convert(args, config: ParsedConfig):
    """Implement the 'namelist convert' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    # Configuration
    # Check that parameters are present
    for parameter, parameter_name in zip(
        [args.from_cycle, args.to_cycle, args.namelist, args.output],
        ["from_cycle", "to_cycle", "namelist", "output"],
    ):
        if not parameter:
            raise SystemExit(f"Please provide parameter {parameter_name}")

    # Convert namelists
    logger.info(f"Convert namelist from cycle {args.from_cycle} to cycle {args.to_cycle}")

    if args.format == "yaml":
        NamelistConverter.convert_yml(
            args.namelist, args.output, args.from_cycle, args.to_cycle
        )
    elif args.format == "ftn":
        NamelistConverter.convert_ftn(
            args.namelist, args.output, args.from_cycle, args.to_cycle
        )
    else:
        raise SystemExit(f"Format {args.format} not handled")


def namelist_format(args, config: ParsedConfig):
    """Implement the 'namelist format' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    # Configuration
    # Check that parameters are present
    for parameter, parameter_name in zip(
        [args.namelist, args.output],
        ["namelist", "output"],
    ):
        if not parameter:
            raise SystemExit(f"Please provide parameter {parameter_name}")

    # Convert namelists
    logger.info("Format namelist")
    if args.format == "yaml":
        NamelistConverter.convert_yml(args.namelist, args.output, None, None)
    elif args.format == "ftn":
        NamelistConverter.convert_ftn(args.namelist, args.output, None, None)
    else:
        raise SystemExit(f"Format {args.format} not handled")


def replace_node(args, config):
    """Implement the 'replace' command.

    Args:
        args (argparse.Namespace): Parsed command line arguments.
        config (ParsedConfig): Parsed config file contents.

    """
    tactus_home = set_tactus_home(config, args.tactus_home)
    config = config.copy(update={"platform": {"tactus_home": tactus_home}})
    config = config.copy(update=set_times(config))
    platform = Platform(config)
    ecfvars = {
        key: platform.substitute(val) for key, val in config["scheduler.ecfvars"].items()
    }
    update = {"scheduler": {"ecfvars": ecfvars}}
    config = config.copy(update=update)

    logger.info("Starting suite...")
    logger.info("Config file: {}", args.config_file)
    logger.info("Ecflow settings: ")

    # Assign Ecfvars
    joboutdir = config["scheduler.ecfvars.ecf_jobout"]
    ecf_files = config["scheduler.ecfvars.ecf_files"]
    ecf_files_remotely = config["scheduler.ecfvars.ecf_files_remotely"]
    ecf_home = config["scheduler.ecfvars.ecf_home"]
    ecf_host = config["scheduler.ecfvars.ecf_host"]
    ecf_port = config["scheduler.ecfvars.ecf_port"]
    ecf_user = config["scheduler.ecfvars.ecf_user"]
    ecf_remoteuser = config["scheduler.ecfvars.ecf_remoteuser"]

    suite_def = config.get("suite_control.suite_definition", "TactusSuiteDefinition")

    logger.info("ecf_host: {}", ecf_host)
    logger.info("ecf_jobout: {}", joboutdir)
    logger.info("ecf_files: {}", ecf_files)
    logger.info("ecf_files_remotely: {}", ecf_files_remotely)
    logger.info("ecf_home: {}", ecf_home)
    logger.info("ecf_user: {}", ecf_user)
    logger.info("ecf_remoteuser: {}", ecf_remoteuser)
    logger.info("suite definition: {}", suite_def)

    os.environ["ECF_HOST"] = ecf_host
    os.environ["ECF_PORT"] = str(ecf_port)
    if ecf_user:
        os.environ["ECF_USER"] = ecf_user

    server = EcflowServer(config)

    suite_name = config["general.case"]
    node_path = args.node_path
    suite_name = Platform(config).substitute(suite_name)
    ecf_files_local = ecf_files

    config = config.copy(update={"general": {"case": suite_name}})
    server = EcflowServer(config)
    if not args.def_file:
        defs = get_suite(suite_def, config)
        def_file = f"{suite_name}.def"
        defs.save_as_defs(def_file)
    else:
        def_file = args.def_file
        if os.path.exists(def_file):
            args.keep_def_file = True
        else:
            defs = get_suite(suite_def, config)
            defs.save_as_defs(def_file)
        logger.info("Replace node {} from def file: {}", node_path, def_file)

    # Clean, then copy troika and containers
    srv = f"{ecf_remoteuser}@{ecf_host}"
    src = f"{ecf_files_local}/{suite_name}"
    dst = f"{srv}:{ecf_files_remotely}/"

    if ecf_files_local != ecf_files_remotely:
        logger.info("--- SSL protocol for remote Ecflow server detected ---")
        logger.info("--- Copying job files to remote server ---")
        logger.info("Copy ecflow files from : {} to: {}", src, dst)

        # Clean command
        del_cmd = f"rm -rf {ecf_files_remotely}/{suite_name}"

        # Copy command
        copy_cmd = [
            "rsync",
            "-az",
            src,
            dst,
        ]

        # Try cleaning and copying commands. If it fails, then stop with message
        if ssh_cmd(ecf_host, ecf_remoteuser, del_cmd):
            logger.info("SSH command successful.")
        else:
            logger.info("Failed to execute SSH command.")

        try:
            subprocess.run(copy_cmd, check=True)
            logger.info("Files transferred successfully.")
        except subprocess.CalledProcessError as e:
            logger.info(f"Error occurred: {e}")
            raise SystemExit("Copying ecf files to ecflow server FAILED.") from e

        logger.info("--- File copying to Ecflow server DONE ---")

    server.replace_node(node_path, def_file)
    logger.info("Replaced node {}", node_path)

    if not args.keep_def_file:
        os.remove(def_file)

"""Module to create the different parts of the tactus ecFlow suite."""

from datetime import datetime, timedelta
from itertools import tee
from typing import Generator, List, Optional, Tuple

from isodate import duration_isoformat

from tactus.boundary_utils import Boundary, use_cams_aerosols
from tactus.datetime_utils import (
    as_datetime,
    as_timedelta,
    get_decadal_list,
    get_decade,
    get_month_list,
)
from tactus.eps.eps_setup import get_member_config
from tactus.host_actions import SelectHost
from tactus.logs import logger
from tactus.scheduler import EcflowServer
from tactus.submission import ProcessorLayout, TaskSettings
from tactus.suites.base import (
    EcflowSuiteFamily,
    EcflowSuiteLimit,
    EcflowSuiteTask,
    EcflowSuiteTrigger,
    EcflowSuiteTriggers,
)
from tactus.suites.da_components import AssimilationFamily
from tactus.suites.suite_utils import (
    Cycles,
    add_lbc_limit,
    cycle_lbc_batches,
    daily_repeat,
    interpolated_lbcs,
    lbc_offsets,
    slaf_planner,
)
from tactus.toolbox import Platform


class PgdInputFamily(EcflowSuiteFamily):
    """Class for creating the PGD input ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            "PgdInput",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        EcflowSuiteTask(
            "Topography",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            variables=None,
            ecf_files_remotely=ecf_files_remotely,
        )

        if config["suite_control.do_soil"]:
            EcflowSuiteTask(
                "Soil",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables=None,
            )


class E923MonthlyFamily(EcflowSuiteFamily):
    """Class for creating the E923Monthly ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
        dry_run: bool = False,
        limit=None,
    ):
        """Class initialization."""
        super().__init__(
            "E923Monthly",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        seasons = {
            "Q1": "01,02,03",
            "Q2": "04,05,06",
            "Q3": "07,08,09",
            "Q4": "10,11,12",
        }

        if config["pgd.one_decade"]:
            month_list = get_month_list(
                config["general.times.start"], config["general.times.end"], extend=True
            )

            seasons = {}
            for mm in sorted(month_list):
                seasons[f"m{mm:02d}"] = f"{mm:02d}"

        for season, months in seasons.items():
            month_family = EcflowSuiteFamily(
                season,
                self,
                ecf_files,
                ecf_files_remotely=ecf_files_remotely,
                limit=limit if not dry_run else None,
            )

            EcflowSuiteTask(
                "E923Monthly",
                month_family,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables={"ARGS": f"months={months}"},
                ecf_files_remotely=ecf_files_remotely,
            )


class PgdNode(EcflowSuiteFamily, EcflowSuiteTask):
    """Class for creating the PGD ecFlow family and task."""

    def __init__(
        self,
        node_name,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
        limit=None,
    ):
        """Class initialization."""
        if config["pgd.one_decade"]:
            EcflowSuiteFamily.__init__(
                self,
                node_name,
                parent,
                ecf_files,
                trigger=trigger,
                ecf_files_remotely=ecf_files_remotely,
            )
            decade_dates = get_decadal_list(
                as_datetime(config["general.times.start"]),
                as_datetime(config["general.times.end"]),
            )

            for dec_date in decade_dates:
                decade_pgd_family = EcflowSuiteFamily(
                    f"decade_{get_decade(dec_date)}",
                    self,
                    ecf_files,
                    ecf_files_remotely=ecf_files_remotely,
                    limit=limit,
                )

                EcflowSuiteTask(
                    node_name,
                    decade_pgd_family,
                    config,
                    task_settings,
                    ecf_files,
                    input_template=input_template,
                    variables={"ARGS": f"basetime={dec_date}"},
                    ecf_files_remotely=ecf_files_remotely,
                )

        else:
            basetime = as_datetime(config["general.times.basetime"])
            EcflowSuiteTask.__init__(
                self,
                node_name,
                parent,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables={"ARGS": f"basetime={basetime}"},
                trigger=trigger,
                ecf_files_remotely=ecf_files_remotely,
            )


class StaticDataFamily(EcflowSuiteFamily):
    """Class for creating the StaticData ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
        dry_run: bool = False,
    ):
        """Class initialization."""
        super().__init__(
            name="StaticData",
            parent=parent,
            ecf_files=ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        if config["suite_control.member_specific_static_data"]:
            # Create the StaticData member generator
            static_data_member_generator = StaticDataMemberGenerator(
                parent=self,
                config=config,
                task_settings=task_settings,
                input_template=input_template,
                ecf_files=ecf_files,
                ecf_files_remotely=ecf_files_remotely,
                dry_run=dry_run,
            )
            # Iterate through the StaticData member generator to create all member
            # families
            self.static_data_members = {}
            for member, static_data_member in static_data_member_generator:
                self.static_data_members[member] = static_data_member

        else:
            static_data_limit = None
            if not dry_run:
                static_data_max = config["suite_control.max_static_data_tasks"]
                if static_data_max > 0:
                    static_data_limit = EcflowSuiteLimit(
                        "static_data_limit", static_data_max
                    )
                    self.ecf_node.add_limit(
                        static_data_limit.limit_name, static_data_limit.max_jobs
                    )

            StaticDataTasks(
                parent=self,
                config=config,
                task_settings=task_settings,
                input_template=input_template,
                ecf_files=ecf_files,
                ecf_files_remotely=ecf_files_remotely,
                limit=static_data_limit,
            )


class StaticDataMemberGenerator:
    """Class for creating the StaticData ecFlow family generator."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        ecf_files_remotely,
        dry_run,
    ):
        """Class initialization."""
        self.parent = parent
        self.config = config
        self.task_settings = task_settings
        self.input_template = input_template
        self.ecf_files = ecf_files
        self.ecf_files_remotely = ecf_files_remotely
        self.dry_run = dry_run

    def get_member_family(self, member: int):
        """Get member specific family with tasks to produce static data.

        Args:
            member (int): The member number.

        Returns:
            EcflowSuiteFamily: The member family that contains tasks to
                                produce static data for the given member.
        """
        member_family = EcflowSuiteFamily(
            f"mbr{member:03d}",
            self.parent,
            self.ecf_files,
            variables={"MEMBER": member},
            ecf_files_remotely=self.ecf_files_remotely,
        )
        static_data_limit = None
        if not self.dry_run:
            static_data_max = self.config["suite_control.max_static_data_tasks"]
            if static_data_max > 0:
                static_data_limit = EcflowSuiteLimit("static_data_limit", static_data_max)
                member_family.ecf_node.add_limit(
                    static_data_limit.limit_name, static_data_limit.max_jobs
                )

        StaticDataTasks(
            member_family,
            self.config,
            self.task_settings,
            self.input_template,
            self.ecf_files,
            ecf_files_remotely=self.ecf_files_remotely,
            limit=static_data_limit,
        )

        return member_family

    def __iter__(self):
        if self.config["suite_control.member_specific_static_data"]:
            for member in self.config["eps.general.members"]:
                yield member, self.get_member_family(member)
        else:
            yield 0, self.get_member_family(0)


class StaticDataTasks:
    """Class for creating the StaticData ecFlow tasks."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        ecf_files_remotely,
        limit: Optional[EcflowSuiteLimit] = None,
    ):
        """Class initialization."""
        pgd_node = None
        if config["suite_control.do_pgd"]:
            pgd_input = PgdInputFamily(
                parent,
                config,
                task_settings,
                input_template,
                ecf_files,
                ecf_files_remotely=ecf_files_remotely,
            )

            pgd_node = PgdNode(
                "Pgd",
                parent,
                config,
                task_settings,
                input_template,
                ecf_files,
                trigger=pgd_input,
                ecf_files_remotely=ecf_files_remotely,
            )

        e923constant = EcflowSuiteTask(
            "E923Constant",
            parent,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            variables=None,
            trigger=pgd_node,
            ecf_files_remotely=ecf_files_remotely,
        )

        e923_monthly_family = E923MonthlyFamily(
            parent,
            config,
            task_settings,
            input_template,
            ecf_files,
            trigger=e923constant,
            ecf_files_remotely=ecf_files_remotely,
            limit=limit,
        )

        archive_static_member_trigger = [e923_monthly_family]

        pgd_update = None
        if config["suite_control.do_pgd"]:
            pgd_update = PgdNode(
                "PgdUpdate",
                parent,
                config,
                task_settings,
                input_template,
                ecf_files,
                trigger=e923constant,
                ecf_files_remotely=ecf_files_remotely,
                limit=limit,
            )
            archive_static_member_trigger.append(pgd_update)

        if config["general.csc"] == "ALARO":
            if config["general.surfex"]:
                pgd_filter_town_frac = PgdNode(
                    "PgdFilterTownFrac",
                    parent,
                    config,
                    task_settings,
                    input_template,
                    ecf_files,
                    trigger=pgd_update,
                    ecf_files_remotely=ecf_files_remotely,
                    limit=limit,
                )
                archive_static_member_trigger.append(pgd_filter_town_frac)
            else:
                e923update = E923UpdateFamily(
                    parent,
                    config,
                    task_settings,
                    input_template,
                    ecf_files,
                    trigger=archive_static_member_trigger,
                    ecf_files_remotely=ecf_files_remotely,
                )
                archive_static_member_trigger.append(e923update)

        if config["general.windfarm"] and config["json2tab.enabled"]:
            generate_wfp_tabfile = EcflowSuiteTask(
                "GenerateWfpTabFile",
                parent,
                config,
                task_settings,
                ecf_files,
                input_template,
                trigger=None,
                ecf_files_remotely=ecf_files_remotely,
            )
            archive_static_member_trigger.append(generate_wfp_tabfile)

        if (
            config["suite_control.do_archiving"]
            and config["suite_control.member_specific_static_data"]
        ):
            EcflowSuiteTask(
                "ArchiveStaticMember",
                parent,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables=None,
                trigger=archive_static_member_trigger,
            )

        if config["suite_control.do_creategrib_static"]:
            PgdNode(
                "CreateGribStatic",
                parent,
                config,
                task_settings,
                input_template,
                ecf_files,
                trigger=archive_static_member_trigger,
                ecf_files_remotely=ecf_files_remotely,
            )


class MirrorFamily(EcflowSuiteFamily):
    """Class for creating the MirrorFamily ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
        cycle_valid=None,
    ):
        """Class initialization."""
        super().__init__(
            "Mirrors",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        platform = Platform(config)

        if config["suite_control.mirror_globalDT"]:
            EcflowSuiteTask(
                config["scheduler.mirror_globalDT"]["remote_path"].split("/")[-1],
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=[trigger],
                mirror=True,
                mirror_config=config["scheduler.mirror_globalDT"],
                ecf_files_remotely=ecf_files_remotely,
            )

        if config["suite_control.mirror_host_case"]:
            mirror_config = config.get_as_dict("scheduler.mirror_host_case")
            remote_host = mirror_config["remote_host"]
            remote_host = platform.substitute(remote_host)
            mirror_config["remote_host"] = platform.evaluate(
                remote_host, object_=SelectHost
            )

            bd_basetime = Boundary(config, start_only_bd0=False).bd_basetime
            mirror_config["remote_path"] = platform.substitute(
                mirror_config["remote_path"],
                basetime=bd_basetime,
                validtime=cycle_valid,
            )
            EcflowSuiteTask(
                config["scheduler.mirror_host_case"]["remote_path"].split("/")[-1],
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=[trigger],
                mirror=True,
                mirror_config=mirror_config,
                ecf_files_remotely=ecf_files_remotely,
            )

        if config["suite_control.mirror_offline"]:
            mirror_config = config.get_as_dict("scheduler.mirror_offline")
            mirror_config["remote_path"] = platform.substitute(
                mirror_config["remote_path"], validtime=cycle_valid
            )
            EcflowSuiteTask(
                config["scheduler.mirror_offline"]["remote_path"].split("/")[-1],
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=[trigger],
                mirror=True,
                mirror_config=mirror_config,
                ecf_files_remotely=ecf_files_remotely,
            )


class MirrorSuite(EcflowSuiteFamily):
    """Class for waiting for a suite."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            f"Mirror_{config['scheduler.mirror_suite.mirror_name']}",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        # Resolve macros, host and port
        platform = Platform(config)
        self.mirror_suite = {
            x: v if isinstance(v := platform.substitute(y), (str, bool)) else str(v)
            for x, y in config["scheduler.mirror_suite"].items()
        }
        self.mirror_suite["remote_host"] = platform.evaluate(
            self.mirror_suite["remote_host"], object_=SelectHost
        )
        self.mirror_suite["remote_port"] = platform.evaluate(
            self.mirror_suite["remote_port"], object_=EcflowServer
        )
        self.mirror_path = self.mirror_suite["remote_path"].split("/")[-1]

        EcflowSuiteTask(
            self.mirror_path,
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=[trigger],
            mirror=True,
            mirror_config=self.mirror_suite,
            ecf_files_remotely=ecf_files_remotely,
        )


class MarsprepFamily(EcflowSuiteFamily):
    """Class for creating the Marsprep ecFlow family with per-marstype sub-families."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        marstype_list=("all"),
        variables=None,
        marsprep_trigger_nodes=None,
        ecf_files_remotely=None,
        add_var_trigger=None,
        remote_path=None,
        forecast_range=None,
        members=None,
    ):
        """Class initialization."""
        super().__init__(
            "Marsprep",
            parent,
            ecf_files,
            ecf_files_remotely=ecf_files_remotely,
            trigger=marsprep_trigger_nodes,
            add_var_trigger=add_var_trigger,
            remote_path=remote_path,
        )
        latlon_deps = ["GG", "SH"]
        latlon_triggers = []
        _args = "" if variables is None else variables.get("ARGS", "")

        for marstype in marstype_list:
            mars_sub_fam = EcflowSuiteFamily(
                f"Marsprep_{marstype}",
                self,
                ecf_files,
                ecf_files_remotely=ecf_files_remotely,
                remote_path=remote_path,
            )
            if marstype in latlon_deps:
                latlon_triggers.append(mars_sub_fam)

            args = _args + f";type={marstype}"
            if forecast_range is not None:
                args += f";forecast_range={forecast_range}"
            if members is not None:
                args += f";members={':'.join([str(x) for x in members])}"
            variables = {"ARGS": args}

            EcflowSuiteTask(
                "Marsprep",
                mars_sub_fam,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=latlon_triggers if marstype == "latlon" else None,
                ecf_files_remotely=ecf_files_remotely,
                add_var_trigger=add_var_trigger,
                variables=variables,
                remote_path=remote_path,
            )


class InputDataFamily(EcflowSuiteFamily):
    """Class for creating the InputDataFamily ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
        external_marsprep_trigger_node=None,
        add_var_trigger=None,
        remote_path=None,
        member=0,
    ):
        """Class initialization."""
        super().__init__(
            "InputData",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        prepare_cycle = EcflowSuiteTask(
            "PrepareCycle",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
        )
        marstype_list = ["all"]
        if config["suite_control.split_mars"]:
            marstype_list = ["GG", "SH", "UA", "latlon"]
        marsprep_trigger_nodes = [prepare_cycle]

        if external_marsprep_trigger_node is not None:
            marsprep_trigger_nodes.extend(external_marsprep_trigger_node)

        if (
            config["suite_control.do_marsprep"]
            and config["suite_control.interpolate_boundaries"]
            and not config["suite_control.split_mars_by_step"]
        ):
            MarsprepFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                marstype_list,
                marsprep_trigger_nodes=marsprep_trigger_nodes,
                ecf_files_remotely=ecf_files_remotely,
                add_var_trigger=add_var_trigger,
                remote_path=remote_path,
            )
            # For SLAF (Scaled Lagged Average Forecasting),
            #   we call Marsprep 2 more times with altered bdshift
            slaflag = config.get(f"eps.members.{member}.boundaries.slaflag", "PT0H")
            slafdiff = config.get(f"eps.members.{member}.boundaries.slafdiff", "PT0H")
            if slaflag != "PT0H" and slafdiff != "PT0H":
                slafk = float(config.get(f"eps.members.{member}.boundaries.slafk", "1.0"))
                logger.info(
                    "member={}, slaflag={}, slafdiff={}, slafk={}",
                    member,
                    slaflag,
                    slafdiff,
                    slafk,
                )
                bdshift = ["PT0H"]
                bdshift.append(
                    duration_isoformat(as_timedelta(slaflag) - as_timedelta(slafdiff))
                )
                bdshift.append(duration_isoformat(as_timedelta(slaflag)))
                for i in 1, 2:
                    SLAFpartFamily(
                        f"SLAFpart{i}",
                        "Marsprep",
                        self,
                        config,
                        task_settings,
                        input_template,
                        ecf_files,
                        trigger=marsprep_trigger_nodes,
                        variables={"ARGS": f"extra_bdshift={bdshift[i]}"},
                        ecf_files_remotely=ecf_files_remotely,
                    )


class CamsAerosolsFamily(EcflowSuiteFamily):
    """Class for creating the CamsAerosols ecFlow family.

    Retrieves the CAMS data (MarsprepCams) and interpolates the CAMS aerosols to
    the model domain (one C903Cams per LBC batch). CAMS has no ensemble, so this
    is done once per cycle and the result is merged into the boundaries of every
    member by MergeCamsLbc.
    """

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        cycles: Cycles,
        trigger=None,
        ecf_files_remotely=None,
        dry_run: bool = False,
    ):
        """Class initialization."""
        super().__init__(
            "CamsAerosols",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )
        self.marsprep = EcflowSuiteTask(
            "MarsprepCams",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            ecf_files_remotely=ecf_files_remotely,
        )

        lbc_family = EcflowSuiteFamily(
            "LBCs", self, ecf_files, ecf_files_remotely=ecf_files_remotely
        )
        limit = add_lbc_limit(lbc_family, "cams_lbc_limit", config, dry_run)

        # C903Cams task per batch, for the same LBCs as the C903 of the members
        self.c903_tasks = {}
        basetime = as_datetime(cycles.current_cycle.basetime)
        for lbc_part, batch in enumerate(cycle_lbc_batches(config, cycles), 1):
            bd_index_time_dict = interpolated_lbcs(
                config, batch, cycles.current_index == 0
            )
            batch_family = EcflowSuiteFamily(
                f"part_{lbc_part}",
                lbc_family,
                ecf_files,
                ecf_files_remotely=ecf_files_remotely,
                limit=limit,
            )
            offsets = lbc_offsets(bd_index_time_dict, basetime)
            task = EcflowSuiteTask(
                "C903Cams",
                batch_family,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables={"ARGS": f"bd_index_offset_dict={offsets};prep_step=False"},
                trigger=self.marsprep,
                ecf_files_remotely=ecf_files_remotely,
            )
            for bd_index in bd_index_time_dict:
                self.c903_tasks[bd_index] = task

    def c903_tasks_for(self, bd_indices) -> List[EcflowSuiteTask]:
        """Return the C903Cams tasks that produce the given boundary indices.

        Args:
            bd_indices (Iterable[int]): Boundary indices

        Returns:
            List[EcflowSuiteTask]: The C903Cams tasks

        Raises:
            KeyError: If no C903Cams task produces one of the indices
        """
        tasks = []
        for bd_index in bd_indices:
            if bd_index not in self.c903_tasks:
                raise KeyError(f"No C903Cams task for boundary index {bd_index}")
            task = self.c903_tasks[bd_index]
            if task not in tasks:
                tasks.append(task)
        return tasks


class E923UpdateFamily(EcflowSuiteFamily):
    """Class for creating the E923Update ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            "E923Update",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        for flag in ("member_specific_mars_prep", "member_specific_static_data"):
            if config[f"suite_control.{flag}"]:
                raise (
                    NotImplementedError(f"This is not yet implemented for {flag} = True")
                )

        input_data = MarsprepFamily(
            self,
            config,
            task_settings,
            input_template,
            ecf_files,
            marstype_list=["GG", "SH", "latlon"],
            ecf_files_remotely=ecf_files_remotely,
            forecast_range="PT0H",
            members=[0],
        )

        prep_task = EcflowSuiteTask(
            "Prep",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=input_data,
            ecf_files_remotely=ecf_files_remotely,
        )

        EcflowSuiteTask(
            "E923Update",
            self,
            config,
            task_settings,
            ecf_files,
            trigger=prep_task,
            input_template=input_template,
            ecf_files_remotely=ecf_files_remotely,
        )


class PrepFamily(EcflowSuiteFamily):
    """Class for creating the PrepFamily ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            "Prep",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        bd_step_index = 0
        mode = config["suite_control.mode"]
        if mode == "restart":
            bd_step_index = 1

        split_mars_by_step_task = None
        if config["suite_control.split_mars_by_step"]:
            args = f"bd_index={bd_step_index};prep_step=True"
            variables = {"ARGS": args}
            split_mars_by_step_task = EcflowSuiteTask(
                "marsprep",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables=variables,
                ecf_files_remotely=ecf_files_remotely,
            )

        EcflowSuiteTask(
            "Prep",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=split_mars_by_step_task,
            ecf_files_remotely=ecf_files_remotely,
        )


class LBCSubFamilyGenerator(EcflowSuiteFamily):
    """Class for creating the ecFlow LBCSubFamilyGenerator.

    When iterating over this class, it will create a new LBC family for each
    time in the lbc_time_generator.
    """

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        bdint: timedelta,
        lbc_time_generator: Generator[Tuple[List[int], List[datetime]], None, None],
        trigger=None,
        ecf_files_remotely=None,
        is_first_cycle: bool = True,
        limit: Optional[EcflowSuiteLimit] = None,
        member=0,
        do_slaf=False,
        cams_family=None,
        basetime: Optional[datetime] = None,
    ):
        """Class initialization."""
        self.parent = parent
        self.basetime = basetime
        self.config = config
        self.task_settings = task_settings
        self.input_template = input_template
        self.ecf_files = ecf_files
        self.ecf_files_remotely = ecf_files_remotely
        self.is_first_cycle = is_first_cycle
        self.limit = limit
        self.bdint = bdint
        self.member = member
        self.lbc_trigger = trigger
        self.split_mars_by_step_fam = None
        self.do_glprep = self.config.get("suite_control.do_glprep", False)
        self.do_slaf = do_slaf and not self.do_glprep
        # CAMS aerosols in the boundaries
        self.use_cams = use_cams_aerosols(config)
        self.cams_family = cams_family
        if self.use_cams and (self.do_glprep or self.do_slaf):
            raise ValueError(
                "nrt_aerosols.active is not supported together with "
                "suite_control.do_glprep or boundaries.do_slaf"
            )

        if self.do_slaf:
            # Must not exhaust the generator in the planning
            ltg1, ltg2 = tee(lbc_time_generator)
            self.lbc_time_generator = ltg1
            self.slaf_doer = slaf_planner(config, ltg2, self.member)
        else:
            self.lbc_time_generator = lbc_time_generator
            self.slaf_doer = {}

    def __iter__(self):
        if self.do_slaf:
            bdshift = [as_timedelta("PT0H") for i in range(3)]
        if self.config["suite_control.do_marsprep"]:
            interpolation_task_name = "C903"
        elif self.do_glprep:
            interpolation_task_name = "GlBd"
        else:
            interpolation_task_name = "E927"
        for lbc_part, bd_index_time_dict_sst in enumerate(self.lbc_time_generator, 1):
            bd_index_time_dict = interpolated_lbcs(
                self.config, bd_index_time_dict_sst, self.is_first_cycle
            )

            args = (
                f"bd_index_offset_dict={lbc_offsets(bd_index_time_dict, self.basetime)};"
                "prep_step=False"
            )
            # With mode "start", the boundary tasks decide when they run whether
            # index 0 is needed, as the cycle family of the start cycle may run
            # again for later dates in a YMD repeat (see Boundary)
            variables = {"ARGS": args}
            member = self.member

            # Numbered, as the boundaries of a batch may be decided when the
            # tasks run (e.g. index 0 with mode "start")
            lbc_family_name = f"part_{lbc_part}"

            super().__init__(
                lbc_family_name,
                self.parent,
                self.ecf_files,
                trigger=None,
                variables=None,
                ecf_files_remotely=self.ecf_files_remotely,
                limit=self.limit,
            )

            self.split_mars_by_step_fam = None
            if self.config["suite_control.split_mars_by_step"]:
                marstype_list = ["all"]
                if self.config["suite_control.split_mars"]:
                    marstype_list = ["GG", "SH", "UA"]
                self.split_mars_by_step_fam = MarsprepFamily(
                    self,
                    self.config,
                    self.task_settings,
                    self.input_template,
                    self.ecf_files,
                    marstype_list,
                    variables=variables,
                    ecf_files_remotely=self.ecf_files_remotely,
                )
            doit = True
            task_name = interpolation_task_name
            trigger = [self.lbc_trigger]
            trigger.append(self.split_mars_by_step_fam)
            if self.do_slaf:
                doer, part, addpert_trigger = self.slaf_worker(
                    interpolation_task_name, None, bdshift[0], bd_index_time_dict
                )
                addpert_args = args
                doit = doer == self.member and part == 0
                if not doit and self.member == 0:
                    # Member 0 does not run Addpert, so must run C903Light
                    task_name += "Light"
                    args += f";duo={doer}:{part};me=0"
                    trigger.append(addpert_trigger)
                    doit = True
            if doit:
                interpolation_task = EcflowSuiteTask(
                    task_name,
                    self,
                    self.config,
                    self.task_settings,
                    self.ecf_files,
                    input_template=self.input_template,
                    variables={"ARGS": args},
                    trigger=[trig for trig in trigger if trig is not None],
                    ecf_files_remotely=self.ecf_files_remotely,
                )
                if self.use_cams:
                    self.add_cams_merge(args, interpolation_task, bd_index_time_dict)
            if self.do_slaf:
                addpert_args += f";doer0={doer};part0={part};me={self.member}"
            if self.config["general.upd_sst_sic"] and interpolation_task_name == "C903":
                offsets = lbc_offsets(bd_index_time_dict_sst, self.basetime)
                args = f"bd_index_offset_dict={offsets};prep_step=False"
                variables = {"ARGS": args}
                EcflowSuiteTask(
                    "InterpolSstSic",
                    self,
                    self.config,
                    self.task_settings,
                    self.ecf_files,
                    input_template=self.input_template,
                    variables=variables,
                    trigger=self.split_mars_by_step_fam,
                    ecf_files_remotely=self.ecf_files_remotely,
                )

            if self.do_slaf:
                # For SLAF (Scaled Lagged Average Forecasting), we call C903 2 more times
                #   with altered bdshift, and add it all up in the end (in Addpert)
                slaflag = self.config.get(
                    f"eps.members.{member}.boundaries.slaflag", "PT0H"
                )
                slafdiff = self.config.get(
                    f"eps.members.{member}.boundaries.slafdiff", "PT0H"
                )
                if slaflag != "PT0H" and slafdiff != "PT0H":
                    bdshift[1] = as_timedelta(slaflag) - as_timedelta(slafdiff)
                    bdshift[2] = as_timedelta(slaflag)
                    for i in (1, 2):
                        bdsi = duration_isoformat(bdshift[i])
                        args = (
                            variables["ARGS"]
                            + f";extra_bdshift={bdsi};target_suffix='_slaf{i}'"
                        )
                        doer, part, addpert_trigger = self.slaf_worker(
                            interpolation_task_name,
                            addpert_trigger,
                            bdshift[i],
                            bd_index_time_dict,
                        )
                        if doer == self.member and part == i:
                            SLAFpartFamily(
                                f"SLAFpart{i}",
                                interpolation_task_name,
                                self,
                                self.config,
                                self.task_settings,
                                self.input_template,
                                self.ecf_files,
                                trigger=self.split_mars_by_step_fam,
                                variables={"ARGS": args},
                                ecf_files_remotely=self.ecf_files_remotely,
                            )
                        addpert_args += (
                            f";doer{i}={doer};part{i}={part};bdshift{i}={bdsi}"
                        )
                    EcflowSuiteTask(
                        "Addpert",
                        self,
                        self.config,
                        self.task_settings,
                        self.ecf_files,
                        input_template=self.input_template,
                        variables={"ARGS": addpert_args},
                        trigger=addpert_trigger,
                        ecf_files_remotely=self.ecf_files_remotely,
                    )

            yield self

    def add_cams_merge(
        self, args: str, interpolation_task: EcflowSuiteTask, bd_index_time_dict
    ):
        """Add the task that merges the CAMS aerosols into the boundaries.

        Args:
            args (str): ARGS of the interpolation task
            interpolation_task (EcflowSuiteTask): The interpolation task
            bd_index_time_dict (dict): Boundary indices and times of this batch

        Raises:
            RuntimeError: If there is no CamsAerosols family
        """
        if self.cams_family is None:
            raise RuntimeError("nrt_aerosols.active requires a CamsAerosols family")
        EcflowSuiteTask(
            "MergeCamsLbc",
            self,
            self.config,
            self.task_settings,
            self.ecf_files,
            input_template=self.input_template,
            variables={"ARGS": args},
            trigger=[
                interpolation_task,
                *self.cams_family.c903_tasks_for(bd_index_time_dict),
            ],
            ecf_files_remotely=self.ecf_files_remotely,
        )

    def slaf_worker(
        self,
        task_name,
        old_trigger,
        bdshift,
        bd_index_time_dict,
    ):
        """Logic to determine worker and additional info for a boundary file batch.

        Args:
            task_name (str):     task name of real job
            old_trigger:         possibly existing trigger
            bdshift (timedelta): SLAF boundary shift for this file
            bd_index_time_dict:  for this batch

        Returns:
            doer:                member that does the actual interpolation
            part:                slaf part for doer
            new_trigger:         (updated) trigger for dependant task (addpert)

        Raises:
            RuntimeError:        if SLAF planning gave inconsistent worker set
        """
        i = 0
        prev_doer = -1
        prev_part = -1
        for bd_index, lbc_time in bd_index_time_dict.items():
            bd_index_shifted = bd_index + bdshift // self.bdint
            lbc_time_shifted = as_datetime(lbc_time) - bdshift
            date_string_shifted = lbc_time_shifted.isoformat(sep="T").replace(
                "+00:00", "Z"
            )
            key = f"{date_string_shifted};{bd_index_shifted}"
            duo = self.slaf_doer[key]
            doer, part = [int(j) for j in duo.split(":", 1)]
            # Could break out here, but check same doer for whole batch
            if i > 0 and (doer != prev_doer or part != prev_part):
                raise RuntimeError("Internal error in SLAF planning")
            prev_doer = doer
            prev_part = part
            i += 1

        new_trigger = EcflowSuiteTriggers([EcflowSuiteTrigger(self)])
        ts_work = new_trigger.trigger_string.replace(
            f"mbr{self.member:03d}", f"mbr{doer:03d}", 1
        )
        if part == 0:
            ts_work = ts_work.replace(" == ", f"/{task_name} == ", 1)
        else:
            ts_work = ts_work.replace(" == ", f"/SLAFpart{part}/{task_name} == ", 1)
        new_trigger.trigger_string = ts_work
        if old_trigger is not None and ts_work != old_trigger.trigger_string:
            new_trigger.trigger_string = "{0} AND {1}".format(
                old_trigger.trigger_string, new_trigger.trigger_string
            )

        return doer, part, new_trigger


class LBCFamily(EcflowSuiteFamily):
    """Class for creating the ecFlow LBCFamily."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        cycles: Cycles,
        trigger=None,
        lbc_family_trigger=None,
        ecf_files_remotely=None,
        dry_run: bool = False,
        member=0,
        cams_family=None,
    ):
        """Class initialization."""
        super().__init__(
            "LBCs",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        lbc_limit = add_lbc_limit(self, "lbc_limit", config, dry_run)

        lbc_family_generator_instance = LBCSubFamilyGenerator(
            self,
            config,
            task_settings,
            input_template,
            ecf_files,
            as_timedelta(config["boundaries.bdint"]),
            cycle_lbc_batches(config, cycles),
            trigger=lbc_family_trigger,
            ecf_files_remotely=ecf_files_remotely,
            is_first_cycle=cycles.current_index == 0,
            limit=lbc_limit,
            member=member,
            do_slaf=config["boundaries.do_slaf"],
            cams_family=cams_family,
            basetime=as_datetime(cycles.current_cycle.basetime),
        )
        # Iterate through the LBC family generator to create the next
        # LBC families
        is_first_lbc_fam = True
        for _ in lbc_family_generator_instance:
            if is_first_lbc_fam and config["suite_control.split_mars_by_step"]:
                lbc_mars_fam = lbc_family_generator_instance.split_mars_by_step_fam
                self.split_mars_by_step_fam = lbc_mars_fam
                is_first_lbc_fam = False


class InterpolationFamily(EcflowSuiteFamily):
    """Class for creating the Interpolation ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        cycles: Cycles,
        trigger=None,
        ecf_files_remotely=None,
        do_prep: bool = True,
        dry_run: bool = False,
        add_var_trigger=None,
        remote_path=None,
        member=0,
        cams_family=None,
        prep_complete=None,
    ):
        """Class initialization."""
        super().__init__(
            "Interpolation",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
            add_var_trigger=add_var_trigger,
            remote_path=remote_path,
        )

        is_first_cycle = cycles.current_index == 0
        mode = config["suite_control.mode"]

        if mode == "restart" or (mode == "start" and not is_first_cycle):
            do_prep = False

        prep_fam = None
        if do_prep:
            prep_fam = PrepFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                ecf_files_remotely=ecf_files_remotely,
            )
            # prep_complete: ecflow complete expression for the Prep family
            if prep_complete is not None and prep_fam.ecf_node is not None:
                prep_fam.ecf_node.add_complete(prep_complete)

        lbc_fam = LBCFamily(
            self,
            config,
            task_settings,
            input_template,
            ecf_files,
            cycles,
            ecf_files_remotely=ecf_files_remotely,
            dry_run=dry_run,
            member=member,
            cams_family=cams_family,
        )

        if config["suite_control.split_mars_by_step"] and prep_fam is not None:
            lbc_mars_fam = lbc_fam.split_mars_by_step_fam
            lbc_mars_fam_path = prep_fam.make_relative(lbc_mars_fam.path)
            if prep_fam.ecf_node is not None:
                prep_fam.ecf_node.add_trigger(f"{lbc_mars_fam_path}==complete")


class InitializationFamily(EcflowSuiteFamily):
    """Class for creating the Initialization ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            "Initialization",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        EcflowSuiteTask(
            "FirstGuess",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            ecf_files_remotely=ecf_files_remotely,
        )


class SubTaskFamily(EcflowSuiteFamily):
    """Class for creating a subtask ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        taskname,
        ntasks: int,
        extra_args=None,
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            f"{taskname}Tasks",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        for tasknr in range(ntasks):
            subfamily = EcflowSuiteFamily(
                f"Subtask_{tasknr:02}",
                self,
                ecf_files,
                ecf_files_remotely=ecf_files_remotely,
            )
            args = f"tasknr={tasknr};ntasks={ntasks}"
            if extra_args is not None:
                args += f";{extra_args}"
            EcflowSuiteTask(
                taskname,
                subfamily,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables={"ARGS": args},
                ecf_files_remotely=ecf_files_remotely,
            )


class ForecastFamily(EcflowSuiteFamily):
    """Class for creating the Forecast ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            "Forecasting",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        # Get the number of I/O processors
        settings = task_settings.get_settings("Forecast")
        procs = ProcessorLayout(settings)
        nproc_io = procs.nproc_io if procs.nproc_io is not None else 0
        n_io_merge = config["suite_control.n_io_merge"] if nproc_io > 0 else 0

        logger.debug(task_settings.get_task_settings("Forecast"))

        forecast_task = EcflowSuiteTask(
            "Forecast",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            ecf_files_remotely=ecf_files_remotely,
        )

        add_calc_fields_trigger = forecast_task
        creategrib_trigger = forecast_task
        if n_io_merge > 0:
            iomerge_trigger = EcflowSuiteTriggers(
                [
                    EcflowSuiteTrigger(forecast_task, "active"),
                    EcflowSuiteTrigger(forecast_task, "complete"),
                ],
                mode="OR",
            )
            io_merge = SubTaskFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                "IOmerge",
                n_io_merge,
                extra_args=f"nproc_io={nproc_io}",
                trigger=iomerge_trigger,
                ecf_files_remotely=ecf_files_remotely,
            )
            add_calc_fields_trigger = io_merge
            creategrib_trigger = io_merge

        fdb_sqlite_trigger = creategrib_trigger
        if len(config.get("creategrib.CreateGrib.conversions", [])) > 0:
            create_grib_family = SubTaskFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                "CreateGrib",
                config.get("suite_control.n_creategrib", 1),
                trigger=creategrib_trigger,
                ecf_files_remotely=ecf_files_remotely,
            )
            add_calc_fields_trigger = create_grib_family
            fdb_sqlite_trigger = create_grib_family

        if config["suite_control.do_addcalculatedfields"]:
            fdb_sqlite_trigger = SubTaskFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                "AddCalculatedFields",
                config.get("suite_control.n_addcalculatedfields", 1),
                trigger=add_calc_fields_trigger,
                ecf_files_remotely=ecf_files_remotely,
            )

        fdb_sel = config.get("archiving.FDB.fdb", {})
        fdb_archiving_active = [v["active"] for v in fdb_sel.values()]
        if any(fdb_archiving_active):
            EcflowSuiteTask(
                "ArchiveFDB",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=fdb_sqlite_trigger,
                ecf_files_remotely=ecf_files_remotely,
            )

        databridge_sel = config.get("archiving.DataBridge.fdb", {})
        databridge_archiving_active = [v["active"] for v in databridge_sel.values()]
        if any(databridge_archiving_active):
            EcflowSuiteTask(
                "ArchiveDataBridge",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=fdb_sqlite_trigger,
                ecf_files_remotely=ecf_files_remotely,
            )

        if config["suite_control.do_extractsqlite"]:
            EcflowSuiteTask(
                "ExtractSQLite",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=fdb_sqlite_trigger,
            )


class CycleFamily(EcflowSuiteFamily):
    """Class for creating the Cycle ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
        interpolation_families=None,
        cycle_basetime=None,
    ):
        """Class initialization."""
        super().__init__(
            "Cycle",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        if (
            config["perturbations.pertana.active"]
            or config["perturbations.pertsurf.active"]
        ):
            perturbation_family = PerturbationFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                pertana_trigger=interpolation_families,
                ecf_files_remotely=ecf_files_remotely,
            )
        else:
            perturbation_family = trigger

        if config["suite_control.do_assimilation"]:
            assimilation_family = AssimilationFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                trigger=perturbation_family,
                ecf_files_remotely=ecf_files_remotely,
                cycle_basetime=cycle_basetime,
            )
            forecast_trigger = assimilation_family
        else:
            forecast_trigger = perturbation_family

        ForecastFamily(
            self,
            config,
            task_settings,
            input_template,
            ecf_files,
            trigger=forecast_trigger,
            ecf_files_remotely=ecf_files_remotely,
        )


class PostCycleFamily(EcflowSuiteFamily):
    """Class for creating the PostCycle ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        external_cycle_cleaning_trigger=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            "PostCycle",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        collectlogs_triggers = []
        cleaning_triggers = []
        if config["suite_control.do_archiving"]:
            archive_hour = EcflowSuiteTask(
                "ArchiveHour",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                ecf_files_remotely=ecf_files_remotely,
            )
            cleaning_triggers.append(archive_hour)
            collectlogs_triggers.append(archive_hour)

        # The first cycle has no previous cycle to clean, unless it is repeated
        if config["suite_control.do_cleaning"] and (
            external_cycle_cleaning_trigger is not None
            or config.get("suite_control.do_repeat", False)
        ):
            if external_cycle_cleaning_trigger is not None:
                cleaning_triggers.append(external_cycle_cleaning_trigger)

            cleaning_task = EcflowSuiteTask(
                "CycleCleaning",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=cleaning_triggers,
                variables={
                    "TACTUS_TASK": "Cleaning",
                    "ARGS": "cleaning_type=CycleCleaning",
                },
                ecf_files_remotely=ecf_files_remotely,
            )
            cleaning_triggers.append(cleaning_task)
            collectlogs_triggers.append(cleaning_task)

        EcflowSuiteTask(
            "CollectLogsHour",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            variables=None,
            trigger=collectlogs_triggers,
            ecf_files_remotely=ecf_files_remotely,
        )


class PerturbationFamily(EcflowSuiteFamily):
    """Class for creating the Perturbation ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        pertana_trigger=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            "Perturbations",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        if config["perturbations.pertana.active"]:
            _pertana_trigger = pertana_trigger.get(0) if pertana_trigger else None

            EcflowSuiteTask(
                "Pertana",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=_pertana_trigger,
                ecf_files_remotely=ecf_files_remotely,
            )

        if config["perturbations.pertsurf.active"]:
            EcflowSuiteTask(
                "Pertsurf",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                trigger=trigger,
                ecf_files_remotely=ecf_files_remotely,
            )


class TimeDependentFamily(EcflowSuiteFamily):
    """Class for creating the time dependent part of a tactus suite.

    Extra nodes per cycle can be added by overriding ``add_time_family_nodes``.
    """

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger: Optional[EcflowSuiteTask | StaticDataFamily] = None,
        ecf_files_remotely=None,
        do_prep: bool = True,
        dry_run: bool = False,
    ):
        """Class initialization."""
        cycles = Cycles(
            first_cycle=config["general.times.start"],
            last_cycle=config["general.times.end"],
            cycle_length=config["general.times.cycle_length"],
        )

        prev_cycle_triggers = {}
        prev_interpolation_triggers = {}
        postcycle_families = {}
        prev_cams_marsprep = None

        # With suite_control.do_repeat, only the cycles of the first day are
        # defined, and the Cycles family is repeated over the dates (YMD).
        repeat = None
        day_cycles = None
        if config.get("suite_control.do_repeat", False):
            if self.has_mirror_family(config):
                raise ValueError("Mirror families do not support suite_control.do_repeat")
            repeat, day_cycles = daily_repeat(
                list(cycles), as_timedelta(config["general.times.cycle_length"])
            )
            # The cycle dates come from YMD, so a day must not cross midnight
            if any(cycle.day != day_cycles[0].day for cycle in day_cycles):
                raise ValueError(
                    "suite_control.do_repeat needs the cycles of a day to start at "
                    f"00 UTC, but the first cycle is at {day_cycles[0].time}"
                )

        cycles_family = EcflowSuiteFamily(
            "Cycles",
            parent,
            ecf_files,
            repeat=repeat,
            ecf_files_remotely=ecf_files_remotely,
        )
        # The Cycles family completes after the last cycle, and in a repeat only
        # after the last date, so the nodes that follow the cycles trigger on it
        self._last_node = cycles_family

        # With mode "start", Prep is only for the start cycle. In a repeat, the
        # family of the start cycle runs again for the later dates, where ecflow
        # sets Prep to complete.
        prep_complete = None
        if repeat is not None and config["suite_control.mode"] == "start":
            prep_complete = f"{cycles_family.path}:{repeat.variable} > {repeat.start}"

        # Iterate over the Cycles object itself: the families below read its
        # current cycle (e.g. InterpolationFamily for the first cycle).
        for cycle in cycles:
            if day_cycles is not None and cycle not in day_cycles:
                break

            # The date is in YMD when repeating, so only the time names the family
            # and ecflow fills the date of the times from the YMD repeat
            if repeat is None:
                name = f"{cycle.day}_{cycle.time}"
                time_variables = {
                    "BASETIME": cycle.basetime,
                    "VALIDTIME": cycle.validtime,
                }
            else:
                name = cycle.time
                cycle_time = datetime.strptime(cycle.time, "%H%M").strftime(
                    "%%YMD_YYYY%%-%%YMD_MM%%-%%YMD_DD%%T%H:%M:%SZ"
                )
                time_variables = {
                    "BASETIME": cycle_time,
                    "VALIDTIME": cycle_time,
                }
            time_family = EcflowSuiteFamily(
                name,
                cycles_family,
                ecf_files,
                variables=time_variables,
                ecf_files_remotely=ecf_files_remotely,
            )

            check_globaldt_date = check_offline_date = path_globaldt = path_offline = None

            if not config["suite_control.member_specific_mars_prep"]:
                external_marsprep_trigger_nodes = [
                    prev_interpolation_triggers.get(member)
                    for member in config["eps.general.members"]
                ]
                external_marsprep_trigger_nodes = (
                    external_marsprep_trigger_nodes
                    if all(external_marsprep_trigger_nodes)
                    else None
                )

                if self.has_mirror_family(config):
                    MirrorFamily(
                        time_family,
                        config,
                        task_settings,
                        input_template,
                        ecf_files,
                        ecf_files_remotely=ecf_files_remotely,
                        cycle_valid=cycle.validtime,
                    )

                    if self.active_mirror(config, "globalDT"):
                        path_globaldt = "{0}/Mirrors/{1}".format(
                            time_family.path,
                            config["scheduler.mirror_globalDT"]["remote_path"].split("/")[
                                -1
                            ],
                        )

                        if config["scheduler.mirror_globalDT"]["check_var"]:
                            check_globaldt_date = {
                                config["scheduler.mirror_globalDT"][
                                    "check_var"
                                ]: cycle.day
                            }

                    if self.active_mirror(config, "offline"):
                        path_offline = "{0}/Mirrors/{1}".format(
                            time_family.path,
                            config["scheduler.mirror_offline"]["remote_path"].split("/")[
                                -1
                            ],
                        )
                        if config["scheduler.mirror_offline"]["check_var"]:
                            check_offline_date = {
                                config["scheduler.mirror_offline"][
                                    "check_var"
                                ]: "{0}/{1}".format(cycle.day, cycle.time)
                            }

                    if self.active_mirror(config, "host_case"):
                        path_offline = "{0}/Mirrors/{1}".format(
                            time_family.path,
                            config["scheduler.mirror_host_case"]["remote_path"].split(
                                "/"
                            )[-1],
                        )
                        logger.info(config["scheduler.mirror_host_case"]["check_var"])
                        if config["scheduler.mirror_host_case"]["check_var"]:
                            check_offline_date = {
                                config["scheduler.mirror_host_case"][
                                    "check_var"
                                ]: "{0}/{1}".format(cycle.day, "0000")
                            }

                inputdata = InputDataFamily(
                    time_family,
                    config,
                    task_settings,
                    input_template,
                    ecf_files,
                    trigger=trigger,
                    ecf_files_remotely=ecf_files_remotely,
                    external_marsprep_trigger_node=external_marsprep_trigger_nodes,
                    add_var_trigger=check_globaldt_date,
                    remote_path=path_globaldt,
                )
                ready_for_cycle = inputdata

            # CAMS aerosols for the boundaries, shared by all members. Retrieved
            # one cycle at a time, as cycles may share a CAMS forecast.
            cams_family = None
            if (
                use_cams_aerosols(config)
                and config["suite_control.interpolate_boundaries"]
            ):
                cams_family = CamsAerosolsFamily(
                    time_family,
                    config,
                    task_settings,
                    input_template,
                    ecf_files,
                    cycles,
                    trigger=[
                        node for node in (trigger, prev_cams_marsprep) if node is not None
                    ],
                    ecf_files_remotely=ecf_files_remotely,
                    dry_run=dry_run,
                )
                prev_cams_marsprep = cams_family.marsprep

            member_families: List[EcflowSuiteFamily] = []
            member_cycle_families: List[EcflowSuiteFamily] = []
            for member in config["eps.general.members"]:
                member_config = get_member_config(config, member=member)

                member_family = EcflowSuiteFamily(
                    f"mbr{member:03d}",
                    time_family,
                    ecf_files,
                    variables={"MEMBER": member},
                    ecf_files_remotely=ecf_files_remotely,
                )
                member_families.append(member_family)

                mbr_trigger = trigger
                if member_config["suite_control.member_specific_static_data"]:
                    # If trigger has static_data_members, then let each member family
                    # trigger on the corresponding static_data_member
                    try:
                        mbr_trigger = trigger.static_data_members[member]
                    except KeyError:
                        logger.warning(
                            f"Static data member for member {member} not found "
                            f"in trigger. Using trigger {trigger}"
                        )

                if member_config["suite_control.member_specific_mars_prep"]:
                    external_marsprep_trigger_nodes = [
                        prev_interpolation_triggers.get(member)
                    ]
                    external_marsprep_trigger_nodes = (
                        external_marsprep_trigger_nodes
                        if all(external_marsprep_trigger_nodes)
                        else None
                    )

                    inputdata = InputDataFamily(
                        member_family,
                        member_config,
                        task_settings,
                        input_template,
                        ecf_files,
                        trigger=mbr_trigger,
                        ecf_files_remotely=ecf_files_remotely,
                        external_marsprep_trigger_node=external_marsprep_trigger_nodes,
                        member=member,
                    )
                    ready_for_cycle = inputdata

                if member_config["suite_control.interpolate_boundaries"]:
                    int_family = InterpolationFamily(
                        member_family,
                        member_config,
                        task_settings,
                        input_template,
                        ecf_files,
                        cycles,
                        trigger=inputdata,
                        ecf_files_remotely=ecf_files_remotely,
                        do_prep=do_prep,
                        dry_run=dry_run,
                        add_var_trigger=check_offline_date,
                        remote_path=path_offline,
                        member=member,
                        cams_family=cams_family,
                        prep_complete=prep_complete,
                    )

                    ready_for_cycle = prev_interpolation_triggers[member] = int_family

                prev_cycle_trigger = prev_cycle_triggers.get(member)
                if prev_cycle_trigger:
                    ready_for_cycle = (
                        [*ready_for_cycle, *prev_cycle_trigger]
                        if isinstance(ready_for_cycle, list)
                        else [ready_for_cycle, *prev_cycle_trigger]
                    )

                cycle_family = CycleFamily(
                    member_family,
                    member_config,
                    task_settings,
                    input_template,
                    ecf_files,
                    trigger=ready_for_cycle,
                    ecf_files_remotely=ecf_files_remotely,
                    interpolation_families=prev_interpolation_triggers,
                    cycle_basetime=cycle.basetime,
                )
                member_cycle_families.append(cycle_family)
                prev_cycle_triggers[member] = [cycle_family]

                postcycle_families[member] = PostCycleFamily(
                    member_family,
                    member_config,
                    task_settings,
                    input_template,
                    ecf_files,
                    trigger=cycle_family,
                    external_cycle_cleaning_trigger=postcycle_families.get(member),
                    ecf_files_remotely=ecf_files_remotely,
                )

            if (
                config["suite_control.do_extractsqlite"]
                and config["suite_control.do_mergesqlite"]
                and len(config["eps.general.members"]) > 1
            ):
                MergeSQLitesFamily(
                    time_family,
                    config,
                    task_settings,
                    ecf_files,
                    trigger=member_families,
                    input_template=input_template,
                    ecf_files_remotely=ecf_files_remotely,
                )

            self.add_time_family_nodes(
                time_family,
                config,
                task_settings,
                input_template,
                ecf_files,
                member_cycle_families,
                ecf_files_remotely=ecf_files_remotely,
            )

    def add_time_family_nodes(
        self,
        time_family,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        member_cycle_families: List[EcflowSuiteFamily],
        ecf_files_remotely=None,
    ):
        """Add extra nodes to the time family of each cycle.

        Called once per cycle after all member families have been created.
        Does nothing by default; override in a subclass to add nodes.

        Args:
            time_family: The time family of the current cycle.
            config: Experiment config.
            task_settings: Submission configuration.
            input_template: ecFlow job template.
            ecf_files: Local ecf script path prefix.
            member_cycle_families: The cycle families of all members.
            ecf_files_remotely: Remote ecf script path prefix.
        """

    @property
    def last_node(self):
        """Return the Cycles family, which completes after the last cycle."""
        return self._last_node

    def active_mirror(self, config, tag):
        """Detects active mirror from a given tag."""
        return (
            config[f"suite_control.mirror_{tag}"] and f"scheduler.mirror_{tag}" in config
        )

    def has_mirror_family(self, config):
        """Detects if we have any active mirrors."""
        mirror_options = ("globalDT", "offline", "host_case")
        return any(
            (config[f"suite_control.mirror_{x}"] and f"scheduler.mirror_{x}" in config)
            for x in mirror_options
        )


class MergeSQLitesFamily(EcflowSuiteFamily):
    """Class for creating the MergeSQLites ecFlow family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        ecf_files,
        trigger=None,
        input_template=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            "MergeSQLites",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )
        merge_sqlites = EcflowSuiteTask(
            "MergeSQLites",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )
        if config["suite_control.do_archiving"]:
            EcflowSuiteTask(
                "ArchiveMergedSQLites",
                self,
                config,
                task_settings,
                ecf_files,
                trigger=merge_sqlites,
                input_template=input_template,
                ecf_files_remotely=ecf_files_remotely,
            )


class SLAFpartFamily(EcflowSuiteFamily):
    """Helper class for constructing SLAF perturbations (for EPS)."""

    def __init__(
        self,
        name,
        subtask,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        variables=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            name,
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        EcflowSuiteTask(
            subtask,
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=trigger,
            variables=variables,
            ecf_files_remotely=ecf_files_remotely,
        )


class CompilationFamily(EcflowSuiteFamily):
    """Class for compilation family."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        ecf_files,
        trigger=None,
        input_template=None,
        ecf_files_remotely=None,
    ):
        """Class initialization."""
        super().__init__(
            "Compilation",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        clone_ial = EcflowSuiteTask(
            "IALClone",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            ecf_files_remotely=ecf_files_remotely,
        )

        create_bundle = EcflowSuiteTask(
            "TactusBundleCreate",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            ecf_files_remotely=ecf_files_remotely,
            trigger=EcflowSuiteTriggers(EcflowSuiteTrigger(clone_ial)),
        )

        build_familiy = EcflowSuiteFamily(
            "TactusBundleBuild",
            self,
            ecf_files,
            ecf_files_remotely=ecf_files_remotely,
        )
        precision_dict = {"R64": "double"}
        if config["submission"]["precision"] == "R32":
            precision_dict["R32"] = "single"

        for precision in precision_dict:
            prec_familiy = EcflowSuiteFamily(
                precision,
                build_familiy,
                ecf_files,
                ecf_files_remotely=ecf_files_remotely,
            )
            EcflowSuiteTask(
                "TactusBundleBuild",
                prec_familiy,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                ecf_files_remotely=ecf_files_remotely,
                variables={
                    "ARGS": f"prec={precision}",
                    "FP_PRECISION": precision_dict[precision],
                },
                trigger=EcflowSuiteTriggers(EcflowSuiteTrigger(create_bundle)),
            )

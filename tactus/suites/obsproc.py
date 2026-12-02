"""Ecflow obs processing suite."""

from datetime import timedelta
from pathlib import Path

from tactus.datetime_utils import as_datetime, as_timedelta
from tactus.logs import logger
from tactus.os_utils import tactusmakedirs
from tactus.suites.base import (
    EcflowSuiteFamily,
    EcflowSuiteRepeatDate,
    EcflowSuiteTask,
    SuiteDefinition,
)
from tactus.suites.obs_components import ObservationFamily
from tactus.suites.suite_utils import Cycles

ONE_DAY = timedelta(days=1)


def daily_repeat(cycles, cycle_length):
    """Return a daily YMD repeat and the cycles of its first day.

    The first day spans 24 hours from the first cycle, so it may cross
    midnight. Its cycle families are repeated for every date from the first
    to the last cycle.

    Args:
        cycles (list): Cycle objects
        cycle_length (timedelta): Cycle length

    Returns:
        tuple: EcflowSuiteRepeatDate and the cycles of the first day

    Raises:
        ValueError: The cycle length does not divide a day
    """
    if cycle_length > ONE_DAY or ONE_DAY % cycle_length:
        raise ValueError(
            f"A daily repeat needs a cycle length that divides a day, got {cycle_length}"
        )
    first = as_datetime(cycles[0].basetime)
    last = as_datetime(cycles[-1].basetime)
    day_cycles = [c for c in cycles if as_datetime(c.basetime) < first + ONE_DAY]
    span = as_datetime(day_cycles[-1].basetime) - first

    # Number of days after the first one, so that the last day contains `last`
    offset = last - span - first
    ndays = -(-offset // ONE_DAY) if offset > timedelta(0) else 0
    if offset % ONE_DAY:
        logger.warning(
            "Repeat runs whole days: the last day ends at {}, not at {}",
            first + ndays * ONE_DAY + span,
            last,
        )
    return EcflowSuiteRepeatDate(first, first + ndays * ONE_DAY), day_cycles


class ObsprocSuiteDefinition(SuiteDefinition):
    """Obsprocessing."""

    def __init__(
        self,
        config,
        dry_run=False,
    ):
        """Construct the definition.

        One family per cycle, from general.times.start to general.times.end.
        With suite_control.do_repeat, only the cycles of one day are defined,
        in a family that is repeated over the dates (ecflow variable YMD).

        Args:
            config (ParsedConfig): Configuration file
            dry_run (bool, optional): Dry run not using ecflow. Defaults to False.

        Raises:
            ModuleNotFoundError: If ecflow is not loaded and not dry_run

        """
        # Call the base class constructor
        SuiteDefinition.__init__(self, config, dry_run=dry_run)

        unix_group = self.platform.get_platform_value("unix_group")
        tactusmakedirs(self.joboutdir, unixgroup=unix_group)

        # Get the default input template path
        input_template = (
            Path(__file__).parent.resolve() / "../templates/ecflow/default.py"
        )
        input_template = input_template.as_posix()

        prep_run = EcflowSuiteTask(
            "PrepRun",
            self.suite,
            config,
            self.task_settings,
            self.ecf_files,
            input_template=input_template,
            ecf_files_remotely=self.ecf_files_remotely,
        )

        cycle_length = config["general.times.cycle_length"]
        cycles = list(
            Cycles(
                first_cycle=config["general.times.start"],
                last_cycle=config["general.times.end"],
                cycle_length=cycle_length,
            )
        )
        repeat = None
        if config.get("suite_control.do_repeat", False):
            repeat, cycles = daily_repeat(cycles, as_timedelta(cycle_length))

        cycles_family = EcflowSuiteFamily(
            "Cycles",
            self.suite,
            self.ecf_files,
            trigger=prep_run,
            repeat=repeat,
            ecf_files_remotely=self.ecf_files_remotely,
        )

        # OBSTABLE sqlite files are independent of the DA activation and are
        # only supported for the surface stream.
        do_obstable = config.get("suite_control.do_obstable", False)
        previous = None
        for cycle in cycles:
            # The date is in YMD when repeating, so only the time names the family
            name = cycle.time if repeat is not None else f"{cycle.day}_{cycle.time}"
            cycle_family = EcflowSuiteFamily(
                name,
                cycles_family,
                self.ecf_files,
                variables={"BASETIME": cycle.basetime, "VALIDTIME": cycle.validtime},
                trigger=previous,
                ecf_files_remotely=self.ecf_files_remotely,
            )
            for da_stream in ("surface", "upper_air"):
                do_odb = config.get(f"da.{da_stream}.active", False)
                do_sqlite = do_obstable and da_stream == "surface"
                if do_odb or do_sqlite:
                    ObservationFamily(
                        cycle_family,
                        config,
                        self.task_settings,
                        input_template,
                        self.ecf_files,
                        da_stream=da_stream,
                        obs_types=config.get("observations.obs_types"),
                        ecf_files_remotely=self.ecf_files_remotely,
                        odb=do_odb,
                        obstable=do_sqlite,
                    )
            previous = cycle_family

        if config["suite_control.do_cleaning"]:
            EcflowSuiteTask(
                "PostMortem",
                self.suite,
                config,
                self.task_settings,
                self.ecf_files,
                input_template=input_template,
                trigger=cycles_family,
                variables={
                    "TACTUS_TASK": "Cleaning",
                    "ARGS": "cleaning_type=PostMortem",
                },
                ecf_files_remotely=self.ecf_files_remotely,
            )

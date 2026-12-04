"""Module for utility functions used in the suite definition scripts."""

from dataclasses import dataclass, field
from datetime import datetime, timedelta
from typing import Dict, Generator, Iterator, List, Optional

from isodate import duration_isoformat

from ..datetime_utils import as_datetime, as_timedelta
from ..logs import logger
from .base import EcflowSuiteFamily, EcflowSuiteLimit, EcflowSuiteRepeatDate


@dataclass(frozen=True, kw_only=True)
class Cycle:
    """Class for representing a cycle."""

    day: str
    time: str
    validtime: str
    basetime: str


@dataclass
class Cycles:
    """Class for generating and iterating over Cycle objects."""

    first_cycle: str  # Format parseable by as_datetime
    last_cycle: str  # Format parseable by as_datetime
    cycle_length: str  # ISO 8601 format
    _current_index: int = field(init=False, default=0)
    _cycles: List[Cycle] = field(init=False, default_factory=list)

    def __post_init__(self):
        # Generate cycles.
        self._generate_cycles()

    def _generate_cycles(self):
        """Generate cycles."""
        # Convert attributes to datetime objects.
        cycle_time = as_datetime(self.first_cycle)
        last_cycle_time = as_datetime(self.last_cycle)
        cycle_length_timedelta = as_timedelta(self.cycle_length)

        # Generate cycles.
        while cycle_time <= last_cycle_time:
            logger.debug("cycle_time {}", cycle_time)
            self._cycles.append(
                Cycle(
                    day=cycle_time.strftime("%Y%m%d"),
                    time=cycle_time.strftime("%H%M"),
                    validtime=cycle_time.strftime("%Y-%m-%dT%H:%M:%SZ"),
                    basetime=cycle_time.strftime("%Y-%m-%dT%H:%M:%SZ"),
                )
            )
            cycle_time += cycle_length_timedelta

    @property
    def current_index(self) -> int:
        """Return the current cycle index."""
        return self._current_index

    @property
    def current_cycle(self) -> Cycle:
        """Return the current Cycle object."""
        return self._cycles[self._current_index]

    @property
    def next_cycle(self) -> Cycle:
        """Return the next Cycle object.

        Raises:
            StopIteration: If there are no more cycles.
        """
        if self._current_index < len(self._cycles) - 1:
            return self._cycles[self._current_index + 1]

        raise StopIteration

    @property
    def previous_cycle(self) -> Cycle:
        """Return the previous Cycle object.

        Raises:
            StopIteration: If there are no more cycles.
        """
        if self._current_index > 0:
            return self._cycles[self._current_index - 1]

        raise StopIteration

    @property
    def end_of_month(self) -> bool:
        """Return True if the next cycle is in a different month.

        Returns:
            bool: True if the next cycle is in a different month
        """
        _end_of_month = False
        try:
            current_cycle = self.current_cycle
            next_cycle = self.next_cycle
            if as_datetime(current_cycle.day).strftime("%m") != as_datetime(
                next_cycle.day
            ).strftime("%m"):
                _end_of_month = True
        except StopIteration:
            logger.debug("It is last cycle")

        return _end_of_month

    def new_month(self) -> bool:
        """Return True if the current cycle is in a different month.

        Returns:
            bool: True if the current cycle is in a different month
        """
        _new_month = False
        try:
            current_cycle = self.current_cycle
            previous_cycle = self.previous_cycle
            if as_datetime(current_cycle.day).strftime("%m") != as_datetime(
                previous_cycle.day
            ).strftime("%m"):
                _new_month = True
        except StopIteration:
            logger.debug("It is first cycle")

        return _new_month

    def __iter__(self) -> Iterator[Cycle]:
        """Return an iterator over the cycles."""
        self._current_index = 0
        while self._current_index < len(self._cycles):
            yield self._cycles[self._current_index]
            self._current_index += 1


def lbc_times_generator(
    basetime: datetime,
    endtime: datetime,
    step: timedelta,
    mode: str = "start",
    is_first_cycle: bool = True,
    upd_sst_sic: bool = False,
    lbc_per_task: int = 1,
) -> Generator[Dict[int, str], None, None]:
    """Generate lbc times.

    For each of them there will be LBC[NN] family.

    Args:
        basetime: The base time.
        endtime: The end time.
        step: The step size.
        mode: The mode of tactus.
        is_first_cycle: Whether this is the first cycle.
        upd_sst_sic: Whether to update SST/SIC.
        lbc_per_task: Number of LBC assigned to each task. Default 1.

    Returns:
            datetime: The time period for which the last LBC will be computed.

    Yields:
            datetime: The time period for which the next LBC will be computed.
    """
    index = 0
    if (
        mode == "restart" or (mode == "start" and not is_first_cycle)
    ) and not upd_sst_sic:
        basetime += step
        index = 1

    while basetime <= endtime:
        batch: Dict[int, datetime] = {}

        for _ in range(lbc_per_task):
            if basetime > endtime:
                break
            batch[index] = basetime.isoformat("T")
            index += 1
            basetime += step

        if batch:
            yield batch
    # Return the last basetime
    return basetime


def cycle_lbc_batches(config, cycles: Cycles) -> Generator[Dict[int, str], None, None]:
    """Generate the LBC batches of the current cycle.

    Args:
        config (ParsedConfig): Configuration
        cycles (Cycles): Cycles, at the current cycle

    Returns:
        Generator[Dict[int, str], None, None]: The batches, see lbc_times_generator
    """
    basetime = as_datetime(cycles.current_cycle.basetime)
    return lbc_times_generator(
        basetime,
        basetime + as_timedelta(config["general.times.forecast_range"]),
        as_timedelta(config["boundaries.bdint"]),
        mode=config["suite_control.mode"],
        is_first_cycle=cycles.current_index == 0,
        upd_sst_sic=config["general.upd_sst_sic"],
        lbc_per_task=int(config["boundaries.lbc_per_task"]),
    )


def interpolated_lbcs(
    config, bd_index_time_dict: Dict[int, str], is_first_cycle: bool
) -> Dict[int, str]:
    """Return the LBCs of a batch that are interpolated (C903/E927).

    When cycling without assimilation, LBC 0 is not interpolated. It is only in
    the batch for the SST/SIC interpolation.

    Args:
        config (ParsedConfig): Configuration
        bd_index_time_dict (Dict[int, str]): LBC indices and times of the batch
        is_first_cycle (bool): Whether this is the first cycle

    Returns:
        Dict[int, str]: The LBC indices and times to interpolate
    """
    mode = config["suite_control.mode"]
    has_bd_index_zero = 0 in bd_index_time_dict
    is_restart_with_bd_zero = mode == "restart" and has_bd_index_zero
    is_start_with_bd_zero = mode == "start" and has_bd_index_zero and not is_first_cycle
    if not config["suite_control.do_assimilation"] and (
        is_restart_with_bd_zero or is_start_with_bd_zero
    ):
        return {k: v for k, v in bd_index_time_dict.items() if k != 0}
    return bd_index_time_dict


def lbc_batch_name(bd_index_time_dict: Dict[int, str], basetime: datetime) -> str:
    """Return the family name of an LBC batch, from its first and last time.

    Named by the forecast hours of its boundaries, so that the name does not
    depend on the date. ecflow names do not allow "+".

    Args:
        bd_index_time_dict (Dict[int, str]): LBC indices and times of the batch
        basetime (datetime): Cycle basetime

    Returns:
        str: Family name, e.g. H0toH3
    """

    def format_time(t):
        hours, seconds = divmod(int((as_datetime(t) - basetime).total_seconds()), 3600)
        minutes = f"M{seconds // 60:02d}" if seconds else ""
        return f"H{hours}{minutes}"

    min_time = bd_index_time_dict[min(bd_index_time_dict)]
    max_time = bd_index_time_dict[max(bd_index_time_dict)]
    return f"{format_time(min_time)}to{format_time(max_time)}"


def lbc_offsets(bd_index_time_dict: Dict[int, str], basetime: datetime) -> Dict[int, str]:
    """Return the boundary times as offsets to the cycle basetime.

    Args:
        bd_index_time_dict (Dict[int, str]): Boundary times by index
        basetime (datetime): Cycle basetime

    Returns:
        Dict[int, str]: ISO 8601 durations by index
    """
    return {
        bd_index: duration_isoformat(as_datetime(bd_time) - basetime)
        for bd_index, bd_time in bd_index_time_dict.items()
    }


def add_lbc_limit(
    family: EcflowSuiteFamily, name: str, config, dry_run: bool
) -> Optional[EcflowSuiteLimit]:
    """Add a limit on the number of interpolation tasks to a family.

    Args:
        family (EcflowSuiteFamily): Family to add the limit to
        name (str): Limit name
        config (ParsedConfig): Configuration
        dry_run (bool): No limit for a dry run

    Returns:
        Optional[EcflowSuiteLimit]: The limit, None if there is no limit
    """
    bdmax = config["boundaries.max_interpolation_tasks"]
    if dry_run or bdmax <= 0:
        return None
    limit = EcflowSuiteLimit(name, bdmax)
    family.ecf_node.add_limit(limit.limit_name, limit.max_jobs)
    return limit


def combine_triggers(triggers):
    """Combines a list of (list of) triggers.

    Args:
       triggers (list): List of triggers

    Returns:
       combined_triggers (list): A cleaned flattened list of valid triggers

    """
    combined_triggers = []
    for trigger in triggers:
        if isinstance(trigger, (list, tuple)):
            combined_triggers.extend([tri for tri in trigger if tri is not None])
        elif trigger is not None:
            combined_triggers.append(trigger)

    return combined_triggers


def slaf_planner(config, lbc_time_generator, me) -> dict:
    """Distribution of work in case several EPS members need the same boundary files.

    This is typically the case with the SLAF method. Note that every member of the EPS
    calls this routine in the present setup (which is strictly not necessary).

    Args:
        config (BaseConfig):             configuration object
        lbc_time_generator (Generator):  as above
        me (int):                        my EPS member number

    Returns:
        doer (dict):                     Holds, for each unique boundary file, information
                                         about which member will do the actual work
                                         and in which SLAF part (0, 1 or 2).

    Raises:
        RuntimeError:                    If the planning logic fails.
    """
    bdint = as_timedelta(config["boundaries.bdint"])
    bdshift = [as_timedelta("PT0H") for i in range(3)]
    # Collect all candidate "doers" for each boundary file
    # - note: we assume that all members have the same forecast range
    cand = {}
    nfuture = 0
    jbatch = 0
    nbatch = {}
    for bd_index_time_dict in lbc_time_generator:
        jbatch += 1
        nbatch[jbatch] = len(bd_index_time_dict)
        for bd_index, lbc_time in bd_index_time_dict.items():
            date_string = lbc_time.replace("+00:00", "Z")
            for member in config["eps.general.members"]:
                # With SLAF, all members need the unperturbed lbc files
                key = f"{date_string};{bd_index}"
                if key in cand:
                    cand[key] += f",{member}:0:{jbatch}"
                else:
                    cand[key] = f"{member}:0:{jbatch}"
                # Now handle the files involved in the perturbations
                slaflag = config.get(f"eps.members.{member}.boundaries.slaflag", "PT0H")
                slafdiff = config.get(f"eps.members.{member}.boundaries.slafdiff", "PT0H")
                if slaflag != "PT0H" and slafdiff != "PT0H":
                    bdshift[1] = as_timedelta(slaflag) - as_timedelta(slafdiff)
                    bdshift[2] = as_timedelta(slaflag)
                    for i in (1, 2):
                        bd_index_shifted = bd_index + bdshift[i] // bdint
                        lbc_time_shifted = as_datetime(lbc_time) - bdshift[i]
                        date_string_shifted = lbc_time_shifted.isoformat(sep="T").replace(
                            "+00:00", "Z"
                        )
                        key = f"{date_string_shifted};{bd_index_shifted}"
                        if key in cand:
                            cand[key] += f",{member}:{i}:{jbatch}"
                        else:
                            cand[key] = f"{member}:{i}:{jbatch}"
                            if bd_index_shifted < 0:
                                nfuture += 1
    # Abort if the setup requires boundary files for "future" cycles
    if nfuture > 0:
        logger.error(
            "SLAF planner: detected need for {} 'future' boundary files, ABORT!",
            nfuture,
        )
        logger.error("Please review your settings of slaflag and slafdiff!")
        raise RuntimeError("Suspect SLAF configuration!")
    # Now distribute the files as evenly as possible, picking one duo for each batch
    n_uniq = len(cand)
    taken = dict.fromkeys(cand, False)
    n_taken = dict.fromkeys(config["eps.general.members"], 0)
    doer = {}
    for key in cand:
        if not taken[key]:
            mbr_min = -1
            taken_min = n_uniq
            part_min = -1
            batch_min = -1
            for trio in cand[key].split(","):
                member, i, jbatch = [int(j) for j in trio.split(":")]
                if n_taken[member] < taken_min:
                    mbr_min = member
                    taken_min = n_taken[member]
                    part_min = i
                    batch_min = jbatch
            # We have a winner, all files in same batch must have same doer
            doer[key] = f"{mbr_min}:{part_min}"
            taken[key] = True
            for k2 in cand:
                if not taken[k2]:
                    for trio in cand[k2].split(","):
                        member, i, jbatch = [int(j) for j in trio.split(":")]
                        if member == mbr_min and i == part_min and jbatch == batch_min:
                            doer[k2] = f"{mbr_min}:{part_min}"
                            taken[k2] = True
                            break
            n_taken[mbr_min] += nbatch[batch_min]
        if not taken[key]:
            # If we reach here, it is a programmer error
            if me == 0:
                logger.error("SLAF planner: key '{}' not taken by any member!", key)
            raise RuntimeError(
                f"The SLAF planner failed to assign worker for key '{key}'"
            )
        if me == 0:
            logger.debug("SLAF planner: key '{}' taken by duo {}", key, doer[key])
    logger.info(
        "SLAF planner: member {} handles {} out of {} files", me, n_taken[me], n_uniq
    )

    return doer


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
    if cycle_length > timedelta(days=1) or timedelta(days=1) % cycle_length:
        raise ValueError(
            f"A daily repeat needs a cycle length that divides a day, got {cycle_length}"
        )
    first = as_datetime(cycles[0].basetime)
    last = as_datetime(cycles[-1].basetime)
    day_cycles = [
        c for c in cycles if as_datetime(c.basetime) < first + timedelta(days=1)
    ]
    span = as_datetime(day_cycles[-1].basetime) - first

    # Number of days after the first one, so that the last day contains `last`
    offset = last - span - first
    ndays = -(-offset // timedelta(days=1)) if offset > timedelta(0) else 0
    if offset % timedelta(days=1):
        logger.warning(
            "Repeat runs whole days: the last day ends at {}, not at {}",
            first + ndays * timedelta(days=1) + span,
            last,
        )
    return EcflowSuiteRepeatDate(first, first + ndays * timedelta(days=1)), day_cycles

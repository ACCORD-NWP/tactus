"""Data assimilation suite components.

Provides composable EcflowSuiteFamily subclasses that implement the full
CANARI (surface OI) + 3D-Var upper-air DA cycle.

"""

from typing import List

from ..submission import TaskSettings
from .base import EcflowSuiteFamily, EcflowSuiteTask
from .suite_utils import combine_triggers

# ---------------------------------------------------------------------------
# Default obs-type lists
# ---------------------------------------------------------------------------

_DEFAULT_OBS_SURFACE: List[str] = ["synop"]

_DEFAULT_OBS_3DVAR: List[str] = [
    "synop",
    "gpssol",
    "amdar",
    "geowind",
    "temp",
    "seviri",
    "amsua",
    "amsub",
    "iasi",
    "ascat",
    "radar",
]

# ---------------------------------------------------------------------------
# OdbFamily — parallel BATOR tasks + OdbMerge
# ---------------------------------------------------------------------------


class OdbFamily(EcflowSuiteFamily):
    """ecFlow family that runs Obsconvert or BATOR per obs type.

    Each obs type gets its own sub-family (``Bator_<obstype>``) containing a
    single ``Bator`` task.  The ``OdbMerge`` task triggers when all Bator
    sub-families are complete.
    """

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        obs_types: List[str],
        task_class: str = "Obsconvert",
        da_stream: str = "surface",
        family_name: str = "Odb",
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Construct OdbFamily.

        Args:
            parent: Parent ecFlow node.
            config: Experiment config.
            task_settings: Submission configuration / task settings.
            input_template: ecFlow job template.
            ecf_files: Local path prefix for ecf scripts.
            obs_types: List of observation type names to process.
            task_class: Task class to use for each obs type (``"Bator"`` or
                ``"Obsconvert"``).  Both archive their output to the same
                ``odb/`` directory so OdbMerge works with either.
            da_stream (str) : Assimilation part identifier.
            family_name: Name of this family node (default ``Odb``).
            trigger: Optional trigger for the whole family.
            ecf_files_remotely: Remote path prefix for ecf scripts.
        """
        super().__init__(
            family_name,
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        bator_tasks = []
        for obstype in obs_types:
            task = EcflowSuiteTask(
                f"{task_class}_{obstype}",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables={
                    "TACTUS_TASK": task_class,
                    "ARGS": f"obstype={obstype};da_stream={da_stream}",
                },
                ecf_files_remotely=ecf_files_remotely,
            )
            bator_tasks.append(task)

        EcflowSuiteTask(
            "OdbMerge",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=bator_tasks,
            variables={"ARGS": f"da_stream={da_stream}"},
            ecf_files_remotely=ecf_files_remotely,
        )


# ---------------------------------------------------------------------------
# SQLiteFamily — OBSTABLE sqlite files per obs type
# ---------------------------------------------------------------------------


class SQLiteFamily(EcflowSuiteFamily):
    """ecFlow family that writes OBSTABLE sqlite files per obs type.

    Each obs type gets its own ``ObsSQLite_<obstype>`` task, run on the
    files staged by ObsPrep, side by side with the Odb family.
    """

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        obs_types: List[str],
        da_stream: str = "surface",
        family_name: str = "SQLite",
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Construct SQLiteFamily.

        Args:
            parent: Parent ecFlow node.
            config: Experiment config.
            task_settings: Submission configuration / task settings.
            input_template: ecFlow job template.
            ecf_files: Local path prefix for ecf scripts.
            obs_types: List of observation type names to process.
            da_stream (str) : Assimilation part identifier.
            family_name: Name of this family node (default ``SQLite``).
            trigger: Optional trigger for the whole family.
            ecf_files_remotely: Remote path prefix for ecf scripts.
        """
        super().__init__(
            family_name,
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        for obstype in obs_types:
            EcflowSuiteTask(
                f"ObsSQLite_{obstype}",
                self,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables={
                    "TACTUS_TASK": "ObsSQLite",
                    "ARGS": f"obstype={obstype};da_stream={da_stream}",
                },
                ecf_files_remotely=ecf_files_remotely,
            )


# ---------------------------------------------------------------------------
# ObservationFamily
# ---------------------------------------------------------------------------


class ObservationFamily(EcflowSuiteFamily):
    """ecFlow family for the observation preprocessing."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        da_stream,
        obs_types,
        name=None,
        trigger=None,
        ecf_files_remotely=None,
        odb=True,
        obstable=False,
    ):
        """Construct ObservationFamily..

        Args:
            parent: Parent ecFlow node.
            config: Experiment config.
            task_settings: Submission configuration.
            input_template: ecflow job template.
            ecf_files: Local ecf script path prefix.
            da_stream (str) : Assimilation part identifier.
            obs_types (list) : list of observations to be used.
            name (str): Family name if different than da_stream.
            trigger: Optional trigger for the whole Surface family.
            ecf_files_remotely: Remote ecf script path prefix.
            odb (bool): Add the Odb family. Defaults to True.
            obstable (bool): Add the SQLite (OBSTABLE) family. Defaults to False.
        """
        super().__init__(
            name if name is not None else da_stream.capitalize(),
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        obs_types = config.get(f"da.{da_stream}.obs_types")
        odb_task = config.get(f"da.{da_stream}.odbconverter")

        obsprep = EcflowSuiteTask(
            "ObsPrep",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            variables={"ARGS": f"da_stream={da_stream}"},
            ecf_files_remotely=ecf_files_remotely,
        )

        if odb:
            OdbFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                obs_types=obs_types,
                task_class=odb_task,
                da_stream=da_stream,
                family_name="Odb",
                trigger=obsprep,
                ecf_files_remotely=ecf_files_remotely,
            )

        if obstable:
            SQLiteFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                obs_types=obs_types,
                da_stream=da_stream,
                trigger=obsprep,
                ecf_files_remotely=ecf_files_remotely,
            )


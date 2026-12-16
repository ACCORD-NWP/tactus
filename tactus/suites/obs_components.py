"""Observation processing suite components.

Provides composable EcflowSuiteFamily subclasses for observation
preprocessing, shared by the DA and obsproc suites.

"""

from typing import List

from ..submission import TaskSettings
from .base import EcflowSuiteFamily, EcflowSuiteTask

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

        odb_fams = []
        for obstype in obs_types:
            odb_family = EcflowSuiteFamily(
                obstype,
                self,
                ecf_files,
                ecf_files_remotely=ecf_files_remotely,
            )
            EcflowSuiteTask(
                f"{task_class}",
                odb_family,
                config,
                task_settings,
                ecf_files,
                input_template=input_template,
                variables={
                    "TACTUS_TASK": "OdbIngestion",
                    "ARGS": f"obstype={obstype};da_stream={da_stream}",
                },
                ecf_files_remotely=ecf_files_remotely,
            )
            odb_fams.append(odb_family)

        EcflowSuiteTask(
            "OdbMerge",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=odb_fams,
            variables={"ARGS": f"da_stream={da_stream}"},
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
    ):
        """Construct ObservationFamily..

        Args:
            parent: Parent ecFlow node.
            config: Experiment config.
            task_settings: Submission configuration.
            input_template: ecflow job template.
            ecf_files: Local ecf script path prefix.
            da_stream (str) : Assimilation part identifier.
            obs_types (list) : Observation types to process.
            name (str): Family name if different than da_stream.
            trigger: Optional trigger for the whole Surface family.
            ecf_files_remotely: Remote ecf script path prefix.
            odb (bool): If true, convert the observations to ODB after ObsPrep.
        """
        super().__init__(
            name if name is not None else da_stream.capitalize(),
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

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
                task_class=config.get(f"observations.{da_stream}.odbconverter"),
                da_stream=da_stream,
                family_name="Odb",
                trigger=obsprep,
                ecf_files_remotely=ecf_files_remotely,
            )

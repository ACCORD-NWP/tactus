"""Data assimilation suite components.

Provides composable EcflowSuiteFamily subclasses that implement the full
CANARI (surface OI) + 3D-Var upper-air DA cycle.

"""

from typing import List

from ..submission import TaskSettings
from .base import EcflowSuiteFamily, EcflowSuiteTask
from .suite_utils import combine_triggers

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


# ---------------------------------------------------------------------------
# SurfaceAnalysisFamily — CANARI surface OI chain
# ---------------------------------------------------------------------------


class SurfaceAnalysisFamily(EcflowSuiteFamily):
    """ecFlow family for the CANARI surface OI assimilation chain.

    Tasks and families within this family (in dependency order):
    1. ``ObservationFamily``  : Process observations.
    2. ``Canari``   : run CANARI surface analysis (MASTERODB conf 701).
    3. ``BlendSur`` : blend CANARI with LBC SST (BLENDSUR executable).
    """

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
        """Construct SurfaceAnalysisFamily.

        Args:
            parent: Parent ecFlow node.
            config: Experiment config.
            task_settings: Submission configuration.
            input_template: ecflow job template.
            ecf_files: Local ecf script path prefix.
            trigger: Optional trigger for the whole Surface family.
            ecf_files_remotely: Remote ecf script path prefix.
        """
        super().__init__(
            "Surface",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        obs_family = ObservationFamily(
            self,
            config,
            task_settings,
            input_template,
            ecf_files,
            da_stream="surface",
            name="Observations",
            ecf_files_remotely=ecf_files_remotely,
        )

        canari = EcflowSuiteTask(
            "Canari",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=obs_family,
            ecf_files_remotely=ecf_files_remotely,
        )

        self.blendsur = EcflowSuiteTask(
            "BlendSur",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=canari,
            ecf_files_remotely=ecf_files_remotely,
        )


# ---------------------------------------------------------------------------
# VariationalFamily — 3D-Var upper-air analysis chain
# ---------------------------------------------------------------------------


class VariationalFamily(EcflowSuiteFamily):
    """ecFlow family for the 3D-Var upper-air assimilation chain.

    Tasks and families within this family (in dependency order):
    1. ``ObservationFamily``  : Process observations.
    2. ``OopsVar`` : OOPS-based screening + minimisation; triggered by both
                     ``Odb`` and ``Surface/BlendSur`` (blended first guess).
    """

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        blendsur_node,
        trigger=None,
        ecf_files_remotely=None,
    ):
        """Construct VariationalFamily.

        Args:
            parent: Parent ecFlow node.
            config: Experiment config.
            task_settings: Submission configuration.
            input_template: ecFlow job template.
            ecf_files: Local ecf script path prefix.
            blendsur_node: The ``BlendSur`` EcflowSuiteTask from the sibling
                ``SurfaceAnalysisFamily``.  OopsVar will wait for it.
            trigger: Optional trigger for the whole UpperAir family.
            ecf_files_remotely: Remote ecf script path prefix.
        """
        super().__init__(
            "UpperAir",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        obs_family = ObservationFamily(
            self,
            config,
            task_settings,
            input_template,
            ecf_files,
            da_stream="upper_air",
            name="Observations",
            ecf_files_remotely=ecf_files_remotely,
        )
        oopsvar_trigger = combine_triggers([obs_family, blendsur_node, trigger])

        # OOPS Var: a single OOVAR call handles screening + minimization.
        EcflowSuiteTask(
            "OopsVar",
            self,
            config,
            task_settings,
            ecf_files,
            input_template=input_template,
            trigger=oopsvar_trigger,
            ecf_files_remotely=ecf_files_remotely,
        )


# ---------------------------------------------------------------------------
# AssimilationFamily — top-level DA family
# ---------------------------------------------------------------------------


class AssimilationFamily(EcflowSuiteFamily):
    """Top-level DA family containing the surface OI and optionally 3D-Var."""

    def __init__(
        self,
        parent,
        config,
        task_settings: TaskSettings,
        input_template,
        ecf_files,
        trigger=None,
        ecf_files_remotely=None,
        cycle_basetime=None,
    ):
        """Construct AssimilationFamily.

        Args:
            parent: Parent ecFlow node (typically ``CycleFamily``).
            config: Experiment config.
            task_settings: Submission configuration.
            input_template: ecFlow job template.
            ecf_files: Local ecf script path prefix.
            trigger: Trigger to start the DA chain (typically
                ``InitializationFamily`` so that FirstGuess is ready).
            ecf_files_remotely: Remote ecf script path prefix.
            cycle_basetime: ISO basetime string for this specific cycle,
                used to set IS_BGCYCLE at generation time.
        """
        super().__init__(
            "Assimilation",
            parent,
            ecf_files,
            trigger=trigger,
            ecf_files_remotely=ecf_files_remotely,
        )

        # Cold-start skip: set IS_BGCYCLE=1 on the bgcycle, 0 otherwise.
        # The ecFlow complete expression fires only when IS_BGCYCLE == 1,
        # bypassing all DA tasks for that slot (forecast uses first-guess).
        # ecFlow string comparison (eq) is unsupported; integer IS_BGCYCLE
        # avoids that limitation while keeping the expression runtime-visible.
        # NOTE: for repeat YMD, IS_BGCYCLE would need to be a derived variable
        # (computed from the repeat counter) rather than a generation-time constant.
        bgcycle = config.get("da.bgcycle", "")
        if bgcycle and len(bgcycle) == 10:
            bgcycle_iso = (
                f"{bgcycle[:4]}-{bgcycle[4:6]}-{bgcycle[6:8]}T{bgcycle[8:10]}:00:00Z"
            )
            is_bgcycle = 1 if cycle_basetime == bgcycle_iso else 0
            self.ecf_node.add_variable("IS_BGCYCLE", is_bgcycle)
            self.ecf_node.add_complete("Assimilation:IS_BGCYCLE == 1")

        # Surface OI chain
        surface_family = None
        variational_trigger = None
        if config.get("da.surface.active", True):
            surface_family = SurfaceAnalysisFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                ecf_files_remotely=ecf_files_remotely,
            )
            variational_trigger = surface_family.blendsur

        # Upper-air 3D-Var chain — optional (da.upper_air, default false)
        if config.get("da.upper_air.active", False):
            VariationalFamily(
                self,
                config,
                task_settings,
                input_template,
                ecf_files,
                blendsur_node=variational_trigger,
                trigger=trigger,
                ecf_files_remotely=ecf_files_remotely,
            )

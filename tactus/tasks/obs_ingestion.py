"""Shared base for ODB observation-ingestion tasks (Bator, Obsconvert)."""

import json
import os
import shutil
import subprocess
from collections.abc import Mapping
from pathlib import Path

import pyproj

from ..config_parser import ConfigPaths
from ..datetime_utils import as_datetime, split_date, td2min
from ..logs import logger
from ..namelist import NamelistGenerator
from ..obs_utils import Observations, odb_io_env
from ..os_utils import tactusmakedirs
from .base import Task
from .batch import BatchJob


class OdbIngestionTask(Task):
    """Abstract base for tasks that run an ODB observation-ingestion binary.

    Subclasses must set the four class attributes below.
    """

    _BINARY_NAME: str = ""
    _PARAM_CFG_NAME: str = ""

    def __init__(self, config):
        """Construct forecast object.

        Args:
            config (ParsedConfig): Configuration
        """
        Task.__init__(self, config, __class__.__name__)
        self.basetime = as_datetime(config["general.times.basetime"])
        self.da_dir = self.platform.get_system_value("dadir")
        self.bator_dir = self.platform.get_platform_value("bator_dir")
        self.domain = config["domain.name"]
        self.stream = config.get("task.args.da_stream", "")
        self.obsconverter = config.get(
            f"observations.{self.stream}.odbconverter", "Obsconvert"
        )
        self.obstype = config.get("task.args.obstype", "")
        if not self.obstype:
            raise RuntimeError(
                f"{self.obsconverter}: task.args.obstype variable is not set. "
            )
        self.obs = Observations(config)

        self.nlgen_key = self.obsconverter.lower()
        self.nlgen = NamelistGenerator(config, self.obsconverter.lower())
        self.paramcfg_name = f"param_{self.nlgen_key}.cfg"
        self.binary_name = f"{self.obsconverter.lower()}.x"
        self.binary = self.get_binary(self.binary_name, self.obsconverter)
        self.bindir = Path(self.binary).parent.absolute()

        logger.debug(
            "Constructed {} task for obstype={}", self.obsconverter, self.obstype
        )

    def execute(self):
        """Run the configured obs-ingestion binary for *self.obstype*."""
        obsprep_dir = os.path.join(
            self.platform.substitute(self.da_dir), f"{self.obs.family}/obsprep"
        )

        for tool in ["create_ioassign", "ioassign"]:
            binpath = self.get_binary(tool)
            self.fmanager.input(binpath, tool, provider_id="symlink")

        # --- namelists and constants ---
        self.nlgen.generate_namelist(self.nlgen_key, "NAMELIST")

        # Fetch static input data
        input_definition = ConfigPaths.path_from_subpath(
            self.platform.substitute("@CYCLE@/obs_process.json")
        )
        logger.info("Read data spec from: {}", input_definition)
        self.platform.add_macro({"ODBCONVERTER": self.nlgen_key})
        with open(input_definition, "r", encoding="utf-8") as f:
            input_data = json.load(f)
        self.fmanager.input_data_iterator(input_data)

        self._write_gpssol_list()
        self._write_nam_lamflag()
        bator_lamflag = "1"

        # --- ODB environment ---
        (yyyy, mm, dd, hh) = split_date(self.basetime)
        rte = {
            "TO_ODB_ECMWF": "0",
            "TO_ODB_SWAPOUT": "0",
            "ODB_DEBUG": "0",
            "ODB_CTX_DEBUG": "0",
            "ODB_REPRODUCIBLE_SEQNO": "2",
            "ODB_STATIC_LINKING": "1",
            **odb_io_env(self.config, self.obs.nbpool),
            "EC_PROFILE_HEAP": "0",
            "F_RECLUNIT": "BYTE",
            "F_UFMTENDIAN": "big",
            "ODB_ANALYSIS_DATE": f"{yyyy}{mm}{dd}",
            "ODB_ANALYSIS_TIME": f"{hh}0000",
            "TIME_INIT_YYYYMMDD": f"{yyyy}{mm}{dd}",
            "TIME_INIT_HHMMSS": f"{hh}0000",
            "ODB_FEBINPATH": self.bindir,
            "ODB_CMA": "ECMA",
            "NBPOOL": str(self.obs.nbpool),
            "BATOR_NBPOOL": str(self.obs.nbpool),
            "BATOR_WINDOW_LEN": td2min(self.obs.bator_window_len),
            "BATOR_WINDOW_SHIFT": td2min(self.obs.bator_window_shift),
            "BATOR_SLOT_LEN": td2min(self.obs.bator_slot_len),
            "BATOR_CENTER_LEN": td2min(self.obs.bator_center_len),
            "BATOR_NBSLOT": str(self.obs.bator_nbslot),
            "BATOR_BASE": self.bindir,
            "BATOR_LAMFLAG": bator_lamflag,
            "IOASSIGN": os.path.join(self.wdir, "IOASSIGN"),
            "SWAPP_ODB_IOASSIGN": os.path.join(self.wdir, "IOASSIGN"),
            "ODB_SRCPATH_ECMA": os.path.join(self.wdir, f"ECMA.{self.obstype}"),
            "ODB_SRCPATH_RSTBIAS": os.path.join(self.wdir, "ECMA"),
            "ODB_DATAPATH_ECMA": os.path.join(self.wdir, f"ECMA.{self.obstype}"),
            "ODB_ECMA_CREATE_POOLMASK": "2",
            "ODB_ECMA_POOLMASK_FILE": os.path.join(
                self.wdir, f"ECMA.{self.obstype}", "ECMA.poolmask"
            ),
            "DR_HOOK_ASSERT_MPI_INITIALIZED": "0",
        }
        rte.update(dict(os.environ))
        bufr_tables = self.platform.get_platform_value("bufr_tables")
        if bufr_tables:
            rte["BUFR_TABLES"] = bufr_tables

        # --- stage obs file(s) from ObsPrep output ---
        local_name = self._stage_obs(obsprep_dir)
        if not local_name:
            logger.info(
                "{}: no obs file for obstype '{}' — skipping run.",
                self.obsconverter,
                self.obstype,
            )
            return

        # --- create refdata and batormap ---
        self._write_refdata_and_batormap(yyyy, mm, dd, hh, local_name)

        # --- create ECMA output directory ---
        tactusmakedirs(f"ECMA.{self.obstype}")

        # --- create IOASSIGN file ---
        # create_ioassign internally calls the `ioassign` binary so `.` must be on PATH.
        ioassign_env = dict(rte)
        ioassign_env["PATH"] = "." + os.pathsep + ioassign_env.get("PATH", "")
        result = subprocess.run(
            f"./create_ioassign -l{rte['ODB_CMA']} -n{self.obs.nbpool}",
            shell=True,
            env=ioassign_env,
            check=False,
        )
        if result.returncode != 0:
            raise RuntimeError(
                f"create_ioassign failed with return code {result.returncode}"
            )
        ioassign_file = os.path.join(self.wdir, "IOASSIGN")
        if not os.path.isfile(ioassign_file):
            raise RuntimeError(
                (
                    "create_ioassign returned 0 but "
                    f"IOASSIGN file not found at {ioassign_file}"
                )
            )
        logger.info("{}: IOASSIGN created at {}", self.obsconverter, ioassign_file)

        # --- run obs-ingestion binary ---
        # The platform wrapper (srun) acts as the MPI launcher on SLURM systems;
        # adding a separate mpirun prefix causes double-MPI-init and DR_HOOK abort.
        BatchJob(rte, wrapper=self.wrapper).run(self.binary)

        # --- verify output ---
        ecma_out = f"ECMA.{self.obstype}"
        if not os.path.isdir(ecma_out):
            logger.warning(
                "{} did not produce {} — marking as complete with warning.",
                self.obsconverter,
                ecma_out,
            )

        # --- archive output ---
        # Use stream-specific subdirectory so surface (16-pool) and upper-air (128-pool)
        # archives don't overwrite each other when both streams process the same obstype.
        out_dir = os.path.join(
            self.platform.substitute(self.da_dir),
            self.obs.family,
            "odb",
            self.obstype,
        )

        tactusmakedirs(out_dir)
        if os.path.isdir(ecma_out):
            dst = os.path.join(out_dir, ecma_out)
            if os.path.exists(dst):
                shutil.rmtree(dst)
            shutil.copytree(ecma_out, dst, symlinks=True, dirs_exist_ok=True)
            logger.info("{}: archived {} to {}", self.obsconverter, ecma_out, out_dir)

    # ------------------------------------------------------------------
    # Private helpers (shared by all subclasses)
    # ------------------------------------------------------------------

    def _stage_obs(self, obsprep_dir):
        """Link the obs file from ObsPrep into the work dir.

        Returns the local filename on success, None if no file is available.
        """
        # New schema: obstypes nested. Old schema: direct keys under provider.
        obstypes = self.obs.provider.get("obstypes") or self.obs.provider
        spec = obstypes.get(self.obstype)
        if not isinstance(spec, Mapping):
            logger.info(
                "{}: no provider entry for obstype '{}' — skipping.",
                self.obsconverter,
                self.obstype,
            )
            return None

        fmt = spec.get("format", "")
        local_name = (
            f"{fmt}.{self.obstype}" if fmt else spec.get("local_name", self.obstype)
        )
        src = os.path.join(obsprep_dir, local_name)
        if not os.path.isfile(src):
            logger.info(
                "{}: no obs file '{}' in obsprep dir for obstype '{}' — skipping.",
                self.obsconverter,
                local_name,
                self.obstype,
            )
            return None

        if not os.path.lexists(local_name):
            if local_name.startswith("OBSOUL."):
                self._copy_obsoul_fixed_header(src, local_name)
            else:
                os.symlink(src, local_name)
        logger.debug("{}: staged {} -> {}", self.obsconverter, src, local_name)
        return local_name

    def _copy_obsoul_fixed_header(self, src, local_name):
        """Copy OBSOUL file rewriting the header time to 6-digit HHMMSS format.

        Some providers write only a 2-digit HH (e.g. "    20250209          00")
        which causes the ingestion binary to abort with "OBsoul incohhect".
        """
        hhmmss = self.basetime.strftime("%H") + "0000"
        yyyymmdd = self.basetime.strftime("%Y%m%d")
        cohhect_header = f"    {yyyymmdd}\t{hhmmss}\n"
        with open(src) as fin, open(local_name, "w") as fout:
            fin.readline()  # discard original header
            fout.write(cohhect_header)
            for line in fin:
                fout.write(line)
        logger.debug(
            "{}: copied {} with fixed OBSOUL header", self.obsconverter, local_name
        )

    def _write_refdata_and_batormap(self, yyyy, mm, dd, hh, local_name):
        """Write refdata and batormap files.

        Format is derived from the local_name prefix (e.g. "OBSOUL.synop" → "OBSOUL").
        """
        fmt = local_name.split(".")[0].upper() if "." in local_name else ""
        if not fmt:
            logger.warning(
                (
                    "{}: cannot derive format from local_name '{}'",
                    " — skipping refdata/batormap",
                ),
                self.obsconverter,
                local_name,
            )
            return

        bator_name = self.obstype
        with open("refdata", "w") as fh:
            fh.write(f"{self.obstype:<8} {fmt:<8} {bator_name:<16} {yyyy}{mm}{dd} {hh}\n")
        with open("batormap", "w") as fh:
            fh.write(f"{self.obstype:<8} {self.obstype:<8} {fmt:<8} {bator_name}\n")

    def _write_gpssol_list(self):
        """Write list_gpssol from da.gpssol_stations config (may be empty)."""
        stations = self.config.get("da.gpssol_stations", [])
        with open("list_gpssol", "w") as fh:
            for s in stations:
                fh.write(f"{s}\n")

    def _write_nam_lamflag(self):
        """Generate NAM_lamflag from domain config parameters.

        Computes SW corner via LCC projection so the ingestion binary can
        spatially filter observations to the model domain.
        """
        nlon = self.config["domain.nimax"]
        nlat = self.config["domain.njmax"]
        latc = float(self.config["domain.xlatcen"])
        lonc = float(self.config["domain.xloncen"])
        xdx = float(self.config["domain.xdx"])
        xdy = float(self.config["domain.xdy"])

        lat0 = float(self.config.get("domain.xlat0", latc))
        lon0 = float(self.config.get("domain.xlon0", lonc))

        redzone = float(self.config.get("da.upper_air.bator_redzone"))
        canzone = float(self.config.get("da.surface.bator_canzone"))

        proj = pyproj.CRS.from_string(
            f"+proj=lcc +lat_0={lat0} +lon_0={lon0} "
            f"+lat_1={lat0} +lat_2={lat0} +units=m +no_defs +R=6371000.0"
        )
        wgs84 = pyproj.CRS.from_string("EPSG:4326")
        to_proj = pyproj.Transformer.from_crs(wgs84, proj, always_xy=True)
        to_geo = pyproj.Transformer.from_crs(proj, wgs84, always_xy=True)

        xc, yc = to_proj.transform(lonc, latc)
        x_sw = xc - 0.5 * (nlon - 1) * xdx
        y_sw = yc - 0.5 * (nlat - 1) * xdy
        lon1, lat1 = to_geo.transform(x_sw, y_sw)

        obs_flags = [
            ("LAIREP", True),
            ("LDRIBU", True),
            ("LPAOB", False),
            ("LPILOT", True),
            ("LRADAR", True),
            ("LSATEM", True),
            ("LSATOB", True),
            ("LSCATT", True),
            ("LSLIMB", True),
            ("LSYNOP", True),
            ("LTEMP", True),
        ]

        def _tf(v):
            return ".T." if v else ".F."

        # LVAR picks the VAR vs CANARI branch in ObsConvertTools.F90. Under
        # `IF (.NOT. LVAR)` BATOR additionally selects observations up to
        # Z_CANZONE km OUTSIDE the domain ("Obs around C+I for CANARI"), which
        # the surface OI is designed to use.
        #
        # OFF BY DEFAULT, because the rest of this chain cannot place them:
        # obatabs.F90 assigns trlat/trlon only to observations inside C+I, so
        # halo observations reach MKGLOBSTAB_MODEL with lat=lon=0 and abort it
        # with "IWRONG1 NE 0". Enable deliberately with canari_halo = true in [da.surface]
        # once the downstream side can handle unplaced observations.
        # Only ever applies to the surface stream; upper-air screening is
        # always the VAR branch (LVAR=.T.).
        halo = self.obs.family == "surface" and self.config.get(
            f"da.{self.obs.family}.canari_halo", False
        )
        lvar = not halo

        with open("NAM_lamflag", "w") as fh:
            fh.write("&NAMFCNT\n")
            fh.write("  LOBSONLY=.F.,\n")
            fh.write("/\n")
            fh.write("&NAMFGEOM\n")
            fh.write(f"  EFDELX={xdx:.11G},\n")
            fh.write(f"  EFDELY={xdy:.11G},\n")
            fh.write(f"  EFLAT0={lat0:.13G},\n")
            fh.write(f"  EFLAT1={lat1:.13G},\n")
            fh.write(f"  EFLATC={latc:.13G},\n")
            fh.write(f"  EFLON0={lon0:.13G},\n")
            fh.write(f"  EFLON1={lon1:.13G},\n")
            fh.write(f"  EFLONC={lonc:.13G},\n")
            fh.write("  LNEWGEOM=.T.,\n")
            fh.write(f"  LVAR={_tf(lvar)},\n")
            fh.write("  NFDGUN=1,\n")
            fh.write(f"  NFDGUX={nlat},\n")
            fh.write("  NFDLUN=1,\n")
            fh.write(f"  NFDLUX={nlon},\n")
            fh.write(f"  REDZONE={redzone:.7G},\n")
            fh.write(f"  Z_CANZONE={canzone:.7G},\n")
            fh.write("/\n")
            fh.write("&NAMFOBS\n")
            for flag, val in obs_flags:
                fh.write(f"  {flag}={_tf(val)},\n")
            fh.write("/\n")
        logger.debug(
            "{}: wrote NAM_lamflag for domain {} ({}x{} @ {}m, SW={:.4f},{:.4f})",
            self.obsconverter,
            self.domain,
            nlon,
            nlat,
            xdx,
            lat1,
            lon1,
        )

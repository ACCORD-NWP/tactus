"""Canari task — surface OI analysis with MASTERODB (CANARI, configuration 701)."""

import json
import os
import shutil

from ..boundary_utils import interpolate_sst_sic
from ..config_parser import ConfigPaths
from ..datetime_utils import as_datetime, as_timedelta, split_date
from ..initial_conditions import InitialConditions
from ..logs import logger
from ..namelist import NamelistGenerator, write_namelist
from ..obs_utils import Observations, odb_io_env
from ..os_utils import tactusmakedirs
from .base import Task
from .batch import BatchJob

# CANARI predictors, NAMPRE IPRSA(NVNUMAX, JPANAL) (canami.F90, varno_module.F90).
# Without them CAPREDI finds no predictor for any analysis and there is no increment.
_NVNUMAX = 284
_JPANAL = 11
_NMDI = 2147483647
_PREDICTORS = {
    5: (39,),  # NAT2: t2m
    6: (58,),  # NAH2: rh2m
    8: (80, 92),  # NASN: snow (as HARMONIE and Meteo-France)
    9: (11,),  # NAST: SST
}
# Data types of canari.json read only by the SURFEX OI
_SURFEX_INPUT_DATA = ("climate_sfx", "ecoclimap")


def canari_iprsa():
    """Return NAMPRE IPRSA as a flat list in Fortran.

    The whole array is written rather than IPRSA(1,5)=39 style element
    assignments, which ifort accepted in the namelist read but did not apply.

    Returns:
        list: NVNUMAX * JPANAL predictor VARNO codes, NMDI where unused.

    """
    iprsa = [_NMDI] * (_NVNUMAX * _JPANAL)
    for column, varnos in _PREDICTORS.items():
        start = (column - 1) * _NVNUMAX
        iprsa[start : start + len(varnos)] = varnos
    return iprsa


def snow_analysis(config):
    """Tell if CANARI analyses the snow in this cycle.

    As in HARMONIE, the snow is analysed only at the times of day (durations
    since 00 UTC) of da.surface.snow_analysis_times, when most SYNOPs report
    the snow depth.

    Args:
        config (ParsedConfig): Configuration

    Returns:
        bool: The basetime is a snow analysis time
    """
    basetime = as_datetime(config["general.times.basetime"])
    time_of_day = basetime - basetime.replace(hour=0, minute=0, second=0, microsecond=0)
    times = config.get("da.surface.snow_analysis_times", [])
    return time_of_day in [as_timedelta(t) for t in times]


def canari_namelists(config, ext_sst=False, surfex=True, snow=False):
    """Write the CANARI namelists fort.4 and EXSEG1.nam to the current directory.

    Args:
        config (ParsedConfig): Configuration
        ext_sst (bool): The external SST/SIC is linked as ICMSHANALESST
        surfex (bool): Analyse the surface with the SURFEX OI, else the ISBA
            fields of the upper-air file (and write no EXSEG1.nam)
        snow (bool): Analyse the snow (LAESNM)

    """
    nlgen = NamelistGenerator(config, "canari")
    nlgen.load("canari")
    # Above canari_base, below any namelist_update from the config
    blocks = nlgen.cndict["canari"]
    above_base = blocks.index("canari_base") + 1
    if ext_sst:
        blocks.insert(above_base, "canari_ext_sst")
    if not surfex:
        blocks.insert(above_base, "canari_nosfx")
    if snow:
        blocks.insert(above_base, "canari_snow")
    nml = nlgen.assemble_namelist("canari")
    if "NAMPRE" not in nml:
        nml["NAMPRE"] = {}
    nml["NAMPRE"]["IPRSA"] = canari_iprsa()
    nml.repeat_counter = True
    write_namelist(nml, "fort.4")
    if not surfex:
        return

    # SURFEX OI: the forecast's SURFEX configuration plus NAM_NACVEG/NAM_ASSIM
    nlgen_surfex = NamelistGenerator(config, "surfex")
    nlgen_surfex.load("canari")
    if snow:
        # Above sfx_canari_oi (LAESNM=F), below any namelist_update from the config
        blocks = nlgen_surfex.cndict["canari"]
        above_oi = blocks.index("sfx_canari_oi") + 1
        # HARMONIE resets the SWE on permanent snow every 1 September
        basetime = as_datetime(config["general.times.basetime"])
        if (basetime.month, basetime.day) == (9, 1):
            blocks.insert(above_oi, "sfx_canari_snow_reset")
        blocks.insert(above_oi, "sfx_canari_snow")
    settings = nlgen_surfex.assemble_namelist("canari")
    nlgen_surfex.write_namelist(settings, "EXSEG1.nam")


class Canari(Task):
    """Run the CANARI surface OI analysis on the merged surface ECMA ODB.

    With SURFEX the surface is analysed in the .sfx file (SURFEX OI), without
    SURFEX in the ISBA fields of the upper-air file (LAEICS).
    The analysis is archived to ``<dadir>/surface/canari``.
    """

    def __init__(self, config):
        """Construct Canari task.

        Args:
            config (ParsedConfig): Configuration

        """
        Task.__init__(self, config, __class__.__name__)
        self.basetime = as_datetime(config["general.times.basetime"])
        self.da_dir = self.platform.get_system_value("dadir")
        self.surfex = config["general.surfex"]
        self.obs = Observations(config)
        self.masterodb = self.get_binary("MASTERODB")
        logger.debug("Constructed Canari task")

    def external_sst(self):
        """Find the SST/SIC of the host model valid at the basetime.

        InterpolSstSic makes it for IFS boundaries (C903). CANARI reads it as
        ICMSHANALESST (LECSST) and writes it into the SURFEX SST of the analysis,
        which is the SST the forecast keeps.

        Returns:
            str: The EXT_SST_SIC file, or None without InterpolSstSic

        Raises:
            FileNotFoundError: InterpolSstSic runs but the file is missing

        """
        if not (
            interpolate_sst_sic(self.config)
            and self.config.get("suite_control.do_marsprep", False)
        ):
            logger.warning("Canari: no external SST, the SURFEX SST is not updated")
            return None
        sst_file = self.platform.substitute(
            f"{self.config['system.intp_bddir']}/"
            f"{self.config['file_templates.sstfile.archive']}",
            bd_index=0,
        )
        if not os.path.isfile(sst_file):
            raise FileNotFoundError(f"Canari: external SST {sst_file} not found")
        return sst_file

    def execute(self):
        """Run CANARI and archive the surface analysis."""
        (yyyy, mm, dd, hh) = split_date(self.basetime)
        odb_dir = os.path.join(self.da_dir, self.obs.family, "odbmerge")
        if self.surfex:
            ext_sst = self.external_sst()
        else:
            ext_sst = None
            logger.info("Canari: without SURFEX the external SST is not used")

        snow = snow_analysis(self.config)
        logger.info("Canari: snow analysis {}", "on" if snow else "off")

        # --- namelists ---
        canari_namelists(
            self.config, ext_sst=ext_sst is not None, surfex=self.surfex, snow=snow
        )

        # --- static input data and climate files ---
        # The climate file of the neighbouring month in time is read as well
        mm2 = int(mm) - 1 if int(dd) <= 15 else int(mm) + 1
        mm2 = (mm2 - 1) % 12 + 1
        self.platform.add_macro({"MM2": f"{mm2:02d}"})
        input_definition = ConfigPaths.path_from_subpath(
            self.platform.substitute("@CYCLE@/canari.json")
        )
        logger.info("Read data spec from: {}", input_definition)
        with open(input_definition, "r", encoding="utf-8") as f:
            input_data = json.load(f)
        if not self.surfex:
            for data_type in _SURFEX_INPUT_DATA:
                input_data.pop(data_type, None)
        self.fmanager.input_data_iterator(input_data)

        # --- first guess ---
        fg_atm, fg_sfx, _ = InitialConditions(self.config).find_initial_files(
            "Canari", fail=True, types=("atm", "surfex") if self.surfex else ("atm",)
        )
        for link in [
            "ICMSHCYCLINIT",
            "ICMGGCYCLINIT",
            "ELSCFCYCLALBC000",
            "ELSCFANALALBC000",
            "ICMSHANALINIT",
        ]:
            self.fmanager.input(fg_atm, link)
        # The analysis is written into copies of the first guess. MASTERODB then
        # only rewrites the fields it analyses, so the hydrometeors, TKE and the
        # non-hydrostatic fields of the guess survive in ICMSHANAL+0000.
        self.fmanager.input(fg_atm, "ICMSHANAL+0000", provider_id="copy")
        if self.surfex:
            self.fmanager.input(fg_sfx, "ICMSHCYCLINIT.sfx")
            self.fmanager.input(fg_sfx, "ICMSHANALINIT.sfx", provider_id="copy")
            self.fmanager.input(fg_sfx, "ICMSHANAL+0000.sfx", provider_id="copy")
        if ext_sst is not None:
            self.fmanager.input(ext_sst, "ICMSHANALESST")

        # --- merged ECMA and its subbases (CANARI updates them) ---
        if not os.path.isdir(odb_dir):
            raise FileNotFoundError(f"Canari: merged ECMA not found at {odb_dir}")
        for entry in sorted(os.listdir(odb_dir)):
            src = os.path.join(odb_dir, entry)
            if os.path.isdir(src) and not os.path.exists(entry):
                shutil.copytree(src, entry, symlinks=True)
        for link in ["IOASSIGN", "IOASSIGN.ECMA"]:
            if not os.path.lexists(link):
                os.symlink(os.path.join("ECMA", "ECMA.IOASSIGN"), link)

        # --- ODB environment ---
        rte = {
            **os.environ,
            "TO_ODB_ECMWF": "0",
            "TO_ODB_SWAPOUT": "0",
            "ODB_DEBUG": "0",
            "ODB_CTX_DEBUG": "0",
            "ODB_REPRODUCIBLE_SEQNO": "4",
            "ODB_STATIC_LINKING": "1",
            **odb_io_env(self.config, self.obs.nbpool),
            "EC_PROFILE_HEAP": "0",
            "TRACEBK": "0",
            "ODB_ANALYSIS_DATE": f"{yyyy}{mm}{dd}",
            "ODB_ANALYSIS_TIME": f"{hh}0000",
            "TIME_INIT_YYYYMMDD": f"{yyyy}{mm}{dd}",
            "TIME_INIT_HHMMSS": f"{hh}0000",
            "ODB_FEBINPATH": os.path.dirname(self.masterodb),
            "ODB_CMA": "ECMA",
            "ODB_SRCPATH_ECMA": os.path.join(self.wdir, "ECMA"),
            "ODB_DATAPATH_ECMA": os.path.join(self.wdir, "ECMA"),
            "ODB_MERGEODB_DIRECT": "0",
            "BASETIME": f"{yyyy}{mm}{dd}{hh}",
            "CNMEXPB": "CYCL",
            "F_RECLUNIT": "BYTE",
            "F_UFMTENDIAN": "big:10,33,50,54,81",
            "ODB_ECMA_CREATE_POOLMASK": "0",
            "ODB_ECMA_POOLMASK_FILE": os.path.join(self.wdir, "ECMA", "ECMA.poolmask"),
            "IOASSIGN": "IOASSIGN",
            "DR_HOOK_ASSERT_MPI_INITIALIZED": "0",
        }

        # --- run MASTERODB ---
        BatchJob(rte, wrapper=self.platform.substitute(self.wrapper)).run(self.masterodb)

        output_file = "ICMSHANAL+0000"
        if not os.path.isfile(output_file) or os.path.getsize(output_file) == 0:
            raise RuntimeError(f"Canari: {output_file} not produced or empty.")

        # --- archive output ---
        out_dir = os.path.join(self.da_dir, self.obs.family, "canari")
        tactusmakedirs(out_dir)
        outputs = [output_file]
        logs = ["fort.4", "NODE.001_01"]
        if self.surfex:
            outputs.append(f"{output_file}.sfx")
            logs.append("EXSEG1.nam")
        for fname in outputs:
            self.fmanager.output(fname, os.path.join(out_dir, fname), provider_id="copy")
        logger.info("Canari: analysis archived to {}", out_dir)
        self.archive_logs(logs)

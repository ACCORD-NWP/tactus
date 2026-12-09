"""Initial_conditions."""

import os

from .datetime_utils import as_datetime, as_timedelta
from .logs import logger
from .toolbox import Platform


def blendsur_active(config):
    """Tell if BlendSur follows Canari in the surface assimilation chain.

    By default only without SURFEX. The surface is then in the upper-air file and
    BlendSur takes it over sea (the SST) from the LBC. With SURFEX, Canari writes
    the SST into the .sfx file (LECSST). da.surface.blendsur overrides the default.

    Args:
        config (ParsedConfig): Configuration

    Returns:
        bool: BlendSur runs
    """
    return config.get("da.surface.blendsur", not config["general.surfex"])


def surface_analysis(config, da_dir):
    """Return the upper-air file the surface assimilation chain ends with.

    Args:
        config (ParsedConfig): Configuration
        da_dir (str): The assimilation directory of the cycle

    Returns:
        str: The BlendSur output, else the Canari analysis
    """
    if blendsur_active(config):
        return f"{da_dir}/surface/blendsur/ICMSHANAL+0000_updated_surface"
    return f"{da_dir}/surface/canari/ICMSHANAL+0000"


class InitialConditions(object):
    """FirstGuess."""

    def __init__(self, config):
        """Construct FirstGuess object.

        Args:
            config (ParsedConfig): Configuration

        """
        self.config = config
        self.platform = Platform(self.config)
        self.wrk = self.platform.get_value("system.wrk")
        self.intp_bddir = self.config["system.intp_bddir"]
        self.basetime = as_datetime(self.config["general.times.basetime"])
        self.starttime = as_datetime(self.config["general.times.start"])
        self.cycle_length = as_timedelta(self.config["general.times.cycle_length"])
        self.archive = self.config["system.archive"]
        self.intp_bddir_sfx = self.config.get("system.intp_bddir_sfx", self.archive)
        self.file_templates = self.config.get_as_dict("file_templates")
        self.surfex = self.config["general.surfex"]
        self.mode = self.config["suite_control.mode"]
        self.member = self.config["general.member"]

        self.source = ""
        self.source_sfx = ""

        self.function_map = {
            "Forecast": self.forecast,
            "Pertana": self.pertana,
            "Pertsurf": self.pertsurf,
            "Canari": self.canari,
        }

    def success(self, task, types):
        """Report of success."""
        msg = f"Found input files for mode={self.mode}, task={task}"
        if "atm" in types:
            msg += f"\n  {self.source}"
        if "surfex" in types:
            msg += f"\n  {self.source_sfx}"
        logger.info(msg)

    def check_if_found(self, task, types):
        """Check if files are present."""
        found = True
        if "atm" in types:
            found = os.path.isfile(self.source)
            if not found:
                logger.warning("Could not find:\n  {}", self.source)

        if "surfex" in types:
            if not os.path.isfile(self.source_sfx):
                logger.warning("Could not find:\n  {}", self.source_sfx)
                found = False
            else:
                found = found and True

        if found:
            self.success(task, types)
        else:
            logger.warning(
                "Failed to find input files for mode={}, task={}", self.mode, task
            )

        return found

    def very_first_guess(self):
        """Find the very _first initial files."""
        # Find data explicitly defined
        if self.mode == "restart" and self.starttime == self.basetime:
            pdtg = self.basetime - self.cycle_length
            initfile = self.config["file_templates.initfile.archive"]
            initfile_sfx = self.config["file_templates.initfile_sfx.archive"]
            self.source = self.platform.substitute(
                initfile,
                basetime=pdtg,
                validtime=self.basetime,
            )
            self.source_sfx = self.platform.substitute(
                initfile_sfx,
                basetime=pdtg,
                validtime=self.basetime,
            )

        # Find data prepared by Prep and the boundary interpolation
        elif self.mode == "cold_start" or self.starttime == self.basetime:
            self.source = self.platform.substitute(
                f"{self.intp_bddir}/{self.file_templates['interpolated_boundaries']['model']}",
                bd_index=0,
            )

            self.source_sfx = self.platform.substitute(
                f"{self.intp_bddir_sfx}/ICMSH@CNMEXP@INIT.sfx"
            )

        else:
            # Find data from previous cycle
            pdtg = self.basetime - self.cycle_length

            self.source = self.platform.substitute(
                f"{self.archive}/{self.file_templates['history']['archive']}",
                basetime=pdtg,
                validtime=self.basetime,
            )
            self.source_sfx = self.platform.substitute(
                f"{self.archive}/{self.file_templates['surfex']['archive']}",
                basetime=pdtg,
                validtime=self.basetime,
            )

    def forecast(self):
        """Find initial files for the Forecast task."""
        self.analysis()
        if self.config["perturbations.pertana.active"]:
            self.source = self.platform.substitute(
                f"@ARCHIVE@/{self.config['file_templates.pertana.archive']}"
            )
        if self.config["perturbations.pertsurf.active"]:
            self.source_sfx = self.platform.substitute(
                f"@ARCHIVE@/{self.config['file_templates.pertsurf.archive']}"
            )
        return self.source, self.source_sfx

    def analysis(self):
        """Use this cycle's analysis instead of the first guess, when there is one.

        The upper-air file is the last one the assimilation chain produced:
        OopsVar, else BlendSur (if it runs), else Canari. The surface file comes
        from Canari. Each is a complete model state, as the analyses are written
        into copies of the first guess. Without an analysis (e.g. the bgcycle)
        the first guess is kept.
        """
        if not self.config["suite_control.do_assimilation"]:
            return
        if not self.config.get("da.use_analysis", True):
            return

        da_dir = self.platform.get_system_value("dadir")
        candidates = []
        if self.config.get("da.upper_air.active", False):
            candidates.append(f"{da_dir}/upper_air/oopsvar/ICMSHOOPS+0000")
        # Without BlendSur in the suite, a BlendSur output must be a stale one
        if blendsur_active(self.config):
            candidates.append(f"{da_dir}/surface/blendsur/ICMSHANAL+0000_updated_surface")
        candidates.append(f"{da_dir}/surface/canari/ICMSHANAL+0000")
        for candidate in candidates:
            if os.path.isfile(candidate):
                logger.info("Using analysis {}", candidate)
                self.source = candidate
                break
        else:
            logger.warning("No analysis found, using the first guess {}", self.source)

        if not self.surfex:
            return
        sfx_analysis = f"{da_dir}/surface/canari/ICMSHANAL+0000.sfx"
        if os.path.isfile(sfx_analysis):
            logger.info("Using surface analysis {}", sfx_analysis)
            self.source_sfx = sfx_analysis
        else:
            logger.warning(
                "No surface analysis found, using the first guess {}", self.source_sfx
            )

    def canari(self):
        """Find initial files for the Canari task.

        The surface analysis background is the plain first guess (previous
        cycle forecast, or the interpolated boundaries on a cold start).  The
        perturbed files used by Forecast are deliberately not applied here:
        they are analysis-time perturbations, not a background.
        """
        return self.source, self.source_sfx

    def pertana(self):
        """Find initial files for the Pertana task."""
        return self.source, self.source_sfx

    def pertsurf(self):
        """Find initial files for the Pertsurf task."""
        return self.source, self.source_sfx

    def find_initial_files(self, task, fail=False, types=("atm", "surfex")):
        """Find input files to various tasks.

        Args:
             task (str): Task name
             fail (boolean): Flag for raising exception
             types (list of str): List of file types to search for

        Returns:
             task (object): Task specific result

        Raises:
             NotImplementedError: For unknown tasks
        """
        # General initial conditions
        self.very_first_guess()

        # Task specific initial conditions
        try:
            self.function_map[task]()
        except KeyError as err:
            raise NotImplementedError(
                f"Could not resolve function call for task={task}"
            ) from err

        found_files = self.check_if_found(task, types)
        if fail and not found_files:
            msg = f"Could not find input files for task={task}"
            if "atm" in types:
                msg += f"\n missing {self.source}"
            if "surfex" in types:
                msg += f"\n missing {self.source_sfx}"
            raise FileNotFoundError(msg)

        return self.source, self.source_sfx, found_files

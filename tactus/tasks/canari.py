"""Canari task — surface OI analysis with MASTERODB (CANARI, configuration 701)."""

import json
import os
import shutil

from ..config_parser import ConfigPaths
from ..datetime_utils import as_datetime, split_date
from ..initial_conditions import InitialConditions
from ..logs import logger
from ..namelist import NamelistGenerator, write_namelist
from ..obs_utils import Observations, odb_io_env
from ..os_utils import tactusmakedirs
from .base import Task


class Canari(Task):
    """Canari task."""

    def __init__(self, config):
        """Construct Canari task.

        Args:
            config (ParsedConfig): Configuration

        """
        Task.__init__(self, config, __class__.__name__)
        logger.debug("Constructed canari task")

    def execute(self):
        """Execute task."""
        # Possibly from input dir
        self.fmanager.input("@CLIMDATA@/m@MM@", "m@MM@", check_archive=True)
        self.fmanager.input(
            "@ARCHIVE@/ICMSH@CNMEXP@+0000", "ICMSH@CNMEXP@+0000", provider_id="symlink"
        )

        res_dict = {
            "input": {
                "@CLIMDATA@/const.clim.@DOMAIN@": {"destination": "const.clim.@DOMAIN@"}
            }
        }
        self.fmanager.set_resources_from_dict(res_dict)

"""Serial task."""

from ..logs import logger
from .base import TactusTask


class Serial(TactusTask):
    """Serial task."""

    def __init__(self, config):
        """Construct serial task.

        Args:
            config (ParsedConfig): Configuration
        """
        logger.info("Construct serial task")
        TactusTask.__init__(self, config, __class__.__name__)

    def execute(self):
        """Execute task."""
        logger.info("Run serial")
        logger.info("Config: {}", self.config)

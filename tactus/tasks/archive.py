"""ARCHIVEHOUR // ARCHIVESTATIC."""

from tactus.archive import Archive
from tactus.tasks.base import TactusTask


class ArchiveTactusTask(TactusTask):
    """Archving data."""

    def __init__(self, config, datatype=None, include=None, exclude=None):
        """Construct the archive object."""
        TactusTask.__init__(self, config, __class__.__name__)
        self.da = Archive(config, datatype, include=include, exclude=exclude)

    def execute(self):
        """Loops over archive choices."""
        self.da.execute()


class ArchiveStaticMember(ArchiveTactusTask):
    """Archving task for static data."""

    def __init__(self, config):
        """Construct object.

        Args:
            config (ParsedConfig): Configuration
        """
        ArchiveTactusTask.__init__(self, config, "staticmember")


class ArchiveStatic(ArchiveTactusTask):
    """Archving task for static data."""

    def __init__(self, config):
        """Construct object.

        Args:
            config (ParsedConfig): Configuration
        """
        ArchiveTactusTask.__init__(self, config, "static")


class ArchiveHour(ArchiveTactusTask):
    """Archving task for time dependent data."""

    def __init__(self, config):
        """Construct object.

        Args:
            config (ParsedConfig): Configuration
        """
        ArchiveTactusTask.__init__(self, config, "hour", exclude=["fdb"])


class ArchiveFDB(ArchiveTactusTask):
    """Archving task for time dependent data dedicated for FDB."""

    def __init__(self, config):
        """Construct object.

        Args:
            config (ParsedConfig): Configuration
        """
        ArchiveTactusTask.__init__(self, config, "FDB", include=["fdb"])


class ArchiveMergedSQLites(ArchiveTactusTask):
    """Archving task for time dependent data."""

    def __init__(self, config):
        """Construct object.

        Args:
            config (ParsedConfig): Configuration
        """
        ArchiveTactusTask.__init__(self, config, "merged_sqlite", exclude=["fdb"])

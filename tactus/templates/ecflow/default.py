"""Default ecflow container."""

import os
from datetime import datetime

try:
    import ecflow as ecf
except ModuleNotFoundError:
    ecf = None

from tactus.config_parser import ConfigParserDefaults, GeneralConstants, ParsedConfig
from tactus.datetime_utils import as_datetime
from tactus.derived_variables import derived_variables
from tactus.eps.eps_setup import get_member_config
from tactus.host_actions import TactusHost
from tactus.logs import LogDefaults, LoggerHandlers, logger
from tactus.scheduler import EcflowClient, EcflowServer, EcflowTask
from tactus.submission import ProcessorLayout
from tactus.tasks.discover_task import get_task

logger.enable(GeneralConstants.PACKAGE_NAME)


def query_ecflow_variable(client, ecf_name: str, variable: str):
    """Query ecflow variable from client.

    Args:
        client (ecf.Client): ecflow client.
        ecf_name (str): ecflow name, i.e. path to ecFlow node.
        variable (str): variable to query.

    Returns:
        str or None: variable value if variable exists on client.
    """
    try:
        return client.query("variable", ecf_name, variable)
    except RuntimeError:
        logger.warning("Could not find variable {} in ecflow", variable)
        return None


def parse_ecflow_vars():
    """Parse the ecflow variables."""
    return {
        "ECF_HOST": os.environ["ECF_HOST"],
        "ECF_PORT": os.environ["ECF_PORT"],
        "ECF_NAME": os.environ["ECF_NAME"],
        "ECF_PASS": os.environ["ECF_PASS"],
        "ECF_TRYNO": os.environ["ECF_TRYNO"],
        "ECF_RID": os.environ["ECF_RID"],
        "ECF_TIMEOUT": os.environ["ECF_TIMEOUT"],
        "YMD": os.environ.get("YMD", ""),
        "BASETIME": os.environ["BASETIME"],
        "VALIDTIME": os.environ["VALIDTIME"],
        "LOGLEVEL": os.environ["LOGLEVEL"],
        "ARGS": os.environ["ARGS"],
        "WRAPPER": os.environ["WRAPPER"],
        "NPROC": os.environ["NPROC"],
        "NPROC_IO": os.environ["NPROC_IO"],
        "NPROCX": os.environ["NPROCX"],
        "NPROCY": os.environ["NPROCY"],
        "CONFIG": os.environ["CONFIG"],
        "TACTUS_HOME": os.environ["TACTUS_HOME"],
        "KEEP_WORKDIRS": os.environ["KEEP_WORKDIRS"],
        "MEMBER": os.environ["MEMBER"],
        "TACTUS_TASK": os.environ.get("TACTUS_TASK", None),
    }


def repeat_times(basetime, validtime, ymd, start):
    """Shift BASETIME/VALIDTIME to the current day of a YMD repeat.

    In a family with a YMD repeat, BASETIME and VALIDTIME hold the times of
    the first day of the repeat. They are moved by the number of days
    between YMD and the start date.

    Args:
        basetime (str): BASETIME of the task
        validtime (str): VALIDTIME of the task
        ymd (str): Current YMD of the repeat, empty if there is none
        start (str): general.times.start

    Returns:
        tuple: basetime and validtime strings
    """
    if not ymd:
        return basetime, validtime
    first_day = as_datetime(start).date()
    days = datetime.strptime(str(ymd), "%Y%m%d").date() - first_day
    fmt = "%Y-%m-%dT%H:%M:%SZ"
    return (
        (as_datetime(basetime) + days).strftime(fmt),
        (as_datetime(validtime) + days).strftime(fmt),
    )


def default_main(kwargs: dict):
    """Ecflow container default method."""
    config_file = kwargs.get("CONFIG")
    tactus_host = TactusHost().detect_tactus_host()
    config = ParsedConfig.from_file(
        config_file,
        json_schema=ConfigParserDefaults.MAIN_CONFIG_JSON_SCHEMA,
        host=tactus_host,
    )

    # Reset loglevel according to (in order of priority):
    #     (a) Configs in ECFLOW UI
    #     (b) What was originally set in the config file
    #     (c) The default `LogDefaults.level` if none of the above is found.
    loglevel = kwargs.get("LOGLEVEL", config.get("loglevel", LogDefaults.LEVEL)).upper()
    logger.configure(handlers=LoggerHandlers(default_level=loglevel))
    logger.info("Read config from {}", config_file)

    args = kwargs.get("ARGS")
    args_dict = {}
    if args:
        for arg in args.split(";"):
            parts = arg.split("=")
            if len(parts) == 2:
                args_dict.update({parts[0]: parts[1]})
            else:
                logger.debug("Could not convert ARGS:{} to dict, skip it", arg)

    basetime, validtime = repeat_times(
        kwargs.get("BASETIME"),
        kwargs.get("VALIDTIME"),
        kwargs.get("YMD"),
        config["general.times.start"],
    )

    # Update config based on ecflow settings
    config = config.copy(
        update={
            "submission": {"task": {"wrapper": kwargs.get("WRAPPER")}},
            "task": {"args": args_dict},
            "general": {
                "times": {
                    "validtime": validtime,
                    "basetime": basetime,
                },
                "keep_workdirs": bool(int(kwargs.get("KEEP_WORKDIRS"))),
                "loglevel": loglevel,
            },
            "platform": {"tactus_home": kwargs.get("TACTUS_HOME")},
        }
    )

    ecf_name = kwargs.get("ECF_NAME")
    ecf_pass = kwargs.get("ECF_PASS")
    ecf_tryno = kwargs.get("ECF_TRYNO")
    ecf_rid = kwargs.get("ECF_RID")
    ecf_timeout = kwargs.get("ECF_TIMEOUT")
    ecf_task = kwargs.get("TACTUS_TASK")
    task = EcflowTask(
        ecf_name,
        ecf_tryno,
        ecf_pass,
        ecf_rid,
        ecf_timeout=ecf_timeout,
        ecf_task=ecf_task,
    )

    # Get member number
    member = kwargs.get("MEMBER")
    # If member is not an integer, skip EPS setup
    try:
        member = int(member)
    except (TypeError, ValueError):
        logger.debug("MEMBER is not an integer, skipping eps setup for task {}", task)
        config = config.copy(update={"task": {"args": {"use_member_stand_alone": False}}})
    else:
        # Update config based on member
        config = get_member_config(config, member=member)

    # Handle possible generic tasks
    if ecf_name != task.ecf_task:
        config = config.copy(
            update={
                "task": {
                    "args": {"tactus_task": task.ecf_task},
                }
            }
        )

    # TODO Add wrapper
    server = EcflowServer(config)
    # This will also handle call to sys.exit(), i.e. Client.__exit__ will still be called.
    with EcflowClient(server, task):
        processor_layout = ProcessorLayout(kwargs)
        update = derived_variables(config, processor_layout=processor_layout)
        config = config.copy(update=update)

        # TODO Add wrapper to config
        logger.info("Running task {}", task.ecf_name)
        get_task(task.ecf_task, config).run()
        logger.info("Finished task {}", task.ecf_name)


if __name__ == "__main__":
    logger.info("Running {} v{}", GeneralConstants.PACKAGE_NAME, GeneralConstants.VERSION)
    # Get ecflow variables
    kwargs_main = parse_ecflow_vars()
    default_main(kwargs_main)

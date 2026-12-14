"""Compare results agains references."""

from __future__ import annotations

import contextlib
import filecmp
import http.client
import json
import os
import shutil
import socket
import subprocess
import time
import urllib.error
import urllib.parse
import urllib.request
from datetime import datetime, timezone

from arpifs_listings import norms

from tactus.config_parser import ParsedConfig
from tactus.experiment import get_git_info
from tactus.logs import logger
from tactus.os_utils import FileLock, Search, tactusmakedirs
from tactus.toolbox import FileManager, Platform

from .datetime_utils import since_str


class ReferenceChecker:
    """Base class for comparison against a reference."""

    def __init__(self, tool, invert_comparison=False):
        """Construct ReferenceChecker object.

        Args:
            tool: Tool for the reference check
            invert_comparison: Inverts the logics. E.g. used to check SPP functionality
        """
        self.tool = tool
        self.invert_comparison = invert_comparison

    def compare(self, test_file, reference_file) -> str:  # noqa ARG001
        """Compare a file to a reference file.

        Args:
            test_file: name of the file to compare
            reference_file: name of the reference file
        Returns:
              str giving the result of the comparison
        """
        return "ERROR - Compare not implemented"

    def prepare(self, platform: Platform):
        """Prepare the binary path by substituting the pattern.

        Args:
            platform: platform class providing the substitution capabilities.
        """

    @staticmethod
    def create_reference_checker(method, config) -> ReferenceChecker:
        """Instanciate a ReferenceChecker following the method and the configuration.

        Args:
           method: str defining the method
           config (ParsedConfig): Configuration
        Returns:
            A ReferenceChecker
        """
        tool = config["methods"][method]["tool"]
        invert_comparison = config["methods"][method].get("invert_comparison", False)

        if tool == "namelist_checker":
            if invert_comparison:
                raise NotImplementedError(
                    f"Inverted comparison not implemented for {tool}"
                )
            ignore_case = config["methods"][method].get("ignore_case", True)
            ignore_blank_lines = config["methods"][method].get("ignore_blank_lines", True)
            ignore_whitespace = config["methods"][method].get("ignore_whitespace", True)
            return NamelistChecker(
                ignore_case=ignore_case,
                ignore_blank_lines=ignore_blank_lines,
                ignore_whitespace=ignore_whitespace,
            )
        if tool == "norms_checker":
            which = config["methods"][method]["which"]
            mode = config["methods"][method]["mode"]
            tolerance = int(config["methods"][method]["tolerance"])
            return NormsChecker(which, tolerance, mode, invert_comparison)
        if tool == "xtool":
            if invert_comparison:
                raise NotImplementedError(
                    f"Inverted comparison not implemented for {tool}"
                )
            binary_pattern = config["methods"][method]["binary"]
            file_format = config["methods"][method]["file_format"]
            tolerance = int(config["methods"][method]["tolerance"])
            args_template = config["methods"][method]["args_template"]
            return XToolChecker(
                binary_pattern,
                file_format=file_format,
                tolerance=tolerance,
                args_template=args_template,
            )

        logger.warning(f"Reference Checker: Comparison {method} not found")
        return None


class NamelistChecker(ReferenceChecker):
    """Compare Fortran NAMELIST files against a reference using diff."""

    def __init__(self, ignore_case=True, ignore_blank_lines=True, ignore_whitespace=True):
        """Construct NamelistChecker object.

        Args:
            ignore_case: if True, ignore case differences (diff -i)
            ignore_blank_lines: if True, ignore blank lines (diff -B)
            ignore_whitespace: if True, ignore whitespace differences (diff -w)
        """
        ReferenceChecker.__init__(self, tool="namelist_checker")
        self.ignore_case = ignore_case
        self.ignore_blank_lines = ignore_blank_lines
        self.ignore_whitespace = ignore_whitespace

    def _build_diff_args(self) -> list[str]:
        """Build the list of options to pass to diff."""
        args = []
        if self.ignore_case:
            args.append("-i")
        if self.ignore_blank_lines:
            args.append("-B")
        if self.ignore_whitespace:
            args.append("-w")
        return args

    def compare(self, test_file, reference_file, out_file) -> str:
        """Compare a NAMELIST file against a reference using diff.

        Args:
            test_file: name of the namelist file to compare
            reference_file: name of the reference namelist file
            out_file: name of the file produced by the comparison

        Returns:
            str giving the result of the comparison

        Raises:
            Exception: Any exception occurring during diff that is not a
                       CalledProcessError with returncode in (0, 1)
        """
        results = []
        unhandled_exception = None

        if not os.path.exists(test_file):
            results.append(f"ERROR - Test file {test_file} not found")
        if not os.path.exists(reference_file):
            results.append(f"ERROR - Reference file {reference_file} not found")

        if os.path.exists(out_file):
            os.remove(out_file)

        if len(results) == 0:
            bit_identical = filecmp.cmp(test_file, reference_file, shallow=False)
            if bit_identical:
                results.append("SUCCESS - Files are bit identical")

        if len(results) == 0:
            cmd = ["diff", *self._build_diff_args(), test_file, reference_file]
            try:
                with open(out_file, "w") as out:
                    completed = subprocess.run(cmd, check=False, stdout=out, stderr=out)
                # diff exit code: 0 = identical, 1 = differences, >1 = error
                if completed.returncode == 0:
                    results.append(
                        "SUCCESS - Namelists are identical (modulo ignored options)"
                    )
                elif completed.returncode == 1:
                    results.append(
                        "FAILURE - Differences found between namelist and reference"
                    )
                else:
                    results.append(
                        "ERROR - executing NamelistChecker\n"
                        + f"Command '{cmd}' failed with exit code: "
                        + f"{completed.returncode}\n"
                    )
            # catching blind exception to make sure we don't miss any error.
            # The exception is stored in unhandled_exception and raised at the end
            except Exception as e:  # noqa: BLE001
                results.append(
                    "ERROR - executing NamelistChecker\n"
                    + "Command 'diff' failed\n"
                    + str(e)
                )
                unhandled_exception = e

        result = "\n".join(results)
        logger.info(f"NamelistChecker result: {result}")

        with open(out_file, "a") as out:
            out.write("\n")
            out.write(result)

        if unhandled_exception:
            raise unhandled_exception

        return result


class NormsChecker(ReferenceChecker):
    """Compare the norms in Node files against a reference."""

    def __init__(self, which, tolerance, mode, invert_comparison=False):
        """Construct NormsChecker object.

        Args:
           which: first_and_last_spectral or all (from arpifs_listing)
           tolerance: integer giving the worstdigit
           mode: get_worst or get_worst_by_step (from arpifs_listings)
           invert_comparison: Inverts the logics. E.g. used to check SPP functionality
        """
        ReferenceChecker.__init__(
            self, tool="norms_checker", invert_comparison=invert_comparison
        )
        self.which = which
        self.tolerance = tolerance
        self.mode = mode

    def _success_message(self, worstdigit, comp_string):
        """Return success message with correct comparision."""
        return (
            f"SUCCESS - Worst digit is {worstdigit} {comp_string} tol = "
            + f"{self.tolerance} (mode={self.mode}, which={self.which})"
        )

    def _failure_message(self, worstdigit, comp_string):
        """Return failure message with correct comparison."""
        return (
            f"FAILURE - Worst digit is {worstdigit} {comp_string} tol = {self.tolerance}"
        )

    def compare(self, test_log, reference_log, out_file) -> str:
        """Compare the norms against a reference.

        Args:
              test_log: name of the lof to compare
              reference_log: name of the reference log file
              out_file: name of the file produced by the comparion
        Returns:
              str giving the result of the comparison
        """
        results = []

        if not os.path.exists(test_log):
            results.append(f"ERROR - Test log {test_log} not found")
        if not os.path.exists(reference_log):
            results.append(f"ERROR - Reference log {reference_log} not found")

        if len(results) == 0:
            try:
                l1_n = norms.NormsSet(test_log)
                l2_n = norms.NormsSet(reference_log)
            except UnicodeDecodeError:
                with (
                    open(test_log, "r", errors="replace") as test,
                    open(reference_log, "r", errors="replace") as reference,
                ):
                    test_log_content = test.readlines()
                    reference_log_content = reference.readlines()
                    l1_n = norms.NormsSet(test_log_content)
                    l2_n = norms.NormsSet(reference_log_content)

            if len(l1_n.norms_at_each_step) == 0:
                results.append(f"ERROR - No norms found in {test_log}")
            if len(l2_n.norms_at_each_step) == 0:
                results.append(f"ERROR - No norms found in {reference_log}")

        with open(out_file, "w") as out:
            if len(results) == 0:
                onlymaxdiff = self.mode == "get_worst"
                worstdigit = norms.compare_normsets(
                    l1_n,
                    l2_n,
                    mode=self.mode,
                    which=self.which,
                    onlymaxdiff=onlymaxdiff,
                    out=out,
                )
                under_tolerance = worstdigit <= self.tolerance
                exceed_tolerance = not under_tolerance
                success = exceed_tolerance if self.invert_comparison else under_tolerance

                comparison_operator = "<=" if under_tolerance else ">"
                if success:
                    results.append(self._success_message(worstdigit, comparison_operator))
                else:
                    results.append(self._failure_message(worstdigit, comparison_operator))

            result = "\n".join(results)
            out.write(result)

        logger.info(f"NormsChecker result: {result}")
        return result


class XToolChecker(ReferenceChecker):
    """Compare fields against reference using xtool."""

    def __init__(self, binary_pattern, file_format, tolerance, args_template=None):
        """Construct XToolChecker object.

        Args:
             binary_pattern: the filepath to xtool executable
             file_format: the file format to be passed to xtool
             tolerance: the tolerance value to be passed to xtool
             args_template: arguments template to be passed to xtool
        """
        ReferenceChecker.__init__(self, tool="xtool")
        self.binary_pattern = binary_pattern
        self.file_format = file_format
        self.tolerance = tolerance
        self.args_template = args_template
        self.binary = binary_pattern

        self.EXIT_CODE_IDENTICAL = 0
        self.EXIT_CODE_DIFFER = 10

    def prepare(self, platform: Platform):
        """Prepare the binary path by substituting the pattern.

        Args:
            platform: platform class providing the substitution capabilities.
        """
        self.binary = platform.substitute(self.binary_pattern)

    def compare(self, test_file, reference_file, out_file) -> str:
        """Compare the fields against a reference using xtool.

        Args:
              test_file: name of the lof to compare
              reference_file: name of the reference log file
              out_file: name of the file produced by the comparison

        Returns:
              str giving the result of the comparison

        Raises:
            Exception: Any exception occuring during xtool that is no CalledProcessError
        """
        results = []
        unhandled_exception = None

        if not os.path.exists(test_file):
            results.append(f"ERROR - Test file {test_file} not found")
        if not os.path.exists(reference_file):
            results.append(f"ERROR - Reference file {reference_file} not found")
        if not os.path.exists(self.binary):
            results.append(f"ERROR - {self.binary} not found")
        if self.file_format not in ["GRIB", "FA"]:
            results.append(f"ERROR - Unsupported file format {self.file_format}")

        if len(results) == 0:
            bit_identical = filecmp.cmp(test_file, reference_file, shallow=False)
            if bit_identical:
                results.append("SUCCESS - Files are bit identical")

        if os.path.exists(out_file):
            os.remove(out_file)

        if len(results) == 0:
            file_format = "-f" if self.file_format == "FA" else ""
            if self.args_template:
                args = self.args_template
            else:
                args = (
                    f"-f1 {test_file} -f2 {reference_file} {file_format}"
                    + f"-s -of SCREEN -de -to {self.tolerance}"
                )

            args = args.format(
                test_file=test_file,
                reference_file=reference_file,
                file_format=file_format,
                tolerance=self.tolerance,
            )
            try:
                cmd = [self.binary, *args.split()]
                with open(out_file, "w") as out:
                    completed = subprocess.run(cmd, check=False, stdout=out, stderr=out)
                if completed.returncode == self.EXIT_CODE_IDENTICAL:
                    results.append(
                        f"SUCCESS - "
                        f"All results within Tolerance Level = {self.tolerance}\n"
                    )
                elif completed.returncode == self.EXIT_CODE_DIFFER:
                    results.append(
                        f"FAILURE - "
                        f"Differences found between {self.file_format} file and reference"
                    )
                else:
                    results.append(
                        "ERROR - executing XtoolChecker\n"
                        f"Command '{cmd}' "
                        f"failed with exit code: {completed.returncode}\n"
                    )
            # catching blind exception to make sure that we don't miss any error.
            # The exception is stored unhandled_exception and raised again at the end
            except Exception as e:  # noqa: BLE001
                results.append(
                    "ERROR - executing XtoolChecker\n"
                    + f"Command '{self.binary}' failed\n"
                    + str(e)
                )
                unhandled_exception = e

        result = "\n".join(results)
        logger.info(f"XToolChecker result: {result}")

        with open(out_file, "a") as out:
            out.write(result)

        if unhandled_exception:
            raise unhandled_exception

        return result


class CheckItem:
    """An item to be checked, describing the test performed and the result."""

    def __init__(
        self, test_file, reference_file, generate_file, result_file, result="N/A"
    ):
        """Creation of a CheckItem.

        Args:
           test_file: the input file that has been tested
           reference_file: the file which was used as reference
           generate_file: the generated reference file
           result_file: the comparison file produced by the method
           result: the result of the comparison (Default: "N/A")
        """
        self.test_file = test_file
        self.reference_file = reference_file
        self.generate_file = generate_file
        self.result_file = result_file
        self.result = result


class CheckDefinition:
    """A definition containing the required information to perform a check."""

    def __init__(
        self,
        taskname,
        rulename,
        label_suffix,
        method,
        inpath_pattern,
        files_pattern,
        references_pattern,
        results_dir_pattern,
        generate_dir_pattern,
        tool="",
    ):
        """Creation of a CheckDefinition.

        Args:
                taskname: the name of the task
                rulename: the name of the rule
                label_suffix: the suffix for the label
                method: the method to perform the comparison
                inpath_pattern:  path to the files to be tested
                files_pattern: pattern defining the files to be tested
                references_pattern: pattern defining the reference files
                results_dir_pattern: pattern defining the directory where to store results
                generate_dir_pattern: pattern defining the directory where to store \
                                    generated references
                tool: the tool used for comparison (Default: "")
        """
        self.taskname = taskname
        self.rulename = rulename
        self.label_suffix = label_suffix
        self.method = method
        self.inpath_pattern = inpath_pattern
        self.files_pattern = files_pattern
        self.references_pattern = references_pattern
        self.results_dir_pattern = results_dir_pattern
        self.generate_dir_pattern = generate_dir_pattern
        self.tool = tool

    @staticmethod
    def create_list_of_check_definitions(
        config, taskname, label_suffix, rules_active, check, generate
    ) -> list[CheckDefinition]:
        """Create the list of items to be checked.

        Args:
            config (ParsedConfig): Configuration
            taskname: the name of the task
            label_suffix: the suffix for the label
            rules_active: list of rules that are active
            check: boolean indicating if the check should be performed
            generate: boolean indicating if the reference generation should be performed
        Returns:
            list of CheckDefinition
        """
        check_definitions = []

        # iterates over tasks and rules from the config file to create check definitions
        if taskname in config["task"]:
            for rulename in rules_active:
                if rulename in config["task"][taskname]:
                    parameters = ["method", "inpath", "pattern", "result_folder"]
                    if generate:
                        parameters.append("generate_folder")
                    if check:
                        parameters.append("reference_folder")

                    have_all_parameters = True
                    for parameter in parameters:
                        if parameter not in config["task"][taskname][rulename]:
                            logger.warning(
                                f"Reference Checker - {parameter} not defined for"
                                + f" task {taskname} and rule {rulename}."
                            )
                            have_all_parameters = False
                    if not have_all_parameters:
                        logger.warning(
                            f"Skipping reference check definition for {taskname}"
                            + f" and rule {rulename}"
                        )
                        continue

                    method = config["task"][taskname][rulename]["method"]
                    inpath = config["task"][taskname][rulename]["inpath"]
                    pattern = config["task"][taskname][rulename]["pattern"]
                    results_dir_pattern = config["task"][taskname][rulename][
                        "result_folder"
                    ]
                    if generate:
                        generate_dir_pattern = config["task"][taskname][rulename][
                            "generate_folder"
                        ]
                    if check:
                        references_pattern = config["task"][taskname][rulename][
                            "reference_folder"
                        ]
                    check_definition = CheckDefinition(
                        taskname,
                        rulename,
                        label_suffix,
                        method,
                        inpath,
                        pattern,
                        references_pattern if check else None,
                        results_dir_pattern,
                        generate_dir_pattern if generate else None,
                    )
                    check_definitions.append(check_definition)
        return check_definitions

    def create_items(self, platform: Platform):
        """Transform the patterns in the definition into a list of items with filepath.

        Args:
            platform: platform class providing the substitution capabilities.
        """
        self.items = []
        self.files = platform.substitute(self.files_pattern)
        self.inpath = platform.substitute(self.inpath_pattern)
        result_dir = platform.substitute(self.results_dir_pattern)

        suffix = platform.substitute(self.label_suffix)
        self.uniquename = f"{self.taskname}.{suffix}"

        reference_dir = (
            platform.substitute(self.references_pattern)
            if self.references_pattern
            else None
        )
        generate_dir = (
            platform.substitute(self.generate_dir_pattern)
            if self.generate_dir_pattern
            else None
        )

        try:
            test_filepaths = Search.find_files(
                directory=self.inpath,
                pattern=self.files,
                prefix="",
                postfix="",
                recursive=False,
                onlyfiles=True,
                fullpath=True,
            )
        except FileNotFoundError:
            logger.warning(
                "Reference Checker - No file found using"
                + f"{self.files_pattern} in {self.inpath}"
            )
            test_filepaths = []

        for test_file in test_filepaths:
            filename = os.path.basename(test_file)
            item = CheckItem(
                test_file,
                os.path.join(reference_dir, filename) if reference_dir else "N/A",
                os.path.join(generate_dir, filename) if generate_dir else "N/A",
                os.path.join(result_dir, f"{filename}.diff"),
            )

            self.items.append(item)


class CheckSummary:
    """Generic class for summary files generation containing comparisons results."""

    def __init__(self, fileformat, filename):
        """Creation of a CheckSummary.

        Args:
           fileformat: the format of the summary file (e.g. "txt", "ciboulai")
           filename: the pattern defining the name of the summary file
        """
        self.fileformat = fileformat
        self.filename = filename
        self.fullpath = None

    @staticmethod
    def create_summary_list(config) -> list[CheckSummary]:
        """Create the list of summary_list from the configuration.

        Args:
           config (ParsedConfig): Configuration
        Returns:
           list of CheckSummary

        """
        summary_list = []
        summaries = config.get("summary", {})

        for summary in config["summary_active"]:
            if summary not in summaries:
                logger.warning(
                    "Reference Checker Summary - no definition found for "
                    f"{summary!r}: add a "
                    f"[reference_checker.summary.{summary}] section or remove it "
                    "from summary_active"
                )
                continue
            file_format = summaries[summary]["format"]
            file_name = summaries[summary]["file"]
            if file_format == "txt":
                summary_list.append(CheckSummaryTxt(file_format, file_name))
            elif file_format == "ciboulai":
                summary_list.append(
                    CheckSummaryCiboulai(
                        file_format,
                        file_name,
                        config.get("ciboulai"),
                        summaries[summary].get("analysis_file"),
                    )
                )
            else:
                logger.warning(
                    f"Reference Checker Summary - format unknown: {file_format}"
                )

        return summary_list

    def init_full_path(self, platform):
        """Init self.full path using platform substitute.

        Args:
           platform: Platform
        """
        if not self.fullpath:
            self.fullpath = platform.substitute(self.filename)

    def delete(self):
        """Delete file if exists with a logger information message."""
        if os.path.exists(self.fullpath):
            logger.info("Delete reference checker summary:", self.fullpath)
            os.remove(self.fullpath)


class CheckSummaryAnalysis:
    """Manage the final section of a summary, containing global tests results."""

    def __init__(self, check):
        """Create a CheckSummaryAnalysis object."""
        self.error_count = 0
        self.success_count = 0
        self.missing_count = 0
        self.generated_count = 0
        self.check = check
        self.error_message = ""

    def increment_error_count(self):
        """Increment error_count."""
        self.error_count = self.error_count + 1

    def increment_success_count(self):
        """Increment success_count."""
        self.success_count = self.success_count + 1

    def increment_missing_count(self):
        """Increment missing_count."""
        self.missing_count = self.missing_count + 1

    def increment_generated_count(self):
        """Increment generated_count."""
        self.generated_count = self.generated_count + 1

    def append_error_message(self, error_message):
        """Append an error message."""
        if len(self.error_message) == 0:
            self.error_message = error_message
        else:
            self.error_message = f"{self.error_message}\n{error_message}"

    def success(self):
        """Return true iff all the tests are successful."""
        if len(self.error_message) > 0:
            return False

        if not self.check:
            return True

        return self.error_count == 0 and self.missing_count == 0

    def total_count(self):
        """Retern total number of files tested and missing."""
        return self.error_count + self.success_count + self.missing_count

    @staticmethod
    def from_tasks(tasks, check) -> CheckSummaryAnalysis:
        """Build the analysis of the results of a summary.

        Args:
            tasks: the results, {task: {rule: {..., "items": [...]}}}, items
                holding either a 'result' or a 'warning'
            check: boolean indicating if the check was performed

        Returns:
            the CheckSummaryAnalysis counting the results of all the items
        """
        analysis = CheckSummaryAnalysis(check)
        for rules in tasks.values():
            for rule in rules.values():
                for item in rule.get("items", []):
                    if "result" in item:
                        if check:
                            if "SUCCESS" not in item["result"]:
                                analysis.increment_error_count()
                            else:
                                analysis.increment_success_count()
                    elif "warning" in item and "No file found" in item["warning"]:
                        analysis.increment_missing_count()
                    if item.get("generate_file", "N/A") != "N/A":
                        analysis.increment_generated_count()
        return analysis

    def to_dict(self):
        """Return the analysis section of a json summary."""
        return {
            "generated_count": self.generated_count,
            "success_count": self.success_count,
            "error_count": self.error_count,
            "missing_count": self.missing_count,
            "total_count": self.total_count(),
            "success": self.success(),
            "result": self.message(),
        }

    def message(self):
        """Return a summary message."""
        if len(self.error_message) > 0:
            return f"ERROR : {self.error_message}"

        if not self.check:
            result_message = "MISSING - check is disabled"
            if self.missing_count > 0:
                result_message = f"{result_message}. {self.missing_count} missing(s)"
            return result_message

        result_message = "SUCCESS" if self.success() else "FAILURE"
        return (
            f"{result_message} - {self.error_count} error(s),"
            + f" {self.success_count} success(es), {self.missing_count} missing(s)"
        )

    @staticmethod
    def colored_result_message(
        summary, verbose, case_name, filename, width, datetime, now, only_bad_news=False
    ):
        """Return a colored message summarizing the result of the analysis.

        Args:
            summary: the summary analysis containing the result of the analysis
            verbose: boolean indicating if the message should contain details
            case_name: the name of the case being analyzed
            filename: the name of the summary file being analyzed
            width: the width to be used for the case name in the message
            datetime: the datetime of the summary file being analyzed
            now: the current datetime
            only_bad_news: Only return missing, errors and failures

        Returns:
            A colored message summarizing the result of the analysis
        """
        message = ""
        color = "cyan"

        if isinstance(summary, str):
            return f"{case_name:<{width}} |<{color}> {summary}</{color}>"

        since = since_str(datetime, now)
        if "analysis" not in summary:
            color = "yellow"
            message = f"{case_name:<{width}} |<{color}> RUNNING</{color}> ({since})"

        else:
            color = "green"
            if summary["analysis"]["missing_count"] > 0:
                color = "red"
            if summary["analysis"]["error_count"] > 0:
                color = "red"
            result = summary["analysis"]["result"].split("-")
            result[1] = result[1].strip()
            message = (
                f"{case_name:<{width}} | <{color}>{result[0]}</{color}>({since})"
                + f" <white>[{result[1]}]</white>"
            )

        if verbose:
            message += "\n"
            message += f"{'from':>10} | {filename}\n"
            if "analysis" not in summary:
                message += (
                    f"{'Unknown':>10} | <{color}>Test is still running"
                    + f" or has failed. </{color}> \n"
                )
            else:
                for task_name, results in summary["tasks"].items():
                    for test_type, result in results.items():
                        if test_type == "Create":
                            continue
                        try:
                            if (
                                only_bad_news
                                and "SUCCESS" in result["items"][0]["result"]
                            ):
                                continue
                            label = f"{task_name}.{test_type}"
                            result_message = (
                                f"{label:>30} | {result['items'][0]['result']}"
                            )
                            result_message = result_message.replace("\n", "")
                            result_message = result_message.replace(
                                "SUCCESS", "<green>SUCCESS</green>"
                            )
                            result_message = result_message.replace(
                                "FAILURE", "<red>FAILURE</red>"
                            )

                            result_message = result_message.replace(
                                "ERROR", "<red>ERROR</red>"
                            )
                            message = f"{message}{result_message}\n"
                        except KeyError:
                            message += f"{test_type:>10} |\
                                {result['items'][0]['warning']}"

        return message


class CheckSummaryTxt(CheckSummary):
    """Class to generate summary File in txt format."""

    def __init__(self, fileformat, filename):
        """Creation of a CheckSummaryTxt object.

        Args:
           fileformat: the format of the summary file (e.g. "txt", "ciboulai")
           filename: the pattern defining the name of the summary file
        """
        CheckSummary.__init__(self, fileformat, filename)
        self.version = "1.0.0"

    def create(self):
        """Create a summary file with header."""
        with (
            FileLock(self.fullpath, delete_existing=True),
            open(self.fullpath, "w") as summary_file,
        ):
            summary_file.write(f"# ReferenceChecker Summary File {self.version}\n")
            git_info = get_git_info()
            summary_file.write("# Git:\n")
            for label in git_info:
                summary_file.write(f"#   {label}:{git_info[label]}\n")
            summary_file.write("\n")
            summary_file.write("-\n")
            summary_file.write("Task: Preparation\n")
            summary_file.write("Rule: Create\n")
            summary_file.write(f"Description: Creation of {self.fullpath}\n")
            summary_file.write("\n")

    def append(self, check_definitions: list[CheckDefinition]):
        """Write check_definitions to summary file to disk in the txt format.

        Args:
            check_definitions: the input list of check definitions

        Raises:
            FileNotFoundError: First call CheckSummaryTxt.create to generate
        """
        if not os.path.exists(self.fullpath):
            raise FileNotFoundError(
                f"First call CheckSummaryTxt.create to generate {self.fullpath}"
            )

        with FileLock(self.fullpath), open(self.fullpath, "a") as summary_file:
            for check_definition in check_definitions:
                for item in check_definition.items:
                    CheckSummaryTxt._to_txt(summary_file, check_definition, item)
                if len(check_definition.items) == 0:
                    CheckSummaryTxt._to_txt(summary_file, check_definition)

        logger.info(f"Appended results to reference checking summary: {self.fullpath}")

    @staticmethod
    def _to_txt(summary_file, check_definition: CheckDefinition, item: CheckItem = None):
        """Append the content of the SummaryItem to a file in txt format.

        Args:
            summary_file: the txt file (needs to be already opened)
            check_definition: the check definition being processed
            item: the check item being processed
        """
        summary_file.write("-\n")
        summary_file.write(f"Name: {check_definition.uniquename}\n")
        summary_file.write(f"Task: {check_definition.taskname}\n")
        summary_file.write(f"Rule: {check_definition.rulename}\n")
        summary_file.write(f"Method: {check_definition.method}\n")
        summary_file.write(f"Tool: {check_definition.tool}\n")
        if item:
            summary_file.write(f"Test File: {item.test_file}\n")
            summary_file.write(f"Reference File: {item.reference_file}\n")
            summary_file.write(f"Generated Reference File: {item.generate_file}\n")
            summary_file.write(f"Result: {item.result}\n")
            summary_file.write(f"Detailed Result: {item.result_file}\n")
        else:
            summary_file.write(
                "Warning: No file found using "
                + f"{check_definition.files_pattern} at {check_definition.inpath}\n"
            )
        summary_file.write("\n")

    def compute_and_append_analysis(self, check):
        """Perform an analysis of the txt summary and append it at the end."""
        analysis = CheckSummaryAnalysis(check)

        with FileLock(self.fullpath):
            with open(self.fullpath, "r") as file:
                for line in file.readlines():
                    clean_line = line.replace("\n", "")
                    if clean_line.startswith("Result:"):
                        result = clean_line.split(":")[1].strip()
                        if check:
                            if "SUCCESS" not in result:
                                analysis.increment_error_count()
                            else:
                                analysis.increment_success_count()
                    if clean_line.startswith("Warning: No file found using"):
                        analysis.increment_missing_count()
                    if clean_line.startswith("Generated Reference File:"):
                        generated = line.split(":")[1].strip()
                        if generated != "N/A":
                            analysis.increment_generated_count()
                    if clean_line.startswith("Task: ReferenceChecker"):
                        analysis = CheckSummaryAnalysis(check)
                        analysis.append_error_message(
                            f"Summary analysis already present in {self.fullpath}"
                        )
                        return analysis

            with open(self.fullpath, mode="a", encoding="utf8") as outfile:
                outfile.write("\n")
                outfile.write("-\n")
                outfile.write("Task: ReferenceChecker\n")
                outfile.write("Rule: Create Summary\n")
                outfile.write(f"# Generated files: {analysis.generated_count}\n")
                outfile.write(f"# Successful tests: {analysis.success_count}\n")
                outfile.write(f"# Failure tests: {analysis.error_count}\n")
                outfile.write(f"# Missing files: {analysis.missing_count}\n")
                outfile.write(f"# Total files: {analysis.total_count()}\n")
                outfile.write(f"# Success: {analysis.success()}\n")
                outfile.write(f"# Result: {analysis.message()}\n")
                outfile.write("\n")

        return analysis

    def contains_summary_analysis(self):
        """Return True if the summary file contains an analysis."""
        with FileLock(self.fullpath), open(self.fullpath, "r") as file:
            for line in file.readlines():
                clean_line = line.replace("\n", "")
                if clean_line.startswith("Task: ReferenceChecker"):
                    return True
        return False


# Timeout in seconds when waiting for the lock of a Ciboulai name or counter file
LOCK_TIMEOUT = 60


def utc_now_iso() -> str:
    """Return the current UTC time, ISO formatted to the second, as Davai does.

    Returns:
        the time as "YYYY-MM-DDTHH:MM:SS", without timezone suffix
    """
    return datetime.now(timezone.utc).replace(tzinfo=None).isoformat(timespec="seconds")


class PublishToCiboulai:
    """Class to publish summary stack files to a Ciboulai server, like Davai."""

    def __init__(self, ciboulai_config, platform, stack_dir):
        """Creation of a PublishToCiboulai.

        Args:
           ciboulai_config: the [reference_checker.ciboulai] configuration
           platform: Platform, used for path substitution and machine name
           stack_dir: the summary stack directory to publish
        """
        ciboulai_default_server = "https://www.umr-cnrm.fr/davai/"
        self.enabled = bool(ciboulai_config.get("enabled", False))
        server = str(
            self._expand(platform, ciboulai_config.get("server"), ciboulai_default_server)
        )
        if not server.endswith("/api/"):
            server = "/".join([server.rstrip("/"), "api", ""])
        self.api_url = server
        self.token_file = self._expand(
            platform,
            ciboulai_config.get("token_file"),
            platform.get_platform_value("ciboulai_token_file"),
        )
        self.xpinfo_file = self._expand(
            platform,
            ciboulai_config.get("xpinfo_file"),
            os.path.join(os.path.dirname(stack_dir), "xpinfo.json"),
        )
        self.counter_file = self._expand(
            platform,
            ciboulai_config.get("counter_file"),
            os.path.join(os.path.dirname(self.xpinfo_file), "ciboulai_counter"),
        )

        default_xp_name = "ttr-{counter}-{machine}@{user}"
        self.name_pattern = str(ciboulai_config.get("experiment_name", default_xp_name))
        self.tries = int(ciboulai_config.get("tries", 3))
        self.sleep = int(ciboulai_config.get("sleep", 3))
        self.timeout = int(ciboulai_config.get("timeout", 60))
        self.manage_experiment = bool(ciboulai_config.get("manage_experiment", True))
        prefix = platform.substitute(str(ciboulai_config.get("task_prefix", "@CASE@")))
        self.task_prefix = prefix.replace("/", ".").strip(".")
        self.stack_dir = stack_dir
        self.machine = platform.get_platform_value("host") or socket.gethostname()
        self.user = os.environ.get("USER", "unknown")
        self.unix_group = platform.get_platform_value("unix_group")
        self.experiment_info = self._experiment_info(
            platform, ciboulai_config.get("usecase", "@CASE@")
        )
        self.xpid = None
        self._token = None
        self._skipped = False

    def _experiment_info(self, platform, usecase):
        """Describe the experiment, as shown in the header of its Ciboulai page.

        Ciboulai displays 'against <ref_xpid>' and '<comment> (<usecase>)', like
        the xpinfo of a Davai experiment: the tested code is the tactus checkout
        recorded in the git_info section of the case configuration. The other
        Davai keys are filled with their tactus equivalent when there is one:
        'tests_version' and 'ref_vconf' are shown in the experiment header,
        'commonenv' gives the base cycle column of the experiment list.

        Args:
            platform: Platform, providing the case configuration
            usecase: the usecase pattern, e.g. the tactus test configuration name

        Returns:
            the dictionary added to the xpinfo of the experiment
        """
        git_info = dict(platform.config.get("git_info") or {})
        comment = git_info.get("log")
        if not comment and git_info.get("commit"):
            comment = f"{git_info['commit'][:10]} ({git_info.get('branch')})"
        references_folder = platform.get_platform_value("references_folder")
        check = bool(platform.config.get("reference_checker.check", False))
        ref_xpid = None
        if check:
            ref_xpid = platform.get_platform_value("reference_tag") or references_folder
        cycle = platform.config.get("general.cycle", None)
        usecase = platform.substitute(str(usecase)) if usecase else None
        return {
            "bufr_tables": platform.get_platform_value("bufr_tables"),
            "ciboulai_send_tries": str(self.tries),
            "comment": comment or None,
            # Ciboulai derives the base cycle of the experiment from commonenv
            "commonenv": str(cycle).lower() if cycle else None,
            "cycle": cycle,
            "davai_server": self.api_url[: -len("api/")],
            "ial_git_ref": git_info.get("branch"),
            "ial_repository": git_info.get("remote_url"),
            "ignore_reference": not check,
            "ref_vconf": references_folder if check else None,
            "ref_xpid": ref_xpid,
            "references_folder": references_folder,
            "tactus_version": git_info.get("describe"),
            "target_host": self.machine,
            "tests_version": git_info.get("describe"),
            "usecase": usecase,
            "vapp": "tactus",
            "vconf": usecase,
        }

    @staticmethod
    def _expand(platform, value, default=None):
        """Substitute the macros of a configured path, or return the default.

        Args:
            platform: Platform, providing the substitution service
            value: the configured path pattern, possibly None or empty
            default: fallback path when no value is configured

        Returns:
            the expanded absolute path, or default
        """
        if not value:
            return default
        return os.path.expanduser(platform.substitute(value))

    def _makedirs(self, directory):
        """Create a directory of the publication environment if missing."""
        if directory and not os.path.exists(directory):
            tactusmakedirs(directory, unixgroup=self.unix_group)

    def _get_token(self):
        """Read the Ciboulai token from the token file.

        Returns:
            the token string, or None when it cannot be found
        """
        if self._token is None:
            token = None
            if self.token_file and os.path.exists(self.token_file):
                with open(self.token_file, "r", encoding="utf8") as file:
                    token = file.readline().strip()
            self._token = token or None
        return self._token

    def _resolve_experiment(self, reset):
        """Read the experiment name from the xpinfo file, or create a new one.

        The xpinfo file (xpinfo.json) holds the description of the experiment,
        as Davai writes it, including its name (xpid). Its lock is held from
        the read to the write, so that concurrent tasks agree on a single
        experiment name. When the experiment is not managed here (shared
        experiment created by tactus test), the file is only read: self.xpid
        stays None if missing. Otherwise the description is (re)written when
        the experiment is new or reset is requested.

        Args:
            reset: rewrite the description of an existing experiment

        Returns:
            the description to post to the server, or None when there is none
        """
        self._makedirs(os.path.dirname(self.xpinfo_file))
        with FileLock(self.xpinfo_file, timeout=LOCK_TIMEOUT, check_interval=1):
            self.xpid = read_ciboulai_xpid(self.xpinfo_file)
            is_new = self.xpid is None
            if is_new:
                if not self.manage_experiment:
                    logger.warning(
                        f"No shared Ciboulai experiment found in {self.xpinfo_file}, "
                        "skipping publication to the server"
                    )
                    self._skipped = True
                    return None
                self.xpid = self._build_name(self._next_counter())
            if not (self.manage_experiment and (reset or is_new)):
                return None
            xpinfo = dict(self.experiment_info)
            xpinfo["initial_time_of_launch"] = utc_now_iso()
            xpinfo["xpid"] = self.xpid
            xpinfo["user"] = self.user
            self._write_xpinfo(xpinfo)
        if is_new:
            logger.info(f"Created the Ciboulai experiment: {self.xpid}")
        return xpinfo

    def _next_counter(self):
        """Return the next experiment counter.

        Returns:
            the incremented counter value
        """
        self._makedirs(os.path.dirname(self.counter_file))
        counter = 0
        with FileLock(self.counter_file, timeout=LOCK_TIMEOUT, check_interval=1):
            if os.path.exists(self.counter_file):
                with open(self.counter_file, "r", encoding="utf8") as file:
                    value = file.read().strip()
                counter = int(value) if value else 0
            counter += 1
            with open(self.counter_file, "w", encoding="utf8") as file:
                file.write(f"{counter}\n")
        return counter

    def _build_name(self, counter):
        """Build the experiment name from the configured pattern.

        Args:
            counter: the experiment counter, padded to 4 digits

        Returns:
            the experiment name, e.g. ttr-0112-atos_bologna@cvap
        """
        return self.name_pattern.format(
            counter=f"{counter:04d}", machine=self.machine, user=self.user
        )

    def _write_xpinfo(self, xpinfo):
        """Write the experiment description to the xpinfo file, atomically.

        Must be called while holding the lock of the xpinfo file. A failure is
        raised: the file holds the experiment name shared by all the tasks.

        Args:
            xpinfo: the experiment description sent to the server
        """
        tmppath = f"{self.xpinfo_file}.{os.getpid()}.tmp"
        try:
            with open(tmppath, "w", encoding="utf8") as file:
                json.dump(xpinfo, file, indent=4, sort_keys=True)
                file.write("\n")
            os.replace(tmppath, self.xpinfo_file)
        except OSError:
            with contextlib.suppress(OSError):
                os.remove(tmppath)
            raise

    def _http_post_form(self, url, form):
        """POST a form-encoded dictionary, return (http_status, body_text).

        Args:
            url: the destination url
            form: dictionary of form fields

        Returns:
            the HTTP status code and the body text
        """
        data = urllib.parse.urlencode(form).encode("utf-8")
        request = urllib.request.Request(  # noqa: S310
            url=url,
            data=data,
            headers={"Content-Type": "application/x-www-form-urlencoded"},
        )
        try:
            # S310: the url is built from the configured ciboulai server
            with urllib.request.urlopen(  # noqa: S310
                request, timeout=self.timeout
            ) as response:
                return response.getcode(), response.read().decode(
                    "utf-8", errors="replace"
                )
        except urllib.error.HTTPError as error:
            return error.code, error.read().decode("utf-8", errors="replace")

    def _post_api(self, jsondata, kind, token):
        """Send data to the Ciboulai api, with retries on network failures.

        Args:
            jsondata: the payload, formatted as output from json.dumps
            kind: the type of data, 'xpinfo' or 'taskinfo'
            token: the Ciboulai token

        Returns:
            (ok, info): ok is True when the server accepted the payload
            (returnCode == 0), info the parsed server answer or the error
        """
        form = {
            "jsonData": jsondata,
            "xpid": self.xpid,
            "type": kind,
            "token": token,
        }
        info = None
        for attempt in range(1, self.tries + 1):
            try:
                status, body = self._http_post_form(self.api_url, form)
            except (OSError, http.client.HTTPException) as error:
                info = {"error": f"connection to {self.api_url} failed: {error}"}
                if attempt < self.tries:
                    logger.warning(f"Ciboulai publication: {info['error']}, retrying...")
                    time.sleep(self.sleep)
                    continue
                # the server is unreachable: do not delay the task any further
                logger.warning(
                    "Ciboulai server unreachable, skipping publication for this task"
                )
                self._skipped = True
                return False, info
            try:
                answer = json.loads(body)
            except ValueError:
                return False, {"http_status": status, "body": body[:500]}
            if not isinstance(answer, dict) or "returnCode" not in answer:
                return False, {"http_status": status, "body": body[:500]}
            ok = answer["returnCode"] == 0
            info = {
                "http_status": status,
                "returnCode": answer["returnCode"],
                "message": " ".join(str(answer.get("message", "")).split()),
            }
            if not ok and "Token is not present or wrong" in info["message"]:
                # No point in hammering the server: the token is invalid.
                self._skipped = True
                return ok, info
            if ok or attempt == self.tries:
                return ok, info
            time.sleep(self.sleep)
        return False, info

    def ensure_experiment(self, reset):
        """Make sure the experiment exists on the server for publishing.

        The experiment name is read from the xpinfo file, or built from a
        new counter value. The experiment is created or cleared by writing
        its description to the xpinfo file and posting it, like Davai: always
        on creation and, when reset is requested, at every stack (re)creation.

        Args:
            reset: also post the xpinfo when reusing an existing name

        Returns:
            True when the experiment name is available for publishing
        """
        if not self.enabled or self._skipped:
            return False
        token = self._get_token()
        if token is None:
            logger.warning("No ciboulai token found, skipping publication to the server")
            self._skipped = True
            return False
        xpinfo = None
        if self.xpid is None or (reset and self.manage_experiment):
            xpinfo = self._resolve_experiment(reset)
        if self.xpid is None:
            # shared experiment not created yet
            return False
        if xpinfo is not None:
            payload = json.dumps({"xpinfo": xpinfo}, indent=4, sort_keys=True)
            ok, info = self._post_api(payload, "xpinfo", token)
            if ok:
                logger.info(f"Initialised the Ciboulai experiment: {info['message']}")
            else:
                logger.warning(
                    f"Could not initialise the Ciboulai experiment {self.xpid}: {info}"
                )
        return True

    def publish(self, task, scope, summary):
        """Send one summary dictionary to the server.

        Args:
            task: the task name, first level key of the payload
            scope: the scope of the summary, 'itself', 'consistency' or
                'continuity'
            summary: the dictionary written to <task>.<scope>.json

        Returns:
            True when the server accepted the payload
        """
        if not self.enabled or self._skipped:
            return False
        if self.xpid is None and not self.ensure_experiment(reset=False):
            return False
        if self.task_prefix:
            task = f"{self.task_prefix}.{task}"
        jsondata = json.dumps({task: {scope: summary}})
        ok, info = self._post_api(jsondata, "taskinfo", self._token)
        if ok:
            logger.info(f"Published to Ciboulai: {self.xpid} {task}.{scope}")
        else:
            logger.warning(f"Could not publish {task}.{scope} to Ciboulai: {info}")
        return ok


def read_ciboulai_xpid(xpinfo_file):
    """Return the experiment name stored in an xpinfo file.

    Args:
        xpinfo_file: path of the xpinfo.json describing the experiment

    Returns:
        the experiment name (xpid), or None when the file is missing or invalid
    """
    if not os.path.exists(xpinfo_file):
        return None
    try:
        with open(xpinfo_file, "r", encoding="utf8") as file:
            xpinfo = json.load(file)
    except (OSError, ValueError) as error:
        logger.warning(f"Invalid Ciboulai experiment info {xpinfo_file}: {error}")
        return None
    xpid = xpinfo.get("xpid") if isinstance(xpinfo, dict) else None
    return str(xpid) if xpid else None


def ciboulai_experiment_status(xpinfo_file, timeout=10):
    """Return the address and the status of an experiment on its Ciboulai server.

    Like davai-ciboulai_init, the experiment id is asked to the server
    (getSummary), which gives the address of its dashboard, lightView/<id>.
    Best effort: errors are logged, never raised.

    Args:
        xpinfo_file: path of the xpinfo.json describing the experiment
        timeout: timeout in seconds of the request

    Returns:
        None when there is no experiment description, else a dictionary with
        the experiment name 'xpid', the dashboard 'url' and the 'summary'
        counts of the server (None when the server does not know them)
    """
    xpid = read_ciboulai_xpid(xpinfo_file)
    if xpid is None:
        return None
    status = {"xpid": xpid, "url": None, "summary": None}
    try:
        with open(xpinfo_file, "r", encoding="utf8") as file:
            server = str(json.load(file).get("davai_server") or "").rstrip("/")
    except (OSError, ValueError):
        return status
    if not server:
        return status
    url = f"{server}/getSummary/{urllib.parse.quote(xpid, safe='@')}"
    try:
        # S310: the url is built from the configured ciboulai server
        with urllib.request.urlopen(url, timeout=timeout) as response:  # noqa: S310
            answer = json.loads(response.read().decode("utf-8", errors="replace"))
    except (OSError, http.client.HTTPException, ValueError) as error:
        logger.warning(f"Could not get the Ciboulai experiment {xpid}: {error}")
        return status
    if isinstance(answer, dict) and answer.get("id") is not None:
        status["url"] = f"{server}/lightView/{answer['id']}"
        status["summary"] = answer.get("summary")
    else:
        logger.warning(f"Ciboulai experiment {xpid} not found on {server}")
    return status


def shared_ciboulai_modifs(xpinfo_file) -> dict:
    """Return the modifications making a case publish to a shared experiment.

    Used by tactus test: all its cases publish to the experiment described in
    xpinfo_file, and never create nor reset it.

    Args:
        xpinfo_file: absolute path of the xpinfo.json of the shared experiment

    Returns:
        the configuration modifications to merge into the case modifs
    """
    return {
        "reference_checker": {
            "ciboulai": {"xpinfo_file": xpinfo_file, "manage_experiment": False}
        }
    }


def _shared_publisher(config_files, xpinfo_file, usecase=None):
    """Return the publisher managing the experiment shared by test cases.

    Args:
        config_files: the configuration files of the test cases
        xpinfo_file: absolute path of the xpinfo.json of the shared experiment
        usecase: the usecase shown on the experiment page, None to keep the
            configured one

    Returns:
        a PublishToCiboulai built from the first case configuration where the
        publication is enabled, or None when there is none
    """
    for config_file in config_files:
        case_config = ParsedConfig.from_file(config_file, json_schema={})
        ciboulai_config = case_config.get("reference_checker.ciboulai")
        if ciboulai_config and ciboulai_config.get("enabled", False):
            ciboulai_config = dict(ciboulai_config)
            ciboulai_config.update({
                "xpinfo_file": xpinfo_file,
                "manage_experiment": True,
            })
            if usecase:
                ciboulai_config["usecase"] = usecase
            return PublishToCiboulai(
                ciboulai_config, Platform(case_config), os.path.dirname(xpinfo_file)
            )
    return None


def init_shared_ciboulai_experiment(config_files, xpinfo_file, usecase=None):
    """Create, or reset, the Ciboulai experiment shared by test cases.

    The Ciboulai settings (server, token, counter...) are taken from the first
    case configuration where the publication is enabled. The experiment name is
    read from xpinfo_file, or built from a new counter value; the description
    is (re)written there, then the experiment is (re)initialised on the server,
    which clears it.
    Best effort: errors are logged, never raised.

    Args:
        config_files: the configuration files of the test cases
        xpinfo_file: absolute path of the xpinfo.json of the shared experiment
        usecase: the usecase shown on the experiment page, e.g. the name of
            the tactus test configuration

    Returns:
        the experiment name, or None when no case publishes to Ciboulai
    """
    try:
        publisher = _shared_publisher(config_files, xpinfo_file, usecase)
        created = publisher is not None and publisher.ensure_experiment(reset=True)
    except Exception as error:  # noqa: BLE001
        logger.warning(f"Could not initialise the shared Ciboulai experiment: {error!r}")
        return None
    if not created:
        return None
    server = publisher.api_url.removesuffix("api/")
    logger.info(f"Ciboulai experiment: {publisher.xpid} ({server})")
    return publisher.xpid


class CheckSummaryCiboulai(CheckSummary):
    """Class to generate summary files in the Ciboulai summary stack format.

    Instead of one aggregate file, this writer produces three files per
    checked task, as a Davai task does:
    - <task>.itself.json: the run status of the task
    - <task>.continuity.json: the comparison to the same task of the reference
      (the reference files), with the details of every compared file
    - <task>.consistency.json: the comparison to another task of the same
      experiment, never performed here ("No ref")
    When a [reference_checker.ciboulai] section is configured and enabled,
    the files of the stack are also published to the Ciboulai server, see
    PublishToCiboulai.

    The analysis gathers the details of all the continuity files of the stack
    into one json analysis file: {"header", "tasks", "analysis"}.
    """

    #: scopes of the task files, in the order they are published: the server
    #: replaces the task on 'itself' and merges the other scopes
    SCOPES = ("itself", "consistency", "continuity")

    VERSION = "1.0.0"
    DEFAULT_ANALYSIS_FILE = "@CASEDIR@/checks/summary.json"

    STATUS_ENDED = {
        "symbol": "E",
        "short": "Ended",
        "text": "Ended: Task ended without crash.",
    }
    STATUS_NO_REF = {
        "symbol": "0",
        "short": "- No ref -",
        "text": "No reference to be compared to",
    }
    STATUS_OK = {
        "symbol": "OK",
        "short": "OK",
        "text": 'Success: "all comparisons against the reference were successful"',
    }
    STATUS_KO = {
        "symbol": "KO",
        "short": "KO",
        "text": 'Fail: "all comparisons against the reference were successful" is False',
    }

    def __init__(self, fileformat, filename, ciboulai_config=None, analysis_file=None):
        """Creation of a CheckSummaryCiboulai.

        Args:
           fileformat: the format of the summary file (e.g. "txt", "ciboulai")
           filename: the pattern defining the summary stack directory
           ciboulai_config: the [reference_checker.ciboulai] configuration,
               when present and enabled the files are also published to the
               Ciboulai server
           analysis_file: the pattern defining the analysis file
               (Default: @CASEDIR@/checks/summary.json)
        """
        CheckSummary.__init__(self, fileformat, filename)
        self.analysis_file = analysis_file or self.DEFAULT_ANALYSIS_FILE
        self.analysis_path = None
        self.rundir = None
        self.unix_group = None
        self.ciboulai_config = ciboulai_config
        self.publisher = None

    def init_full_path(self, platform):
        """Init self.fullpath and the run context using platform substitute.

        Args:
           platform: Platform
        """
        if not self.fullpath:
            self.fullpath = platform.substitute(self.filename)
            self.analysis_path = platform.substitute(self.analysis_file)
            self.rundir = platform.get_system_value("wrk") or os.getcwd()
            self.unix_group = platform.get_platform_value("unix_group")
            if self.ciboulai_config is not None and bool(
                self.ciboulai_config.get("enabled", False)
            ):
                self.publisher = PublishToCiboulai(
                    self.ciboulai_config, platform, self.fullpath
                )

    def create(self):
        """Create the summary stack directory, and initialise the experiment.

        The analysis file is initialised without analysis: the case is running.
        """
        self._ensure_dir()
        self._write_analysis_placeholder()
        self._best_effort(lambda publisher: publisher.ensure_experiment(reset=True))

    def delete(self):
        """Delete the summary stack directory and the analysis file."""
        if os.path.isdir(self.fullpath):
            logger.info(f"Delete reference checker summary: {self.fullpath}")
            shutil.rmtree(self.fullpath)
        if self.analysis_path and os.path.exists(self.analysis_path):
            logger.info(f"Delete reference checker analysis: {self.analysis_path}")
            os.remove(self.analysis_path)

    def append(self, check_definitions: list[CheckDefinition]):
        """Write one pair of summary files per task contained in the definitions.

        Args:
            check_definitions: the input list of check definitions
        """
        self._ensure_dir()
        if self._analysis_is_stale():
            # new results make a previous analysis obsolete
            self._write_analysis_placeholder()

        tasks: dict[str, list[CheckDefinition]] = {}
        for check_definition in check_definitions:
            stem = self._stem(check_definition)
            tasks.setdefault(stem, []).append(check_definition)

        for stem, definitions in tasks.items():
            summaries = {
                "itself": self._itself_to_dict(definitions),
                "consistency": self._consistency_to_dict(),
                "continuity": self._continuity_to_dict(definitions),
            }
            for scope in self.SCOPES:
                self._write(
                    os.path.join(self.fullpath, f"{stem}.{scope}.json"), summaries[scope]
                )
            self._best_effort(
                lambda publisher, stem=stem, summaries=summaries: self._publish_task(
                    publisher, stem, summaries
                )
            )

        logger.info(
            f"Appended Ciboulai results to reference checking summary: {self.fullpath}"
        )

    def compute_and_append_analysis(self, check):
        """Analyze the continuity files and write the analysis file.

        The details of all the continuity files are gathered into the 'tasks'
        section of the analysis file, followed by the 'analysis' section.

        Args:
            check: boolean indicating if the check was performed

        Returns:
            A CheckSummaryAnalysis built from the continuity files
        """
        if not os.path.isdir(self.fullpath):
            analysis = CheckSummaryAnalysis(check)
            analysis.append_error_message(f"No Ciboulai summary found in {self.fullpath}")
            return analysis

        tasks = {}
        verdicts = []
        for filename in sorted(os.listdir(self.fullpath)):
            if not filename.endswith(".continuity.json"):
                continue
            with open(
                os.path.join(self.fullpath, filename), "r", encoding="utf8"
            ) as file:
                continuity = json.load(file)
            if "details" in continuity:
                tasks.update(continuity["details"])
            else:
                verdicts.append(continuity.get("comparisonStatus", {}))

        analysis = CheckSummaryAnalysis.from_tasks(tasks, check)
        for status in verdicts:
            # continuity file without details: count its verdict only
            self._count_verdict(analysis, status, check)

        content = {
            "header": self._header_to_dict(),
            "tasks": tasks,
            "analysis": analysis.to_dict(),
        }
        self._write(self.analysis_path, content)
        logger.info(f"Reference checking analysis written to: {self.analysis_path}")
        return analysis

    def contains_summary_analysis(self):
        """Return False: Ciboulai files never contain an aggregate analysis."""
        return False

    @classmethod
    def _publish_task(cls, publisher, stem, summaries):
        """Publish the summary files of one task.

        Args:
            publisher: the PublishToCiboulai
            stem: the task stem, first level key of the payloads
            summaries: the content of the <stem>.<scope>.json files, by scope
        """
        publisher.ensure_experiment(reset=False)
        # the server merges scopes unless 'itself' replaces the task,
        # so itself must be published first
        for scope in cls.SCOPES:
            publisher.publish(stem, scope, summaries[scope])

    def _best_effort(self, action):
        """Run a publication action, never letting it fail the task.

        Any unexpected error disables the publication for the rest of the task.

        Args:
            action: callable taking the PublishToCiboulai as argument
        """
        if self.publisher is None:
            return
        try:
            action(self.publisher)
        except Exception as error:  # noqa: BLE001
            logger.warning(
                f"Ciboulai publication failed, skipping it for this task: {error!r}"
            )
            self.publisher = None

    @staticmethod
    def _count_verdict(analysis, status, check):
        """Count the verdict of a continuity file in an analysis.

        Args:
            analysis: the CheckSummaryAnalysis to update
            status: the comparisonStatus section of the continuity file
            check: boolean indicating if the check was performed
        """
        symbol = status.get("symbol")
        if check and symbol == "OK":
            analysis.increment_success_count()
        elif check and symbol != "0":
            analysis.increment_error_count()
        if "No file found" in status.get("text", ""):
            analysis.increment_missing_count()

    def _header_to_dict(self):
        """Return the header section of the analysis file."""
        return {"version": self.VERSION, "git_info": get_git_info()}

    def _write_analysis_placeholder(self):
        """Write the analysis file without analysis, while the case is running."""
        self._write(self.analysis_path, {"header": self._header_to_dict(), "tasks": {}})

    def _analysis_is_stale(self):
        """Return True when the analysis file is missing or holds an analysis."""
        if not os.path.exists(self.analysis_path):
            return True
        try:
            with open(self.analysis_path, "r", encoding="utf8") as file:
                return "analysis" in json.load(file)
        except ValueError:
            return True

    def _ensure_dir(self):
        """Create the summary stack and analysis directories if missing."""
        for directory in (self.fullpath, os.path.dirname(self.analysis_path)):
            if directory and not os.path.exists(directory):
                tactusmakedirs(directory, unixgroup=self.unix_group)

    def _write(self, filepath, content):
        """Write a JSON file atomically.

        Args:
            filepath: path of the file to write
            content: dictionary to serialize
        """
        tmppath = f"{filepath}.{os.getpid()}.tmp"
        with open(tmppath, mode="w", encoding="utf8") as outfile:
            json.dump(content, outfile, indent=2, sort_keys=True)
            outfile.write("\n")
        # atomic replacement: readers never see a partially written file
        os.replace(tmppath, filepath)

    @staticmethod
    def _stem(check_definition: CheckDefinition) -> str:
        """Return the file stem of the task owning the check definition.

        Args:
            check_definition: the check definition being processed

        Returns:
            the task stem, suitable for a file name
        """
        return check_definition.uniquename.replace("/", ".").rstrip(".")

    def _itself_to_dict(self, definitions: list[CheckDefinition]) -> dict:
        """Build the content of the <stem>.itself.json file.

        Args:
            definitions: the check definitions of the task

        Returns:
            the dictionary describing the run status of the task
        """
        content = {
            "Context": {
                "jobname": definitions[0].taskname,
                "rundir": self.rundir,
            },
            "Status": dict(self.STATUS_ENDED),
            # written once the task and its comparisons are finished (UTC, as Davai)
            "Updated": utc_now_iso(),
        }
        listings = sorted({
            item.result_file
            for definition in definitions
            for item in definition.items
            if os.path.exists(item.result_file)
        })
        if listings:
            content["Listing"] = {"Task listing uri(s)": listings}
        return content

    @staticmethod
    def _consistency_to_dict() -> dict:
        """Build the content of the <stem>.consistency.json file.

        The consistency is the comparison to another task of the same
        experiment, which the reference checker never performs.

        Returns:
            the dictionary stating that there is no reference
        """
        return {"comparisonStatus": dict(CheckSummaryCiboulai.STATUS_NO_REF)}

    @staticmethod
    def _continuity_to_dict(definitions: list[CheckDefinition]) -> dict:
        """Build the content of the <stem>.continuity.json file.

        The continuity is the comparison to the same task of the reference: the
        verdict is OK when all the comparisons succeeded, KO when one failed, and
        0 (No ref) when no comparison was performed.

        Args:
            definitions: the check definitions of the task

        Returns:
            the dictionary containing the comparison verdict and the details
            of every compared file
        """
        results = [item.result for definition in definitions for item in definition.items]
        warnings = [
            f"No file found using {definition.files_pattern} at {definition.inpath}"
            for definition in definitions
            if len(definition.items) == 0
        ]

        if len(results) == 0:
            status = dict(CheckSummaryCiboulai.STATUS_NO_REF)
            if warnings:
                status["text"] = "; ".join(warnings)
        elif all(result == "N/A" for result in results):
            status = dict(CheckSummaryCiboulai.STATUS_NO_REF)
        elif all("SUCCESS" in result for result in results):
            status = dict(CheckSummaryCiboulai.STATUS_OK)
        else:
            status = dict(CheckSummaryCiboulai.STATUS_KO)

        if warnings and status["symbol"] != "0":
            status["text"] = f"{status['text']} ({'; '.join(warnings)})"

        details = {}
        for definition in definitions:
            for item in definition.items:
                CheckSummaryCiboulai._to_dict(details, definition, item)
            if len(definition.items) == 0:
                CheckSummaryCiboulai._to_dict(details, definition)

        return {"comparisonStatus": status, "details": details}

    @staticmethod
    def _to_dict(summary_dict, check_definition: CheckDefinition, item: CheckItem = None):
        """Append the SummaryItem to an existing dictionary.

        Args:
            summary_dict: the dictionary to complete, {task: {rule: {...}}}
            check_definition: the check definition being processed
            item: the check item being processed
        """
        if check_definition.uniquename not in summary_dict:
            summary_dict[check_definition.uniquename] = {}

        if check_definition.rulename not in summary_dict[check_definition.uniquename]:
            summary_dict[check_definition.uniquename][check_definition.rulename] = {}

            summary_dict[check_definition.uniquename][check_definition.rulename][
                "rule"
            ] = check_definition.rulename
            summary_dict[check_definition.uniquename][check_definition.rulename][
                "method"
            ] = check_definition.method

            summary_dict[check_definition.uniquename][check_definition.rulename][
                "task"
            ] = check_definition.taskname

            summary_dict[check_definition.uniquename][check_definition.rulename][
                "tool"
            ] = check_definition.tool
            summary_dict[check_definition.uniquename][check_definition.rulename][
                "items"
            ] = []

        if item:
            content = {
                "test_file": item.test_file,
                "reference_file": item.reference_file,
                "generate_file": item.generate_file,
                "result": item.result,
                "result_file": item.result_file,
            }
        else:
            content = {
                "warning": f"No file found using {check_definition.files_pattern}"
                + f" at {check_definition.inpath}\n"
            }

        summary_dict[check_definition.uniquename][check_definition.rulename][
            "items"
        ].append(content)


class ReferenceCheckManager:
    """A class managing the checks against reference."""

    def __init__(
        self,
        config,
        taskname,
        label_suffix,
        rules_active,
        check,
        generate,
        create_summary,
        analyze_summary,
        suppress_exception,
    ):
        """Creation of the ReferenceCheckManager.

        Args:
            config: configuration dictionary
            taskname: the name of the task
            label_suffix: the suffix for the label
            rules_active: list of rules that are active
            check: boolean indicating if the check should be performed
            generate: boolean indicating if the reference generation should be performed
            create_summary: boolean indicating if the summary file should be created
            analyze_summary: boolean indicating if the summary file should be analyzed
            suppress_exception: boolean indicating to suppress exception when
                                checking references or analyzing summaries
        """
        self.taskname = taskname
        self.label_suffix = label_suffix
        self.check = check
        self.generate = generate
        self.rules_active = rules_active
        self.create_summary = create_summary
        self.analyze_summary = analyze_summary
        self.suppress_exception = suppress_exception

        self.check_definitions = CheckDefinition.create_list_of_check_definitions(
            config,
            self.taskname,
            self.label_suffix,
            self.rules_active,
            self.check,
            self.generate,
        )
        self.summary_list = CheckSummary.create_summary_list(config)
        self.reference_checkers = {}
        if check:
            for check_definition in self.check_definitions:
                if check_definition.method not in self.reference_checkers:
                    reference_checker = ReferenceChecker.create_reference_checker(
                        check_definition.method, config
                    )
                    if reference_checker:
                        check_definition.tool = reference_checker.tool
                    else:
                        check_definition.tool = "N/A"
                    self.reference_checkers[check_definition.method] = reference_checker

    @staticmethod
    def create_reference_check_manager(config, taskname) -> "ReferenceCheckManager":
        """Static method to create a ReferenceCheckManager.

        Args:
            config: configuration dictionary
            taskname: the name of the task
        Returns:
            A ReferenceCheckManager object or None
        """
        config_rc = config["reference_checker"]
        check = config_rc["check"]
        generate = config_rc["generate"]
        rules_excluded = config_rc.get("rules_excluded", [])
        rules_active = list(set(config_rc["rules_active"]) - set(rules_excluded))
        task_rules_active = []
        for rules in rules_active:
            rule_array = rules.split(".")
            active_task_name = rule_array[0]
            rule_name = rule_array[1]
            if taskname == active_task_name:
                task_rules_active.append(rule_name)
        summary_creation_tasks = config_rc["create_summary"]
        summary_analysis_tasks = config_rc["analyze_summary"]

        create_summary = taskname in summary_creation_tasks
        analyze_summary = taskname in summary_analysis_tasks
        task_is_active = len(task_rules_active) > 0
        suppress_exception = config_rc["suppress_exception"]
        label_suffix = config_rc["label_suffix"]

        logger.debug(
            f"ReferenceChecker configuration for task {taskname}:\n\
                       label_suffix={label_suffix}\n\
                       task_is_active={task_is_active}\
                       task_rules_active={task_rules_active}\n\
                       check={check}\n\
                       generate={generate}\n\
                       create_summary={create_summary}\n\
                       analyze_summary={analyze_summary}\n\
                       suppress_exception={suppress_exception}"
        )

        if (check or generate) and (task_is_active or create_summary or analyze_summary):
            return ReferenceCheckManager(
                config_rc,
                taskname,
                label_suffix,
                task_rules_active,
                check,
                generate,
                create_summary,
                analyze_summary,
                suppress_exception,
            )

        return None

    def prepare(self, platform: Platform):
        """Prepare for comparing against references.

        Args:
            platform: platform class providing the substitution capabilities.
        """
        # Retrieve the folders from the configuration
        self.references_folder = platform.get_platform_value("references_folder")

        self.references_generation_folder = platform.get_platform_value(
            "references_generation_folder"
        )

        # For each check definition, prepare the file_paths
        for check_definition in self.check_definitions:
            check_definition.create_items(platform)

        # For each summary, transform the pattern defininig the summary into a filepath
        for summary in self.summary_list:
            summary.init_full_path(platform)

        unix_group = platform.get_platform_value("unix_group")

        # create the missing output directories
        workdirs = [os.path.dirname(summary.fullpath) for summary in self.summary_list]

        for check_definition in self.check_definitions:
            workdirs.extend([
                os.path.dirname(item.result_file) for item in check_definition.items
            ])

        for workdir in workdirs:
            if not os.path.exists(workdir):
                tactusmakedirs(workdir, unixgroup=unix_group)
        for reference_checker in self.reference_checkers.values():
            reference_checker.prepare(platform)

    def create_summaries_with_header_if_empty(self):
        """Create summary_list file on disk with the correct output format."""
        for summary in self.summary_list:
            if not os.path.exists(summary.fullpath):
                summary.create()

    def analyze_summaries(self):
        """Analyze the summaries."""
        failed_messages = ""
        for summary in self.summary_list:
            logger.info(f"ReferenceChecker summary: {summary.fullpath}")
            analysis = summary.compute_and_append_analysis(self.check)
            message = analysis.message()
            if not analysis.success():
                failed_messages = f"{failed_messages}{summary.fullpath}\n{message}\n"
                logger.error(f"{message}")
            else:
                logger.info(f"{message}")

        if len(failed_messages) > 0:
            message = "Reference check failed for some summaries:\n" + failed_messages

            if self.suppress_exception:
                logger.warning(message)
                logger.warning("suppress_exception = true, execution continue")
            else:
                logger.error(message)
                raise RuntimeError(failed_messages)

    def append_results_to_summaries(self):
        """Write the summary_list to disk in the correct output format."""
        if len(self.check_definitions) > 0:
            for summary in self.summary_list:
                summary.append(self.check_definitions)

    def check_references(self):
        """Check the result files against the reference files."""
        for check_definition in self.check_definitions:
            reference_checker = self.reference_checkers[check_definition.method]
            # Loop over all the tests, compare files and store the results
            for item in check_definition.items:
                item.result = ""
                if not reference_checker:
                    item.result = "ERROR: comparison {method} is not available\n"
                else:
                    item.result = reference_checker.compare(
                        item.test_file, item.reference_file, item.result_file
                    )

    def generate_references(self, fmanager: FileManager):
        """Generate the reference files into the reference folder.

        Already existing files will be overwitten
        Args:
           fmanager: a file manager
        """
        for check_definition in self.check_definitions:
            for item in check_definition.items:
                logger.info("Generate reference file:", item.generate_file)
                if os.path.exists(item.generate_file):
                    logger.warning(f"{item.generate_file} already exists, overwriting")
                    os.remove(item.generate_file)

                fmanager.output(item.test_file, item.generate_file, provider_id="copy")

    def execute(self, fmanager: FileManager):
        """Do reference against reference checking.

        Args:
           fmanager: a file manager
        """
        self.prepare(fmanager.platform)
        force_deletion = self.create_summary

        for summary in self.summary_list:
            if os.path.exists(summary.fullpath):
                delete = force_deletion
                if not delete:
                    has_summary = summary.contains_summary_analysis()
                    if has_summary:
                        delete = not self.analyze_summary
                if delete:
                    summary.delete()

        self.create_summaries_with_header_if_empty()

        if self.generate:
            self.generate_references(fmanager)

        if self.check:
            self.check_references()

        self.append_results_to_summaries()

        if self.analyze_summary:
            self.analyze_summaries()

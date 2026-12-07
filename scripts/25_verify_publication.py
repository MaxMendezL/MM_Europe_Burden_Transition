#!/usr/bin/env python3
"""Compare a completed publication run with the frozen retained references.

Python 3.8+; standard library only. No downloads or package installation.
Each invocation writes a fresh verification attempt in the explicit run folder.
The original analysis record, analysis CSVs and reference CSVs are never edited.
"""
from __future__ import annotations

import argparse
import csv
from datetime import datetime, timezone
from decimal import Decimal, InvalidOperation
import hashlib
import io
import json
import math
from pathlib import Path
import platform
import sys
import tempfile


ROOT = Path(__file__).resolve().parents[1]
REFERENCE_MANIFEST_SHA256 = "1163b7288f87cee0d9768e0060a4fe78e0aa0d645fefeabc182e0d5926714a9f"
REFERENCE_DEFAULT = "data_reference/publication_reference_2026-12-06"
MISSING = frozenset(("", "NA", "NaN"))
MAX_EXAMPLES = 5


def utc_now():
    return datetime.now(timezone.utc).isoformat(timespec="seconds").replace("+00:00", "Z")


def digest(data, algorithm="sha256"):
    return hashlib.new(algorithm, data).hexdigest()


def relative_to_root(value, root):
    path = Path(value).expanduser()
    return (path if path.is_absolute() else root / path).resolve(strict=True)


def require(condition, message):
    if not condition:
        raise ValueError(message)


def safe_filename(value):
    return (isinstance(value, str) and bool(value) and value not in (".", "..")
            and "/" not in value and "\\" not in value and Path(value).name == value)


def read_csv_bytes(data, label):
    parsed = list(csv.reader(io.StringIO(data.decode("utf-8-sig"), newline=""), strict=True))
    require(bool(parsed), f"Empty CSV: {label}")
    headers = parsed[0]
    require(bool(headers) and all(x.strip() for x in headers), f"Blank CSV header: {label}")
    require(len(headers) == len(set(headers)), f"Duplicate CSV headers: {label}")
    require(all(len(row) == len(headers) for row in parsed[1:]), f"Ragged CSV rows: {label}")
    return headers, [dict(zip(headers, row)) for row in parsed[1:]]


def load_file(path, snapshots):
    require(path.is_file(), f"Required file missing: {path}")
    data = path.read_bytes()
    fingerprint = digest(data)
    key = str(path.resolve(strict=True))
    require(key not in snapshots or snapshots[key] == fingerprint,
            f"File changed while being read: {path}")
    snapshots[key] = fingerprint
    return data


def missing(value):
    return value.strip() in MISSING


def number(value):
    if missing(value):
        return None
    parsed = float(value)
    require(math.isfinite(parsed), f"Nonfinite numerical value: {value!r}")
    return parsed


def boolean(value):
    if missing(value):
        return None
    token = value.strip().upper()
    require(token in ("TRUE", "FALSE"), f"Invalid Boolean value: {value!r}")
    return token == "TRUE"


def row_index(rows, keys, numeric_keys, label):
    if not keys:
        require(len(rows) == 1, f"The unkeyed reference table must be a singleton: {label}")
        return {(): rows[0]}
    indexed = {}
    for row in rows:
        values = []
        for field in keys:
            value = row[field]
            require(not missing(value), f"Missing row key {field}: {label}")
            if field in numeric_keys:
                try:
                    value = Decimal(value.strip())
                except InvalidOperation as error:
                    raise ValueError(f"Invalid numerical key {field}: {label}") from error
                require(value.is_finite(), f"Nonfinite row key {field}: {label}")
            values.append(value)
        key = tuple(values)
        require(key not in indexed, f"Duplicate row key {key}: {label}")
        indexed[key] = row
    return indexed


def display_key(key, fields):
    return {field: str(value) for field, value in zip(fields, key)}


def compare_table(actual, reference, contract, rtol, atol):
    """Fixed schema, exact row keys/missingness, original asymmetric tolerance."""
    name = contract["file"]
    result = {"file": name, "status": "failed", "issues": [],
              "numeric_columns": [], "label_columns": [], "annotation_differences": []}
    try:
        a_headers, a_rows = actual
        b_headers, b_rows = reference
        result.update(actual_rows=len(a_rows), reference_rows=len(b_rows), keys=contract["keys"])
        require(b_headers == contract["columns"] and len(b_rows) == contract["rows"],
                "Reference shape differs from its frozen contract")
        absent = sorted(set(b_headers) - set(a_headers))
        require(not absent, "Missing reference columns: " + ", ".join(absent))
        result["additional_actual_columns"] = [c for c in a_headers if c not in b_headers]
        a = row_index(a_rows, contract["keys"], contract["numeric_key_columns"], name + " actual")
        b = row_index(b_rows, contract["keys"], contract["numeric_key_columns"], name + " reference")
        if a.keys() != b.keys():
            result["only_actual_keys"] = [display_key(k, contract["keys"]) for k in a if k not in b][:MAX_EXAMPLES]
            result["only_reference_keys"] = [display_key(k, contract["keys"]) for k in b if k not in a][:MAX_EXAMPLES]
            raise ValueError("Row keys or row counts differ")

        for column in contract["numeric_columns"]:
            check = {"column": column, "passed": True, "n_compared": 0,
                     "n_both_missing": 0, "n_mismatches": 0,
                     "maximum_absolute_difference": None, "examples": []}
            for key, reference_row in b.items():
                raw_actual, raw_reference = a[key][column], reference_row[column]
                reason = ""
                try:
                    av, bv = number(raw_actual), number(raw_reference)
                    if av is None or bv is None:
                        if av is None and bv is None:
                            check["n_both_missing"] += 1
                        else:
                            reason = "Missingness differs"
                    else:
                        difference = abs(av - bv)
                        check["n_compared"] += 1
                        previous = check["maximum_absolute_difference"]
                        if not math.isfinite(difference):
                            reason = "Numerical difference overflowed"
                        else:
                            check["maximum_absolute_difference"] = difference if previous is None else max(previous, difference)
                            # Match the original np.isclose(actual, reference) rule.
                            if column in contract["exact_numeric_columns"]:
                                if Decimal(raw_actual.strip()) != Decimal(raw_reference.strip()):
                                    reason = "Discrete count, year or group code differs"
                            elif difference > atol + rtol * abs(bv):
                                reason = "Outside numerical tolerance"
                except (ValueError, OverflowError) as error:
                    reason = str(error)
                if reason:
                    check["passed"] = False
                    check["n_mismatches"] += 1
                    if len(check["examples"]) < MAX_EXAMPLES:
                        check["examples"].append({"key": display_key(key, contract["keys"]),
                                                  "actual": raw_actual, "reference": raw_reference, "reason": reason})
            result["numeric_columns"].append(check)
            if not check["passed"]:
                result["issues"].append("Numerical values or missingness differ: " + column)

        for column in contract["boolean_columns"] + contract["text_columns"]:
            check = {"column": column, "passed": True, "n_compared": len(b),
                     "n_mismatches": 0, "examples": []}
            for key, reference_row in b.items():
                av, bv = a[key][column], reference_row[column]
                try:
                    if column in contract["boolean_columns"]:
                        equal = boolean(av) == boolean(bv)
                    else:
                        equal = (None if missing(av) else av) == (None if missing(bv) else bv)
                except ValueError:
                    equal = False
                if not equal:
                    check["passed"] = False
                    check["n_mismatches"] += 1
                    if len(check["examples"]) < MAX_EXAMPLES:
                        check["examples"].append({"key": display_key(key, contract["keys"]), "actual": av, "reference": bv})
            result["label_columns"].append(check)
            if not check["passed"]:
                result["issues"].append("Scientific label or flag differs: " + column)

        for column, explanation in contract["annotation_columns"].items():
            differences = [(key, a[key][column], row[column]) for key, row in b.items()
                           if (None if missing(a[key][column]) else a[key][column]) !=
                           (None if missing(row[column]) else row[column])]
            result["annotation_differences"].append({
                "column": column, "meaning": explanation, "n_differences": len(differences),
                "examples": [{"key": display_key(k, contract["keys"]), "actual": av, "reference": bv}
                             for k, av, bv in differences[:MAX_EXAMPLES]]})
        result["status"] = "passed" if not result["issues"] else "failed"
    except (ValueError, KeyError, TypeError) as error:
        result["issues"].append(str(error))
    return result


def write_report(report, attempt_dir):
    # The JSON report is the completion record, replaced only inside this attempt.
    temporary = attempt_dir / "verification_report.json.tmp"
    temporary.write_text(json.dumps(report, indent=2, ensure_ascii=False, allow_nan=False) + "\n", encoding="utf-8")
    temporary.replace(attempt_dir / "verification_report.json")


def verify(run_dir, reference_dir, root=ROOT):
    root = Path(root).resolve(strict=True)
    run_dir = relative_to_root(run_dir, root)
    outputs = (root / "outputs").resolve(strict=True)
    require(run_dir.is_dir() and outputs in run_dir.parents,
            "Select a completed run within this repository's outputs directory.")
    prefix = datetime.now(timezone.utc).strftime("verification-%Y%m%dT%H%M%SZ-")
    attempt_dir = Path(tempfile.mkdtemp(prefix=prefix, dir=str(run_dir)))
    report = {"schema_version": 1, "status": "running", "stage": "preflight",
              "started_utc": utc_now(), "finished_utc": None, "run_id": run_dir.name,
              "run_directory": str(run_dir), "attempt_directory": str(attempt_dir),
              "python_version": platform.python_version(), "python_executable": sys.executable,
              "platform": platform.platform(), "verifier": str(Path(__file__).resolve()),
              "relative_tolerance": 1e-7, "absolute_tolerance": 1e-8,
              "meaning": "Reproduction of retained numerical results and scientific labels. Not independent validation of upstream estimates or of every generated output.",
              "publication_rendering": "not_checked", "file_checks": [], "errors": []}
    snapshots = {}
    try:
        write_report(report, attempt_dir)
        script_data = load_file(Path(__file__), snapshots)
        report["verifier_sha256"] = digest(script_data)
        reference_dir = relative_to_root(reference_dir, root)
        require(reference_dir.is_dir(), "Reference directory is not a directory")
        report["reference_directory"] = str(reference_dir)
        manifest_data = load_file(reference_dir / "reference_manifest.json", snapshots)
        require(digest(manifest_data) == REFERENCE_MANIFEST_SHA256,
                "The reference manifest does not match the frozen publication reference package.")
        manifest = json.loads(manifest_data)
        require(manifest["schema_version"] == 1, "Unsupported reference manifest version")
        require(manifest["relative_tolerance"] == report["relative_tolerance"] and
                manifest["absolute_tolerance"] == report["absolute_tolerance"], "Unexpected reference tolerance")
        report["reference_id"] = manifest["reference_id"]
        report["reference_manifest_sha256"] = REFERENCE_MANIFEST_SHA256
        report["source_package_sha256"] = manifest["source_package_sha256"]
        contracts = manifest["files"]
        expected = manifest["expected_analysis_files"]
        require(len(contracts) == 35 and len({c["file"] for c in contracts}) == 35,
                "Expected 35 distinct retained-reference contracts")
        require(len(expected) == 46 and len(set(expected)) == 46 and all(safe_filename(n) for n in expected),
                "Expected 46 distinct analysis files in the frozen publication contract")
        require(all(safe_filename(c["file"]) and c["file"] in expected for c in contracts), "Invalid reference filenames")
        uncovered = sorted(set(expected) - {c["file"] for c in contracts})
        require(uncovered == manifest["files_without_retained_numerical_references"], "Inconsistent reference coverage")
        report["files_without_retained_numerical_references"] = uncovered

        status_data = load_file(run_dir / "run_status.csv", snapshots)
        headers, status_rows = read_csv_bytes(status_data, "run_status.csv")
        require(headers == ["field", "value"], "Unexpected run status columns")
        status = {r["field"]: r["value"] for r in status_rows}
        require(len(status) == len(status_rows), "Duplicate run status fields")
        require(status.get("run_id") == run_dir.name and status.get("mode") == "analysis" and
                status.get("status") == "analysis_completed" and status.get("stage") == "complete",
                "The selected run is not a completed full analysis")
        report["analysis_run_status"] = status
        load_file(run_dir / "run_manifest.rds", snapshots)

        report["stage"] = "analysis_integrity"
        require((run_dir / "analysis").resolve(strict=True).parent == run_dir,
                "The analysis directory must belong to the selected run")
        manifest_data = load_file(run_dir / "analysis" / "analysis_output_manifest.csv", snapshots)
        report["analysis_manifest_sha256"] = digest(manifest_data)
        headers, output_rows = read_csv_bytes(manifest_data, "analysis_output_manifest.csv")
        require(set(("file", "rows", "columns", "md5", "analysis_scope")) <= set(headers),
                "Analysis completion manifest columns are missing")
        require(len(output_rows) == len(expected) and {r["file"] for r in output_rows} == set(expected),
                "Analysis completion manifest does not identify exactly the 46 expected outputs")
        require(all(r["analysis_scope"] == "Complete publication analysis" for r in output_rows),
                "The analysis completion manifest contains a partial or unknown scope")
        actual_tables = {}
        report["analysis_integrity_checks"] = []
        for row in output_rows:
            name = row["file"]
            path = run_dir / "analysis" / name
            require(path.resolve(strict=True).parent == (run_dir / "analysis").resolve(strict=True),
                    "Analysis output resolves outside its analysis directory: " + name)
            data = load_file(path, snapshots)
            table = read_csv_bytes(data, name)
            passed = (digest(data, "md5") == row["md5"] and
                      len(table[0]) == int(row["columns"]) and len(table[1]) == int(row["rows"]))
            report["analysis_integrity_checks"].append({"file": name, "passed": passed,
                                                        "sha256": digest(data), "md5": digest(data, "md5")})
            actual_tables[name] = table
        require(all(c["passed"] for c in report["analysis_integrity_checks"]),
                "An analysis output no longer matches its completion manifest")

        metadata_headers, metadata_rows = actual_tables["analysis_run_metadata.csv"]
        require(metadata_headers == ["item", "value"], "Unexpected analysis metadata columns")
        metadata = {row["item"]: row["value"] for row in metadata_rows}
        require(len(metadata) == len(metadata_rows), "Duplicate analysis metadata items")
        require(metadata.get("clustered_models_executed") == "TRUE" and
                metadata.get("source_uncertainty_propagated") == "FALSE",
                "Analysis execution flags differ from the full publication contract")
        require(all(name in metadata and not missing(metadata[name]) for name in
                    ("R", "dplyr", "tidyr", "sandwich", "clubSandwich", "run_time_utc")),
                "Analysis software versions or run time are missing")
        report["analysis_execution_metadata"] = metadata

        report["stage"] = "reference_integrity"
        reference_tables = {}
        report["reference_integrity_checks"] = []
        for contract in contracts:
            name = contract["file"]
            data = load_file(reference_dir / name, snapshots)
            passed = digest(data) == contract["sha256"] and len(data) == contract["bytes"]
            report["reference_integrity_checks"].append({"file": name, "passed": passed, "sha256": digest(data)})
            reference_tables[name] = read_csv_bytes(data, name + " reference")
        require(all(c["passed"] for c in report["reference_integrity_checks"]),
                "A retained reference CSV does not match its original archived checksum")

        report["stage"] = "numerical_comparison"
        write_report(report, attempt_dir)
        for contract in contracts:
            name = contract["file"]
            report["file_checks"].append(compare_table(actual_tables[name], reference_tables[name], contract,
                                                      report["relative_tolerance"], report["absolute_tolerance"]))
        report["files_checked"] = len(report["file_checks"])
        report["files_passed"] = sum(c["status"] == "passed" for c in report["file_checks"])
        report["finite_numerical_values_compared"] = sum(x["n_compared"] for c in report["file_checks"] for x in c["numeric_columns"])
        report["paired_missing_numerical_values"] = sum(x["n_both_missing"] for c in report["file_checks"] for x in c["numeric_columns"])
        report["annotation_differences"] = sum(x["n_differences"] for c in report["file_checks"] for x in c["annotation_differences"])
        report["stage"] = "final_integrity_check"
        changed = [path for path, checksum in snapshots.items()
                   if not Path(path).is_file() or digest(Path(path).read_bytes()) != checksum]
        require(not changed, "Selected files changed during verification: " + ", ".join(changed))
        report["verified_file_sha256"] = snapshots
        report["status"] = "passed" if report["files_passed"] == len(contracts) else "failed"
        report["stage"] = "complete"
    except Exception as error:
        report["status"] = "failed"
        report["errors"].append(f"{type(error).__name__}: {error}")
    report["finished_utc"] = utc_now()
    write_report(report, attempt_dir)
    return report, attempt_dir / "verification_report.json"


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--run-dir", required=True, help="Explicit completed analysis run, relative to the repository root or absolute")
    parser.add_argument("--reference-dir", default=REFERENCE_DEFAULT,
                        help="Frozen reference directory, relative to the repository root or absolute")
    args = parser.parse_args(argv)
    try:
        result, report_path = verify(args.run_dir, args.reference_dir)
    except Exception as error:
        print(f"Verification could not complete: {error}", file=sys.stderr)
        return 1
    integrity = sum(c["passed"] for c in result.get("analysis_integrity_checks", []))
    print(f"Analysis output integrity: {integrity}/46 files passed.")
    print(f"Retained numerical references: {result.get('files_passed', 0)}/35 files passed.")
    if "finite_numerical_values_compared" in result:
        print(f"Finite numerical values compared: {result['finite_numerical_values_compared']}")
        print(f"Files without retained numerical references: {len(result['files_without_retained_numerical_references'])}")
        print(f"Explanatory annotation differences recorded separately: {result['annotation_differences']}")
    for check in result["file_checks"]:
        if check["status"] != "passed":
            print(check["file"] + ": " + "; ".join(check["issues"]))
    for error in result["errors"]:
        print(f"Failure at {result['stage']}: {error}")
    print(f"Verification status: {result['status']}")
    print(f"Report: {report_path}")
    return 0 if result["status"] == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())

#!/usr/bin/env python3
"""Verify the published three-decimal CEIV output without printing participant keys."""

import argparse
import csv
import re
import sys
from collections import Counter
from pathlib import Path
from typing import NamedTuple


ROOT = Path(__file__).resolve().parent
PAIRS = 652
KEY = re.compile(r"[0-9]{14}_[01]")
CEIV = re.compile(r"(?:0\.[0-9]{3}|1\.000)")
REQUIRED = {"group_wave_id", "CEIV", "attained_at_1", "upper_engine2", "flag"}


class Record(NamedTuple):
    ceiv: str
    attained: bool
    upper_engine2: str


def empty_or_na(value):
    return value.strip().upper() in {"", "NA"}


def read_output(path, label, errors):
    records = {}
    keys = set()
    with path.open(encoding="utf-8-sig", newline="") as stream:
        reader = csv.DictReader(stream, strict=True)
        fields = reader.fieldnames or []
        if len(set(fields)) != len(fields) or not REQUIRED.issubset(fields):
            errors[f"{label}: missing required or duplicate column names"] += 1
            return keys, records

        for row in reader:
            if None in row or any(value is None for value in row.values()):
                errors[f"{label}: rows with incorrect field count"] += 1
                continue
            key = row["group_wave_id"]
            if not KEY.fullmatch(key):
                errors[f"{label}: missing or malformed group-wave keys"] += 1
                continue
            if key in keys:
                errors[f"{label}: duplicate group-wave keys"] += 1
                continue
            keys.add(key)
            ceiv = row["CEIV"]
            attained = row["attained_at_1"].strip().upper()
            upper = row["upper_engine2"].strip().lower()
            if not CEIV.fullmatch(ceiv):
                errors[f"{label}: invalid CEIV or precision (expected 0.000 to 1.000)"] += 1
                continue
            if attained not in {"TRUE", "FALSE"}:
                errors[f"{label}: invalid or missing endpoint flags"] += 1
                continue
            if not empty_or_na(row["flag"]):
                errors[f"{label}: nonempty solver flags"] += 1
            # Some values below one round to 1.000. Preserve the solver's endpoint test.
            if attained == "TRUE":
                if ceiv != "1.000" or not empty_or_na(upper):
                    errors[f"{label}: inconsistent attained endpoint rows"] += 1
            elif upper != "unsat":
                errors[f"{label}: interior rows lacking an unsat upper check"] += 1
            records[key] = Record(ceiv, attained == "TRUE", "" if empty_or_na(upper) else upper)

    baseline = {key[:-2] for key in keys if key.endswith("_0")}
    endline = {key[:-2] for key in keys if key.endswith("_1")}
    if len(baseline) != PAIRS or len(endline) != PAIRS or baseline != endline:
        errors[f"{label}: expected the same {PAIRS} pairs in both waves"] += 1
    return keys, records


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--reference", type=Path, default=ROOT / "reference" / "ceiv_fresh_3dp.csv")
    parser.add_argument("--actual", type=Path, default=ROOT / "results" / "ceiv_fresh_3dp.csv")
    args = parser.parse_args()
    errors = Counter()
    inputs = []
    for label, path in (("reference", args.reference), ("actual", args.actual)):
        try:
            inputs.append(read_output(path, label, errors))
        except OSError as exc:
            print(f"FAIL: {label} file could not be read ({exc.strerror}).", file=sys.stderr)
            return 1
        except (UnicodeError, csv.Error):
            print(f"FAIL: {label} is not a valid UTF-8 CSV.", file=sys.stderr)
            return 1

    (reference_keys, reference), (actual_keys, actual) = inputs
    for message, count in (
        ("keys missing from actual", len(reference_keys - actual_keys)),
        ("extra keys in actual", len(actual_keys - reference_keys)),
    ):
        if count:
            errors[message] = count
    for key in reference.keys() & actual.keys():
        expected, observed = reference[key], actual[key]
        if expected.ceiv != observed.ceiv:
            errors["three-decimal CEIV mismatches"] += 1
        if expected.attained != observed.attained:
            errors["attained_at_1 mismatches"] += 1
        if expected.upper_engine2 != observed.upper_engine2:
            errors["upper_engine2 mismatches"] += 1
    if errors:
        for message, count in sorted(errors.items()):
            print(f"FAIL: {message} ({count})", file=sys.stderr)
        return 1
    exact = sum(row.attained for row in actual.values())
    rounded = sum(row.ceiv == "1.000" and not row.attained for row in actual.values())
    print(f"PASS: matched all {len(actual):,} group-wave keys and all three-decimal CEIV values.")
    print(f"Endpoint and solver checks match: {exact} attained one, {rounded} more round to 1.000.")
    return 0


if __name__ == "__main__":
    sys.exit(main())

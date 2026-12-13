"""Rebuild the five Stata inputs from the original RP project archive.

Optional provenance step. Run from the package directory with pandas 2.2.3:
    python3 provenance/prepare_inputs.py /path/to/RP_compress_20261202.zip /path/to/new_input

The output directory must be new. It will contain data/*.dta and provenance.csv.
The writer uses Stata format 118 and a fixed header timestamp to reproduce the
packaged bytes. The timestamp is metadata, independent of the choice records.
"""

import argparse
import csv
from datetime import datetime
from hashlib import sha256
from io import BytesIO
from pathlib import Path
from tempfile import TemporaryDirectory
from zipfile import ZipFile

import pandas as pd


ARCHIVE_DATA = "RP_final/CEI2/data/P-RP/Replication_Package/data"
MANIFEST = Path(__file__).resolve().parents[1] / "input" / "provenance.csv"
FIXED_TIMESTAMP = datetime(2026, 10, 10, 12, 49, 44)
RAW_COLUMNS = ["group_id", "id", "round_number", "coord_x", "coord_y", "intercept_x", "intercept_y"]
KEEP_COLUMNS = {
    "panel_group.dta": ["group_id", "post", "id_mover", "id_nonmover", "ccei_1", "ccei_2",
                        "ccei_g", "cei_g", "cei_g_untempered"],
    "panel_final.dta": ["group_id", "ccei_1_base", "ccei_2_base", "ccei_1_end", "ccei_2_end"],
    "panel_individual.dta": ["group_id", "post", "id", "partner_id", "ccei_i"],
    "base_raw.dta": RAW_COLUMNS,
    "end_raw.dta": RAW_COLUMNS,
}
MANIFEST_COLUMNS = ["dataset", "source_archive_member", "source_rows", "source_columns",
                    "included_rows", "included_columns", "source_sha256", "included_sha256"]


def prepare(archive_path: Path, destination: Path) -> None:
    if destination.exists() or destination.is_symlink():
        raise ValueError(f"Choose a new output directory. {destination} already exists.")
    destination.parent.mkdir(parents=True, exist_ok=True)
    with TemporaryDirectory(dir=destination.parent) as temp, ZipFile(archive_path) as archive:
        staged = Path(temp) / "input"
        data = staged / "data"
        data.mkdir(parents=True)
        rows = []
        group_source = f"{ARCHIVE_DATA}/panel_group.dta"
        groups = pd.read_stata(BytesIO(archive.read(group_source)), columns=["group_id"],
                               convert_categoricals=False)
        matched_ids = set(groups["group_id"])
        for name, columns in KEEP_COLUMNS.items():
            member = f"{ARCHIVE_DATA}/{name}"
            source_bytes = archive.read(member)
            original = pd.read_stata(BytesIO(source_bytes), convert_categoricals=False)
            source_rows, source_columns = original.shape
            if name in ("base_raw.dta", "end_raw.dta"):
                original = original.loc[original["group_id"].isin(matched_ids)]
            included = original.loc[:, columns].reset_index(drop=True)
            path = data / name
            included.to_stata(path, write_index=False, version=118, byteorder="little",
                              time_stamp=FIXED_TIMESTAMP)
            pd.testing.assert_frame_equal(included, pd.read_stata(path, convert_categoricals=False))
            rows.append([name, member, source_rows, source_columns, *included.shape,
                         sha256(source_bytes).hexdigest(), sha256(path.read_bytes()).hexdigest()])

        manifest = staged / "provenance.csv"
        with manifest.open("w", encoding="utf-8", newline="") as handle:
            writer = csv.writer(handle, lineterminator="\n")
            writer.writerow(MANIFEST_COLUMNS)
            writer.writerows(rows)
        if MANIFEST.is_file() and manifest.read_bytes() != MANIFEST.read_bytes():
            raise ValueError("The input hashes or dimensions differ from the packaged manifest. "
                             "Use the original archive and pandas 2.2.3 for matching DTA bytes.")
        staged.rename(destination)
    print(f"Wrote five datasets and their provenance to {destination}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("archive", type=Path)
    parser.add_argument("new_input", type=Path)
    args = parser.parse_args()
    try:
        prepare(args.archive, args.new_input)
    except (OSError, ValueError, KeyError) as error:
        parser.exit(1, f"{error}\n")

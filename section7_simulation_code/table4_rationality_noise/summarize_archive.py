"""Convert the supplied, previously estimated MLE joint table to noise units."""

import csv
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parent
SOURCE = ROOT / "reference" / "archived_joint_mle.tex"
OUTPUT = ROOT / "results" / "archived_joint_mle.csv"
ROWS = {
    "Higher CCEI$_i$": ("higher_ccei", 1),
    r"Higher $\hat r_i$": ("lower_noise", 1),
    "CCEI$_i-$CCEI$_j$": ("ccei_gap", 1),
    r"$\log(\hat r_i/\hat r_j)$, standardized": ("log_noise_ratio_std", -1),
    "$M_{ig}$": ("M_ccei", 1),
}
SPECS = ("class_fe", "class_fe_controls", "individual_fe_controls")


def main():
    lines = SOURCE.read_text().splitlines()
    results = []
    for i, line in enumerate(lines):
        cells = line.removesuffix(r"\\").split("&")
        label = cells[0].strip()
        if label not in ROWS:
            continue
        term, sign = ROWS[label]
        errors = lines[i + 1].removesuffix(r"\\").split("&")[1:]
        for col, (cell, error) in enumerate(zip(cells[1:], errors)):
            match = re.match(r"\s*([-+]?\d+\.\d+)(?:\$\^\{([^}]+)\}\$)?", cell)
            if match is None:
                continue
            se = re.search(r"\(([\d.]+)\)", error)
            results.append({
                "form": "indicator" if col < 3 else "continuous",
                "specification": SPECS[col % 3],
                "term": term,
                "estimate": sign * float(match[1]),
                "std_error": float(se[1]),
                "significance_original": match[2] or "",
                "n": 2560,
                "estimator": "MLE",
                "result_status": "archived_rounded_coefficients_not_refitted",
                "source": "reference/archived_joint_mle.tex",
            })
    assert len(results) == 18, f"Expected 18 nonempty cells, found {len(results)}"
    OUTPUT.parent.mkdir(exist_ok=True)
    with OUTPUT.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(results[0]))
        writer.writeheader()
        writer.writerows(results)
    print(f"Converted {len(results)} archived coefficients to {OUTPUT.name}.")


if __name__ == "__main__":
    main()

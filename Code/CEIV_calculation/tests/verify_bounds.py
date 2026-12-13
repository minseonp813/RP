"""Compare all archived full-precision estimates and certified endpoints by key."""
import csv
from decimal import Decimal
from pathlib import Path
import sys

FIELDS = ('CEIV_lower', 'CEIV_upper', 'CEIV')


def estimates(path):
    with Path(path).open(newline='', encoding='utf-8-sig') as handle:
        rows = list(csv.DictReader(handle))
    values = {row['group_wave_id']: tuple(Decimal(row[c]) for c in FIELDS) for row in rows}
    if len(rows) != 1304 or len(values) != 1304:
        raise ValueError('Expected exactly 1,304 distinct keys')
    return values


if __name__ == '__main__':
    reference, actual = [estimates(f) for f in sys.argv[1:]]
    if reference.keys() != actual.keys():
        sys.exit('The full-precision files have different keys')
    for i, field in enumerate(FIELDS):
        mismatches = sum(v[i] != actual[k][i] for k, v in reference.items())
        print(f'{field} full-precision mismatches: {mismatches} / {len(reference)}')
        if mismatches:
            sys.exit(1)

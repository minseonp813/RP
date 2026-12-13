"""Exercise the published-data verifier with deliberate errors and equivalent files."""
import csv
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]


def read_rows(name):
    with (ROOT / 'reference' / name).open(newline='', encoding='utf-8') as stream:
        reader = csv.DictReader(stream)
        return reader.fieldnames, list(reader)


def write_rows(path, fields, rows):
    with path.open('w', newline='', encoding='utf-8') as stream:
        writer = csv.DictWriter(stream, fieldnames=fields)
        writer.writeheader()
        writer.writerows(rows)


class ValidationTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.actual = Path(self.temp.name) / 'actual.csv'
        self.fields, self.rows = read_rows('ceiv_fresh_3dp.csv')

    def run_display_check(self, should_pass):
        write_rows(self.actual, self.fields, self.rows)
        result = subprocess.run([sys.executable, str(ROOT / 'verify.py'), '--actual', str(self.actual)],
                                capture_output=True, text=True)
        self.assertEqual(result.returncode == 0, should_pass, result.stderr)

    def test_runtime_order_and_empty_flag(self):
        self.rows.reverse()
        self.rows[0].update(seconds='123.45', flag='NA')
        self.run_display_check(True)

    def test_rounded_endpoint_flip(self):
        row = next(r for r in self.rows if r['CEIV'] == '1.000' and r['attained_at_1'] == 'FALSE')
        row.update(attained_at_1='TRUE', upper_engine2='NA')
        self.run_display_check(False)

    def test_missing_key(self):
        self.rows.pop()
        self.run_display_check(False)

    def test_duplicate_key(self):
        self.rows.append(dict(self.rows[0]))
        self.run_display_check(False)

    def test_changed_value_precision_or_solver_diagnostic(self):
        row = next(r for r in self.rows if r['CEIV'] != '1.000')
        changes = {'CEIV': [f"{float(row['CEIV']) + .001:.3f}", row['CEIV'] + '0'],
                   'upper_engine2': ['unknown'], 'flag': ['unresolved']}
        for field, values in changes.items():
            original = row[field]
            for value in values:
                with self.subTest(field=field, value=value):
                    row[field] = value
                    self.run_display_check(False)
            row[field] = original

    def test_subrounding_error_in_each_full_precision_field(self):
        fields, rows = read_rows('ceiv_fresh.csv')
        row = rows[0]
        for field in ('CEIV_lower', 'CEIV_upper', 'CEIV'):
            with self.subTest(field=field):
                original = row[field]
                row[field] = str(float(original) + 1e-9)
                write_rows(self.actual, fields, rows)
                result = subprocess.run([sys.executable, str(ROOT / 'tests' / 'verify_bounds.py'),
                                         str(ROOT / 'reference' / 'ceiv_fresh.csv'), str(self.actual)],
                                        capture_output=True)
                self.assertNotEqual(result.returncode, 0)
                row[field] = original


if __name__ == '__main__':
    unittest.main()

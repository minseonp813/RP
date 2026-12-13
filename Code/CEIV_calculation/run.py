#!/usr/bin/env python3
"""Recompute the October CEIV estimate and verify it before publishing CSVs."""
import argparse
import os
from pathlib import Path
import platform
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parent


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--workers', type=int, default=min(os.cpu_count() or 1, 8))
    parser.add_argument('--placebo', action='store_true', help='Compute all non-own same-wave donor CEIVs')
    parser.add_argument('--pilot', type=int, help='Compute only this many sampled donor cells (requires --placebo)')
    options = parser.parse_args()
    if options.workers < 1:
        parser.error('--workers must be positive')
    if options.pilot is not None and (not options.placebo or options.pilot < 1):
        parser.error('--pilot must be positive and used with --placebo')
    rscript = shutil.which('Rscript')
    if not rscript:
        parser.exit(1, 'Rscript is required. See README.md for setup.\n')
    env = os.environ.copy()
    if platform.system() == 'Darwin':
        r_info = subprocess.check_output([rscript, '--vanilla', '-e',
                                          'cat(R.version$arch, as.character(getRversion()))'], text=True)
        r_arch, r_version = r_info.split()
        bundled = ROOT / 'runtime' / 'macos-arm64'
        if r_arch in ('aarch64', 'arm64'):
            if (bundled / 'bin' / 'z3').is_file():
                env.setdefault('Z3_BINARY', str(bundled / 'bin' / 'z3'))
            if r_version.startswith('4.6.') and (bundled / 'R-library' / 'gmp' / 'libs' / 'gmp.so').is_file():
                env.setdefault('COLLECTIVE_R_LIB', str(bundled / 'R-library'))
    z3 = env.get('Z3_BINARY') or shutil.which('z3')
    if not z3 or not os.access(z3, os.X_OK):
        parser.exit(1, 'Set Z3_BINARY to an executable Z3 binary. See README.md.\n')
    env['Z3_BINARY'] = str(Path(z3).resolve())
    workers = 1 if os.name == 'nt' else options.workers
    result_dir = ROOT / 'results'
    if options.placebo:
        output = result_dir / 'placebo'
        if options.pilot:
            output /= f'pilot_{options.pilot}'
        output.mkdir(parents=True, exist_ok=True)
        with (output / '.run.lock').open('a') as lock:
            if os.name != 'nt':
                import fcntl
                try:
                    fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
                except BlockingIOError:
                    parser.exit(1, f'A placebo calculation is already running for {output}.\n')
            subprocess.run([rscript, '--vanilla', str(ROOT / 'programs' / 'placebo_ceiv.R'),
                            str(ROOT), str(output), str(workers), str(options.pilot or 0)],
                           env=env, check=True,
                           pass_fds=(lock.fileno(),) if os.name != 'nt' else ())
        print(f'Placebo outputs: {output}')
        return
    with tempfile.TemporaryDirectory(prefix='.ceiv-run-', dir=ROOT) as tmp:
        stage = Path(tmp)
        subprocess.run([rscript, '--vanilla', str(ROOT / 'programs' / 'replicate_3dp.R'),
                        str(ROOT), str(stage), str(workers)], env=env, check=True)
        verification = subprocess.run([sys.executable, str(ROOT / 'verify.py'), '--actual',
                                       str(stage / 'ceiv_fresh_3dp.csv')],
                                      capture_output=True, text=True)
        print(verification.stdout, end='')
        if verification.returncode:
            raise SystemExit(verification.stderr or 'Verification failed')
        precisions = subprocess.run([sys.executable, str(ROOT / 'tests' / 'verify_bounds.py'),
                                     str(ROOT / 'reference' / 'ceiv_fresh.csv'),
                                     str(stage / 'ceiv_fresh.csv')], capture_output=True, text=True)
        print(precisions.stdout, end='')
        if precisions.returncode:
            raise SystemExit(precisions.stderr or 'Full-precision verification failed')
        r_version = subprocess.check_output([rscript, '--version'], stderr=subprocess.STDOUT, text=True).strip()
        z3_version = subprocess.check_output([env['Z3_BINARY'], '-version'], text=True).strip()
        report = verification.stdout + precisions.stdout + f'\n{r_version}\n{z3_version}\nWorkers: {workers}\n'
        (stage / 'verification.txt').write_text(report, encoding='utf-8')
        # Only complete, verified outputs are published. Each replacement is atomic.
        result_dir.mkdir(exist_ok=True)
        for name in ('ceiv_fresh.csv', 'ceiv_fresh_3dp.csv', 'verification.txt'):
            os.replace(stage / name, result_dir / name)
    print(f'Verified outputs: {result_dir}')


if __name__ == '__main__':
    main()

"""Re-estimate and report the isolated zero-tremble sensitivity analysis."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parent
JOINT = ROOT / 'section7' / 'joint_estimation'

def run(name, command, extra_env=None):
    env = os.environ.copy()
    env.update({'PYTHONDONTWRITEBYTECODE': '1', 'OPENBLAS_NUM_THREADS': '1',
                'OMP_NUM_THREADS': '1', 'VECLIB_MAXIMUM_THREADS': '1',
                'MPLCONFIGDIR': str(ROOT / '.cache' / 'matplotlib'),
                'XDG_CACHE_HOME': str(ROOT / '.cache')})
    env.pop('SECTION7_RESULTS', None)
    env.update(extra_env or {})
    logs = ROOT / 'logs'
    logs.mkdir(exist_ok=True)
    logfile = logs / f'{name}.log'
    print(f'{name}: {logfile}', flush=True)
    with logfile.open('w') as stream:
        result = subprocess.run([sys.executable, *map(str, command)], cwd=ROOT,
                                env=env, stdout=stream, stderr=subprocess.STDOUT)
    if result.returncode:
        print('\n'.join(logfile.read_text().splitlines()[-30:]), flush=True)
        raise SystemExit(result.returncode)

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('stage', nargs='?', default='all',
                        choices=['all', 'preflight', 'estimate', 'polish', 'outputs', 'audit', 'compare'])
    parser.add_argument('--workers', type=int, default=8)
    parser.add_argument('--resume', action='store_true')
    args = parser.parse_args()
    manifest = json.loads((ROOT / 'source_manifest.json').read_text())
    start = manifest['additional_numerical_start']
    if hashlib.sha256((ROOT / start['path']).read_bytes()).hexdigest() != start['sha256']:
        raise ValueError('The frozen baseline joint starting estimates changed.')
    if args.stage in ('all', 'preflight'):
        run('baseline_table4_reproduction',
            [ROOT / 'section7/table_precision_distance.py', '--members',
             ROOT / 'baseline/results/member_estimates.csv'],
            {'SECTION7_RESULTS': str(ROOT / 'baseline/table4_reproduced')})
        import numpy as np
        import pandas as pd
        filename = 'estimation/table4_coefficients_joint.csv'
        old = pd.read_csv(ROOT / 'baseline/table4' / filename)
        new = pd.read_csv(ROOT / 'baseline/table4_reproduced' / filename)
        assert old[['x', 'col']].equals(new[['x', 'col']])
        assert np.allclose(old.select_dtypes('number'), new.select_dtypes('number'), atol=1e-9, rtol=1e-9)
        print('Baseline Table 4 reproduced.', flush=True)
    if args.stage in ('all', 'estimate'):
        command = [JOINT / 'estimate_joint.py', '--workers', args.workers]
        if args.resume:
            command.append('--resume')
        run('estimate_zero_tremble', command)
    if args.stage in ('all', 'polish'):
        run('postfit_polish', [ROOT / 'polish.py'])
    if args.stage in ('all', 'outputs'):
        run('table4_zero_tremble', [ROOT / 'section7/table_precision_distance.py'])
        run('figure8_zero_tremble', [JOINT / 'plot_alpha_alignment.py'])
        run('parameter_distributions_zero_tremble', [JOINT / 'table4/build_parameter_appendix.py'])
        run('precision_ccei_zero_tremble', [JOINT / 'plot_precision_ccei.py'])
    if args.stage in ('all', 'audit'):
        run('audit', [ROOT / 'audit.py'])
    if args.stage in ('all', 'compare'):
        run('comparison', [ROOT / 'compare.py'])

if __name__ == '__main__':
    main()

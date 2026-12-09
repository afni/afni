#!/usr/bin/env python3
"""Exact per-model measurement grids: Decimal/Fraction oracle and CLI contracts.

RSA_BIN selects the build under test. Optional argv[1] is a fresh work directory.
Only numpy is required; the existing audit helpers write synthetic NIfTI data.
"""
from decimal import Decimal, localcontext
from fractions import Fraction
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

import numpy as np
import oracle as o
from harness import BIN, read_rsa_table, run_3drsa, write_mask, write_model, write_patterns, write_timeseries


def main(work):
    """Exercise exact construction, inference and errors; save all check results."""
    work = Path(work).resolve()
    work.mkdir(parents=True, exist_ok=True)
    results = []
    rng = np.random.default_rng(12082026)
    ns, nt = 9, 29
    signals = rng.normal(size=(ns, nt)).astype(np.float32)
    for s in range(ns):
        write_timeseries(work / f's{s}.nii', np.repeat(signals[s, :, None], 2, axis=1))
    write_mask(work / 'mask.nii', 2)
    scores = ['1.0', '1.5', '5.3', '5.8', '2.6', '3.9', '4.1', '7.2', '9.5']
    base = ['-mode', 'IS-RSA', '-featuretype', 'mean', '-polort', -1,
            '-mask', 'mask.nii', '-dataTableFile', 'table.txt', '-neural_metric', 'corr',
            '-seed', 73, '-no_dset', '-quiet']

    def check(name, ok, **detail):
        results.append(dict(check=name, passed=bool(ok), **detail))
        if not ok:
            print('FAIL', name, detail)

    def table(values):
        (work / 'table.txt').write_text('Subj Score InputFile\n' + ''.join(
            f's{s} {v} s{s}.nii\n' for s, v in enumerate(values)))

    def run(args):
        return run_3drsa(args, str(work))

    def reject(name, args, message):
        proc = subprocess.run([BIN] + list(map(str, args)), cwd=work, text=True,
                              capture_output=True, env=dict(os.environ, OMP_NUM_THREADS='2'))
        check(name, proc.returncode != 0 and message in proc.stderr, error=proc.stderr[-400:])

    def exact_matrix(values, step, rule):
        # Membership and differences are independently computed with rationals.
        ticks = [Fraction(v)/Fraction(step) for v in values]
        assert all(t.denominator == 1 for t in ticks)
        ticks = [int(t) for t in ticks]
        diff = [[abs(a-b) for b in ticks] for a in ticks]
        span = max(ticks)-min(ticks)
        if rule == 'absdiff':
            return np.array([[float(Fraction(d)*Fraction(step)) for d in row]
                             for row in diff], dtype=np.float32)
        return np.array([[float(Fraction(span-d, span)) if span else 1. for d in row]
                         for row in diff], dtype=np.float32)

    table(scores)
    exact = exact_matrix(scores, '.1', 'absdiff')
    # Integer-unit reference has identical exact ties and ordering. The same
    # synchronized label draws must therefore produce identical rank-null p's.
    integer_model = np.array([[abs(int(Fraction(a)*10)-int(Fraction(b)*10))
                               for b in scores] for a in scores], dtype=float)
    write_model(work / 'integer.1D', integer_model)
    neural = o.simmat_pearson(signals.astype(float))
    for metric in ['spearman', 'rhoa', 'ktaua', 'ktaub', 'pearson']:
        prefix = 'metric_' + metric
        args = base + ['-metric', metric, '-nperm', 301,
                       '-model_step', 'grid', '0.1', '-model_step', 'near', '1e-1',
                       '-model', 'grid', 'Score:absdiff', '-model', 'near', 'Score:euclid',
                       '-model', 'legacy', 'Score:absdiff', '-model_mat', 'integer', 'integer.1D',
                       '-save_rdm', prefix, '-prefix', prefix]
        run(args)
        tab = read_rsa_table(work / f'{prefix}.rsa.1D')
        for rule, label in [('absdiff', 'grid'), ('euclid', 'near')]:
            expected = exact_matrix(scores, '.1', rule)
            saved = np.loadtxt(work / f'{prefix}_model_{label}.1D')
            check(prefix + '_' + rule + '_matrix', np.allclose(saved, expected, atol=6e-6))
            want = o.COMPARE[metric](neural, o.triu(expected))
            check(prefix + '_' + rule + '_statistic', abs(tab[label+'_r'][0]-want) < 2e-6)
        check(prefix + '_integer_permutation_reference', all(
            abs(tab['grid_'+c][0]-tab['integer_'+c][0]) < 2e-6 for c in ['r', 'p', 'pfwe']))
        if metric == 'spearman':
            default_args = base + ['-model', 'legacy', 'Score:absdiff', '-metric', metric,
                                  '-nperm', 301, '-prefix', 'default_only']
            run(default_args)
            default = read_rsa_table(work / 'default_only.rsa.1D')
            check('per_model_default_unchanged', all(
                tab['legacy_'+c][0] == default['legacy_'+c][0] for c in ['r', 'p', 'pfwe']))
            check('grid_restores_decimal_ties', abs(tab['grid_r'][0]-tab['legacy_r'][0]) > 1e-6)
            header = (work / f'{prefix}.rsa.1D').read_text()
            check('step_provenance', '# model_step grid: 0.1;' in header and '# model_step legacy:' not in header)

    # Large offsets must be subtracted before float conversion. Non-power-of-ten
    # steps, signs, equivalent spellings, and near-limit indices stress parsing.
    cases = [('.1', [10**16+i for i in range(ns)]),
             ('.03', [-13, -5, -1, 0, 1, 4, 5, 11, 13]),
             ('2.5e-7', [-4, -3, -1, 0, 1, 2, 3, 4, 7]),
             ('.123456789012345678901234567890123456789', list(range(ns))),
             ('1', [-(2**63), -(2**63)+1, -2, -1, 0, 1, 2, 2**63-2, 2**63-1]),
             ('1e-300', list(range(ns))),
             ('.1', [7]*ns)]
    for ci, (step, ticks) in enumerate(cases):
        with localcontext() as ctx:
            ctx.prec = 160
            values = [str(Decimal(t)*Decimal(step)) for t in ticks]
        table(values)
        for rule in ['absdiff', 'euclid']:
            if step == '1e-300' and rule == 'absdiff':
                continue  # This storage underflow is checked as an error below.
            prefix = f'case{ci}_{rule}'
            # 2026.12.8: all-tied rho-a is defined; Spearman is not.
            metric = 'rhoa' if len(set(ticks)) == 1 else 'spearman'
            run(base + ['-model', 'm', 'Score:'+rule, '-model_step', 'm', step,
                        '-metric', metric, '-nperm', 0, '-save_rdm', prefix, '-prefix', prefix])
            if metric == 'rhoa':
                reject(prefix + '_undefined_spearman', base + [
                    '-model', 'm', 'Score:'+rule, '-model_step', 'm', step,
                    '-metric', 'spearman', '-nperm', 0, '-prefix', prefix+'_rejected'],
                    'undefined RDM comparison')
            got = np.loadtxt(work / f'{prefix}_model_m.1D')
            check(prefix, np.allclose(got, exact_matrix(values, step, rule), rtol=6e-6, atol=1e-40))

    table(['+1.00e+0', '15e-1', '53E-1', '.58e1', '2.600', '39e-1', '4.1', '+7.2', '9.50'])
    run(base + ['-model', 'm', 'Score:absdiff', '-model_step', 'm', '10e-2',
                '-nperm', 0, '-save_rdm', 'spellings', '-prefix', 'spellings'])
    check('equivalent_decimal_spellings', np.allclose(np.loadtxt(work / 'spellings_model_m.1D'), exact, atol=6e-6))

    # Inline table scanning must recognize the new option after the table.
    inline = ['Subj', 'Score', 'InputFile']
    for s, v in enumerate(scores):
        inline += [f's{s}', v, f's{s}.nii']
    args = [x for x in base]
    idx = args.index('-dataTableFile'); del args[idx:idx+2]
    run(args + ['-model', 'm', 'Score:absdiff', '-nperm', 0, '-prefix', 'inline',
                '-dataTable'] + inline + ['-model_step', 'm', '.1'])
    check('inline_table_stop_option', '# model_step m: .1;' in (work / 'inline.rsa.1D').read_text())

    table(scores)
    normal = base + ['-model', 'm', 'Score:absdiff', '-nperm', 0, '-prefix', 'must_not_exist']
    for step in ['0', '-0', '-.1', 'nan', 'inf', '0x1p0', '.', '1e', '1e999', '1e-999']:
        reject('invalid_step_' + step, normal + ['-model_step', 'm', step], 'positive finite decimal')
    reject('unknown_label', normal + ['-model_step', 'other', '.1'], 'must name exactly one')
    reject('duplicate_step', normal + ['-model_step', 'm', '.1', '-model_step', 'm', '.1'], 'duplicate -model_step')
    reject('missing_step', normal + ['-model_step', 'm'], 'needs LABEL STEP')
    for rule in ['nn', 'annak', 'match', 'mahal']:
        reject('unsupported_rule_' + rule, base + ['-model', 'm', 'Score:'+rule,
               '-model_step', 'm', '.1', '-nperm', 0], 'scalar euclid or absdiff')
    reject('unsupported_profile', base + ['-model', 'm', 'Score,Score:euclid',
           '-model_step', 'm', '.1'], 'scalar euclid or absdiff')
    reject('matrix_label', base + ['-model_mat', 'm', 'integer.1D', '-model_step', 'm', '.1'], 'must name exactly one')
    reject('unsupported_loo', normal + ['-model_step', 'm', '.1', '-loo'], 'not supported with -loo')
    for value, step, message in [('5.81', '.1', 'off-grid'),
                                 ('0.100000000000000000000000000000000000001', '.1', 'off-grid'),
                                 ('9223372036854775808', '1', 'overflow'),
                                 ('-9223372036854775809', '1', 'overflow'),
                                 ('nan', '.1', 'finite decimal score'),
                                 ('inf', '.1', 'finite decimal score'),
                                 ('0x1p0', '.1', 'finite decimal score'),
                                 ('1e-300', '1e-300', 'float range'),
                                 ('1e300', '1e300', 'float range')]:
        values = ['0']*ns; values[4] = value; table(values)
        reject('invalid_value_' + value, normal + ['-model_step', 'm', step], message)
    check('invalid_grid_writes_no_results', not (work / 'must_not_exist.rsa.1D').exists())

    # Classic subject/condition ratings: shuffled rows must use the Cartesian
    # condition order and original per-subject text, not representative rows.
    nsclassic, nc, nv = 4, 6, 7
    write_mask(work / 'classic_mask.nii', nv)
    rows = []
    ratings = []
    for s in range(nsclassic):
        write_patterns(work / f'c{s}.nii', rng.normal(size=(nc, nv)))
        vals = [10+s, 15, 53-s, 58, 26+s, 39]
        ratings.append(vals)
        rows.extend((s, c) for c in range(nc))
    rng.shuffle(rows)
    common = ['-mode', 'RSA', '-condition_column', 'Cond', '-condition_order', 'c0,c1,c2,c3,c4,c5',
              '-mask', 'classic_mask.nii', '-dataTableFile', 'classic.txt', '-model', 'm', 'Rating:absdiff',
              '-neural_metric', 'euclid', '-metric', 'spearman', '-classic_null', 'conditions',
              '-nperm', 301, '-seed', 73, '-no_dset', '-quiet']
    for grid in [False, True]:
        (work / 'classic.txt').write_text('Subj Cond Rating InputFile\n' + ''.join(
            f's{s} c{c} {str(Decimal(ratings[s][c])/10) if grid else ratings[s][c]} c{s}.nii[{c}]\n'
            for s, c in rows))
        run(common + ['-prefix', f'classic_{grid}'] + (['-model_step', 'm', '.1'] if grid else []))
    a = read_rsa_table(work / 'classic_False.rsa.1D')
    b = read_rsa_table(work / 'classic_True.rsa.1D')
    check('classic_condition_order_and_permutations', all(a['m_'+c][0] == b['m_'+c][0] for c in ['r', 'p', 'pfwe']))
    original = (work / 'classic.txt').read_text()
    # Corrupt a non-representative condition; every rating must be validated.
    lines = original.splitlines(); fields = lines[-1].split(); fields[2] = '1.01'; lines[-1] = ' '.join(fields)
    (work / 'classic.txt').write_text('\n'.join(lines)+'\n')
    reject('classic_off_grid', common + ['-model_step', 'm', '.1', '-prefix', 'bad_classic'], 'off-grid')

    (work / 'results.json').write_text(json.dumps(results, indent=2)+'\n')
    passed = sum(r['passed'] for r in results)
    print(f'test7 exact measurement grid: {passed}/{len(results)} checks pass')
    return passed == len(results)


if __name__ == '__main__':
    work = sys.argv[1] if len(sys.argv) > 1 else tempfile.mkdtemp(prefix='rsa_grid_')
    sys.exit(0 if main(work) else 1)

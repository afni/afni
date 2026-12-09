#!/usr/bin/env python3
"""Regression checks for December 2026 audit fixes using synthetic float inputs.

Use RSA_BIN to select the executable. All outputs go under the supplied work
folder; choose a fresh folder because output collision checks are intentional.
"""
import json
import os
from pathlib import Path
import resource
import signal
import subprocess
import sys
import tempfile

import numpy as np
import oracle as o
from harness import (BIN, make_models, read_1d, read_rsa_table, run_3drsa,
                     write_mask, write_model, write_patterns, write_timeseries)


def main(work):
    """Run RSA_BIN checks, save JSON under work, and return whether all pass."""
    work = Path(work).resolve()
    work.mkdir(parents=True, exist_ok=True)
    results = []

    def check(name, ok, **values):
        results.append(dict(check=name, passed=bool(ok), **values))
        if not ok:
            print('  FAIL', name, values)

    def run(args):
        return run_3drsa(args, str(work))

    rng = np.random.default_rng(20261208)
    ns, nt = 9, 131
    series = rng.normal(size=(ns, nt)).astype(np.float32)
    scores = np.array([10, 15, 53, 58, 26, 39, 41, 72, 95])
    write_mask(work / 'mask.nii', 2)
    (work / 'table.txt').write_text('Subj Score InputFile\n' + ''.join(
        f's{s} {scores[s]} s{s}.nii\n' for s in range(ns)))
    base = ['-mode', 'IS-RSA', '-featuretype', 'mean', '-polort', -1,
            '-mask', 'mask.nii', '-dataTableFile', 'table.txt', '-model', 'm',
            'Score:absdiff', '-metric', 'spearman', '-no_dset', '-quiet', '-seed', 17]
    reference = {}
    for metric in ['cosine', 'euclid']:
        for label, scale, offset in [('unit', 1., 0.), ('tiny', 1e-30, 0.),
                                     ('large', 1e19, 0.), ('offset', 1., 20.)]:
            actual = ((series + offset) * scale).astype(np.float32)
            for s in range(ns):
                write_timeseries(work / f's{s}.nii', np.repeat(actual[s, :, None], 2, axis=1))
            prefix = f'{metric}_{label}'
            args = base + ['-neural_metric', metric, '-nperm', 101, '-null',
                           'timeshift', '-save_rdm', prefix, '-prefix', prefix]
            try:
                run(args)
                got = o.triu(read_1d(work / f'{prefix}_roi0001.1D'))
                expected = (o.simmat_cosine(actual.astype(float)) if metric == 'cosine'
                            else o.simmat_euclid(actual.astype(float)))
                # Saved 1D matrices print six significant digits.
                check(prefix + '_matrix', np.allclose(got, expected, rtol=6e-6, atol=1e-40))
                table = read_rsa_table(work / f'{prefix}.rsa.1D')
                stats = np.array([table['m_r'][0], table['m_p'][0], table['m_pfwe'][0]])
                if label == 'unit':
                    reference[metric] = stats
                elif label != 'offset':
                    check(prefix + '_timeshift_scale', np.allclose(stats, reference[metric], atol=2e-6))
            except (RuntimeError, OSError) as exc:
                check(prefix + '_runs', False, error=str(exc)[-350:])

    # True spacings must survive even when float values have a large offset.
    # The proposed 4*eps*max|x| merger would collapse 8,16,24,... here.
    exact = np.arange(ns, dtype=np.float32) * 8 + np.float32(1e8)
    (work / 'table.txt').write_text('Subj Score InputFile\n' + ''.join(
        f's{s} {exact[s]:.9g} s{s}.nii\n' for s in range(ns)))
    run(base + ['-neural_metric', 'corr', '-nperm', 0, '-save_rdm', 'spacing', '-prefix', 'spacing'])
    got = read_1d(work / 'spacing_model_m.1D')
    check('preserve_real_score_spacing', np.array_equal(got, np.abs(exact[:, None]-exact)))
    (work / 'table.txt').write_text('Subj Score InputFile\n' + ''.join(
        f's{s} {scores[s]} s{s}.nii\n' for s in range(ns)))
    run(base + ['-neural_metric', 'corr', '-nperm', 0, '-save_rdm', 'integer', '-prefix', 'integer'])
    got = read_1d(work / 'integer_model_m.1D')
    check('integer_measurement_grid_ties', np.array_equal(got, np.abs(scores[:, None]-scores)))

    # Decimal scores retain the float-input contract; demonstrate why automatic
    # near-tie merging is not a safe replacement for declared measurement units.
    decimal = (scores / 10.).astype(np.float32)
    (work / 'table.txt').write_text('Subj Score InputFile\n' + ''.join(
        f's{s} {decimal[s]:.9g} s{s}.nii\n' for s in range(ns)))
    run(base + ['-neural_metric', 'corr', '-nperm', 0, '-prefix', 'decimal'])
    neural = o.simmat_pearson(actual.astype(float))
    float_diffs = o.triu(np.abs(decimal[:, None] - decimal))
    want = o.COMPARE['spearman'](neural, float_diffs)
    got = read_rsa_table(work / 'decimal.rsa.1D')['m_r'][0]
    check('decimal_float_input_contract', abs(got-want) < 2e-6)
    integer_fit = read_rsa_table(work / 'integer.rsa.1D')['m_r'][0]
    check('decimal_tie_split_reproduced', abs(got-integer_fit) > 1e-6,
          decimal_r=float(got), integer_r=float(integer_fit))

    # Exercise table collisions, matrix collisions, explicit overwrite and I/O
    # failure with fresh prefixes so no stale table can masquerade as a result.
    io_args = base + ['-neural_metric', 'corr', '-nperm', 0, '-save_rdm', 'io', '-prefix', 'io']
    run(io_args)
    path = work / 'io.rsa.1D'
    path.write_text('sentinel: previous table\n')
    def failed(args, deconflict='NO'):
        env = dict(os.environ, AFNI_DECONFLICT=deconflict, OMP_NUM_THREADS='2')
        return subprocess.run([BIN] + list(map(str, args)), cwd=work, env=env,
                              capture_output=True, text=True).returncode != 0

    check('existing_table_refused', failed(io_args))
    check('existing_table_preserved', path.read_text() == 'sentinel: previous table\n')
    check('table_requires_explicit_overwrite', failed(io_args, deconflict='YES'))
    check('existing_matrix_refused', failed(io_args[:-1] + ['new_table']))
    check('failed_save_emits_no_table', not (work / 'new_table.rsa.1D').exists())
    run(['-overwrite'] + io_args)
    check('explicit_overwrite_succeeds', path.read_text().startswith('# 3dRSA output'))
    bad_args = base + ['-neural_metric', 'corr', '-nperm', 0,
                       '-save_rdm', 'absent/directory/file', '-prefix', 'bad_io']
    check('save_io_failure_is_fatal', failed(bad_args))

    def limit_output_size():
        # Force buffered writes/close to fail without relying on /dev/full
        # (which is not available on macOS) or exhausting filesystem space.
        signal.signal(signal.SIGXFSZ, signal.SIG_IGN)
        resource.setrlimit(resource.RLIMIT_FSIZE, (64, 64))

    for save in [False, True]:
        args = base + ['-neural_metric', 'corr', '-nperm', 0,
                       '-prefix', f'limited_{save}']
        if save:
            args += ['-save_rdm', 'limited_matrix']
        result = subprocess.run([BIN] + list(map(str, args)), cwd=work,
                                capture_output=True, text=True,
                                preexec_fn=limit_output_size)
        message = 'failed to save matrix' if save else 'failed to write table'
        check(f'buffered_write_failure_{save}', result.returncode != 0 and message in result.stderr)

    # Untied rank sums/differences are Pearson-orthogonal; asymmetric tie
    # groups break the reflection argument in the original help text.
    for label, ranks in [('untied', np.arange(12)),
                         ('tied', np.repeat(np.arange(5), [2, 3, 1, 2, 4]))]:
        for ss in range(12):
            write_timeseries(work / f's{ss}.nii', np.repeat(series[ss % 9, :, None], 2, axis=1))
        (work / 'table.txt').write_text('Subj Score InputFile\n' + ''.join(
            f's{ss} {ranks[ss]} s{ss}.nii\n' for ss in range(12)))
        run(base + ['-neural_metric', 'corr', '-nperm', 0, '-model', 'ak', 'Score:annak',
                    '-model', 'nn', 'Score:nn', '-save_rdm', label, '-prefix', label])
        ak = o.triu(read_1d(work / f'{label}_model_ak.1D'))
        nn = o.triu(read_1d(work / f'{label}_model_nn.1D'))
        correlation = float(np.corrcoef(ak, nn)[0, 1])
        check(label + '_model_orthogonality', abs(correlation) < 1e-5 if label == 'untied'
              else 0.09 < correlation < 0.10, correlation=correlation)

    # Classic CV must not depend on target RDM units.
    nc, nv, ns = 8, 24, 6
    pats = rng.normal(size=(ns, nc, nv)).astype(np.float32)
    write_mask(work / 'classic_mask.nii', nv)
    (work / 'classic.txt').write_text('Subj InputFile\n' + ''.join(
        f's{s} c{s}.nii\n' for s in range(ns)))
    for name, (tri, _) in make_models(rng, nc).items():
        write_model(work / f'{name}.1D', tri)
    classic = ['-mode', 'RSA', '-mask', 'classic_mask.nii', '-dataTableFile', 'classic.txt',
               '-neural_metric', 'euclid', '-metric', 'pearson', '-model_mat', 'cont', 'cont.1D',
               '-model_mat', 'cat', 'cat.1D', '-model_fit', 'mix=cont,cat', '-fit_ridge', 0,
               '-nperm', 0, '-no_dset', '-quiet']
    fit_reference = None
    for i, scale in enumerate([1., 1e-11, 1e-13, 1e-20]):
        for s in range(ns):
            write_patterns(work / f'c{s}.nii', pats[s]*scale)
        prefix = f'fit{i}'
        run(classic + ['-prefix', prefix])
        tab = read_rsa_table(work / f'{prefix}.rsa.1D')
        vals = np.array([v[0] for k, v in tab.items() if k.startswith('mix_')])
        if fit_reference is None:
            fit_reference = vals
        else:
            check(prefix + '_cv_scale', np.allclose(vals, fit_reference, atol=2e-6))
    for s in range(ns):
        write_patterns(work / f'c{s}.nii', np.zeros_like(pats[s]))
    check('constant_neural_rdm_rejected', failed(classic + ['-prefix', 'constant']))

    # Perfect identical subjects hit the documented Fisher clipping convention.
    for s in range(ns):
        write_patterns(work / f'c{s}.nii', pats[0])
    write_model(work / 'perfect.1D', o.simmat_euclid(pats[0].astype(float)))
    run(['-mode', 'RSA', '-mask', 'classic_mask.nii', '-dataTableFile', 'classic.txt',
         '-neural_metric', 'euclid', '-metric', 'spearman', '-model_mat', 'perfect',
         'perfect.1D', '-noise_ceiling', '-nperm', 0, '-no_dset', '-quiet', '-prefix', 'perfect'])
    tab = read_rsa_table(work / 'perfect.rsa.1D')
    check('perfect_fit_fisher_clip', all(abs(tab[c][0]-np.tanh(4.)) < 1e-6
                                       for c in ['perfect_r', 'nc_low', 'nc_high']))
    check('perfect_constant_subject_p', tab['perfect_p'][0] == 0.)

    # Dot-masked RDMs used to bypass the ordinary matrix overwrite policy.
    masked = o.squareform(o.simmat_euclid(pats[0].astype(float)))
    masked[0, 1] = masked[1, 0] = np.nan
    (work / 'partial.1D').write_text('\n'.join(' '.join(
        '.' if np.isnan(v) else f'{v:.9g}' for v in row) for row in masked) + '\n')
    partial_args = ['-mode', 'RSA', '-mask', 'classic_mask.nii', '-dataTableFile', 'classic.txt',
                    '-model_mat', 'partial', 'partial.1D', '-nperm', 0, '-no_dset', '-quiet',
                    '-save_rdm', 'partial_saved', '-prefix', 'partial_result']
    run(partial_args)
    check('masked_matrix_refused', failed(partial_args[:-1] + ['partial_second']))
    run(['-overwrite'] + partial_args)
    check('masked_matrix_overwrite_preserves_dots', '.' in (work / 'partial_saved_model_partial.1D').read_text().split())
    # 2026.12.8: reject undefined observed data and unidentifiable coefficients,
    # with diagnostics that distinguish these cases from incidental failures.
    def reject_with(name, args, message):
        proc = subprocess.run([BIN] + list(map(str, args)), cwd=work,
                              capture_output=True, text=True,
                              env=dict(os.environ, OMP_NUM_THREADS='2'))
        messages = [message] if isinstance(message, str) else message
        check(name, proc.returncode != 0 and all(m in proc.stderr for m in messages),
              error=proc.stderr[-500:])

    (work / 'table.txt').write_text('Subj Score InputFile\n' + ''.join(
        f's{s} {scores[s]} s{s}.nii\n' for s in range(len(scores))))
    for s, ts in enumerate(series):
        write_timeseries(work / f's{s}.nii', np.repeat(ts[:, None], 2, axis=1))
    for metric in ['pearson', 'spearman']:
        reject_with('collinear_joint_'+metric, base + [
            '-neural_metric', 'corr', '-metric', metric, '-model', 'e', 'Score:euclid',
            '-model_joint', '-nperm', 19, '-prefix', 'bad_joint_'+metric],
            'numerically dependent design')
        reject_with('collinear_nuisance_'+metric, base + [
            '-neural_metric', 'corr', '-metric', metric, '-ortvec', 'Score',
            '-nperm', 19, '-prefix', 'bad_ort_'+metric], 'Score_diff')
    # 2026.12.8: reject redundant commonality models before any null or CI.
    for metric in ['pearson', 'spearman']:
        for nmodel in [2, 3]:
            extra = ['-model', 'n', 'Score:nn'] if nmodel == 3 else []
            reject_with(f'collinear_commonality{nmodel}_{metric}', base + [
                '-neural_metric', 'corr', '-metric', metric, '-model', 'e', 'Score:euclid',
                '-model_commonality', 'm,e,n' if nmodel == 3 else 'm,e',
                '-nperm', 19, '-prefix', f'bad_commonality{nmodel}_{metric}'] + extra,
                ['commonality model: m', 'commonality model: e', 'numerically dependent',
                 'ROI/searchlight 1'])
    for constant in [0., .3]:
        write_timeseries(work / 's0.nii', np.full((series.shape[1], 2), constant, np.float32))
        reject_with('constant_subject_'+str(constant), base + [
            '-neural_metric', 'corr', '-nperm', 19, '-prefix', 'bad_subject_'+str(constant)],
            ['undefined feature similarity', "subject 1 ('s0')", 'ROI 1'])
    reject_with('searchlight_subject_diagnostic', base + [
        '-neural_metric', 'corr', '-searchlight', 2, '-nperm', 19,
        '-prefix', 'bad_searchlight'],
        ["subject 1 ('s0')", 'searchlight center voxel/node'])
    reject_with('censored_constant_subject', base + [
        '-neural_metric', 'corr', '-zcensor', '-nperm', 19, '-prefix', 'bad_censored'],
        'constant series')

    (work / 'results.json').write_text(json.dumps(results, indent=2) + '\n')
    passed = sum(r['passed'] for r in results)
    print(f'test6 precision/outputs: {passed}/{len(results)} checks pass')
    return passed == len(results)


if __name__ == '__main__':
    work = sys.argv[1] if len(sys.argv) > 1 else tempfile.mkdtemp(prefix='rsa_precision_')
    sys.exit(0 if main(work) else 1)

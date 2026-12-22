#!/usr/bin/env python3
"""Regression checks for December 2026 audit fixes using synthetic float inputs.

Use RSA_BIN to select the executable. All outputs go under the supplied work
folder; choose a fresh folder because output collision checks are intentional.
"""
from itertools import permutations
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
from niftiio import write_nifti
from harness import (BIN, make_models, read_1d, read_rsa_table, run_3drsa,
                     write_mask, write_model, write_patterns, write_timeseries)


def audit_isrsa_fixture(work, series):
    """2026.12.09: Give an atlas and a searchlight identical neighboring voxel series."""
    work.mkdir(exist_ok=True)
    write_mask(work / 'mask.nii', 2)
    rows = ['Subj InputFile']
    for subject, ts in enumerate(series):
        name = f's{subject}.nii'
        write_timeseries(work / name, np.repeat(ts[:, None], 2, axis=1))
        rows.append(f's{subject} {name}')
    (work / 'table.txt').write_text('\n'.join(rows) + '\n')
    return ['-mode', 'IS-RSA', '-featuretype', 'mean', '-polort', -1,
            '-mask', 'mask.nii', '-dataTableFile', 'table.txt', '-neural_metric', 'corr',
            '-metric', 'pearson', '-no_dset', '-seed', 711]


def check_mantel_counts(work, check):
    """2026.12.09: Check inclusive local/FWE counts over the complete six-item group."""
    tri = np.triu_indices(6, 1)
    order = np.array(list(permutations(range(6))))
    distance = np.abs(np.subtract.outer(np.arange(6), np.arange(6)))
    group = np.arange(6) // 3
    match = np.equal.outer(group, group)
    other_group = [1, 1, 0, 1, 0, 0]
    other = np.equal.outer(other_group, other_group)
    cases = [('scale', np.random.default_rng(97103).normal(size=(6, 16)), distance),
             ('ties', np.random.default_rng(611).normal(size=(6, 24, 16))[:, 9], match)]
    for name, series, model in cases:
        folder = work / name
        series = series.astype(np.float32)
        args = audit_isrsa_fixture(folder, series)
        neural = np.corrcoef(series)[tri].astype(np.float32).astype(float)
        # Relabeling leaves the model mean and norm invariant. For these integer
        # models and 15 float dyads, the scaled covariance numerator is exact in double.
        relabeled = model[order[:, tri[0]], order[:, tri[1]]].astype(float)
        numer = np.abs(15 * (relabeled @ neural) - relabeled.sum(axis=1) * neural.sum())
        count = np.count_nonzero(numer >= numer[0])
        check(name + '_audit_count', count == (398 if name == 'scale' else 360))
        for scale in ([1., 1e-28, 1e28] if name == 'scale' else [1.]):
            np.savetxt(folder / 'm.1D', (scale * model).astype(np.float32), fmt='%.9g')
            opts = args + ['-model_mat', 'm', 'm.1D', '-nperm', 720]
            counts = {'m': count}
            if name == 'ties':
                write_model(folder / 'other.1D', other)
                opts += ['-model_mat', 'other', 'other.1D', '-model_contrast', 'm-other',
                         '-contrast_hypothesis', 'alignment']
                # Both balanced match models also have the same norm as each other.
                diff = model.astype(int) - other.astype(int)
                delta = np.abs(diff[order[:, tri[0]], order[:, tri[1]]] @ neural)
                counts['m-other'] = np.count_nonzero(delta >= delta[0])
                check('ties_contrast_audit_count', counts['m-other'] == 80)
            for domain, spatial in [('atlas', []), ('cache', ['-searchlight', 'SPHERE(2.01)'])]:
                prefix = f'{name}_{scale}_{domain}'
                log = run_3drsa(opts + spatial + ['-prefix', prefix], str(folder))
                if domain == 'cache':
                    check(prefix + '_uses_cache', f'cached {len(counts)} fixed model' in log)
                table = read_rsa_table(folder / (prefix + '.rsa.1D'))
                observed = np.corrcoef(neural, (scale * model).astype(np.float32)[tri])[0, 1]
                check(prefix + '_observed', np.allclose(table['m_r'], observed, atol=5e-7, rtol=0))
                for label, expected in counts.items():
                    for suffix in ('p', 'pfwe'):
                        values = table[f'{label}_{suffix}']
                        # Text output has six significant digits, much finer than one slot.
                        check(f'{prefix}_{label}_{suffix}',
                              np.allclose(values, expected / 720, atol=5e-7, rtol=0),
                              count=int(expected), actual=values.tolist())


def check_skip_undefined(work, check):
    """2026.12.12: Check the tested domain and spatial null using independent single-voxel spheres."""
    work.mkdir(exist_ok=True)
    rng = np.random.default_rng(1212)
    full = np.ones((4, 1, 1), np.int16)
    write_nifti(work / 'full.nii', full)
    rows = ['Subj Run Score InputFile']
    for subject in range(6):
        for run in range(2):
            ts = rng.normal(size=(12, 4))
            if subject == 0:
                ts[:, 0] = 0              # Constant in both runs and after concatenation.
                ts[:, 1] = run             # Constant per run, different across runs.
            name = f's{subject}_r{run}.nii'
            write_timeseries(work / name, ts)
            rows.append(f's{subject} {run} {subject} {name}')
    (work / 'runs.txt').write_text('\n'.join(rows) + '\n')
    for mode, norm, first in [('concatenate', 'none', 1), ('concatenate', 'zscore', 2),
                               ('separate', 'none', 2), ('mean', 'none', 2)]:
        # 2026.12.12: At this radius the reference mask changes only the tested centers.
        mask = full.copy()
        mask[:first] = 0
        write_nifti(work / 'reference.nii', mask)
        args = ['-dataTableFile', 'runs.txt', '-run_column', 'Run', '-run_analysis', mode,
                '-run_normalize', norm, '-model', 'm', 'Score:nn', '-searchlight', 1,
                '-seed', 1212, '-nperm', 120]
        name = mode + '_' + norm
        def result(maskname, suffix, extra):
            prefix = name + suffix
            log = run_3drsa(args + ['-mask', maskname, '-prefix', prefix] + extra, str(work))
            lines = (work / (prefix + '.rsa.1D')).read_text().splitlines()
            return [line for line in lines if line and not line.startswith('#')], log
        expected, _ = result('reference.nii', '_ref', [])
        # 2026.12.12: The scan denominator includes excluded centers in every display mode.
        display = {('concatenate', 'none'): 'line', ('concatenate', 'zscore'): 'bar',
                   ('separate', 'none'): 'off', ('mean', 'none'): 'quiet'}[mode, norm]
        opts = ['-quiet'] if display == 'quiet' else ['-progress', display]
        got, log = result('full.nii', '_auto', ['-skip_undefined'] + opts)
        label = '[3/5] Checking searchlight centers for constant time courses'
        reports = [line for line in log.splitlines() if label in line]
        if display in ('bar', 'line'):
            check(name + '_progress', bool(reports) and '0/4' in reports[0] and
                  '4/4' in reports[-1] and '100.0%' in reports[-1])
        else:
            check(name + '_progress_suppressed', not reports)
        check(name + '_valid_rows_and_spatial_corrections', got == expected and bool(got))
        # 2026.12.12: AFNI writes this 4 x 1 x 1 bucket as a text dataset.
        tested = read_1d(work / (name + '_auto.1D'))[:, -1]
        check(name + '_tested_center_map', np.array_equal(tested, mask.ravel()))

    # 2026.12.12: A skipped center can still contribute signal to a valid
    # neighbor. Center 0 cancels for subject 0, but center 1 uses all three voxels.
    write_mask(work / 'overlap.nii', 3)
    rows = ['Subj Score InputFile']
    for subject in range(6):
        ts = rng.normal(size=(17, 3))
        if subject == 0:
            ts[:, 1] = -ts[:, 0]
        name = f'overlap{subject}.nii'
        write_timeseries(work / name, ts)
        rows.append(f's{subject} {subject} {name}')
    (work / 'overlap.txt').write_text('\n'.join(rows) + '\n')
    args = ['-mask', 'overlap.nii', '-dataTableFile', 'overlap.txt',
            '-model', 'm', 'Score:nn', '-neural_metric', 'scorr', '-seed', 1212,
            '-nperm', 120, '-no_dset']
    run_3drsa(args + ['-searchlight', 2, '-skip_undefined', '-prefix', 'overlap_sl'], str(work))
    run_3drsa(args + ['-prefix', 'overlap_roi'], str(work))
    sl = read_rsa_table(work / 'overlap_sl.rsa.1D')
    roi = read_rsa_table(work / 'overlap_roi.rsa.1D')
    check('skip_keeps_neighbor_geometry', np.array_equal(sl['ROI'], [1, 2]) and
          all(sl[field][0] == roi[field][0] for field in ['m_r', 'm_p']))


def check_packed_searchlights(work, check):
    """2026.12.12: Padding outside the mask switches storage without changing any analyzed data."""
    reference = {}
    for width in (8, 120):
        folder = work / str(width)
        folder.mkdir(parents=True)
        rng = np.random.default_rng(1212)
        mask = np.zeros((width, 1, 1), np.int16)
        mask[[1, 2, 4, 5, 6]] = 1
        write_nifti(folder / 'mask.nii', mask)
        mask[:] = 0
        mask[[0, 7]] = 1
        write_nifti(folder / 'seed.nii', mask)
        runs = ['Subj Run Score InputFile']
        single = ['Subj Score Modality InputFile']
        # 2026.12.12: Unequal run lengths and non-unit scale factors exercise
        # brick offsets and the native conversion to float32.
        for subj in range(6):
            for run, nt in enumerate([19, 13]):
                data = np.zeros((width, 1, 1, nt), np.int16)
                data[:8, 0, 0] = rng.integers(-500, 500, size=(8, nt))
                data[:8, 0, 0, 1] = 0  # all-zero frame for the -zcensor comparison
                name = f's{subj}_r{run}.nii'
                path = folder / name
                write_nifti(path, data)
                with path.open('r+b') as f:
                    f.seek(112)  # NIfTI scl_slope, varying by subject and run
                    f.write(np.array([0.31 + 0.05 * (subj + run)], dtype='<f4').tobytes())
                runs.append(f's{subj} {run} {subj} {name}')
            single.append(f's{subj} {subj} s{subj}_r1.nii s{subj}_r0.nii')
        (folder / 'runs.txt').write_text('\n'.join(runs) + '\n')
        (folder / 'single.txt').write_text('\n'.join(single) + '\n')
        score = ['-model', 'm', 'Score:nn']
        modes = {
            'runs': ['-run_column', 'Run', '-run_analysis', 'separate', '-skip_undefined',
                     '-polort', 1, '-dataTableFile', 'runs.txt'] + score,
            'censor': ['-zcensor', '-dataTableFile', 'single.txt'] + score,
            'seed': ['-seed_mask', 'seed.nii', '-dataTableFile', 'single.txt'],
            'model': ['-model_dset', 'other', 'Modality', '-dataTableFile', 'single.txt'] + score,
        }
        for name, opts in modes.items():
            log = run_3drsa(['-mask', 'mask.nii', '-searchlight', 2, '-seed', 42,
                             '-nperm', 31, '-prefix', name] + opts, str(folder))
            packed = 'continuous searchlight data held as exact float32' in log
            check(f'{name}_automatic_storage_{width}', packed == (width == 120))
            # 2026.12.12: Only the packed path combines the validation and I/O stages.
            check(f'{name}_validation_stage_{width}',
                  ('Loading and validating packed searchlight data' in log) == packed and
                  ('Data validation:' in log) != packed)
            lines = (folder / (name + '.rsa.1D')).read_text().splitlines()
            rows = [line for line in lines if line and not line.startswith('#')]
            maps = read_1d(folder / (name + '.1D'))
            if width == 8:
                reference[name] = (rows, maps)
            else:
                refrows, refmaps = reference[name]
                check(name + '_packed_table_and_maps', rows == refrows and
                      np.array_equal(maps[:8], refmaps) and not maps[8:].any())

        # 2026.12.12: Finite stored values overflow only after applying the NIfTI
        # scale. Report the first affected original voxel, even for a seed-only
        # voxel or a different modality. Values outside the domain are irrelevant.
        cases = [('runs', 1, 5, 'neural', 'Subj s2, Run 1'),
                 ('seed', 0, 7, 'seed neural', 's2'),
                 ('model', 1, 4, 'model dataset', 's2')]
        if width == 120:
            cases.append(('runs', 1, 119, None, None))
        for mode, run, voxel, role, owner in cases:
            path = folder / f's2_r{run}.nii'
            original = path.read_bytes()
            nt = 13 if run == 1 else 19
            data = rng.normal(size=(width, 1, 1, nt)).astype(np.float32)
            data[voxel, 0, 0, 2] = np.finfo(np.float32).max
            if role:
                data[voxel, 0, 0, 3] = np.finfo(np.float32).max
            prefix = f'validation_{mode}_{voxel}'
            try:
                write_nifti(path, data)
                with path.open('r+b') as f:
                    f.seek(112)
                    f.write(np.array([2], dtype='<f4').tobytes())
                args = ['-mask', 'mask.nii', '-searchlight', 2, '-seed', 42,
                        '-nperm', 31, '-prefix', prefix] + modes[mode]
                res = subprocess.run([BIN, *map(str, args)], cwd=folder, capture_output=True,
                                     text=True, env=dict(os.environ, OMP_NUM_THREADS='2'))
                if role:
                    expected = [f'non-finite {role} data', path.name, f'({owner}): brick 2',
                                f'voxel/node {voxel}']
                    check(f'{prefix}_{width}', res.returncode != 0 and
                          all(msg in res.stderr for msg in expected) and
                          not (folder / (prefix + '.rsa.1D')).exists(), error=res.stderr[-400:])
                else:
                    check('packed_ignores_overflow_outside_domain', res.returncode == 0,
                          error=res.stderr[-400:])
            finally:
                path.write_bytes(original)


def check_output_history(work, check):
    """2026.12.12: Use a mask with identifiable history and verify the result's own command."""
    work.mkdir(exist_ok=True)
    rng = np.random.default_rng(1212)
    write_nifti(work / 'grid.nii', np.ones((3, 2, 2), dtype=np.int16))
    rows = ['Subj Run Score InputFile']
    for subj in range(6):
        for run in range(2):
            name = f's{subj}_r{run}.nii'
            write_nifti(work / name, rng.normal(size=(3, 2, 2, 12)))
            rows.append(f's{subj} {run} {subj} {name}')
    (work / 'runs.txt').write_text('\n'.join(rows) + '\n')
    args = ['-searchlight', 1, '-dataTableFile', 'runs.txt', '-run_column', 'Run',
            '-skip_undefined', '-model', 'm', 'Score:nn', '-nperm', 0]
    run_3drsa(args + ['-mask', 'grid.nii', '-prefix', 'ancestor_mask'], str(work))
    source = next(work.glob('ancestor_mask+*.HEAD'))
    original = source.read_bytes()
    check('mask_has_source_command', b'-prefix ancestor_mask' in original)
    (work / 'patterns.txt').write_text('Subj InputFile\n' + ''.join(
        f's{s} s{s}_r0.nii\n' for s in range(6)))
    (work / 'people.txt').write_text('Subj Score\n' + ''.join(
        f's{s} {s}\n' for s in range(6)))
    write_model(work / 'condition_model.1D', np.abs(np.subtract.outer(np.arange(12), np.arange(12))))
    classic = ['-mode', 'RSA', '-searchlight', 4, '-dataTableFile', 'patterns.txt',
               '-model_mat', 'm', 'condition_model.1D', '-nperm', 0]
    subject = classic + ['-subject_outcome', 'model_fit', '-subject_table', 'people.txt',
                         '-subject_predictor', 'Score']
    for mode, opts in [('concatenate', args), ('separate', args + ['-run_analysis', 'separate']),
                       ('classic', classic), ('subject', subject)]:
        prefix = 'history_' + mode
        run_3drsa(opts + ['-mask', source.name + '[tested_center]', '-prefix', prefix], str(work))
        header = next(work.glob(prefix + '+*.HEAD')).read_text()
        history = header.split('name = HISTORY_NOTE\n', 1)[1].split('~', 1)[0]
        check(prefix, history.count('3dRSA ') == 1 and '-prefix ancestor_mask' not in history and
              '-prefix ' + prefix in history and source.name in history)
    check('source_mask_history_preserved', source.read_bytes() == original)


def check_rank_contrast_counts(work, check):
    """2026.12.09: Replay the audit's 24 rank triangles through both Mantel paths."""
    work.mkdir(exist_ok=True)
    tri = np.triu_indices(6, 1)
    perm = np.array(list(permutations(range(6))))
    perm_pairs = (perm[:, tri[0]], perm[:, tri[1]])
    group = np.arange(6) // 3
    a = np.equal.outer(group, group)
    other_group = [0, 1, 1, 0, 0, 1]
    b = np.equal.outer(other_group, other_group)
    # A third model has three tie groups of five. Its Spearman rank norm
    # is 10/9 of A's, so even the unequal-denominator oracle uses integers.
    c = np.eye(6)
    c[tri] = c[tri[::-1]] = np.arange(15) % 3
    def doubled_ranks(model):
        values = model[tri]
        ranks = (values[:, None] > values).sum(axis=1) - (values[:, None] < values).sum(axis=1)
        mat = np.zeros((6, 6), dtype=int)
        mat[tri] = mat[tri[::-1]] = ranks
        return mat

    ar, br, cr = map(doubled_ranks, (a, b, c))
    assert 100 * (ar[tri] @ ar[tri]) == 81 * (cr[tri] @ cr[tri])
    audit_counts = [592, 80, 208, 112, 656, 272, 288, 576, 576, 304, 80, 624,
                   560, 608, 512, 128, 368, 672, 720, 144, 272, 448, 448, 688]
    triangles = np.random.default_rng(547).normal(size=(24, 15)).astype(np.float32)
    for idx, values in enumerate(triangles):
        ranks = values.argsort().argsort() - 7
        # 2026.12.09: Realize the audited order as six zero-mean series with
        # a positive definite correlation matrix. Ranking removes the scale.
        corr = np.eye(6)
        corr[tri] = corr[tri[::-1]] = ranks / 64.
        L = np.linalg.cholesky(corr)
        series = np.column_stack((L, -L)).astype(np.float32)
        assert np.array_equal(np.corrcoef(series)[tri].argsort(), values.argsort())
        folder = work / str(idx)
        args = audit_isrsa_fixture(folder, series)
        for label, matrix in zip('abc', (a, b, c)):
            write_model(folder / (label + '.1D'), matrix)
            args += ['-model_mat', label, label + '.1D']
        args += ['-model_contrast', 'a-b', '-model_contrast', 'a-c',
                 '-contrast_hypothesis', 'alignment', '-nperm', 720]
        for metric in ('spearman', 'rhoa'):
            args[args.index('-metric') + 1] = metric
            unequal = 10*ar - 9*cr if metric == 'spearman' else ar - cr
            expected = {}
            for label, weights, second in [('a-b', ar - br, br), ('a-c', unequal, cr)]:
                numer = np.abs(weights[perm_pairs] @ ranks)
                count = np.count_nonzero(numer >= numer[0])
                # 2026.12.09: Check the signed output separately from ordering.
                # Model ranks are doubled. Untied rank variance for 15 dyads is 280.
                if metric == 'spearman':
                    effect = ranks @ (ar[tri] / np.linalg.norm(ar[tri]) -
                                      second[tri] / np.linalg.norm(second[tri])) / np.linalg.norm(ranks)
                else:
                    effect = ranks @ (ar[tri] - second[tri]) / (2 * 280)
                expected[label] = (count, effect)
            assert expected['a-b'][0] == audit_counts[idx]
            for domain, spatial in [('atlas', []), ('cache', ['-searchlight', 'SPHERE(2.01)'])]:
                prefix = metric + '_' + domain
                log = run_3drsa(args + spatial + ['-prefix', prefix], str(folder))
                assert ('cached 3 fixed model' in log) == (domain == 'cache')
                table = read_rsa_table(folder / (prefix + '.rsa.1D'))
                for label, (count, effect) in expected.items():
                    got = np.array([table[label + '_p'], table[label + '_pfwe']])
                    diff = table[label + '_diff']
                    check(f'rank_contrast_{idx}_{prefix}_{label}',
                          len(diff) == (2 if domain == 'cache' else 1) and
                          np.allclose(diff, effect, atol=6e-7, rtol=0) and
                          np.allclose(got, count / 720, atol=5e-7, rtol=0),
                          count=int(count), actual=got.tolist(), effect=effect, diff=diff.tolist())


def check_commonality_projection(work, check):
    """2026.12.09: Compare full and leave-one-model-out R² to independent least squares."""
    rng = np.random.default_rng(97103)
    series = rng.normal(size=(8, 16)).astype(np.float32)
    args = audit_isrsa_fixture(work, series)
    tri = np.triu_indices(8, 1)
    y = np.corrcoef(series)[tri].astype(np.float32).astype(float)
    y -= y.mean()
    y /= np.linalg.norm(y)
    # A, B and C are individually almost orthogonal to y, but together span it.
    q, _ = np.linalg.qr(np.column_stack([np.ones(len(y)), y, rng.normal(size=(len(y), 2))]))
    u, v = q[:, 2:].T
    delta = .0007 / np.sqrt(2.)
    x = np.column_stack([u, u + delta*(y+v), u + delta*(y-v)]).astype(np.float32)
    for label, col in zip('ABC', x.T):
        mat = np.eye(8)
        mat[tri] = mat[tri[::-1]] = col
        np.savetxt(work / (label + '.1D'), mat, fmt='%.9g')
        args += ['-model_mat', label, label + '.1D']
    x = x.astype(float)
    x -= x.mean(axis=0)
    x /= np.linalg.norm(x, axis=0)
    singular = np.linalg.svd(x, compute_uv=False)
    check('commonality_accepted_rank', singular[-1] / singular[0] > 1e-4)

    def r2(columns):
        design = x[:, columns]
        fitted = design @ np.linalg.lstsq(design, y, rcond=None)[0]
        return 1. - np.sum((y - fitted)**2)

    full = r2([0, 1, 2])
    expected = [full - r2(cols) for cols in ([1, 2], [0, 2], [0, 1])]
    run_3drsa(args + ['-model_commonality', 'A,B,C', '-nperm', 24, '-prefix', 'joint'], str(work))
    table = read_rsa_table(work / 'joint.rsa.1D')
    unique = [table[key][0] for key in ('uniq_A_given_B_C', 'uniq_B_given_A_C', 'uniq_C_given_A_B')]
    shared = [table[key][0] for key in ('common_A_B_not_C', 'common_A_C_not_B',
                                        'common_B_C_not_A', 'common_A_B_C')]
    # The CLI standardizes into float. Error in those input columns is amplified
    # by their conditioning. The reference uses the original float data in double.
    check('commonality_unique_r2', np.allclose(unique, expected, atol=5e-5, rtol=0),
          actual=unique, expected=expected)
    check('commonality_full_r2', abs(sum(unique + shared) - full) < 5e-6,
          actual=sum(unique + shared), expected=full)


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

    # 2026.12.12: The shared parser also knows "counter", outside 3dRSA's CLI.
    unsupported = subprocess.run([BIN, '-progress', 'counter'], cwd=work,
                                 capture_output=True, text=True)
    check('reject_shared_only_progress_mode', unsupported.returncode != 0 and
          '-progress must be auto, bar, line, or off' in unsupported.stderr)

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
    # Every individual series varies, but the shared segment makes the entire
    # split triangle constant. Check both splits and both partition schemes.
    for split, index, side in [('half', slice(0, nt//2), 'first'),
                               ('interleave', slice(1, None, 2), 'second')]:
        for s, ts in enumerate(series):
            values = ts.copy()
            values[index] = np.arange(len(values[index]))
            write_timeseries(work / f's{s}.nii', np.repeat(values[:, None], 2, axis=1))
        reject_with('constant_split_' + split, base + [
            '-noise_ceiling', '-nc_split', split, '-nperm', 0, '-prefix', 'bad_' + split],
            ['undefined RDM comparison', side + ' reliability split', 'ROI/searchlight 1'])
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

    reject_with('skip_undefined_requires_valid_center', base + [
        '-searchlight', 2, '-skip_undefined', '-prefix', 'skip_all'],
        '-skip_undefined excluded all')
    check_skip_undefined(work / 'skip_undefined', check)
    check_packed_searchlights(work / 'packed_searchlights', check)
    check_output_history(work / 'output_history', check)
    check_mantel_counts(work, check)
    check_rank_contrast_counts(work / 'rank_contrasts', check)
    check_commonality_projection(work / 'commonality_projection', check)

    (work / 'results.json').write_text(json.dumps(results, indent=2) + '\n')
    passed = sum(r['passed'] for r in results)
    print(f'test6 precision/outputs: {passed}/{len(results)} checks pass')
    return passed == len(results)


if __name__ == '__main__':
    work = sys.argv[1] if len(sys.argv) > 1 else tempfile.mkdtemp(prefix='rsa_precision_')
    sys.exit(0 if main(work) else 1)

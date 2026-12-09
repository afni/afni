#!/usr/bin/env python3
"""C1 descriptive CLI: unequal spaces, maps, strict replay and inference gate.

Uses an explicit executable and the frozen numerical reference. No production
null statistic or calibration is claimed by these tests.
"""
import argparse
import json
from pathlib import Path
import struct
import tempfile

import numpy as np
from numpy.testing import assert_allclose, assert_array_equal

import cca_separate_reference as ref
from test_cli import run, table, write_matrix, read_map
from test_cca_separate import fixtures
from test_cca_separate_production import additional_fixtures, close


def inputs(root, x, y, zx, zy, **kwargs):
    """Use noncontiguous voxels to check feature identity and geometry on output."""
    x, y = np.asarray(x, np.float32), np.asarray(y, np.float32)
    shape = (max(4, (2*x.shape[1]+5)//6), 3, 2)
    nv = int(np.prod(shape)); indices = np.arange(x.shape[1])*2
    full = np.zeros((len(x), nv), np.float32); full[:, indices] = x
    mask = np.zeros((1, nv), np.int16); mask[0, indices] = 1
    write_matrix(root/'input.nii', full, shape=shape)
    write_matrix(root/'mask.nii', mask, shape=shape)
    columns = [y]; options = []
    offset = y.shape[1]
    for side, z in [('x', zx), ('y', zy)]:
        if z is not None:
            z = np.asarray(z, np.float32); columns.append(z)
            options += ['-nuisance_'+side, ','.join(f'y{offset+j}' for j in range(z.shape[1]))]
            offset += z.shape[1]
    table(root/'table.txt', root/'input.nii', np.column_stack(columns), **kwargs)
    return ['-behav', ','.join(f'y{j}' for j in range(y.shape[1])),
            '-mask', root/'mask.nii', '-dataTableFile', root/'table.txt']+options, indices


def audit(binary, root):
    """Compare numerical outputs, then corrupt each replay binding independently."""
    cases = fixtures()+additional_fixtures()
    records = []
    for serial, (name, x, y, zx, zy, px, py) in enumerate(cases):
        # Selecting C1 requires at least one option; constants mean intercept-only.
        if zx is None and zy is None: zx = np.ones((len(x), 1))
        case = root/str(serial); case.mkdir()
        base, indices = inputs(case, x, y, zx, zy)
        caps = (['-cca_pca_x', str(px)] if px else [])+(['-cca_pca_y', str(py)] if py else [])
        base += caps
        expected = ref.fit(x, y, zx, zy, px, py)
        idx = case/'maps.idx'; stem = case/'fit'
        generate = ['-permute_exact'] if serial < 5 else ['-permute', '19', '-permute_seed', '13']
        run(binary, base+generate+['-permute_save', idx, '-prefix', str(stem)+'.nii.gz'])
        meta = json.loads((case/'fit.cca.json').read_text()); k = meta['components']
        close(meta['rho'], expected['rho'])
        close(np.loadtxt(case/'fit.cca.1D', ndmin=2)[:, 1], expected['rho'])
        assert meta['inference'] is None and meta['inference_status'].startswith('disabled_')
        assert meta['covariance_denominator'] is None and meta['x_mean'] is None and meta['y_mean'] is None
        assert meta['union_dimension'] == expected['union_dimension']
        assert meta['forced_unit_correlations'] == expected['forced']
        assert meta['program_version'] == 'C1'
        assert meta['nuisance']['permutation_axis'] == 'x_residual_y_fixed'
        assert_array_equal(meta['feature_voxel_indices'], indices)
        scores = np.loadtxt(case/'fit.cca_scores.1D', ndmin=2)[:, 1:]
        identified = np.array(meta['mode_flags']) == 0
        for side, value, score in [('x', x, scores[:, :k]), ('y', y, scores[:, k:])]:
            block = expected[side]; d = block['df']
            assert meta['nuisance'][side]['rank_including_intercept'] == block['nuisance_rank']
            assert meta['nuisance'][side]['residual_dimension'] == d
            assert meta['covariance_denominator_'+side] == d
            assert meta['rank_'+side] == block['rank'] and meta['retained_'+side] == block['retained']
            weights = np.array(meta[side+'_weights']).reshape(-1, k)
            loadings = np.array(meta[side+'_loadings'], float).reshape(-1, k)
            close(score, block['residual']@weights)
            close(score.T@score, d*np.eye(k))
            close(score.mean(0), 0)
            close(weights[:, identified], block['weights'][:, identified])
            close(loadings[:, identified], block['loadings'][:, identified])
            close(meta[side+'_sd'], np.linalg.norm(block['residual'], axis=0)/np.sqrt(d))
        denom = np.sqrt(expected['x']['df']*expected['y']['df'])
        close(meta['covariance_denominator_xy'], denom)
        close(scores[:, :k].T@scores[:, k:]/denom, np.diag(meta['rho']))
        ytable = np.loadtxt(case/'fit.cca_y.1D', ndmin=2)
        close(ytable[:, 2], meta['y_weights']); close(ytable[:, 3], np.array(meta['y_loadings'], float))
        assert_array_equal(ytable[:, 4], np.isfinite(ytable[:, 3]))
        for suffix, key in [('weight', 'x_weights'), ('loading', 'x_loadings'), ('loading_valid', 'x_loadings')]:
            values, header = read_map(case/f'fit.cca_{suffix}.nii.gz')
            want = np.array(meta[key], float).reshape(-1, k)
            want = np.isfinite(want) if suffix == 'loading_valid' else np.nan_to_num(want)
            assert_allclose(values[indices], want, rtol=2e-7, atol=2e-7)
            assert not values[np.setdiff1d(np.arange(len(values)), indices)].any()
            assert struct.unpack_from('<h', header, 68)[0] == 0
            assert_allclose(struct.unpack_from('<12f', header, 280), [2,0,0,0, 0,2,0,0, 0,0,2,0])
        mask, _ = read_map(case/'fit.cca_mask.nii.gz')
        assert_array_equal(np.flatnonzero(mask[:, 0]), indices)
        lines = idx.read_text().splitlines()
        assert lines[0].startswith('3dCCA_SEPARATE_RESIDUAL 1 x_residual_y_fixed ')
        maps = np.array([[int(v)-1 for v in line.split()[2:]] for line in lines if line.startswith('map ')])
        dx = expected['x']['df']; assert maps.shape == (meta['permutation']['n_arrangements'], dx)
        assert_array_equal(maps[0], np.arange(dx))
        assert_array_equal(np.sort(maps, axis=1), np.tile(np.arange(dx), (len(maps), 1)))
        if meta['permutation']['is_exact']: assert len(np.unique(maps, axis=0)) == len(maps)
        replay = case/'replay.idx'
        run(binary, base+['-permute_load', idx, '-permute_save', replay, '-prefix', case/'replay.nii.gz'])
        assert idx.read_bytes() == replay.read_bytes()
        for suffix in ['.cca.1D', '.cca_scores.1D', '.cca_y.1D']:
            assert (case/('fit'+suffix)).read_bytes() == (case/('replay'+suffix)).read_bytes()
        other = json.loads((case/'replay.cca.json').read_text())
        meta.pop('command'); other.pop('command'); assert meta == other
        assert not list(case.glob('*.cca_inference*')) and not list(case.glob('*.cca_permutation*'))
        run(binary, base+['-permute_test', '-permute_load', idx, '-prefix', case/'bad'],
            good=False, contains='disabled')
        assert not list(case.glob('bad.cca*'))
        records.append(name)
        print('PASS C1 CLI', name, flush=True)

    case = root/'2'; _, x, y, zx, zy, _, _ = cases[2]
    base, _ = inputs(case, x, y, zx, zy); idx = case/'maps.idx'
    original = idx.read_text(); lines = original.splitlines()
    def reject(options, phrase=None):
        run(binary, base+options+['-prefix', case/'bad'], good=False, contains=phrase)
        assert not list(case.glob('bad.cca*'))
    # Mutate both bases and both designs, plus every identity/settings family.
    edits = [('header-axis', 0, 2), ('engine', 0, 3)]
    for prefix in ['basis ', 'dimensions ', 'rank_tol ', 'gap_tol ', 'sampling ', 'direction ',
                   'voxel ', 'behavior ', 'row ', 'block ', 'columns', 'design_row ', 'basis_row ', 'map ']:
        positions = [i for i, line in enumerate(lines) if line.startswith(prefix)]
        selected = [positions[0]]
        if prefix in ['block ', 'columns', 'design_row ', 'basis_row ']: selected.append(positions[len(positions)//2])
        edits += [(prefix.strip()+str(i), i, len(lines[i].split())-1) for i in selected]
    for name, i, column in edits:
        changed = lines.copy(); fields = changed[i].split(); fields[column] += '9'
        changed[i] = ' '.join(fields); bad = case/'broken.idx'; bad.write_text('\n'.join(changed)+'\n')
        reject(['-permute_load', bad], 'replay')
    for content in [original+'extra\n', original[:-5], original.replace('end\n', 'end\n\0')]:
        bad.write_text(content); reject(['-permute_load', bad], 'replay')
    for header in ['3dCCA_SEPARATE_RESIDUAL '+('x'*300)+'\n',
                   lines[0].replace(' exact 0 0', ' exact 1 0'),
                   lines[0].replace(' exact 0 0', ' auto 2147483647 1')]:
        bad.write_text(header+'\n'.join(lines[1:])+'\n')
        reject(['-permute_load', bad])
    for option in [['-permute_test'], ['-permute_test', '-permute_load', idx]]:
        reject(option, 'disabled')
    for option in [['-nuisance', 'y2'], ['-cluster', 'Subj'], ['-eval_modes', '1'],
                   ['-ridge_plan', 'missing'], ['-nuisance_x', 'y2']]:
        reject(option)
    for option in [['-cca_pca_x', '1'], ['-cca_pca_y', '1'], ['-rank_tol', '1e-9']]:
        reject(option+['-permute_load', idx], 'replay')
    for side in ['x', 'y']:
        altered = base.copy(); pos = altered.index('-nuisance_'+side)
        altered[pos+1] = 'missing'
        run(binary, altered+['-prefix', case/'bad'], good=False)
        altered[pos+1] = 'y2,y2'
        run(binary, altered+['-prefix', case/'bad'], good=False)
    for sx, sy in [(zx+1, zy), (zx, zy+1)]:
        altered, _ = inputs(case, x, y, sx, sy)
        run(binary, altered+['-permute_load', idx, '-prefix', case/'bad'], good=False, contains='replay')
    for kwargs in [dict(groups=['A']*3+['B']*4),
                   dict(subjects=['s0']*len(x)), dict(subjects=[f's{i}' for i in range(len(x)-1, -1, -1)])]:
        altered, _ = inputs(case, x, y, zx, zy, **kwargs)
        run(binary, altered+['-permute_load', idx, '-prefix', case/'bad'], good=False)
    for a, b, c, d in [(np.ones_like(x), y, zx, zy), (x, np.ones_like(y), zx, zy),
                        (x, y, np.eye(len(x)), zy), (x, y, zx, np.eye(len(x))),
                        (x, y, zx*np.nan, zy), (x, y, zx, zy*np.inf)]:
        altered, _ = inputs(case, a, b, c, d)
        run(binary, altered+['-prefix', case/'bad'], good=False)
    base, _ = inputs(case, x, y, zx, zy)
    plain = base.copy()
    for side in ['x', 'y']:
        pos = plain.index('-nuisance_'+side); del plain[pos:pos+2]
    for options, label in [(plain, 'ordinary'), (plain+['-nuisance', 'y2'], 'common')]:
        legacy = case/(label+'.idx')
        run(binary, options+['-permute', '3', '-permute_save', legacy, '-prefix', case/label])
        reject(['-permute_load', legacy], 'header')
        run(binary, options+['-permute_load', idx, '-prefix', case/'bad'], good=False, contains='header')
    reject(['-permute', '3', '-permute_save', case/'bad.cca.json'], 'collid')
    run(binary, base+['-prefix', case/'descriptive'])
    descriptive = json.loads((case/'descriptive.cca.json').read_text())
    assert descriptive['inference'] is None and 'permutation' not in descriptive
    run(binary, base+['-prefix', case/'descriptive'], good=False, contains='exists')
    for flag in ['-nuisance_x', '-nuisance_y', '3dCCA_SEPARATE_RESIDUAL', 'DISABLED', 'sqrt(dx*dy)']:
        assert flag in run(binary, ['-help']).stdout
    assert not list(case.glob('bad.cca*'))
    print('PASS C1 replay binding, inference gate, restrictions, collisions and help', flush=True)
    return records


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--bin', type=Path, required=True)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='cca-c1-cli-') as folder:
        audit(args.bin.resolve(strict=True), Path(folder))

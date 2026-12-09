#!/usr/bin/env python3
"""C1 owned C fit/score API versus frozen separate-space reference and QR/eigen.

This test does not expose or validate production permutation inference or CLI.
Every invocation uses the explicitly supplied non-installed numeric adapter.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess

import numpy as np
from numpy.testing import assert_allclose, assert_array_equal
from scipy.linalg import hadamard

import cca_separate_reference as ref
from test_cca_separate import fixtures, direct_residual
from test_cca import eigen_reference

RTOL, ATOL = ref.PROTOCOL['rtol'], ref.PROTOCOL['atol']


def close(a, b):
    assert_allclose(a, b, rtol=RTOL, atol=ATOL)


def invoke(driver, x, y, zx=None, zy=None, px=0, py=0, tol=ref.TOL, error=None, rows=None, exact=False, state=None):
    """Run only the selected C implementation; preserve its precise failure."""
    arrays = [np.asarray(v, np.float32) for v in (x, y, zx, zy) if v is not None]
    n, p = x.shape; q = y.shape[1]
    nzx = 0 if zx is None else zx.shape[1]; nzy = 0 if zy is None else zy.shape[1]
    header = f'{n} {p} {q} {nzx} {nzy} {px} {py} {tol}'
    data = '\n'.join([header]+[' '.join(map(str, v.ravel())) for v in arrays])+'\n'
    command = [str(driver)]
    if rows is not None:
        command.append('--inference-state' if state is not None else '--inference')
        data += f'{len(rows)} {int(exact)}\n'+' '.join(map(str, np.asarray(rows).ravel()))+'\n'
        if state is not None:
            data += ' '.join(str(state[key]) for key in ('n', 'k', 'union_dimension', 'forced', 'rank_tol'))+'\n'
            data += ' '.join(map(str, state['rho']))+'\n'+' '.join(map(str, state['flags']))+'\n'
            for side in ('x', 'y'):
                b = state[side]
                data += ' '.join(str(b[key]) for key in ('p', 'd', 'rank', 'retained'))+'\n'
                for key in ('basis', 'coordinates', 'weight', 'sd', 'loading'):
                    data += ' '.join('nan' if v is None else str(v) for v in b[key])+'\n'
    proc = subprocess.run(command, input=data, text=True, capture_output=True,
                          env=dict(os.environ, OMP_NUM_THREADS='1', OPENBLAS_NUM_THREADS='1'))
    assert 'runtime error:' not in proc.stderr and 'ERROR: AddressSanitizer' not in proc.stderr, proc.stderr
    if error:
        assert proc.returncode != 0 and error in proc.stderr, proc.stderr
        return None
    assert proc.returncode == 0, proc.stderr
    result = json.loads(proc.stdout)
    assert result['before'] == result['after'], 'score call mutated owned state'
    return result


def check(driver, case):
    """Check roots, spaces, feature weights/loadings and original-row scores.

    Bases can rotate across numerical libraries: compare their projectors and
    reconstructed residuals. Individual tied/zero directions are not identified;
    compare score Grams/subspaces there, never arbitrary signed coefficients.
    """
    name, x, y, zx, zy, px, py = case
    x, y = ref.matrix(x), ref.matrix(y)
    zx = None if zx is None else ref.matrix(zx)
    zy = None if zy is None else ref.matrix(zy)
    expected = ref.fit(x, y, zx, zy, px, py)
    result = invoke(driver, x, y, zx, zy, px, py)
    actual = result['before']; k = actual['k']; n = len(x)
    assert actual['basis_algorithm'] == 'normalized_design_svd_householder_v1'
    assert actual['n'] == n and k == len(expected['rho'])
    assert actual['union_dimension'] == expected['union_dimension']
    assert actual['forced'] == expected['forced'] and actual['rank_tol'] == ref.TOL
    close(actual['rho'], expected['rho'])
    flags = np.zeros(k, int)
    for i, root in enumerate(expected['rho']):
        if root <= ref.TOL: flags[i] |= 1
        if any(i != j and abs(root-other) <= ref.GAP for j, other in enumerate(expected['rho'])):
            flags[i] |= 2
    assert_array_equal(actual['flags'], flags)
    identifiable = flags == 0
    score_blocks = []
    for block, value, z, cap in [('x', x, zx, px), ('y', y, zy, py)]:
        a, b = actual[block], expected[block]
        width, d = a['p'], a['d']
        assert width == value.shape[1] and a['pca'] == cap
        assert a['nz'] == (0 if z is None else z.shape[1])
        for key, other in [('nuisance_rank', 'nuisance_rank'), ('d', 'df'), ('rank', 'rank'), ('retained', 'retained')]:
            assert a[key] == b[other], (name, key, a[key], b[other])
        basis = np.array(a['basis']).reshape(n, d)
        coords = np.array(a['coordinates']).reshape(d, width)
        weights = np.array(a['weight']).reshape(width, k)
        loadings = np.array(a['loading'], float).reshape(width, k)
        scores = np.array(result[block+'s']).reshape(n, k)
        residual = basis@coords
        close(basis.T@basis, np.eye(d))
        close(basis@basis.T, b['basis']@b['basis'].T)
        close(basis.T@b['design'], 0)
        close(residual, b['residual'])
        close(a['sd'], np.linalg.norm(residual, axis=0)/np.sqrt(d))
        close(scores, residual@weights)
        close(scores.mean(0), 0)
        close(scores.T@scores, d*np.eye(k))
        close(weights[:, identifiable], b['weights'][:, identifiable])
        close(scores[:, identifiable], b['scores'][:, identifiable])
        close(loadings[:, identifiable], b['loadings'][:, identifiable])
        valid = np.linalg.norm(residual, axis=0) > 0
        close(loadings[valid], (residual[:, valid].T@scores)/(
              np.linalg.norm(residual[:, valid], axis=0)[:, None]*np.sqrt(d)))
        assert np.isnan(loadings[~valid]).all()
        assert_array_equal(weights[~valid], 0)
        score_blocks.append(scores)
    close(score_blocks[0].T@score_blocks[1]/np.sqrt(actual['x']['d']*actual['y']['d']), np.diag(actual['rho']))
    # The fixed continuous fixtures have well-separated numerical ranks, allowing
    # an independent original-row QR nuisance / covariance-eigen comparison.
    if name in {f[0] for f in fixtures()}:
        xr, _ = direct_residual(x, zx); yr, _ = direct_residual(y, zy)
        rho, wx, wy, _, _ = eigen_reference(xr, yr, px, py)
        close(actual['rho'], rho)
        wx *= np.sqrt(actual['x']['d']/(n-1)); wy *= np.sqrt(actual['y']['d']/(n-1))
        close(np.array(actual['x']['weight']).reshape(wx.shape), wx)
        close(np.array(actual['y']['weight']).reshape(wy.shape), wy)
    print('PASS C1 C fit/score', name, flush=True)
    return dict(name=name, dx=actual['x']['d'], dy=actual['y']['d'], k=k,
                rho=actual['rho'], flags=actual['flags'], union=actual['union_dimension'],
                max_root_error=float(np.max(abs(np.array(actual['rho'])-expected['rho']))))


def additional_fixtures():
    """Prespecified numerical boundaries; no basis matching at tied roots."""
    rng = np.random.default_rng(ref.PROTOCOL['seed']+29)
    x = rng.normal(size=(24, 4)); y = rng.normal(size=(24, 3)); z = np.arange(24)[:, None]
    h = hadamard(16)[:, 1:].astype(float)
    rho = np.array([.8, .8, .2])
    small = hadamard(8)[:, 1:].astype(float)
    # Sparse designs preserve tiny between-space angles in float32; forming a
    # Gram matrix for the union would erase these singular-value distinctions.
    zbase = np.zeros((24, 1)); zbase[:2, 0] = [1, -1]
    perturb = np.zeros((24, 1)); perturb[2:4, 0] = [1, -1]
    return [
        ('near-union-retained', x, y, zbase, zbase+2**-28*perturb, 0, 0),
        ('near-union-discarded', x, y, zbase, zbase+2**-36*perturb, 0, 0),
        ('explained-deficient', np.column_stack((x, x[:, 0], z, np.ones(24))),
         np.column_stack((y, y[:, 0], np.ones(24))), z, None, 0, 0),
        ('wide-pca', rng.normal(size=(20, 160)), rng.normal(size=(20, 90)),
         rng.normal(size=(20, 2)), rng.normal(size=(20, 4)), 4, 3),
        ('wide-full-unit', rng.normal(size=(10, 20)), rng.normal(size=(10, 15)),
         rng.normal(size=(10, 1)), rng.normal(size=(10, 2)), 0, 0),
        ('zero', h[:, :2], h[:, 2:4], h[:, 5:6], h[:, 6:8], 0, 0),
        ('tied', h[:, :3], h[:, :3]*rho+h[:, 3:6]*np.sqrt(1-rho**2), h[:, 8:9], h[:, 9:11], 0, 0),
        ('unit', h[:, :2], h[:, :2], h[:, 5:6], h[:, 6:8], 0, 0),
        ('union-capacity', small[:, [0, 3, 4, 5]], small[:, [0, 1, 2, 6]], small[:, 1:3], small[:, 3:5], 0, 0),
        ('constant-nuisance', x, y, np.ones((24, 3)), np.ones((24, 2)), 0, 0),
        ('minimum-residual-dimension', small[:, :2], small[:, [1, 3]], small[:, 2:7], small[:, [0, 2, 4, 5]], 0, 0),
        ('rank-cutoff', h[:, :3]*[1, 2**-20, 2**-40], h[:, 3:5]+.2*h[:, :2], h[:, 8:9], h[:, 9:11], 0, 0)]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--driver', type=Path, required=True)
    parser.add_argument('--report', type=Path)
    args = parser.parse_args(); driver = args.driver.resolve(strict=True)
    cases = fixtures()+additional_fixtures()
    records = [check(driver, case) for case in cases]
    _, x, y, zx, zy, px, py = fixtures()[6]
    # Semantic invariance: refit after reordering rows or recoding nuisance.
    for name, order, ax, ay in [('reverse-rows', np.arange(len(x))[::-1], zx, zy),
                               ('recode-nuisance', np.arange(len(x)), -2*zx[:, ::-1], 4*zy[:, ::-1])]:
        records.append(check(driver, (name, x[order], y[order], ax[order], ay[order], px, py)))
    negatives = [
        (dict(zx=zx*np.nan), 'nonfinite'), (dict(zy=zy*np.inf), 'nonfinite'),
        (dict(x=x*np.nan), 'nonfinite'), (dict(y=y*np.inf), 'nonfinite'),
        (dict(zx=np.eye(len(x))), 'fewer than two'),
        (dict(x=np.ones(x.shape)), 'nonzero residual rank'),
        (dict(x=zx), 'nonzero residual rank'),
        (dict(px=-1), 'invalid separate'), (dict(py=-1), 'invalid separate'),
        (dict(tol=0), 'invalid separate'), (dict(tol=1), 'invalid separate'),
        (dict(tol=np.nan), 'invalid separate')]
    for override, message in negatives:
        request = dict(x=x, y=y, zx=zx, zy=zy, px=px, py=py)
        request.update(override)
        invoke(driver, **request, error=message)
    h = hadamard(16)[:, 1:].astype(float)
    invoke(driver, h[:, :3], h[:, 3:5], px=2, error='tied singular')
    invoke(driver, h[:, :2], h[:, 3:6], py=2, error='tied singular')
    print('PASS C1 C negative controls, ownership and repeatable immutable scores', flush=True)
    report = dict(protocol=ref.PROTOCOL['protocol'], protocol_sha256=ref.PROTOCOL_SHA256,
                  driver=str(driver), driver_sha256=hashlib.sha256(driver.read_bytes()).hexdigest(),
                  reference_module=str(Path(ref.__file__).resolve()), fixtures=records,
                  negative_cases=len(negatives)+2, production_fit_score=True,
                  production_inference=False, cli_enabled=False, calibration_run=False)
    if args.report: args.report.write_text(json.dumps(report, indent=2)+'\n')


if __name__ == '__main__':
    main()

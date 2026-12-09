#!/usr/bin/env python3
"""C1 one-sided unequal-space operator audit and unmodified PermCCA export.

This is method validation, not a simulation calibration or C inference API.
The optional driver supplies the actual owned C fit/bases, never a C p-value.
"""
import argparse
import copy
import hashlib
import json
from pathlib import Path

import numpy as np
from numpy.testing import assert_array_equal
from scipy.linalg import qr, svdvals
from scipy.io import savemat

import cca_separate_reference as ref
from test_cca_separate import fixtures, independent_tails
from test_cca_separate_production import invoke, close

PROTOCOL_PATH = Path(__file__).with_name('cca_separate_method_protocol.json')
PROTOCOL_SHA256 = 'c31bf6330db2a794ffa4123a8fa3c6f15e3a8518f65aa268d81e911cefc01807'
if hashlib.sha256(PROTOCOL_PATH.read_bytes()).hexdigest() != PROTOCOL_SHA256:
    raise RuntimeError('C1 method validation protocol changed')
PROTOCOL = json.loads(PROTOCOL_PATH.read_text())


def cases():
    """Deterministic continuous examples with unequal feature and nuisance ranks."""
    result = fixtures()
    rng = np.random.default_rng(PROTOCOL['seed'])
    for name, p, q, nx, ny, signal in [
            ('wider-x', 5, 3, 2, 4, []), ('wider-y', 3, 5, 4, 2, []),
            ('rank-one-example', 5, 3, 2, 4, [.8]),
            ('rank-two-example', 3, 5, 4, 2, [.85, .6])]:
        n = 32; x = rng.normal(size=(n, p)); y = rng.normal(size=(n, q))
        for j, rho in enumerate(signal): y[:, j] = rho*x[:, j]+np.sqrt(1-rho*rho)*y[:, j]
        zx = rng.normal(size=(n, nx)); zy = rng.normal(size=(n, ny))
        x += 2+zx@rng.normal(size=(nx, p)); y += -3+zy@rng.normal(size=(ny, q))
        result.append((name, *(ref.matrix(v) for v in (x, y, zx, zy)), 0, 0))
    return result


def model_for(case, driver):
    """Keep the frozen fit contract; substitute actual C bases/coefficients."""
    _, x, y, zx, zy, px, py = case
    model = ref.fit(x, y, zx, zy, px, py)
    if driver:
        actual = invoke(driver, x, y, zx, zy, px, py)['before']
        close(actual['rho'], model['rho'])
        for side in ('x', 'y'):
            block, c = model[side], actual[side]
            assert c['d'] == block['df'] and c['retained'] == block['retained']
            block['basis'] = np.array(c['basis']).reshape(len(x), c['d'])
            block['coordinates'] = np.array(c['coordinates']).reshape(c['d'], c['p'])
            block['weights'] = np.array(c['weight']).reshape(c['p'], actual['k'])
            close(block['basis']@block['coordinates'], block['residual'])
        model['rho'] = np.array(actual['rho'])
    return model


def audit(driver=None, export=None):
    """Check all statistics against covariance/eigen tails and operator identities."""
    rng = np.random.default_rng(PROTOCOL['seed']+1)
    work = [(case, model_for(case, driver)) for case in cases()]
    original_case, original_model = work[6]
    for side in ('y', 'x'):
        model = copy.deepcopy(original_model); block = model[side]
        rotate = qr(rng.normal(size=(block['df'], block['df'])))[0]
        block['basis'] = block['basis']@rotate
        block['coordinates'] = rotate.T@block['coordinates']
        case = (side+'-basis-rotation', *original_case[1:])
        work.append((case, model))
    records, external = [], []
    for case, model in work:
        name, x, y, zx, zy, px, py = case; bx, by = model['x'], model['y']
        dx = bx['df']; exact = dx <= 5
        # Same maps for rotation controls: only basis orientation changes.
        local = np.random.default_rng(PROTOCOL['seed']+dx)
        rows = ref.exact_maps(dx) if exact else np.array([np.arange(dx)]+[local.permutation(dx) for _ in range(79)])
        actual = ref.inference(model, rows, exact)
        assert not actual['flags'].any(), name
        stats, counts = independent_tails(model, rows)
        close(stats, actual['statistics']); assert_array_equal(counts, actual['count'])
        assert_array_equal(np.maximum.accumulate(counts/len(rows)), actual['pfwer'])
        # Identity on nuisance space + permute on residual space is orthogonal.
        q = bx['basis']; residual_projector = q@q.T
        p1, p2 = np.eye(dx)[rows[1]], np.eye(dx)[rows[2]]
        def lifted(p): return np.eye(len(x))-residual_projector+q@p@q.T
        t1, t2 = lifted(p1), lifted(p2)
        close(t1.T@t1, np.eye(len(x))); close(t1@t2, lifted(p1@p2))
        close(t1@residual_projector@t1.T, residual_projector)
        close(t1@bx['design'], bx['design'])
        close(q@p1@bx['coordinates'], t1@bx['residual'])
        close((p1@bx['coordinates']).T@(p1@bx['coordinates']), bx['coordinates'].T@bx['coordinates'])
        if name.endswith('basis-rotation'):
            baseline = ref.inference(original_model, rows, exact)['statistics']
            if name.startswith('y'): close(actual['statistics'], baseline)
            else: assert np.max(abs(actual['statistics']-baseline)) > 1e-3
        if name == 'equal-rank-distinct':
            ux = qr(bx['coordinates']@bx['v'], mode='economic')[0]
            uy = qr(by['coordinates']@by['v'], mode='economic')[0]
            wrong = svdvals(ux.T@uy)
            assert np.max(abs(wrong-model['rho'])) > 1e-3
        # Export raw data, designs and Q only, not canonical coefficients/tails.
        external.append(dict(name=name, X=x, Y=y,
            Zx=np.empty((len(x), 0)) if zx is None else zx,
            Zy=np.empty((len(x), 0)) if zy is None else zy,
            Qx=bx['basis'], Qy=by['basis'], px=px, py=py,
            rx=bx['retained'], ry=by['retained'],
            Pset=(rows+1).T, rho=model['rho'], **actual))
        records.append(dict(name=name, dx=dx, dy=by['df'], exact=exact,
            arrangements=len(rows), statistics=int(stats.size),
            max_statistic_error=float(np.max(abs(stats-actual['statistics'])))))
        print('PASS C1 unequal-space method', name, flush=True)
    # A subject permutation generally leaves the residual subspace: it is not
    # the lifted residual action, even though it has the same number of rows.
    q = original_model['x']['basis']; subject = rng.permutation(len(q)); r = q@q.T
    assert np.linalg.norm(r[np.ix_(subject, subject)]-r) > .1
    if export: savemat(export, {'fixtures': np.array(external, dtype=object)})
    return dict(protocol=PROTOCOL['protocol'],
        protocol_sha256=hashlib.sha256(PROTOCOL_PATH.read_bytes()).hexdigest(),
        driver=None if driver is None else str(driver),
        driver_sha256=None if driver is None else hashlib.sha256(driver.read_bytes()).hexdigest(),
        production_inference=False, calibration_run=False, fixtures=records)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--driver', type=Path)
    parser.add_argument('--export-matlab', type=Path)
    parser.add_argument('--report', type=Path)
    args = parser.parse_args()
    result = audit(None if args.driver is None else args.driver.resolve(strict=True), args.export_matlab)
    if args.report: args.report.write_text(json.dumps(result, indent=2)+'\n')

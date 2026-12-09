#!/usr/bin/env python3
"""C1 production candidate inference vs frozen QR/eigen and native-loop export.

Deterministic numerical/negative fixtures only; this does not run calibration.
"""
import argparse
import hashlib
import json
from pathlib import Path

import numpy as np
from numpy.testing import assert_array_equal
from scipy.io import savemat

import cca_separate_reference as ref
import cca_separate_calibration as calibration
from test_cca_separate import independent_tails
from test_cca_separate_method import cases, model_for
from test_cca_separate_production import additional_fixtures, close, invoke


def check_protocol():
    """Check the frozen generator/budget and endpoint rule without inference."""
    assert calibration.PROTOCOL['datasets_per_scenario'] == 2000
    assert calibration.PROTOCOL['random_draws'] == 1999
    assert len(calibration.PROTOCOL['scenarios']) == 20
    for i, s in enumerate(calibration.PROTOCOL['scenarios']):
        a = calibration.dataset(i, 0); b = calibration.dataset(i, 0)
        for x, y in zip(a, b):
            if x is None: assert y is None
            else: assert_array_equal(x, y)
        for x in a[:4]:
            if x is not None: assert x.dtype == np.float32 and np.isfinite(x).all()
        assert a[0].shape == (s['n'], s['p']) and a[1].shape == (s['n'], s['q'])
        assert len(s['rho']) < min(s.get('px', s['p']), s.get('py', s['q']))
    assert calibration.inflation(0, 2000) == (0., False)
    assert not calibration.inflation(100, 2000)[1]
    assert calibration.inflation(200, 2000)[1]
    try: calibration.inflation(0, 1999)
    except ValueError: pass
    else: raise AssertionError('Incomplete calibration budget accepted')


def audit(driver, export=None, compare_driver=None):
    """Use C-owned bases for identical maps; fit comparisons alone are insufficient."""
    check_protocol()
    all_cases = cases()+additional_fixtures()
    records, external = [], []
    for serial, case in enumerate(all_cases):
        name, x, y, zx, zy, px, py = case
        model = model_for(case, driver); dx = model['x']['df']
        rng = np.random.default_rng(2026120823+serial)
        exact = dx <= 5
        rows = ref.exact_maps(dx) if exact else np.array([np.arange(dx)]+[rng.permutation(dx) for _ in range(79)])
        result = invoke(driver, x, y, zx, zy, px, py, rows=rows, exact=exact)
        actual = result['test']
        if compare_driver:
            # Integer permutations are basis-specific. Copy the entire numeric
            # inference state, with no post-hoc rotation/alignment or refit.
            other = invoke(compare_driver, x, y, zx, zy, px, py, rows=rows, exact=exact,
                           state=result['before'])['test']
            close(np.array(actual['statistics'], float), np.array(other['statistics'], float))
            for key in ('count', 'flags', 'mode_flags', 'p', 'pfwer'):
                assert actual[key] == other[key], (name, key, 'builds differ')
        expected = ref.inference(model, rows, exact)
        stats = np.array(actual['statistics'], float).reshape(len(rows), -1)
        close(stats, expected['statistics'])
        close(actual['rho'], model['rho'])
        for key in ('count', 'flags'): assert_array_equal(actual[key], expected[key])
        for key in ('p', 'pfwer'): assert_array_equal(np.array(actual[key], float), expected[key])
        if not expected['flags'].any():
            eigen, counts = independent_tails(model, rows)
            close(stats, eigen); assert_array_equal(actual['count'], counts)
        # Native-loop parity uses raw data, C bases and the C inference result.
        # Degenerate/near-threshold analytic cases retain C1 policy checks only.
        if serial < len(cases()):
            external.append(dict(name=name, X=x, Y=y,
                Zx=np.empty((len(x), 0)) if zx is None else zx,
                Zy=np.empty((len(x), 0)) if zy is None else zy,
                Qx=model['x']['basis'], Qy=model['y']['basis'], px=px, py=py,
                rx=model['x']['retained'], ry=model['y']['retained'], Pset=(rows+1).T,
                rho=actual['rho'], statistics=stats, count=actual['count'],
                p=actual['p'], pfwer=actual['pfwer']))
        finite = np.isfinite(stats) & np.isfinite(expected['statistics'])
        error = float(np.max(abs(stats[finite]-expected['statistics'][finite]))) if finite.any() else 0.
        records.append(dict(name=name, arrangements=len(rows), statistics=int(stats.size),
                            max_statistic_error=error, exact=exact, count=actual['count'],
                            p=actual['p'], pfwer=actual['pfwer'], flags=actual['flags']))
        print('PASS C1 production inference', name, flush=True)

    case = cases()[2]; _, x, y, zx, zy, px, py = case
    model = model_for(case, driver); dx = model['x']['df']; maps = ref.exact_maps(dx)
    def reject(rows, exact, text):
        invoke(driver, x, y, zx, zy, px, py, rows=rows, exact=exact, error=text)
    broken = maps.copy(); broken[0] = broken[1]; reject(broken, True, 'nonidentity')
    broken = maps.copy(); broken[-1] = broken[-2]; reject(broken, True, 'duplicate exact')
    broken = maps.copy(); broken[-1, 0] = -1; reject(broken, True, 'invalid/nonidentity')
    broken = maps.copy(); broken[-1, 0] = dx; reject(broken, True, 'invalid/nonidentity')
    broken = maps.copy(); broken[-1, 0] = broken[-1, 1]; reject(broken, False, 'invalid/nonidentity')
    reject(maps[:-1], True, 'incomplete exact'); reject(maps[:1], False, 'mapping set')
    reject(maps, 2, 'mapping set')
    # Monte Carlo duplicates, including identity, remain in the denominator.
    duplicate = np.tile(np.arange(dx), (4, 1))
    actual = invoke(driver, x, y, zx, zy, rows=duplicate)['test']
    assert_array_equal(actual['count'], [4]*len(actual['count']))
    assert_array_equal(actual['pfwer'], [1.]*len(actual['count']))
    # An arbitrary exact enumeration order is allowed after identity.
    shuffled = maps.copy(); shuffled[1:] = shuffled[:0:-1]
    a = invoke(driver, x, y, zx, zy, rows=maps, exact=True)['test']
    b = invoke(driver, x, y, zx, zy, rows=shuffled, exact=True)['test']
    assert_array_equal(a['count'], b['count'])
    print('PASS C1 map validation, exact completeness, duplicates and frozen protocol guards', flush=True)
    if export: savemat(export, {'fixtures': np.array(external, dtype=object)})
    return dict(driver=str(driver), driver_sha256=hashlib.sha256(driver.read_bytes()).hexdigest(),
        compare_driver=None if compare_driver is None else str(compare_driver),
        protocol_sha256=calibration.SHA256, calibration_run=False, cli_inference_enabled=False,
        fixtures=records, negative_maps=8)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--driver', type=Path, required=True)
    parser.add_argument('--report', type=Path)
    parser.add_argument('--export-matlab', type=Path)
    parser.add_argument('--compare-driver', type=Path)
    args = parser.parse_args()
    report = audit(args.driver.resolve(strict=True), args.export_matlab,
                   None if args.compare_driver is None else args.compare_driver.resolve(strict=True))
    if args.report: args.report.write_text(json.dumps(report, indent=2)+'\n')

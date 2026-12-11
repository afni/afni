#!/usr/bin/env python3
"""Optional numerical check. Run with a 3dMVPA executable as the first argument."""
import os
from pathlib import Path
import tempfile
import warnings

import numpy as np
import sklearn
from sklearn.exceptions import ConvergenceWarning
from sklearn.linear_model import Ridge
from sklearn.svm import LinearSVC, LinearSVR

from test_mvpa_regression import nifti, read, run


def check_case(p):
    """Compare continuous held-out margins and predictions on correlated features."""
    n, held_out = 120, 12
    rng = np.random.default_rng(19)
    shared = rng.normal(size=(n + held_out, 1))
    x = (shared + 0.25 * rng.normal(size=(n + held_out, p))).astype(np.float32)
    x[:, 1] = x[:, 0]  # Exercise rank deficiency as well as the solver crossover.
    y = (0.4 * shared + rng.normal(size=(len(x), 2))).astype(np.float32)
    classes = np.arange(len(x)) % 2
    nifti('x.nii', x)
    nifti('mask.nii', [np.ones(p)])
    rows = ['Subj Run Sample Split Category Y0 Y1 InputFile']
    for i, (y0, y1) in enumerate(y):
        split = 'train' if i < n else 'test'
        rows.append(f'a r s{i} {split} c{classes[i]} {y0:.9g} {y1:.9g} x.nii[{i}]')
    Path('samples.txt').write_text('\n'.join(rows) + '\n')
    common = ['-dataTableFile', 'samples.txt', '-partition_column', 'Split',
              '-scale', 'feature_zscore', '-mask', 'mask.nii']

    # 2026.12.11: Match the AFNI training-only population SD, float32
    # transform and penalized unit intercept used by the two margin methods.
    x = x.astype(np.float64)
    x = ((x - x[:n].mean(axis=0)) / x[:n].std(axis=0)).astype(np.float32).astype(np.float64)
    margin = dict(C=10, dual=True, fit_intercept=True, intercept_scaling=1,
                  tol=1e-9, max_iter=2_000_000, random_state=1)
    run(common + ['-mode', 'classify', '-method', 'svm', '-svm_c', '10', '-svm_max_iter', '320',
                  '-target_column', 'Category', '-prefix', 'svc', '-save_predictions', 'svc.tsv'])
    svc = LinearSVC(loss='squared_hinge', **margin).fit(x[:n], classes[:n])
    tested = read('svc.tsv')[n:]
    margins = np.array([float(r['DecisionClass1']) for r in tested])
    expected = svc.decision_function(x[n:])
    np.testing.assert_allclose(margins, expected, rtol=1e-5, atol=2e-5)
    assert [r['Predicted'] for r in tested] == [f'c{c}' for c in svc.predict(x[n:])]
    print(f'p={p} SVM maximum absolute margin error {np.max(np.abs(margins-expected)):.3g}')

    for method in ('svr', 'ridge'):
        epsilon = 0.1
        opts = (['-svr_c', '10', '-svr_epsilon', str(epsilon), '-reg_max_iter', '320']
                if method == 'svr' else ['-lambda', '0.000001'])
        run(common + ['-mode', 'decode', '-method', method, '-target_columns', 'Y0,Y1',
                      '-prefix', method, '-save_predictions', method + '.tsv'] + opts)
        audit = read(method + '.tsv')
        for o in range(y.shape[1]):
            model = (LinearSVR(loss='squared_epsilon_insensitive', epsilon=epsilon, **margin)
                     if method == 'svr' else Ridge(alpha=1e-6, solver='svd'))
            model.fit(x[:n], y[:n, o].astype(np.float64))
            expected = model.predict(x[n:])
            tested = [r for r in audit if r['Response'] == f'Y{o}' and r['Predicted'] != 'NA']
            actual = np.array([float(r['Predicted']) for r in tested])
            np.testing.assert_allclose(actual, expected, rtol=1e-5, atol=2e-5)
            print(f'p={p} {method} Y{o} maximum absolute prediction error {np.max(np.abs(actual-expected)):.3g}')


if __name__ == '__main__':
    print(f'Comparing against scikit-learn {sklearn.__version__}', flush=True)
    warnings.simplefilter('error', ConvergenceWarning)
    with tempfile.TemporaryDirectory(prefix='mvpa-sklearn-') as work:
        for width in (32, 123, 241, 512):
            case = Path(work) / str(width)
            case.mkdir()
            os.chdir(case)
            check_case(width)

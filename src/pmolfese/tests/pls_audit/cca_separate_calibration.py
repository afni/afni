"""Frozen C1 calibration data and acceptance rule; no calibration run on import.

Dataset generation is separate from numerical API tests and may not select,
discard or retry datasets based on inference outcomes.
"""
import hashlib
import json
from pathlib import Path

import numpy as np
from scipy.stats import beta

PATH = Path(__file__).with_name('cca_separate_calibration_protocol.json')
SHA256 = 'eff8e7a1d10c83404e7c99fefd9f2b069a60eb08af9f32ee783b88f47e4d42b8'
if hashlib.sha256(PATH.read_bytes()).hexdigest() != SHA256:
    raise RuntimeError('Frozen C1 calibration protocol changed')
PROTOCOL = json.loads(PATH.read_text())
assert len(PROTOCOL['scenarios'])*2 == PROTOCOL['diagnostic_family']


def dataset(scenario_id, dataset_id):
    """Return float32 X,Y,Zx,Zy and the production permutation seed."""
    if not 0 <= scenario_id < len(PROTOCOL['scenarios']) or not 0 <= dataset_id < PROTOCOL['datasets_per_scenario']:
        raise ValueError('Dataset outside the frozen calibration budget')
    s = PROTOCOL['scenarios'][scenario_id]; n, p, q = s['n'], s['p'], s['q']
    row = np.arange(n)+.5
    columns = {'one': np.ones(n)}
    columns.update({f'c{j}': np.sqrt(2)*np.cos(np.pi*j*row/n) for j in range(1, 5)})
    def design(tokens):
        return None if not tokens else np.column_stack([
            sum(columns[v] for v in token.split('+')) for token in tokens]).astype(np.float32)
    zx, zy = design(s['zx']), design(s['zy'])
    rng = np.random.default_rng(np.random.SeedSequence([PROTOCOL['seed'], scenario_id, dataset_id]))
    x = rng.standard_normal((n, p)); y = rng.standard_normal((n, q))
    for j, rho in enumerate(s['rho']): y[:, j] = rho*x[:, j]+np.sqrt(1-rho*rho)*y[:, j]
    if s.get('px', 0) or s.get('py', 0):
        x[:, :len(s['rho'])] *= 10; y[:, :len(s['rho'])] *= 10
    x = x@np.triu(np.eye(p)+.2*np.ones((p, p)))+2
    y = y@np.triu(np.eye(q)+.15*np.ones((q, q)))-3
    if zx is not None:
        x += zx@(3*np.arange(1, zx.shape[1]*p+1).reshape(-1, p)/(zx.shape[1]*p))
    if zy is not None:
        y += zy@(3*np.arange(1, zy.shape[1]*q+1).reshape(-1, q)[:, ::-1]/(zy.shape[1]*q))
    seed = int(np.random.SeedSequence([PROTOCOL['seed'], scenario_id, dataset_id, 1]).generate_state(1, dtype=np.uint32)[0]) % 2147483647
    return x.astype(np.float32), y.astype(np.float32), zx, zy, seed


def inflation(count, total):
    """One endpoint's prespecified lower-binomial-bound diagnostic, not power."""
    if total != PROTOCOL['datasets_per_scenario'] or not 0 <= count <= total:
        raise ValueError('Incomplete/invalid calibration count')
    lower = 0. if count == 0 else float(beta.ppf(PROTOCOL['family_error']/PROTOCOL['diagnostic_family'], count, total-count+1))
    return lower, lower > PROTOCOL['alpha']

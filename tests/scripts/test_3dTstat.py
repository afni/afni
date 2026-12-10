import pytest
import nibabel as nib
import numpy as np
import subprocess
from afni_test_utils import tools

# Define Data
data_paths = {"epi": "AFNI_data6/afni/epi_r1+orig.HEAD"}


def durbin_watson(series):
    """Return DW after a least-squares linear detrend along the last axis.

    The statistic is sum(diff(residual)**2) / sum(residual**2), with zero
    returned for an exactly constant residual series, as in 3dTstat.
    """
    series = np.asarray(series, dtype=np.float64)
    time = np.arange(series.shape[-1], dtype=np.float64)
    time -= time.mean()
    centered = series - series.mean(axis=-1, keepdims=True)
    slope = np.sum(centered * time, axis=-1, keepdims=True) / np.sum(time**2)
    residual = centered - slope * time
    numerator = np.sum(np.diff(residual, axis=-1) ** 2, axis=-1)
    denominator = np.sum(residual**2, axis=-1)
    return np.divide(
        numerator, denominator, out=np.zeros_like(numerator), where=denominator != 0
    )


def test_3dTstat_DW_nzmean_synthetic(tmp_path):
    """Check offset/trend invariance, constants, and zero-only nzmean inputs."""
    residual = np.tile([-1, 1, 1, -1], 2)
    # These residuals have zero mean and zero linear trend, with DW exactly 2.
    series = np.array(
        [
            residual,
            residual + 1000,
            residual + 1000 + 13 * np.arange(8),
            residual / 16 + 1000,
            np.zeros(8),
            np.ones(8) * 1000,
            np.arange(8),
            [0, 2, 0, 2, 0, 2, 0, 2],
        ],
        dtype=np.float32,
    ).reshape(2, 2, 2, 8)
    infile = tmp_path / "series.nii.gz"
    nib.save(nib.Nifti1Image(series, np.eye(4)), infile)
    expected_dw = durbin_watson(series)
    np.testing.assert_allclose(expected_dw.ravel()[:7], [2, 2, 2, 2, 0, 0, 0])
    counts = np.count_nonzero(series, axis=-1)
    expected_mean = np.divide(
        series.sum(axis=-1), counts, out=np.zeros(counts.shape), where=counts != 0
    )
    for statistic, expected in [("DW", expected_dw), ("nzmean", expected_mean)]:
        outfile = tmp_path / f"{statistic}.nii.gz"
        result = subprocess.run(
            ["3dTstat", f"-{statistic}", "-prefix", str(outfile), str(infile)],
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        assert "bad floats computed" not in result.stderr
        np.testing.assert_allclose(
            nib.load(outfile).get_fdata(), expected, rtol=1e-6, atol=0
        )


# Parametrize over different potential statistics; we will have a _lot_ of
# tests here, however error messages will be a bit more interpretable and we'll
# be able to better figure out which stat measure is causing issues without
# having to trudge through the stderr output
@pytest.mark.parametrize(
    "statistic",
    [
        "mean",
        "sum",
        "abssum",
        "slope",
        "sos",
        "stdev",
        "l2norm",
        "cvar",
        "cvarinv",
        "tsnr",
        "MAD",
        "DW",
        "median",
        "nzmedian",
        "nzstdev",
        "bmv",
        "MSSD",
        "MSSDsqrt",
        "MASDx",
        "min",
        "max",
        "absmax",
        "signed_absmax",
        "argmin",
        "argmin1",
        "argmax",
        "argmax1",
        "argabsmax",
        "argabsmax1",
        "duration",
        "onset",
        "offset",
        "centroid",
        "nzmean",
        "zcount",
        "nzcount",
        "centromean",
        "percentile 10",
        "autoreg 1",
        pytest.param("accumulate", marks=pytest.mark.slow),
        pytest.param("autocorr 1", marks=pytest.mark.slow),
    ],
)
def test_3dTstat_basic(data, statistic):
    outfile = data.outdir / "stat.nii.gz"
    cmd = """
    3dTstat
        -prefix {outfile}
        -{statistic}
        {data.epi}
    """
    cmd = " ".join(cmd.format(**locals()).split())

    kwargs_scans = {"data_kwargs": {}, "header_kwargs": {}}

    if statistic == "DW":
        # The archived output predates the denominator fix in 3c1ab2ea6.
        # Compare every voxel to the definition instead of preserving that bug.
        tools.run_cmd(data, cmd, timeout=60)
        source = nib.load(str(data.epi))
        result = nib.load(str(outfile))
        expected = durbin_watson(source.get_fdata())
        assert result.shape == source.shape[:3]
        np.testing.assert_allclose(result.affine, source.affine, rtol=0, atol=1e-5)
        # 3dTstat accumulates in float32: allow roundoff proportional to NT.
        rtol = source.shape[-1] * np.finfo(np.float32).eps
        np.testing.assert_allclose(result.get_fdata(), expected, rtol=rtol, atol=0)
        return

    kwargs_log = {}
    if statistic == "nzmean":
        # The same fix removed 0/0 for all-zero voxels. Ignore only this obsolete
        # baseline warning, and separately require no bad floats in the new log.
        kwargs_log["append_to_ignored"] = [
            "++ Warning: 10593 bad floats computed in MAKER_4D_to_typed_fbuc"
        ]

    # Run command and test all outputs match
    differ = tools.OutputDiffer(
        data, cmd, kwargs_scans=kwargs_scans, kwargs_log=kwargs_log
    )
    _, stderr = differ.run(timeout=60)
    if statistic == "nzmean":
        assert "bad floats computed" not in stderr.read_text()

from afni_test_utils import tools
from pathlib import Path
import nibabel as nib
import numpy as np
import pytest
from scipy import ndimage, stats
import subprocess
import sys

fatdir = Path("AFNI_demos/FATCAT_DEMO")
fatdir2 = fatdir / "test_extra"
# Define Data
data_paths = {
    "SOME_ICA_NETS_in_DWI": fatdir / "SOME_ICA_NETS_in_DWI+orig.BRIK.gz",
    "MULTISITE_in_DWI": fatdir / "MULTISITE_in_DWI+orig.BRIK",
    "mask_DWI": fatdir / "mask_DWI+orig.BRIK.gz",
    "grad_BMAT": fatdir2 / "grad_BMAT.txt",
    "AVEB0_DWI": fatdir / "AVEB0_DWI.nii.gz",
    "bvec": fatdir / "bvec",
    "bval": fatdir / "bval",
    "DT_FA": fatdir2 / "DT_FA+orig.BRIK.gz",
    "DT_DT": fatdir2 / "DT_DT+orig.BRIK.gz",
    "DT_V1": fatdir2 / "DT_V1+orig.BRIK.gz",
    "ROI_ICMAP_GMI": fatdir2 / "ROI_ICMAP_GMI+orig.BRIK.gz",
    "ROI_ICMAP_GM": fatdir2 / "ROI_ICMAP_GM+orig.BRIK.gz",
    "REST_in_DWI": fatdir / "REST_in_DWI.nii.gz",
    "all_dt_files": fatdir2 / "DT_*",
    "grad_cvec_n_one": fatdir2 / "grad_cvec_n-1.txt",
    "OLSAMP": fatdir2 / "o.3dLombScargle_amp.nii.gz",
    "odtT": fatdir2 / "DT_TORTOISE_PREP.nii.gz",
    "uncert": fatdir2 / "o.UNCERT+orig.BRIK.gz",
    "mask_minisphere_dwi": fatdir2 / "mask_minisphere_dwi.nii.gz",
    "mini_REST_proc_unfilt": fatdir2 / "mini_REST_proc_unfilt.nii.gz",
    "mask_eroded_dwi": fatdir2 / "mask_eroded_dwi.nii.gz",
}


# -------------------------------------------------------------------------
# -------------------------------------------------------------------------
def test_3ddot_beta(data, ptaylor_env):
    opref = data.outdir / "o.3ddot_beta"
    cmd = f"""
    3ddot_beta
        -echo_edu
        -input {data.SOME_ICA_NETS_in_DWI}
        -mask {data.mask_DWI}
        -doeta2
        -prefix {opref}
    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------


def test_1dDW_Grad_o_Mat_plus_plus_colmat(data, ptaylor_env):
    outfile = data.outdir / "o.1dDW_Grad_o_Mat++_BMAT.txt"
    cmd = f"""
    1dDW_Grad_o_Mat++
        -echo_edu
        -in_row_vec {data.bvec}'[2..32]'
        -in_bvals {data.bval}'[2..32]'
        -flip_y
        -out_col_matA {outfile}
    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(data, cmd)
    differ.run()


def test_1dDW_Grad_o_Mat_plus_plus_colvec(data, ptaylor_env):
    outfile = data.outdir / "o.1dDW_Grad_o_Mat++_cvec_n-1.txt"
    cmd = f"""
    1dDW_Grad_o_Mat++
        -echo_edu
        -in_row_vec {data.bvec}'[3..32]'
        -flip_y
        -out_col_vec {outfile}

    """
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------
def assert_eigenvectors_equal(actual, expected, rtol):
    """Compare (..., 3) vectors allowing one sign reversal per voxel.

    Eigenvectors of a symmetric tensor describe unoriented axes: v and -v
    are equivalent. Align whole vectors, preserving component magnitudes and
    relative signs; taking component-wise absolute values would hide rotations.
    Apply the relative tolerance to vector length: a component near zero must
    not demand arbitrarily precise orientation. At rtol=0.01, unit vectors may
    differ by at most a chord length of 0.01 (about 0.57 degrees).
    """
    assert actual.shape == expected.shape and actual.shape[-1] == 3
    assert np.isfinite(actual).all() and np.isfinite(expected).all()
    sign = np.where(np.sum(actual * expected, axis=-1, keepdims=True) < 0, -1, 1)
    error = np.linalg.norm(actual * sign - expected, axis=-1)
    limit = rtol * np.linalg.norm(expected, axis=-1)
    assert np.all(
        error <= limit
    ), f"Maximum vector error beyond tolerance: {np.max(error - limit)}"


class TensorOutputDiffer(tools.OutputDiffer):
    """Retain normal header/scalar checks; align only DTI eigenvector signs."""

    def assert_scans_equal(self, files_scans):
        for fname in files_scans:
            if not any(f"_V{index}+orig." in Path(fname).name for index in (1, 2, 3)):
                super().assert_scans_equal([fname])
                continue
            image = nib.load(str(fname))
            reference = nib.load(str(tools.get_equivalent_name(self.data, fname)))
            self.assert_scan_headers_equal(image.header, reference.header)
            assert_eigenvectors_equal(
                image.get_fdata(),
                reference.get_fdata(),
                **self.kwargs_scans["data_kwargs"],
            )


def test_eigenvector_comparison():
    """Accept sign ambiguity, but reject changed directions, scales and NaNs."""
    expected = np.array([[0.6, 0.8, 0.0], [0.0, 0.0, 0.0]])
    assert_eigenvectors_equal(-expected, expected, rtol=0.01)
    for changed in (
        expected * [1, -1, 1],
        expected * 2,
        np.full_like(expected, np.nan),
    ):
        with pytest.raises(AssertionError):
            assert_eigenvectors_equal(changed, expected, rtol=0.01)


@pytest.mark.veryslow
def test_3dDWItoDT(data, ptaylor_env):
    opref = data.outdir / "3dDWItoDT"
    # just using '-linear' for speed!
    cmd = f"""
    3dDWItoDT
        -echo_edu
        -prefix {opref}
        -mask {data.mask_DWI}
        -eigs
        -scale_out_1000
        -sep_dsets
        -linear
        -bmatrix_FULL {data.grad_BMAT}
        {data.AVEB0_DWI}
    """
    cmd = " ".join(cmd.split())

    differ = TensorOutputDiffer(data, cmd, kwargs_scans={"data_kwargs": {"rtol": 0.01}})
    differ.run(timeout=90)


# -------------------------------------------------------------------------


def test_3dROIMaker(data, ptaylor_env):
    opref = data.outdir / "o.3dROIMaker"
    cmd = f"""
    3dROIMaker
        -echo_edu
        -nifti
        -inset {data.SOME_ICA_NETS_in_DWI}
        -thresh 3.0
        -volthr 130
        -inflate 2
        -wm_skel {data.DT_FA}
        -skel_thr 0.2
        -skel_stop
        -mask {data.mask_DWI}
        -prefix {opref}
        -overwrite
    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------


@pytest.mark.slow
def test_3dDTtoNoisyDWI(data, ptaylor_env):
    opref = data.outdir / "o.3dDTtoNoisyDWI"
    cmd = f"""
    3dDTtoNoisyDWI
        -echo_edu
            -grads {data.grad_cvec_n_one}
        -choose_seed 7
        -dt_in {data.DT_DT}
        -mask {data.mask_minisphere_dwi}
        -noise_DWI 0.05
        -noise_B0 0
        -prefix {opref}
    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------


def test_3dEigsToDT(data, ptaylor_env):
    opref = data.outdir / "o.3dEigsToDT"
    cmd = f"""
    3dEigsToDT
    -echo_edu
    -eig_vals '{data.tests_data_dir / fatdir2}/DT_L*'
    -eig_vecs '{data.tests_data_dir / fatdir2}/DT_V*'
    -prefix {opref}
    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------


def test_3dVecRGB_to_HSL(data, ptaylor_env):
    opref = data.outdir / "o.3dVecRGB_to_HSL"
    cmd = f"""
    3dVecRGB_to_HSL
        -echo_edu
        -in_vec {data.DT_V1}
        -in_scal {data.DT_FA}
        -mask {data.mask_DWI}
        -prefix {opref}
    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# ------------------------------------------------------------------------


def test_3dTORTOISEtoHere(data, ptaylor_env):
    opref = data.outdir / "o.3dTORTOISEtoHere"

    cmd = f"""
    3dTORTOISEtoHere
        -echo_edu
        -dt_tort {data.odtT}
        -prefix {opref}
    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------


@pytest.mark.veryslow
def test_3dDWUncert(data, ptaylor_env):
    opref = data.outdir / "o.3dDWUncert"
    cmd = f"""
    3dDWUncert
        -echo_edu
        -inset {data.AVEB0_DWI}
        -mask {data.mask_DWI}
        -pt_choose_seed 5
        -prefix {opref}
        -input {data.tests_data_dir / fatdir2}/DT
        -bmatrix_FULL {data.grad_BMAT}
        -iters 10

    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(
        data,
        cmd,
        kwargs_log={"append_to_ignored": [" min", "Nvox progress proxy count"]},
        # Bias and stdev are accumulated/stored as float32 (angles in radians,
        # FA dimensionless). Near-zero biases need an absolute roundoff floor:
        # allow two float32 epsilons at unit scale for independently computed
        # outputs, retaining the default relative check and all header/log checks.
        kwargs_scans={
            "data_kwargs": {"rtol": 1e-7, "atol": 2 * np.finfo(np.float32).eps}
        },
    )

    differ.run(timeout=60)


# -------------------------------------------------------------------------


@pytest.mark.slow
@pytest.mark.xfail(raises=NotImplementedError)
def test_3dTrackID_DET(data, ptaylor_env):
    opref = data.outdir / "o.3dTrackID_DET"

    cmd = f"""
    3dTrackID
        -echo_edu
        -mode DET
        -dti_in {data.tests_data_dir / fatdir2}/DT
        -netrois {data.mask_eroded_dwi}
        -logic OR
        -alg_Thresh_Len 30
        -alg_Nseed_X 1
        -alg_Nseed_Y 1
        -alg_Nseed_Z 1
        -prefix {opref}
    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(data, cmd)
    differ.run(timeout=60)


@pytest.mark.veryslow
@pytest.mark.xfail(raises=NotImplementedError)
@pytest.mark.skipif(
    sys.platform == "darwin",
    reason=(
        "3dTrackID produces different output on MacOS. Different tracts "
        "produce different output files."
    ),
)
def test_3dTrackID_PROB(data, ptaylor_env):
    opref = data.outdir / "o.3dTrackID_PROB"
    cmd = f"""
    3dTrackID
        -echo_edu
        -mode PROB
        -choose_seed 5
        -no_indipair_out
        -nifti
        -dti_in {data.tests_data_dir / fatdir2}/DT
        -uncert {data.uncert}
        -netrois {data.ROI_ICMAP_GMI}
        -mask {data.mask_DWI}
        -alg_Thresh_Frac 0.2
        -alg_Nseed_Vox 5
        -alg_Nmonte 5
        -dump_rois AFNI
        -prefix {opref}

    """
    cmd = " ".join(cmd.split())

    differ = tools.OutputDiffer(data, cmd)
    differ.run(timeout=90)


# -------------------------------------------------------------------------


@pytest.mark.slow
@pytest.mark.xfail(raises=NotImplementedError)
def test_3dNetCorr(data, ptaylor_env):
    opref = data.outdir / "o.3dNetCorr"
    cmd = f"""
    3dNetCorr
        -echo_edu
        -inset {data.REST_in_DWI}'[5..50]'
        -in_rois {data.ROI_ICMAP_GM}
        -prefix {opref}
        -fish_z
        -ts_wb_Z
        -nifti
        -ts_out
    """
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(data, cmd)
    differ.run(timeout=60)


# -------------------------------------------------------------------------


@pytest.mark.slow
def test_3dMatch(data, ptaylor_env):
    opref = data.outdir / "o.3dMatch"
    cmd = f"""
    3dMatch
        -echo_edu
        -only_dice_thr
        -inset {data.SOME_ICA_NETS_in_DWI}
        -refset {data.MULTISITE_in_DWI}
        -mask {data.mask_DWI}
        -in_min 1.0
        -ref_min 3
        -prefix {opref}
    """
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------


def test_3dRSFC(data, ptaylor_env):
    opref = data.outdir / "o.3dRSFC"
    cmd = f"""
    3dRSFC
        -echo_edu
        -input {data.mini_REST_proc_unfilt}
        -prefix {opref}
        -band 0.01 0.1
    """
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------


def test_3dLombScargle(data, ptaylor_env):
    olsamp = data.outdir / "o.3dLombScargle"
    cmd = f"""
    3dLombScargle
        -echo_edu
        -nifti
        -inset {data.mini_REST_proc_unfilt}
        -prefix {olsamp}
        -censor_str '[0..3,5,6..18,22..34,36..47,49,51..60,63..84,86..88,90,92..$]'
    """
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------


def test_3dAmpToRSFC(data, ptaylor_env):

    opref = data.outdir / "o.3dAmpToRSFC"
    cmd = f"""
    3dAmpToRSFC
        -nifti
        -band 0.01 0.1
        -mask {data.mask_DWI}
        -in_amp {data.OLSAMP}
        -prefix {opref}
    """
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(data, cmd)
    differ.run()


# -------------------------------------------------------------------------


def test_3dClusterize(data, ptaylor_env):
    opref = data.outdir / "o.3dClusterize"
    cmd = f"""
    3dClusterize
        -echo_edu
        -mask {data.mask_DWI}
        -inset {data.SOME_ICA_NETS_in_DWI}
        -ithr 0
        -idat 0
        -bisided -3 3
        -NN 2
        -clust_nvox 200
        -pref_map {opref}_MAP.nii.gz
        -pref_dat {opref}_DAT.nii.gz
    """
    # > {opref}_REP.txt
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(data, cmd)
    differ.run(skip_output_diff=True)


def test_3dClusterize_new(data, ptaylor_env):
    opref = data.outdir / "o.3dClusterize"
    cmd = f"""
    3dClusterize
        -echo_edu
        -mask {data.mask_DWI}
        -inset {data.SOME_ICA_NETS_in_DWI}
        -ithr 0
        -idat 0
        -bisided -3 3
        -NN 2
        -clust_nvox 200
        -pref_map {opref}_MAP.nii.gz
        -pref_dat {opref}_DAT.nii.gz
    """
    # > {opref}_REP.txt
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(
        data, cmd, kwargs_log={"append_to_ignored": "Mean and SEM based"}
    )
    differ.run(skip_output_diff=True)


# -------------------------------------------------------------------------


def reho_reference(series, mask, box=None):
    """Return voxelwise Kendall's W and centered ranks for masked time series.

    Average ranks retain ties. For M neighbors, W is the squared norm of their
    summed centered ranks divided by M times the sum of their squared norms.
    This is the tie-corrected concordance formula, evaluated independently of
    AFNI's sorting and explicit tie counts. Zero-padding excludes off-grid and
    masked neighbors. A missing box selects the center plus six face neighbors.
    """
    ranks = stats.rankdata(series[mask], axis=-1) - (series.shape[-1] + 1) / 2

    def neighborhood_sum(values):
        if box is not None:
            result = values
            for axis, radius in enumerate(box):
                result = ndimage.correlate1d(
                    result,
                    np.ones(2 * radius + 1),
                    axis=axis,
                    mode="constant",
                    cval=0,
                )
            return result
        kernel = ndimage.generate_binary_structure(3, 1)
        return ndimage.convolve(values, kernel, mode="constant", cval=0)

    rank_map = np.zeros(mask.shape, dtype=np.float64)
    numerator = np.zeros_like(rank_map)
    # One time point at a time bounds memory for the large DWI-space fixture.
    for time in range(series.shape[-1]):
        rank_map[mask] = ranks[:, time]
        numerator += neighborhood_sum(rank_map) ** 2
    rank_map[mask] = np.sum(ranks**2, axis=-1)
    denominator = neighborhood_sum(mask.astype(float)) * neighborhood_sum(rank_map)
    expected = np.divide(
        numerator, denominator, out=np.zeros_like(numerator), where=denominator != 0
    )
    expected[~mask] = 0
    return expected, ranks


def check_reho_output(prefix, source, time_slice, mask_path=None, box=None, rois=None):
    """Check the full ReHo map, geometry, and optional four-decimal ROI table."""
    image = nib.load(str(source))
    series = np.asarray(image.dataobj[..., time_slice], dtype=np.float32)
    if mask_path is None:
        # 3dReHo's implicit mask includes series with sum(abs(x)) > EPS_V.
        mask = np.sum(np.abs(series), axis=-1, dtype=np.float64) > 1e-6
    else:
        mask = nib.load(str(mask_path)).get_fdata().reshape(series.shape[:3]) > 0
    expected, ranks = reho_reference(series, mask, box)
    actual = nib.load(str(prefix) + "+orig.HEAD")
    assert actual.shape == expected.shape + (1,)
    np.testing.assert_allclose(actual.affine, image.affine, rtol=0, atol=1e-5)
    # The independent reference is double precision; AFNI stores W as float32.
    np.testing.assert_allclose(actual.get_fdata()[..., 0], expected, rtol=1e-7, atol=0)
    if rois is not None:
        roi_data = nib.load(str(rois)).get_fdata().reshape(mask.shape + (-1,))
        for volume in range(roi_data.shape[-1]):
            labels = roi_data[..., volume][mask]
            ids = np.unique(labels[labels > 0])
            suffix = "" if roi_data.shape[-1] == 1 else f"_{volume:03d}"
            table = np.loadtxt(str(prefix) + f"_ROI_reho{suffix}.vals", ndmin=2)
            np.testing.assert_array_equal(table[:, 0], ids)
            values = []
            for label in ids:
                selected = ranks[labels == label]
                denominator = len(selected) * np.sum(selected**2)
                values.append(
                    np.sum(selected.sum(axis=0) ** 2) / denominator
                    if denominator
                    else 0
                )
            np.testing.assert_allclose(table[:, 1], values, rtol=0, atol=5e-5)


def test_reho_reference():
    """Check concordance, reversal, fractional ties, and constant time series."""
    series = np.array([0.1, 0.2, 0.2, 0.4])[None, None, None, :]
    series = np.repeat(series, 2, axis=0)
    mask = np.ones(series.shape[:3], dtype=bool)
    np.testing.assert_allclose(reho_reference(series, mask)[0], 1)
    series[1] = -series[0]
    np.testing.assert_allclose(reho_reference(series, mask)[0], 0)
    np.testing.assert_allclose(reho_reference(np.ones_like(series), mask)[0], 0)


@pytest.mark.parametrize("box", [None, (2, 2, 2)])
def test_3dReHo_fractional_ties(tmp_path, box):
    """Exercise fractional/tied ranks, constant series, edges and mask holes."""
    rng = np.random.default_rng(42)
    series = rng.integers(1, 5, size=(4, 4, 3, 8)).astype(np.float32) / 8
    series[0, 0, 0] = 0.25
    mask = np.ones(series.shape[:3], dtype=np.uint8)
    mask[1, 1, 1] = 0
    source, mask_path = tmp_path / "series.nii.gz", tmp_path / "mask.nii.gz"
    nib.save(nib.Nifti1Image(series, np.eye(4)), source)
    nib.save(nib.Nifti1Image(mask, np.eye(4)), mask_path)
    prefix = tmp_path / "reho"
    neighborhood = ["-nneigh", "7"] if box is None else ["-box_RAD", "2"]
    subprocess.run(
        [
            "3dReHo",
            "-inset",
            str(source),
            "-mask",
            str(mask_path),
            "-prefix",
            str(prefix),
            *neighborhood,
        ],
        check=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    check_reho_output(prefix, source, slice(None), mask_path=mask_path, box=box)


@pytest.mark.slow
def test_3dReHo(data, ptaylor_env):
    opref = data.outdir / "o.3dReHo"

    cmd = f"""
    3dReHo
        -echo_edu
        -inset {data.mini_REST_proc_unfilt}'[0..45]'
        -nneigh 7
        -prefix {opref}
    """
    cmd = " ".join(cmd.split())
    # Archived maps predate the float-rank/tie fixes (94ee52be8 and 29384a2).
    tools.run_cmd(data, cmd)
    check_reho_output(opref, data.mini_REST_proc_unfilt, slice(0, 46))


def test_3dReHo_with_box(data, ptaylor_env):
    # check with ROIs (and different kind of neighborhood opts
    opref = data.outdir / "o.3dReHo_ROI"
    cmd = f"""
        3dReHo
            -echo_edu
            -mask {data.mask_DWI}
            -inset {data.REST_in_DWI}'[5..50]'
            -box_X 2
            -box_Y 2
            -box_Z 3
            -prefix {opref}
            -in_rois {data.ROI_ICMAP_GM}
        """
    cmd = " ".join(cmd.split())
    tools.run_cmd(data, cmd)
    check_reho_output(
        opref,
        data.REST_in_DWI,
        slice(5, 51),
        mask_path=data.mask_DWI,
        box=(2, 2, 3),
        rois=data.ROI_ICMAP_GM,
    )


# -------------------------------------------------------------------------
def test_3dSliceNDice(data, ptaylor_env):
    opref = data.outdir / "o.3dSliceNDice"
    # make masks first
    cmd = f"""
        3dcalc
            -echo_edu
            -a {data.SOME_ICA_NETS_in_DWI}'[0]'
            -b {data.mask_DWI}
            -expr 'step(b)*(step(a-3)+step(-3-a))'
            -prefix {opref}_preA.nii.gz;
        3dcalc
            -echo_edu
            -a {data.SOME_ICA_NETS_in_DWI}'[1]'
            -b {data.mask_DWI}
            -expr 'step(b)*(step(a-3)+step(-3-a))'
            -prefix {opref}_preB.nii.gz;

        3dSliceNDice
            -echo_edu
            -out_domain all
            -insetA {opref}_preA.nii.gz
            -insetB {opref}_preB.nii.gz
            -prefix {opref}
        """
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(
        data,
        cmd,
    )
    differ.run(timeout=60)


# -------------------------------------------------------------------------


def test_3dSpaceTimeCorr(data, ptaylor_env):
    opref = data.outdir / "o.3dSpaceTimeCorr"
    cmd = f"""
    3dSpaceTimeCorr
        -echo_edu
        -insetA {data.REST_in_DWI}'[5..15]'
        -insetB {data.REST_in_DWI}'[25..35]'
        -mask {data.mask_minisphere_dwi}
        -prefix {opref}
    """
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(
        data,
        cmd,
        kwargs_log={"append_to_ignored": [" min"]},
        kwargs_scans={"data_kwargs": {"rtol": 0.01}},
    )
    differ.run()


# -------------------------------------------------------------------------


def test_3dZipperZapper(data, ptaylor_env):
    opref = data.outdir / "o.3dZipperZapper"
    cmd = f"""
    3dZipperZapper
        -echo_edu
        -input {data.AVEB0_DWI}'[0..10]'
        -mask {data.mask_minisphere_dwi}
        -prefix {opref}
        -do_out_slice_param
    """
    cmd = " ".join(cmd.split())
    differ = tools.OutputDiffer(data, cmd)
    differ.run()

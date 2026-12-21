"""Check the serialized NIfTI transforms independently of AFNI's read priority."""

import os
import subprocess

import nibabel as nib
import numpy as np
import pytest


@pytest.mark.parametrize("version", [1, 2])
@pytest.mark.parametrize("writer", ["3dAFNItoNIFTI", "3dcopy"])
@pytest.mark.parametrize("grid", ["cardinal", "oblique", "permuted"])
def test_recentered_qform(tmp_path, version, writer, grid):
    """Recenter the cardinal origin without moving the scanner-space grid."""
    shape = (9, 11, 13)
    data = np.arange(np.prod(shape), dtype=np.int16).reshape(shape)
    affine = np.eye(4)
    if grid != "cardinal":
        angle = np.deg2rad(18)
        c, s = np.cos(angle), np.sin(angle)
        affine[1:3, 1:3] = [[c, -s], [s, c]]
    if grid == "permuted":
        # Exercise the X offset too, with unequal spacings and negative qfac.
        affine[:3, :3] = affine[[1, 2, 0], :3] @ np.diag([1.25, 2, -3])

    # Put the center voxel at scanner zero. After recentering, the cardinal
    # and oblique grids agree there but have different voxel-zero positions.
    affine[:3, 3] = -affine[:3, :3] @ ((np.array(shape) - 1) / 2)
    source = nib.Nifti1Image(data, affine)
    source.set_qform(affine, code=1)
    source.set_sform(affine, code=1)
    source.header.set_xyzt_units("mm")
    nib.save(source, tmp_path / "input.nii")

    env = dict(os.environ, AFNI_NIFTI_WRITE_TYPE=str(version), AFNI_NIFTI_PRIORITY="SFORM")
    subprocess.run(["3dcopy", "input.nii", "native"], cwd=tmp_path, env=env, check=True)
    subprocess.run(["3drefit", "-oblique_recenter_raw", "native+orig"],
                   cwd=tmp_path, env=env, check=True)
    if writer == "3dAFNItoNIFTI":
        cmd = [writer, "-pure", "-prefix", "out.nii.gz", "native+orig"]
    else:
        cmd = [writer, "native+orig", "out.nii.gz"]
    subprocess.run(cmd, cwd=tmp_path, env=env, check=True)

    result = nib.load(tmp_path / "out.nii.gz")
    assert type(result) is (nib.Nifti1Image if version == 1 else nib.Nifti2Image)
    qform, qcode = result.get_qform(coded=True)
    sform, scode = result.get_sform(coded=True)
    assert qcode == scode == 1
    # Allow rounding through AFNI's text header and single-precision affine.
    np.testing.assert_allclose(sform, affine, rtol=0, atol=1e-5)
    np.testing.assert_allclose(qform, affine, rtol=0, atol=1e-5)
    np.testing.assert_array_equal(qform[:3, 3], sform[:3, 3])
    np.testing.assert_array_equal(np.asarray(result.dataobj), data)

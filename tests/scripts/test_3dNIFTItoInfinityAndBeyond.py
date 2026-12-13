"""Non-finite NIfTI masks and ingestion, including downstream TR counts."""
import csv
import gzip
import os
import subprocess

import nibabel as nib
import numpy as np
import pytest


AFFINE = np.array([[-2, 0, 0, 12], [0, -3, 0, -6], [0, 0, 4, 8], [0, 0, 0, 1]])


def run(directory, *args, success=True, floatscan="NO"):
    env = dict(os.environ, AFNI_FLOATSCAN=floatscan, AFNI_COMPRESSOR="NONE",
               AFNI_DECONFLICT="NO", OMP_NUM_THREADS="1")
    proc = subprocess.run(args, cwd=directory, env=env, capture_output=True, text=True)
    assert (proc.returncode == 0) == success, (args, proc.stderr)
    return proc.stderr


def write_nifti(path, raw, slope=1, intercept=0, cls=nib.Nifti1Image, endian="<"):
    """Write explicit on-disk samples and scaling, including a 1.5-second TR."""
    header = cls.header_class(endianness=endian)
    header.set_data_dtype(raw.dtype)
    img = cls(raw, AFFINE, header)
    img.set_sform(AFFINE, code=1)
    img.header.set_xyzt_units("mm", "sec")
    if raw.ndim == 4:
        img.header["pixdim"][4] = 1.5
    img.header.set_slope_inter(slope, intercept)
    nib.save(img, path)


def test_scaled_insync(tmp_path):
    shape = (2, 2, 2, 12)
    write_nifti(tmp_path / "mask.nii", np.ones(shape[:3], np.float32))
    write_nifti(tmp_path / "template.nii", np.ones(shape, np.float32))
    subjects = ("A", "B", "C")
    expected_counts = {}
    for s, subject in enumerate(subjects):
        raw = np.arange(np.prod(shape), dtype=np.float32).reshape(shape) % (13+s) - 5
        # Every voxel has both a physical zero and a stored zero at distinct TRs.
        raw[..., 0], raw[..., 1] = -5, 0
        raw[0, 0, 0, 2:4-s] = np.nan
        raw[1, 0, 0, 4:5+s] = np.nan
        physical = 2 * raw + 10
        expected_counts[subject] = np.isfinite(physical).sum(axis=3)
        src = subject + ".nii.gz"
        write_nifti(tmp_path / src, raw, 2, 10)
        run(tmp_path, "3dNIFTItoInfinityAndBeyond", "-prefix", "converted"+subject, src)

        # Obtain an independent native float header from an all-finite template.
        # Populate its BRIK directly, in the advertised byte order and voxel order.
        run(tmp_path, "3dcopy", "template.nii", "ref"+subject)
        ref = nib.load(tmp_path / ("ref"+subject+"+orig.HEAD"))
        brick = tmp_path / ("ref"+subject+"+orig.BRIK")
        brick.write_bytes(physical.astype(ref.get_data_dtype()).tobytes(order="F"))
        converted = nib.load(tmp_path / ("converted"+subject+"+orig.HEAD"))
        np.testing.assert_equal(converted.get_fdata(), physical)
        np.testing.assert_equal(ref.get_fdata(), physical)
        np.testing.assert_allclose(converted.affine, AFFINE)
        assert converted.header.get_zooms() == (2, 3, 4, 1.5)
        assert converted.header.info["TAXIS_NUMS"] == ref.header.info["TAXIS_NUMS"]

    # Ordinary NIfTI ingestion still clears the original NaN samples.
    run(tmp_path, "3dcopy", "A.nii.gz", "legacy")
    legacy = nib.load(tmp_path / "legacy+orig.HEAD").get_fdata()
    assert np.isfinite(legacy).all()
    assert legacy[0, 0, 0, 2] == legacy[0, 0, 0, 1]  # NaN and stored 0 collapse

    for cohort in ("ref", "converted"):
        table = tmp_path / (cohort + ".txt")
        table.write_text("Subj Group Condition InputFile\n" + "".join(
            f"{s} G Rest {cohort}{s}+orig.HEAD\n" for s in subjects))
        run(tmp_path, "3dInSync", "-missing", "pairwise", "-mask", "mask.nii",
            "-prefix", cohort, "-dataTableFile", table.name)
        with (tmp_path / (cohort+".bricks.tsv")).open() as fp:
            bricks = list(csv.DictReader((line for line in fp if not line.startswith("#")),
                                         delimiter="\t"))
        for s in subjects:
            row, = [b for b in bricks if b["Label"] == "ValidTR_Rest_"+s]
            result = nib.load(tmp_path / row["File"]).get_fdata()
            # AFNI writes a NIfTI bucket with singleton time and bricks on axis 5.
            np.testing.assert_equal(result[:, :, :, 0, int(row["Brick"])], expected_counts[s])
    assert [expected_counts[s][0, 0, 0] for s in subjects] == [10, 11, 12]


@pytest.mark.parametrize("cls", [nib.Nifti1Image, nib.Nifti2Image])
def test_unscaled_big_endian_float64(tmp_path, cls):
    raw = np.array([np.nan, -np.inf, 0, 1/3, 5, 6, 7, np.inf]).reshape(2, 2, 2)
    path = tmp_path / "double.nii"
    write_nifti(path, raw, cls=cls, endian=">")
    # NiBabel disallows zero slope when authoring. Encode the NIfTI identity
    # sentinel and a nonzero (ignored) intercept in the on-disk header.
    with path.open("r+b") as fp:
        hdr = cls.header_class.from_fileobj(fp)
        assert hdr.endianness == ">"
        hdr["scl_slope"], hdr["scl_inter"] = 0, 7
        fp.seek(0)
        fp.write(hdr.binaryblock)
    run(tmp_path, "3dNIFTItoInfinityAndBeyond", "-prefix", "out", path.name)
    actual = nib.load(tmp_path / "out+orig.HEAD").get_fdata()
    np.testing.assert_equal(actual, raw.astype(np.float32)[..., None])


def test_short_read(tmp_path):
    path = tmp_path / "short.nii.gz"
    write_nifti(path, np.ones((2, 2, 2), np.float32))
    path.write_bytes(gzip.compress(gzip.decompress(path.read_bytes())[:-1]))
    assert "Incomplete" in run(tmp_path, "3dNIFTItoInfinityAndBeyond", "-prefix", "out",
                               path.name, success=False)
    assert not list(tmp_path.glob("out*"))


@pytest.mark.parametrize("floatscan", ["NO", "YES"])
def test_slope_only_and_overwrite(tmp_path, floatscan):
    raw = np.array([np.nan, 0, 2, -3, np.inf, -np.inf, 6, 7], np.float32)
    raw = raw.reshape(2, 2, 2)
    write_nifti(tmp_path / "input.nii", raw, -2)
    args = ("3dNIFTItoInfinityAndBeyond", "-prefix", "out", "input.nii")
    # Read the output with NiBabel to isolate the converter from AFNI's BRIK reader.
    run(tmp_path, *args, floatscan=floatscan)
    assert "already exists" in run(tmp_path, *args, success=False)
    actual = nib.load(tmp_path / "out+orig.HEAD").get_fdata()
    np.testing.assert_equal(actual[..., 0], -2 * raw)


@pytest.mark.parametrize("floatscan", ["NO", "YES"])
@pytest.mark.parametrize("dtype", [np.float32, np.float64])
def test_zero_nan(tmp_path, floatscan, dtype):
    """Replace only input NaNs, using physical zero even with a nonzero intercept."""
    raw = np.array([np.nan, 0, 2, -3, np.inf, -np.inf, 6, np.nan], dtype=dtype)
    raw = raw.reshape(2, 2, 1, 2)
    write_nifti(tmp_path / "input.nii.gz", raw, slope=-2, intercept=4)
    run(tmp_path, "3dNIFTItoInfinityAndBeyond", "-prefix", "out", "-zero_nan", "input.nii.gz",
        floatscan=floatscan)
    actual = nib.load(tmp_path / "out+orig.HEAD").get_fdata()
    expected = np.where(np.isnan(raw), 0, -2 * raw + 4)
    np.testing.assert_equal(actual, expected)


@pytest.mark.parametrize("dtype,value,error", [
    (np.int16, 2, "float32 and float64"),
    (np.float64, 1e300, "overflow"),
])
def test_unrepresentable_input(tmp_path, dtype, value, error):
    write_nifti(tmp_path / "input.nii", np.full((2, 2, 2), value, dtype))
    assert error in run(tmp_path, "3dNIFTItoInfinityAndBeyond", "-prefix", "out",
                        "input.nii", success=False)
    assert not list(tmp_path.glob("out*"))


@pytest.mark.parametrize("cls,endian,suffix", [
    (nib.Nifti1Image, "<", ".nii.gz"),
    (nib.Nifti2Image, ">", ".nii"),
])
@pytest.mark.parametrize("dtype", [np.float32, np.float64])
@pytest.mark.parametrize("floatscan", ["NO", "YES"])
@pytest.mark.parametrize("mode", ["-mask", "-mask_all"])
@pytest.mark.parametrize("invert", [False, True])
def test_validity_mask(tmp_path, cls, endian, suffix, dtype, floatscan, mode, invert):
    """Verify both mask polarities for finite zeros, large doubles, infinities and NaNs."""
    raw = np.zeros((2, 2, 2, 4), dtype=dtype)
    raw[0, 0, 0, 0] = np.nan
    raw[0, 1, 0, 0] = np.inf
    raw[1, 0, 0, 0] = -np.inf
    raw[1, 1, 0, 2] = np.nan  # A later TR invalidates an otherwise finite voxel.
    raw[0, 0, 1, -1] = np.inf
    raw[1, 0, 1, -1] = -np.inf
    raw[0, 1, 1, :] = 1e300 if dtype == np.float64 else 7
    if mode == "-mask":
        raw = raw[..., 0]
    path = tmp_path / ("input" + suffix)
    write_nifti(path, raw, slope=-2, intercept=10, cls=cls, endian=endian)
    original = path.read_bytes()
    modifiers = ["-invert"] if invert else []
    run(tmp_path, "3dNIFTItoInfinityAndBeyond", mode, *modifiers, "-prefix", "valid", path.name,
        floatscan=floatscan)
    result = nib.load(tmp_path / "valid+orig.HEAD")
    expected = np.isfinite(raw)
    if mode == "-mask_all":
        expected = expected.all(axis=3)
    if invert:
        expected = ~expected
        label = "nonfinite_mask" if mode == "-mask" else "nonfinite_any_TR"
        assert result.header.get_volume_labels() == [label]
    assert result.shape == (2, 2, 2, 1)
    assert result.get_data_dtype() == np.dtype("uint8")
    np.testing.assert_equal(result.get_fdata()[..., 0], expected)
    np.testing.assert_allclose(result.affine, AFFINE)
    assert not result.header.info.get("TAXIS_NUMS", [0])[0]
    assert not result.header.info.get("BRICK_STATAUX", [])
    assert "3dNIFTItoInfinityAndBeyond" in result.header.info["HISTORY_NOTE"]
    assert path.read_bytes() == original
    assert sorted(p.suffix for p in tmp_path.glob("valid*")) == [".BRIK", ".HEAD"]


@pytest.mark.parametrize("value", [0, np.nan, np.inf, -np.inf])
@pytest.mark.parametrize("nt", [1, 3])
def test_uniform_mask(tmp_path, value, nt):
    """All-finite and all-invalid inputs produce full and empty masks."""
    raw = np.full((2, 2, 2, nt), value, np.float32)
    write_nifti(tmp_path / "input.nii", raw)
    run(tmp_path, "3dNIFTItoInfinityAndBeyond", "-mask_all", "-prefix", "valid", "input.nii")
    result = nib.load(tmp_path / "valid+orig.HEAD")
    np.testing.assert_equal(result.get_fdata(), np.full((2, 2, 2, 1), np.isfinite(value)))


@pytest.mark.parametrize("options,error", [
    (("-invert",), "requires -mask"),
    (("-zero_nan", "-invert"), "requires -mask"),
    (("-mask",), "single 3D volume"),
    (("-mask", "-mask_all"), "only one"),
    (("-mask_all", "-mask"), "only one"),
    (("-mask", "-zero_nan"), "Cannot combine"),
    (("-zero_nan", "-mask_all"), "Cannot combine"),
])
def test_mask_option_errors(tmp_path, options, error):
    write_nifti(tmp_path / "input.nii", np.ones((2, 2, 2, 3), np.float32))
    assert error in run(tmp_path, "3dNIFTItoInfinityAndBeyond", *options,
                        "-prefix", "out", "input.nii", success=False)
    assert not list(tmp_path.glob("out*"))


def test_mask_short_read(tmp_path):
    """Even an already-empty mask must detect a truncated later TR."""
    path = tmp_path / "input.nii.gz"
    write_nifti(path, np.full((2, 2, 2, 3), np.nan, np.float32))
    path.write_bytes(gzip.compress(gzip.decompress(path.read_bytes())[:-1]))
    assert "Incomplete" in run(tmp_path, "3dNIFTItoInfinityAndBeyond", "-mask_all",
                               "-prefix", "out", path.name, success=False)
    assert not list(tmp_path.glob("out*"))

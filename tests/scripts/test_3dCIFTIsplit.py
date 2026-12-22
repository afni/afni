"""Synthetic CIFTI-2 files exercise both XML mappings and the on-disk order."""
import csv
import gzip
import io
from pathlib import Path
import shutil
import struct
import subprocess
import xml.etree.ElementTree as ET

import nibabel as nib
import numpy as np
import pytest


AX = nib.cifti2
PROGRAM = "3dCIFTI"
AFFINE = np.array([[0, -3, 0, -8], [-2, 0, 0, 11], [0, 0, 4, -3], [0, 0, 0, 1]])
SHAPE = (3, 4, 5)
NAMES = ['alpha & beta', 'A<B "t"']


@pytest.fixture(autouse=True, params=["3dCIFTI", "3dCIFTIsplit"])
def afni_environment(request, monkeypatch):
    """Exercise both installed names without touching user logs or traces."""
    monkeypatch.setattr(request.module, "PROGRAM", request.param)
    monkeypatch.setenv("AFNI_DONT_LOGFILE", "YES")
    monkeypatch.setenv("AFNI_MESSAGE_COLORIZE", "NO")
    monkeypatch.delenv("AFNI_TRACE", raising=False)
    monkeypatch.delenv("AFNI_TRACE_FILE", raising=False)


def run_split(directory, *args, error=False):
    """Check the exit status and keep diagnostics separate from query output."""
    result = subprocess.run([PROGRAM, *args], cwd=directory,
                            capture_output=True, text=True)
    if error:
        assert result.returncode > 0 and result.stderr, result
    else:
        assert result.returncode == 0, result.stderr
    return result


def split(directory, *args, error=False):
    return run_split(directory, *args, error=error).stdout.strip()


def models():
    """Use sparse, non-monotonic vertices and interleave voxels and surfaces."""
    left = AX.BrainModelAxis.from_surface([4, 0, 2], 6, "CortexLeft")
    right = AX.BrainModelAxis.from_surface([2, 1], 4, "CortexRight")
    mask = np.zeros(SHAPE, bool)
    mask[1, 2, 3] = mask[2, 0, 4] = True
    thal = AX.BrainModelAxis.from_mask(mask, "ThalamusLeft", AFFINE)
    mask[:] = False
    mask[0, 2, 1] = True
    stem = AX.BrainModelAxis.from_mask(mask, "BrainStem", AFFINE)
    return thal, left, stem, right


def save(path, axis, locations, dtype=np.float32):
    """Number each value by sample and location so a transpose cannot pass."""
    x = (100*np.arange(len(axis))[:, None] + np.arange(len(locations))).astype(dtype)
    image = AX.Cifti2Image(x, header=(axis, locations))
    nib.save(image, path)
    return x


def check_outputs(prefix, x, locations, series, names=NAMES):
    """Reconstruct the expected complete grids, including every omitted location."""
    vol = np.zeros(SHAPE + (len(x),), np.float32)
    mask = np.zeros(SHAPE, np.uint8)
    for name, sl, part in locations.iter_structures():
        if name not in locations.nvertices:
            ijk = tuple(part.voxel.T)
            vol[ijk] = x[:, sl].T
            mask[ijk] = 1
            continue
        side = "L" if name.endswith("_LEFT") else "R"
        g = nib.load(f"{prefix}.{side}.func.gii")
        expected = np.zeros((len(x), locations.nvertices[name]), np.float32)
        expected[:, part.vertex] = x[:, sl]
        np.testing.assert_equal(np.stack([d.data for d in g.darrays]), expected)
        roi = nib.load(f"{prefix}.{side}.roi.shape.gii").darrays[0].data
        np.testing.assert_array_equal(np.flatnonzero(roi), sorted(part.vertex))
        assert g.meta["AnatomicalStructurePrimary"] == ("CortexLeft" if side == "L" else "CortexRight")
        if series:
            assert float(g.meta["TimeStep"]) == pytest.approx(0.72)
            assert float(g.meta["TimeStart"]) == pytest.approx(0.25)
            assert all(d.intent == 2001 for d in g.darrays)
        else:
            assert [d.meta["Name"] for d in g.darrays] == names
            assert "TimeStep" not in g.meta
            labels = subprocess.check_output(["3dinfo", "-label", f"{prefix}.{side}.func.gii"],
                                             text=True)
            assert labels.strip() == "|".join(names)
    if locations.volume_shape is None:
        assert not Path(f"{prefix}.vol.nii.gz").exists()
        return
    img = nib.load(f"{prefix}.vol.nii.gz")
    roi = nib.load(f"{prefix}.vol.roi.nii.gz")
    for v in (img, roi):
        np.testing.assert_array_equal(v.affine, AFFINE)
        assert v.header.get_zooms()[:3] == (2, 3, 4)
        assert v.header.get_xyzt_units()[0] == "mm"
    np.testing.assert_array_equal(roi.get_fdata(), mask)
    assert img.get_data_dtype() == np.float32
    if series:
        assert img.header.get_xyzt_units()[1] == "sec"
        assert img.header.get_zooms()[3] == pytest.approx(0.72)
        assert img.header["toffset"] == pytest.approx(0.25)
        np.testing.assert_equal(img.get_fdata(), vol)
    else:
        np.testing.assert_equal(img.get_fdata(), vol[..., None, :])
        assert img.header.get_xyzt_units()[1] == "unknown"
        labels = subprocess.check_output(["3dinfo", "-label", f"{prefix}.vol.nii.gz"], text=True)
        assert labels.strip() == "|".join(names)


@pytest.mark.parametrize("series", [False, True])
def test_dense(tmp_path, series):
    thal, left, stem, right = models()
    b = thal + left + stem + right
    a = AX.SeriesAxis(.25, .72, 4) if series else AX.ScalarAxis(NAMES)
    path = tmp_path / "input.nii"
    x = save(path, a, b)
    report = split(tmp_path, "-info", path)
    assert "CORTEX_LEFT: offset 2, 3 of 6 vertices" in report
    assert "3 voxels on 3 x 4 x 5" in report
    assert split(tmp_path, "-input", path, "-info") == report
    assert split(tmp_path, path) == split(tmp_path, "-input", path) == report
    assert split(tmp_path, "-nmap", "-nloc", "-nvox", "-tr", "-type", path) == (
        "4\t8\t3\t0.72\tdtseries" if series else "2\t8\t3\tNA\tdscalar")
    assert split(tmp_path, "-structures", path) == "THALAMUS_LEFT|CORTEX_LEFT|BRAIN_STEM|CORTEX_RIGHT"
    assert split(tmp_path, "-label", path) == ("NA" if series else "|".join(NAMES))
    assert list(tmp_path.iterdir()) == [path]
    split(tmp_path, "-vol_labels", "-input", path, "-prefix", "out")
    check_outputs(tmp_path/"out", x, b, series)
    structure = nib.load(tmp_path/"out.vol.structures.nii.gz").get_fdata()
    assert structure[1, 2, 3] == structure[2, 0, 4] == 1
    assert structure[0, 2, 1] == 2
    assert np.count_nonzero(structure) == 3
    assert (tmp_path/"out.vol.structures.tsv").read_text().splitlines() == [
        "ID\tStructure", "1\tTHALAMUS_LEFT", "2\tBRAIN_STEM"]


def test_help_compile_date(tmp_path):
    help_text = split(tmp_path, "-help")
    assert f"{PROGRAM} [-info]" in help_text
    assert "Examples ~1~" in help_text
    assert all(len(line) < 80 for line in help_text.splitlines())
    assert any(line.startswith("  -header_line ") for line in help_text.splitlines())
    assert help_text.splitlines()[-1].startswith("++ Compile date = ")
    assert split(tmp_path, "-h") == split(tmp_path) == help_text


def test_explicit_split(tmp_path):
    """Explicit splitting needs a prefix and cannot be mixed with queries."""
    thal, left, stem, right = models()
    locations = thal + left + stem + right
    path = tmp_path/"in.nii"
    x = save(path, AX.ScalarAxis(NAMES), locations)
    split(tmp_path, "-split", path, error=True)
    split(tmp_path, "-split", "-type", "-prefix", "out", path, error=True)
    assert list(tmp_path.iterdir()) == [path]
    split(tmp_path, "-split", "-prefix", "out", path)
    check_outputs(tmp_path/"out", x, locations, False)


def test_afni_diagnostics(tmp_path, monkeypatch):
    """AFNI formats feedback on stderr. Only exports print a version banner."""
    monkeypatch.setenv("AFNI_MESSAGE_PREFIX", "cifti-test")
    monkeypatch.setenv("AFNI_QUIET_STARTUP", "NO")
    save(tmp_path/"in.nii", AX.ScalarAxis(NAMES), models()[1])
    result = run_split(tmp_path, "-prefix", "out", "in.nii")
    assert result.stdout == ""
    assert f"cifti-test::++ {PROGRAM}: AFNI version=" in result.stderr
    assert "cifti-test::++ Wrote out.L.func.gii" in result.stderr
    result = run_split(tmp_path, "-hdr", "-type", "in.nii", "missing.nii", error=True)
    assert result.stdout == "type\ndscalar\nNA\n"
    assert "cifti-test::** ERROR:" in result.stderr
    assert "AFNI version=" not in result.stderr
    result = run_split(tmp_path, "-DAFNI_QUIET_STARTUP=YES", "-prefix", "quiet", "in.nii")
    assert "AFNI version=" not in result.stderr
    assert "cifti-test::++ Wrote quiet.L.func.gii" in result.stderr


def test_afni_logging(tmp_path, monkeypatch):
    """Log each invocation once and honor the AFNI opt-out."""
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.setenv("AFNI_DONT_LOGFILE", "NO")
    monkeypatch.setenv("AFNI_ECHO_COMMANDLINE", "YES")
    save(tmp_path/"in.nii", AX.ScalarAxis(NAMES), models()[1])
    result = run_split(tmp_path, "-type", "in.nii")
    assert result.stdout == "dscalar\n"
    assert f"{PROGRAM} -type in.nii" in result.stderr
    run_split(tmp_path, "-prefix", "out", "in.nii")
    log = tmp_path/".afni.log"
    lines = log.read_text().splitlines()
    assert len(lines) == 2
    assert lines[0].endswith(f"{PROGRAM} -type in.nii")
    assert lines[1].endswith(f"{PROGRAM} -prefix out in.nii")
    run_split(tmp_path, "-DAFNI_DONT_LOGFILE=YES", "-info", "in.nii")
    assert log.read_text().splitlines() == lines


def test_afni_trace(tmp_path, monkeypatch):
    """Tracing stays off stdout, including when the trace file cannot open."""
    monkeypatch.setenv("AFNI_TRACE", "YES")
    save(tmp_path/"in.nii", AX.ScalarAxis(NAMES), models()[1])
    for target in (None, tmp_path/"missing"/"trace"):
        if target:
            monkeypatch.setenv("AFNI_TRACE_FILE", str(target))
        result = run_split(tmp_path, "-hdr", "-type", "in.nii")
        assert result.stdout == "type\ndscalar\n"
        assert f"{PROGRAM} main" in result.stderr and "cifti_open" in result.stderr
    trace = tmp_path/"trace"
    monkeypatch.setenv("AFNI_TRACE_FILE", str(trace))
    result = run_split(tmp_path, "-prefix", "out", "in.nii")
    assert result.stdout == "" and "{ENTRY" not in result.stderr
    text = trace.read_text()
    assert "write_surface" in text and "read_mapping" in text
    assert text.count("{ENTRY") == text.count("EXIT}")


def test_standalone_reader(tmp_path, monkeypatch):
    """Compile and use the reader API without AFNI or GIFTI libraries."""
    cc = shutil.which("cc")
    if not cc:
        pytest.skip("A C compiler is required for the standalone reader test")
    src = Path(__file__).resolve().parents[2]/"src"
    nifti = src/"nifti"
    client = tmp_path/"client.c"
    client.write_text('''#include "thd_cifti.h"
int main(int argc, char **argv)
{
   CiftiReader *r = cifti_open(argv[1]);
   float row[2];
   double values[2];
   int ok = r && cifti_info(r)->size[0] == 2 && cifti_check_payload(r) &&
            cifti_read_rows(r, 1, 1, row) && row[0] == 1 && row[1] == 101 &&
            cifti_read_double_rows(r, 2, 1, values) &&
            values[0] == 2 && values[1] == 102;
   cifti_close(r);
   return ok ? 0 : 1;
}
''')
    exe = tmp_path/"client"
    subprocess.run([cc, "-DCIFTI_READER_ONLY", "-DHAVE_ZLIB", "-I", src,
                    "-I", nifti/"nifti2", "-I", nifti/"znzlib",
                    client, src/"thd_cifti.c", nifti/"nifti2/nifti2_io.c",
                    nifti/"znzlib/znzlib.c", "-lexpat", "-lz", "-lm", "-o", exe],
                   cwd=tmp_path, check=True)
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.setenv("AFNI_DONT_LOGFILE", "NO")
    monkeypatch.setenv("AFNI_TRACE", "YES")
    monkeypatch.setenv("AFNI_TRACE_FILE", str(tmp_path/"trace"))
    path = tmp_path/"in.nii"
    save(path, AX.ScalarAxis(NAMES), models()[1])
    result = subprocess.run([exe, path], check=True, capture_output=True)
    assert not result.stdout and not result.stderr
    path.write_bytes(path.read_bytes().replace(b"4 0 2", b"4 0 4"))
    result = subprocess.run([exe, path], capture_output=True)
    assert result.returncode == 1 and b"CIFTI XML" in result.stderr
    assert not (tmp_path/".afni.log").exists() and not (tmp_path/"trace").exists()


def test_intent_mismatch(tmp_path, monkeypatch):
    """Only the contradictory header warns. Both queries and export use XML."""
    thal, left, _, _ = models()
    b = thal + left
    paths = []
    for code in (0, 3000, 3002, 3006):
        path = tmp_path/f"intent{code}.nii"
        x = save(path, AX.ScalarAxis(NAMES), b)
        # Set the on-disk intent after saving so NiBabel cannot replace NONE.
        with path.open("r+b") as fp:
            hdr = nib.Nifti2Header.from_fileobj(fp)
            hdr.set_intent(code, allow_unknown=True)
            fp.seek(0)
            fp.write(hdr.binaryblock)
        paths.append(path)
    monkeypatch.setenv("AFNI_MESSAGE_PREFIX", "cifti-test")
    result = run_split(tmp_path, "-type", "-nmap", *paths)
    assert result.stdout == "dscalar\t2\n" * len(paths)
    assert result.stderr.count("WARNING") == 1
    assert "cifti-test::*+ WARNING:" in result.stderr
    assert str(paths[2]) in result.stderr
    assert "3002 (dtseries)" in result.stderr and "dscalar" in result.stderr
    result = run_split(tmp_path, "-prefix", "out", paths[2])
    assert "3002 (dtseries)" in result.stderr and result.stdout == ""
    check_outputs(tmp_path/"out", x, b, False)


def test_metadata_export(tmp_path):
    """Ignore Matrix and NamedMap MetaData while retaining names and values."""
    thal, left, _, _ = models()
    b = thal + left
    a = AX.ScalarAxis(NAMES, meta=[{"PaletteColorMapping": "palette-marker"}, {}])
    x = np.arange(len(a)*len(b), dtype=np.float32).reshape(len(a), len(b))
    image = AX.Cifti2Image(x, header=(a, b))
    image.header.matrix.metadata = AX.Cifti2MetaData({"Provenance": "source-marker"})
    path = tmp_path/"metadata.dscalar.nii"
    nib.save(image, path)
    split(tmp_path, "-prefix", "out", path)
    check_outputs(tmp_path/"out", x, b, False)
    surface = (tmp_path/"out.L.func.gii").read_bytes()
    with gzip.open(tmp_path/"out.vol.nii.gz", "rb") as fp:
        volume = fp.read()
    for marker in (b"source-marker", b"palette-marker"):
        assert marker in path.read_bytes()
        assert marker not in surface and marker not in volume


def test_scaled_gzip_and_units(tmp_path):
    thal, left, _, _ = models()
    path = tmp_path/"run.nii"
    x = save(path, AX.SeriesAxis(250, 72, 4), thal + left, np.int16)
    buf = bytearray(path.read_bytes())
    # Author nondefault exponents directly. NiBabel's high-level axes
    # normalize series units and assume mm for the volume transform.
    buf = buf.replace(b'SeriesExponent="0"', b'SeriesExponent="-2"')
    buf = buf.replace(b'MeterExponent="-3"', b'MeterExponent="-2"')
    # Shorten 250 to 25 to compensate for the extra exponent byte.
    buf = buf.replace(b'SeriesStart="250', b'SeriesStart="25', 1)
    struct.pack_into("<dd", buf, 176, -2.5, 5)
    with gzip.open(tmp_path/"run.nii.gz", "wb") as fp:
        fp.write(buf)
    assert split(tmp_path, "-tstart", "-tr", "-datum", "-d3", "run.nii.gz") == (
        "0.25\t0.72\tINT16\t20\t30\t40")
    split(tmp_path, "-prefix", "run", "run.nii.gz")
    img = nib.load(tmp_path/"run.vol.nii.gz")
    np.testing.assert_array_equal(img.affine[:3], 10*AFFINE[:3])
    assert img.header.get_zooms()[3] == pytest.approx(.72)
    assert img.header["toffset"] == pytest.approx(.25)
    expected = x * -2.5 + 5
    np.testing.assert_equal(img.get_fdata()[1, 2, 3], expected[:, 0])
    g = nib.load(tmp_path/"run.L.func.gii")
    np.testing.assert_equal(np.stack([d.data for d in g.darrays])[:, left.vertex], expected[:, 2:])
    assert nib.load(tmp_path/"run.L.roi.shape.gii").darrays[0].data[4] == 1


def test_nonfinite_and_overflow(tmp_path):
    thal, left, _, _ = models()
    x = np.array([[np.nan, -np.inf, np.inf, np.nan, 0]], dtype=np.float64)
    img = AX.Cifti2Image(x, header=(AX.ScalarAxis(["map"]), thal + left))
    nib.save(img, tmp_path/"input.nii")
    split(tmp_path, "-prefix", "out", "input.nii")
    v = nib.load(tmp_path/"out.vol.nii.gz").get_fdata()
    np.testing.assert_equal(v[tuple(thal.voxel.T)], x[0, :2])
    g = nib.load(tmp_path/"out.L.func.gii").darrays[0].data
    np.testing.assert_equal(g[left.vertex], x[0, 2:])
    x[0, 0] = 1e100
    nib.save(img, tmp_path/"overflow.nii")
    split(tmp_path, "-prefix", "bad", "overflow.nii", error=True)
    assert not list(tmp_path.glob("bad*"))


def test_selection_and_preflight(tmp_path, monkeypatch):
    thal, left, _, _ = models()
    for name, b in (("surf", left), ("vol", thal), ("both", thal + left)):
        save(tmp_path/f"{name}.nii", AX.ScalarAxis(["x"]), b)
    split(tmp_path, "-volume_only", "surf.nii", "-prefix", "s", error=True)
    split(tmp_path, "-surface_only", "vol.nii", "-prefix", "v", error=True)
    split(tmp_path, "-prefix", "s", "surf.nii")
    split(tmp_path, "-prefix", "v", "vol.nii")
    assert not list(tmp_path.glob("s.vol.*")) and not list(tmp_path.glob("v.L.*"))
    split(tmp_path, "-volume_only", "-prefix", "v2", "both.nii")
    split(tmp_path, "-surface_only", "-prefix", "s2", "both.nii")
    assert not list(tmp_path.glob("s2.vol.*")) and not list(tmp_path.glob("v2.L.*"))
    collision = tmp_path/"out.vol.roi.nii.gz"
    collision.write_bytes(b"existing")
    monkeypatch.setenv("AFNI_DECONFLICT", "OVERWRITE")
    split(tmp_path, "-prefix", "out", "both.nii", error=True)
    assert list(tmp_path.glob("out*")) == [collision]
    assert collision.read_bytes() == b"existing"
    split(tmp_path, "-overwrite", "-prefix", "out", "both.nii")
    assert nib.load(collision).get_fdata().sum() == 2


@pytest.mark.parametrize("old,new", [
    (b"4 0 2", b"4 0  "), (b"4 0 2", b"4 6 2"), (b"4 0 2", b"4 0 4"),
    (b"1 2 3", b"3 2 3"), (b"2 0 4", b"1 2 3"),
    (b'IndexOffset="2"', b'IndexOffset="1"'),
    (b'IndexCount="3"', b'IndexCount="4"'),
    (b"</CIFTI>", b"</OTHER>"),
])
def test_invalid_mapping(tmp_path, old, new):
    thal, left, _, _ = models()
    path = tmp_path/"bad.nii"
    save(path, AX.ScalarAxis(NAMES), thal + left)
    data = path.read_bytes()
    assert old in data
    path.write_bytes(data.replace(old, new, 1))
    split(tmp_path, "-prefix", "out", path, error=True)
    assert not list(tmp_path.glob("out*"))


def test_truncation_and_inspection_only(tmp_path):
    thal, left, _, _ = models()
    b = left + thal
    path = tmp_path/"input.nii"
    save(path, AX.ScalarAxis(NAMES), b)
    path.write_bytes(path.read_bytes()[:-1])
    assert "dscalar" in split(tmp_path, "-info", path)
    assert split(tmp_path, "-hdr", "-type", path) == "type\ndscalar"
    split(tmp_path, "-prefix", "out", path, error=True)
    save(path, AX.SeriesAxis(0, 1, 3, "HERTZ"), b)
    path.write_bytes(path.read_bytes().replace(b'SeriesUnit="HERTZ"', b'SeriesUnit="OTHER"'))
    assert "Inspection only" in split(tmp_path, "-info", path)
    assert split(tmp_path, "-series_unit", "-tr", "-tstart", path) == "OTHER\tNA\tNA"
    split(tmp_path, "-prefix", "out", path, error=True)
    nib.save(nib.Nifti2Image(np.ones(SHAPE), AFFINE), path)
    split(tmp_path, "-info", path, error=True)
    assert not list(tmp_path.glob("out*"))


def test_big_endian_second_extension(tmp_path):
    """Swap the header, extension headers and samples, leaving the XML intact."""
    thal, left, _, _ = models()
    path = tmp_path/"big.nii"
    b = thal + left
    x = save(path, AX.ScalarAxis(NAMES), b)
    raw = path.read_bytes()
    hdr = nib.Nifti2Header(raw[:540], check=False)
    offset = int(hdr["vox_offset"])
    hdr["vox_offset"] = offset + 16
    size, code = struct.unpack_from("<ii", raw, 544)
    comment = struct.pack(">ii8s", 16, 6, b"comment")
    data = np.frombuffer(raw[offset:], dtype="<f4").byteswap().tobytes()
    path.write_bytes(hdr.as_byteswapped(">").binaryblock + raw[540:544] +
                     comment + struct.pack(">ii", size, code) + raw[552:offset] + data)
    split(tmp_path, "-prefix", "big", path)
    check_outputs(tmp_path/"big", x, b, False)


def test_singleton_and_named_surface(tmp_path):
    b = AX.BrainModelAxis.from_surface([1], 3, "Cerebellum")
    save(tmp_path/"one.nii", AX.SeriesAxis(0, 1, 1), b)
    split(tmp_path, "-prefix", "one", "one.nii")
    g = nib.load(tmp_path/"one.CEREBELLUM.func.gii")
    assert g.meta["AnatomicalStructurePrimary"] == "Cerebellum"
    assert len(g.darrays) == 1
    np.testing.assert_equal(nib.load(tmp_path/"one.CEREBELLUM.roi.shape.gii").darrays[0].data,
                            [0, 1, 0])


def test_multiblock_surface(tmp_path):
    """Cross both the raw input chunk and the surface transpose block."""
    vertices = np.arange(8192, -1, -1)
    b = AX.BrainModelAxis.from_surface(vertices, 8195, "CortexRight")
    x = save(tmp_path/"many.nii", AX.SeriesAxis(0, 1.25, 129), b)
    split(tmp_path, "-prefix", "many", "many.nii")
    arrays = nib.load(tmp_path/"many.R.func.gii").darrays
    data = np.stack([array.data for array in arrays])
    np.testing.assert_array_equal(data[:, vertices], x)
    np.testing.assert_array_equal(data[:, -2:], 0)


def test_multi_file_inspection(tmp_path):
    """Implicit summaries and explicit tables follow the given input order."""
    thal, left, stem, right = models()
    run, scalar = "run 1.nii", "cortex.nii"
    save(tmp_path/run, AX.SeriesAxis(-.25, .72, 4), thal + left + stem + right)
    save(tmp_path/scalar, AX.ScalarAxis(NAMES), left)
    report = split(tmp_path, run, scalar)
    assert report == split(tmp_path, "-info", "-input", run, "-input", scalar)
    assert report == (f"File: {run}\n{split(tmp_path, run)}\n\n"
                      f"File: {scalar}\n{split(tmp_path, scalar)}")
    default = ("iname\ttype\tnmap\tnloc\ttr\tnvox\n"
               "run 1.nii\tdtseries\t4\t8\t0.72\t3\n"
               "cortex.nii\tdscalar\t2\t3\tNA\t0")
    assert split(tmp_path, "-hdr", run, scalar) == default
    assert split(tmp_path, "-header_line", "-input", run, scalar) == default
    assert split(tmp_path, "-nloc", "-type", scalar, run, scalar) == (
        "3\tdscalar\n8\tdtseries\n3\tdscalar")
    assert {p.name for p in tmp_path.iterdir()} == {run, scalar}


def test_query_grid_and_counts(tmp_path):
    """Grid sizes are in IJK order and counts exclude omitted locations."""
    thal, left, stem, right = models()
    save(tmp_path/"mixed.nii", AX.SeriesAxis(-.25, .72, 4), thal + left + stem + right)
    save(tmp_path/"surface.nii", AX.ScalarAxis(NAMES), left, np.float64)
    save(tmp_path/"volume.nii", AX.ScalarAxis(NAMES), stem, np.int16)
    report = split(tmp_path, "-header_line", "-type", "-n3", "-d3", "-nsurf", "-nvert",
                   "-nvox", "-datum", "-tstart", "-nlabels",
                   "mixed.nii", "surface.nii", "volume.nii")
    assert report.splitlines() == [
        "type\tni\tnj\tnk\tdi\tdj\tdk\tnsurf\tnvert\tnvox\tdatum\ttstart\tnlabels",
        "dtseries\t3\t4\t5\t2\t3\t4\t2\t5\t3\tFLOAT32\t-0.25\tNA",
        "dscalar\tNA\tNA\tNA\tNA\tNA\tNA\t1\t3\t0\tFLOAT64\tNA\tNA",
        "dscalar\t3\t4\t5\t2\t3\t4\t0\t0\t1\tINT16\tNA\tNA",
    ]


def test_query_failed_input(tmp_path):
    """Keep row positions intact across an invalid file and exit nonzero."""
    save(tmp_path/"ok.nii", AX.ScalarAxis(NAMES), models()[0])
    nib.save(nib.Nifti2Image(np.ones(SHAPE), AFFINE), tmp_path/"bad.nii")
    result = split(tmp_path, "-hdr", "-iname", "-n3", "-type",
                   "ok.nii", "bad.nii", "ok.nii", error=True)
    assert result.splitlines() == [
        "iname\tni\tnj\tnk\ttype", "ok.nii\t3\t4\t5\tdscalar",
        "bad.nii\tNA\tNA\tNA\tNA", "ok.nii\t3\t4\t5\tdscalar",
    ]


def test_query_escaping_and_exclusive_modes(tmp_path):
    path = tmp_path/"input.nii"
    save(path, AX.ScalarAxis(["a|b", "m\tn\np"]), models()[1])
    assert split(tmp_path, "-label", "-type", path) == r"a\|b|m\tn\np" + "\tdscalar"
    path = path.rename(tmp_path/"a|b\tc.nii")
    assert split(tmp_path, "-iname", path) == str(tmp_path) + r"/a\|b\tc.nii"
    for args in (("-info", "-prefix", "out"), ("-tr", "-volume_only"),
                 ("-hdr", "-prefix", "out"), ("-info", "-hdr"), ("-overwrite",),
                 ("-prefix", "out", path), ("-labeltable", path), ("-hdr", "-labeltable"),
                 ("-surface_only", "-vol_labels", "-prefix", "out")):
        split(tmp_path, *args, path, error=True)
    split(tmp_path, "-hdr", error=True)
    assert list(tmp_path.iterdir()) == [path]


CHANNELS = ("Red", "Green", "Blue", "Alpha")


def tsv_labels(rows):
    return {int(row["Key"]): (row["Name"], tuple(float(row[ch]) for ch in CHANNELS))
            for row in rows}


def check_label_map(prefix, title, table, x, b, background):
    """Compare all values and full tables, including unused keys and alpha."""
    with open(f"{prefix}.labels.tsv", newline="") as fp:
        assert tsv_labels(csv.DictReader(fp, delimiter="\t")) == table
    # gifti_io stores float channels and writes them with C's default %g.
    # Check that exact conversion. The TSV and Caret checks use the originals.
    gifti_table = {
        key: (name, tuple(float(format(float(np.float32(v)), ".6g")) for v in rgba))
        for key, (name, rgba) in table.items()
    }
    volume = np.full(SHAPE, background, dtype=np.int32)
    for name, sl, part in b.iter_structures():
        if name not in b.nvertices:
            volume[tuple(part.voxel.T)] = x[sl]
            continue
        side = "L" if name.endswith("_LEFT") else "R"
        g = nib.load(f"{prefix}.{side}.label.gii")
        da, = g.darrays
        assert da.intent == 1002 and da.data.dtype == np.int32
        assert da.meta["Name"] == title
        assert {e.key: (e.label, e.rgba) for e in g.labeltable.labels} == gifti_table
        expected = np.full(b.nvertices[name], background, dtype=np.int32)
        expected[part.vertex] = x[sl]
        np.testing.assert_array_equal(da.data, expected)
    path = f"{prefix}.vol.nii.gz"
    img = nib.load(path)
    np.testing.assert_array_equal(img.affine, AFFINE)
    assert img.header.get_intent()[0] == "label" and img.get_data_dtype() == np.int32
    np.testing.assert_array_equal(np.asanyarray(img.dataobj), volume)
    # Workbench reads Caret extension 30. AFNI reads extension 4.
    # Recent NiBabel versions expose raw Caret XML only via .content.
    exts = {e.get_code(): e.content if hasattr(e, "content") else e.get_content()
            for e in img.header.extensions}
    assert b'atr_name="VALUE_LABEL_DTABLE"' in exts[4]
    root = ET.fromstring(exts[30].rstrip(b"\0"))
    assert root.tag == "CaretExtension"
    info = root.find("VolumeInformation[@Index='0']")
    assert info.findtext("GuiLabel") == title and info.findtext("VolumeType") == "Label"
    labels = info.findall("LabelTable/Label")
    assert {int(e.get("Key")): (e.text, tuple(float(e.get(ch)) for ch in CHANNELS))
            for e in labels} == table
    assert subprocess.check_output(["3dinfo", "-label", path], text=True).strip() == title
    for ext in (".vol.nii.gz", ".L.label.gii"):
        niml = subprocess.check_output(["3dinfo", "-labeltable", f"{prefix}{ext}"], text=True)
        dt = ET.fromstring(niml)
        assert dt.tag == "VALUE_LABEL_DTABLE" and int(dt.get("ni_dimen")) == len(table)
        for key, (name, _) in table.items():
            assert f'"{key}" "{name}"' in dt.text


def test_dlabel_conflicting_maps(tmp_path):
    thal, left, stem, right = models()
    b = thal + left + stem + right
    tables = [
        {-4: ("???", (0.4, 0.4, 0.4, 0)),
         0: ("A & B", (0.123456789, 1, 0, 1)),
         3: ('S <T> "quoted"', (1, 0.3, 0.9, 0.65)),
         12: ("Unused", (0.9, 0.125, 0.6, 1))},
        {0: ("Medial wall", (0.1, 0.2, 0.3, 0)),
         3: ("Cortex", (0, 0.8, 0.75, 0.4)),
         16777217: ("Large key", (0, 0.875, 0, 1))},
    ]
    x = np.array([[0, 3, 0, 3, -4, 3, -4, 0],
                  [16777217, 0, 3, 0, 16777217, 3, 3, 0]], dtype=np.int32)
    path = tmp_path/"two.dlabel.nii"
    nib.save(AX.Cifti2Image(x, header=(AX.LabelAxis(NAMES, tables), b)), path)
    report = split(tmp_path, "-info", path)
    assert "dlabel" in report and "(4 labels)" in report and "(3 labels)" in report
    assert split(tmp_path, "-hdr", "-nlabels", "-label", path) == (
        "nlabels\tlabel\n4|3\t" + "|".join(NAMES))
    rows = list(csv.DictReader(io.StringIO(split(tmp_path, "-labeltable", path)), delimiter="\t"))
    for i, table in enumerate(tables):
        assert tsv_labels(row for row in rows if int(row["Map"]) == i) == table
    result = run_split(tmp_path, "-prefix", "out", "-vol_labels", path)
    # The same table goes to both hemispheres. Only map 0 has a negative key.
    assert result.stderr.count("WARNING") == 1
    assert "Map 0" in result.stderr and "negative label keys" in result.stderr
    assert "GIFTI" in result.stderr
    for i, bg in enumerate([-4, 0]):
        check_label_map(tmp_path/f"out.map{i:03}", NAMES[i], tables[i], x[i], b, bg)
    split(tmp_path, "-create", "dlabel", "-master", path, "-from_split", "out", "-prefix", "again")
    rebuilt = nib.load(tmp_path/"again.dlabel.nii")
    assert rebuilt.header.get_axis(0) == AX.LabelAxis(NAMES, tables)
    assert rebuilt.header.get_axis(1) == b
    np.testing.assert_array_equal(rebuilt.get_fdata(), x)
    # A common key must keep its meaning across hemispheres and volume.
    vol = tmp_path/"out.map001.vol.nii.gz"
    xml_and_data = gzip.decompress(vol.read_bytes())
    assert b"Cortex" in xml_and_data
    vol.write_bytes(gzip.compress(xml_and_data.replace(b"Cortex", b"Change")))
    split(tmp_path, "-create", "dlabel", "-master", path, "-from_split", "out",
          "-prefix", "bad", error=True)
    assert not (tmp_path/"bad.dlabel.nii").exists()
    assert len(list(tmp_path.glob("out*.roi.*"))) == 3
    assert nib.load(tmp_path/"out.vol.roi.nii.gz").get_fdata().sum() == 3
    assert nib.load(tmp_path/"out.vol.structures.nii.gz").get_fdata()[0, 2, 1] == 2


def test_negative_unused_label(tmp_path):
    """Even an unused key goes into the surface table. Other outputs stay quiet."""
    thal, left, _, _ = models()
    table = {-7: ("Unused", (1, 0, 0, 1)), 0: ("???", (0, 0, 0, 0))}
    axis = AX.LabelAxis(["Regions"], [table])
    for name, b in [("mixed", thal + left), ("voxels", thal)]:
        x = np.zeros((1, len(b)), np.int32)
        nib.save(AX.Cifti2Image(x, header=(axis, b)), tmp_path/f"{name}.nii")
    for args in [("-labeltable", "mixed.nii"),
                 ("-prefix", "v", "-volume_only", "mixed.nii"),
                 ("-prefix", "only", "voxels.nii")]:
        assert "WARNING" not in run_split(tmp_path, *args).stderr
    result = run_split(tmp_path, "-prefix", "s", "-surface_only", "mixed.nii")
    assert "negative label keys" in result.stderr
    labels = nib.load(tmp_path/"s.L.label.gii").labeltable.labels
    assert {e.key for e in labels} == {-7, 0}


def test_dlabel_padding_and_selection(tmp_path):
    thal, left, _, _ = models()
    b = thal + left
    table = {0: ("Zero", (1, 0, 0, 1)), 2: ("Two", (0, 0, 1, 1))}
    x = np.array([[0, 2, 2, 0, 2]], np.float32)
    path = tmp_path/"single.dlabel.nii"
    nib.save(AX.Cifti2Image(x, header=(AX.LabelAxis(["atlas"], [table]), b)), path)
    split(tmp_path, "-prefix", "single", path)
    check_label_map(tmp_path/"single", "atlas", {**table, 1: ("???", (0, 0, 0, 0))}, x[0], b, 1)
    split(tmp_path, "-surface_only", "-prefix", "s", path)
    split(tmp_path, "-volume_only", "-prefix", "v", path)
    assert not list(tmp_path.glob("s.vol*")) and not list(tmp_path.glob("v.L.*"))
    assert (tmp_path/"s.labels.tsv").read_bytes() == (tmp_path/"v.labels.tsv").read_bytes()


def test_dlabel_gifti_colors_and_text(tmp_path):
    """Check all 8-bit levels, including alpha, and literal CDATA delimiters."""
    values = np.arange(256).reshape(64, 4)
    table = {i: (f"Area ]]> {i} ]]>", tuple(row / 255.0)) for i, row in enumerate(values)}
    axis = AX.LabelAxis(["Regions ]]> atlas"], [table])
    path = tmp_path/"colors.dlabel.nii"
    left = AX.BrainModelAxis.from_surface(np.arange(64), 64, "CortexLeft")
    nib.save(AX.Cifti2Image(np.arange(64, dtype=np.int32)[None, :], header=(axis, left)), path)
    split(tmp_path, "-prefix", "colors", path)
    surface = tmp_path/"colors.L.label.gii"
    g = nib.load(surface)
    assert g.darrays[0].meta["Name"] == axis.name[0]
    assert ET.parse(surface).find("DataArray").get("Encoding") == "GZipBase64Binary"
    np.testing.assert_array_equal(g.darrays[0].data, np.arange(64))
    assert [(e.key, e.label) for e in g.labeltable.labels] == [(i, v[0]) for i, v in table.items()]
    rgba = np.array([e.rgba for e in g.labeltable.labels])
    np.testing.assert_array_equal(np.rint(255*rgba), values)


def test_dlabel_scaled_full_surface(tmp_path):
    """Cross a read block mid-row with different valid keys in each map."""
    n = 3000
    b = AX.BrainModelAxis.from_surface(np.arange(n), n, "CortexLeft")
    keys = [-1, 1, 3]
    tables = [{key: ("region", (1, 0, 0, 1))} for key in keys]
    axis = AX.LabelAxis(["one", "two", "three"], tables)
    raw = np.repeat(np.arange(3, dtype=np.int16)[:, None], n, axis=1)
    path = tmp_path/"scaled.dlabel.nii"
    nib.save(AX.Cifti2Image(raw, header=(axis, b)), path)
    buf = bytearray(path.read_bytes())
    struct.pack_into("<dd", buf, 176, 2, -1)  # NIfTI-2 scl_slope and scl_inter
    path.write_bytes(buf)
    split(tmp_path, "-prefix", "scaled", path)
    for i, key in enumerate(keys):
        g = nib.load(tmp_path/f"scaled.map{i:03}.L.label.gii")
        assert [e.key for e in g.labeltable.labels] == [key]  # no padding needed
        np.testing.assert_array_equal(g.darrays[0].data, np.full(n, key))


@pytest.mark.parametrize("bad", [np.nan, np.inf, 1.25, 2, 2**31])
def test_dlabel_invalid_sample(tmp_path, bad):
    table = {1: ("region", (1, 1, 1, 1))}
    axis = AX.LabelAxis(["areas"], [table])
    path = tmp_path/"bad.dlabel.nii"
    nib.save(AX.Cifti2Image(np.array([[1, bad, 1]], np.float64),
                             header=(axis, models()[1])), path)
    split(tmp_path, "-prefix", "out", path, error=True)
    assert not list(tmp_path.glob("out*"))


@pytest.mark.parametrize("old,new", [(b'Key="2"', b'Key="1"'),
                                      (b'Red="0.5"', b'Red="1.5"')])
def test_dlabel_invalid_table(tmp_path, old, new):
    table = {1: ("one", (0.5, 0, 0, 1)), 2: ("two", (0, 0, 1, 1))}
    axis = AX.LabelAxis(["areas"], [table])
    path = tmp_path/"bad.dlabel.nii"
    nib.save(AX.Cifti2Image(np.array([[1, 2, 1]], np.float32),
                             header=(axis, models()[1])), path)
    data = path.read_bytes()
    assert old in data
    path.write_bytes(data.replace(old, new, 1))
    split(tmp_path, "-info", path, error=True)


def parcel_axis():
    """A bilateral parcel with voxels, single-domain parcels and an empty column."""
    left, right = "CIFTI_STRUCTURE_CORTEX_LEFT", "CIFTI_STRUCTURE_CORTEX_RIGHT"
    empty = np.empty((0, 3), dtype=int)
    return AX.ParcelsAxis(
        ["Bilateral", "Right", "Nucleus", "Empty"],
        [np.array([[1, 2, 3], [2, 0, 4]]), empty, np.array([[0, 2, 1]]), empty],
        [{left: [4, 1], right: [2]}, {right: [0]}, {}, {}],
        affine=AFFINE, volume_shape=SHAPE, nvertices={left: 6, right: 4})


@pytest.mark.parametrize("tsv", [False, True])
@pytest.mark.parametrize("kind", ["ptseries", "pscalar", "single"])
def test_parcel_export(tmp_path, kind, tsv):
    """Match the original axes without inserting time, index or name columns."""
    b = parcel_axis()
    series = kind == "ptseries"
    a = AX.SeriesAxis(-.25, .72, 5) if series else AX.ScalarAxis(
        ["mean"] if kind == "single" else ["Thickness", "Myelin"])
    path = tmp_path/"parcel.nii"
    x = save(path, a, b)
    expected_type = "ptseries" if series else "pscalar"
    report = split(tmp_path, path)
    assert expected_type in report and "4 parcel columns" in report
    assert "Inspection only" not in report
    assert split(tmp_path, "-hdr", "-nparcel", "-parcels", "-label", path) == (
        "nparcel\tparcels\tlabel\n4\tBilateral|Right|Nucleus|Empty\t" +
        ("NA" if series else "|".join(a.name)))
    table = split(tmp_path, "-parcel_table", path)
    assert list(csv.reader(io.StringIO(table), delimiter="\t")) == [
        ["Column", "Parcel", "Nvertices", "Nvoxels"],
        ["0", "Bilateral", "3", "2"], ["1", "Right", "1", "0"],
        ["2", "Nucleus", "0", "1"], ["3", "Empty", "0", "0"]]
    assert list(tmp_path.iterdir()) == [path]
    split(tmp_path, "-prefix", "out", path, *(["-tsv"] if tsv else []))
    matrix = tmp_path/("out.tsv" if tsv else "out.1D")
    cols = tmp_path/"out.parcels.tsv"
    assert cols.read_text() == table + "\n"
    files = {path, matrix, cols}
    header = matrix.read_text().splitlines()
    if tsv:
        assert header[0].split("\t") == list(b.name)
        col = "[Right]"
    else:
        assert header[0] == '# ColumnLabels = "Bilateral ; Right ; Nucleus ; Empty"'
        col = "[1]"
    if series:
        if tsv:
            timing = tmp_path/"out.timing.tsv"
            files.add(timing)
            assert timing.read_text().splitlines()[0] == "StartSeconds\tTRSeconds"
            np.testing.assert_array_equal(np.loadtxt(timing, skiprows=1), [a.start, a.step])
        else:
            assert float(header[1].split('"')[1]) == a.step and "RowTR" in header[1]
            assert header[2] == '# CIFTISeriesStart = "-0.25"'
    else:
        maps = tmp_path/"out.maps.tsv"
        files.add(maps)
        assert list(csv.reader(maps.read_text().splitlines(), delimiter="\t")) == (
            [["Row", "Map"]] + [[str(i), name] for i, name in enumerate(a.name)])
        if not tsv:
            assert header[1] == '# RowLabels = "' + " ; ".join(a.name) + '"'
            assert not any("RowTR" in line for line in header)
    assert set(tmp_path.iterdir()) == files
    np.testing.assert_array_equal(np.loadtxt(matrix, ndmin=2, skiprows=int(tsv)), x)
    values = subprocess.check_output(["1dcat", str(matrix) + col], text=True)
    np.testing.assert_array_equal(np.fromstring(values, sep=" "), x[:, 1])


def test_parcel_names_and_precision(tmp_path):
    b = parcel_axis()
    b.name = np.array(['a;b', 'x "y"', 'p|q', '100%'])
    a = AX.ScalarAxis(['one;"two"'])
    x = np.array([[1.000000000000012, 16777217, np.nan, -np.inf]], np.float64)
    path = tmp_path/"names.pscalar.nii"
    nib.save(AX.Cifti2Image(x, header=(a, b)), path)
    assert split(tmp_path, "-parcels", path) == r'a;b|x "y"|p\|q|100%'
    split(tmp_path, "-prefix", "out", path)
    header = (tmp_path/"out.1D").read_text().splitlines()
    assert header[:2] == ['# ColumnLabels = "a%3Bb ; x %22y%22 ; p|q ; 100%25"',
                          '# RowLabels = "one%3B%22two%22"']
    np.testing.assert_equal(np.loadtxt(tmp_path/"out.1D", ndmin=2), x)
    for file, column, expected in [("parcels", "Parcel", b.name), ("maps", "Map", a.name)]:
        with open(tmp_path/f"out.{file}.tsv", newline="") as fp:
            assert [r[column] for r in csv.DictReader(fp, delimiter="\t")] == list(expected)


def test_parcel_scaled_gzip(tmp_path):
    """Transpose across a read block boundary and apply NIfTI scaling once."""
    path = tmp_path/"long.ptseries.nii"
    axis = AX.SeriesAxis(0, .5, 3001)
    x = np.arange(4 * len(axis), dtype=np.int16).reshape(len(axis), 4)
    nib.save(AX.Cifti2Image(x, header=(axis, parcel_axis())), path)
    buf = bytearray(path.read_bytes())
    struct.pack_into("<dd", buf, 176, -2.5, 5)
    with gzip.open(tmp_path/"run.nii.gz", "wb") as fp:
        fp.write(buf)
    split(tmp_path, "-prefix", "out", "run.nii.gz")
    np.testing.assert_array_equal(np.loadtxt(tmp_path/"out.1D"), x * -2.5 + 5)


def test_inspection_only_parcels(tmp_path):
    """A parcel axis alone does not make invalid series timing exportable."""
    b = parcel_axis()
    path = tmp_path/"inspect.nii"
    save(path, AX.SeriesAxis(0, -1, 2), b)
    assert "Inspection only" in split(tmp_path, path)
    assert split(tmp_path, "-nparcel", path) == "4"
    split(tmp_path, "-prefix", "out", path, error=True)
    assert list(tmp_path.iterdir()) == [path]


def test_parcel_options_and_collisions(tmp_path):
    path = tmp_path/"parcel.nii"
    save(path, AX.SeriesAxis(0, 1, 2), parcel_axis())
    dense = tmp_path/"dense.nii"
    save(dense, AX.ScalarAxis(NAMES), models()[1])
    assert split(tmp_path, "-nparcel", "-parcels", dense) == "NA\tNA"
    for args in [("-tsv", path), ("-hdr", "-parcel_table", path),
                 ("-parcel_table", path, path), ("-parcel_table", dense),
                 ("-tsv", "-prefix", "out", dense)]:
        split(tmp_path, *args, error=True)
    for flag in ["-surface_only", "-volume_only", "-vol_labels"]:
        split(tmp_path, flag, "-prefix", "out", path, error=True)
    assert not list(tmp_path.glob("out*"))
    existing = tmp_path/"out.timing.tsv"
    existing.write_text("keep this")
    split(tmp_path, "-prefix", "out", "-tsv", path, error=True)
    assert list(tmp_path.glob("out*")) == [existing] and existing.read_text() == "keep this"
    split(tmp_path, "-prefix", "out", "-tsv", "-overwrite", path)
    assert existing.read_text().startswith("StartSeconds")
    path.write_bytes(path.read_bytes()[:-1])
    assert "Bilateral" in split(tmp_path, "-parcel_table", path)
    split(tmp_path, "-prefix", "short", path, error=True)
    assert not list(tmp_path.glob("short*"))


@pytest.mark.parametrize("old,new", [
    (b">4 1</Vertices>", b">6 1</Vertices>"),   # outside surface
    (b">0</Vertices>", b">2</Vertices>"),       # overlap across parcels
    (b"0 2 1</Voxel", b"1 2 3</Voxel"),        # repeated voxel
    (b"0 2 1</Voxel", b"0 2 5</Voxel"),        # outside volume
    (b"0 2 1</Voxel", b"0 2  </Voxel"),        # incomplete IJK
    (b'CORTEX_LEFT" Surface', b'CORTEX_NONE" Surface'),
])
def test_invalid_parcel_membership(tmp_path, old, new):
    path = tmp_path/"bad.nii"
    save(path, AX.ScalarAxis(NAMES), parcel_axis())
    raw = path.read_bytes()
    assert old in raw and len(old) == len(new)
    path.write_bytes(raw.replace(old, new, 1))
    split(tmp_path, "-info", path, error=True)
    split(tmp_path, "-prefix", "out", path, error=True)
    assert not list(tmp_path.glob("out*"))


@pytest.mark.parametrize("tsv", [False, True])
@pytest.mark.parametrize("shared", [False, True])
def test_pconn_matrix(tmp_path, shared, tsv):
    """Asymmetric values expose a transpose even for a shared mapping."""
    rows = parcel_axis()
    cols = rows if shared else rows[1:3]
    path = tmp_path/"network.pconn.nii"
    x = save(path, rows, cols, np.float64)
    assert split(tmp_path, "-hdr", "-nrow", "-ncol", "-row_type", "-col_type",
                 "-same_mapping", "-data_bytes", path) == (
        "nrow\tncol\trow_type\tcol_type\tsame_mapping\tdata_bytes\n"
        f"4\t{len(cols)}\tPARCELS\tPARCELS\t{int(shared)}\t{x.nbytes}")
    assert "Inspection only" not in split(tmp_path, path)
    split(tmp_path, "-prefix", "net", path, *(["-tsv"] if tsv else []))
    matrix = tmp_path/("net.tsv" if tsv else "net.1D")
    header = matrix.read_text().splitlines()
    if tsv:
        assert header[0].split("\t") == list(cols.name)
    else:
        assert header[:2] == ['# ColumnLabels = "' + ' ; '.join(cols.name) + '"',
                              '# RowLabels = "' + ' ; '.join(rows.name) + '"']
    np.testing.assert_array_equal(np.loadtxt(matrix, skiprows=int(tsv), ndmin=2), x)
    for field, axis in (("Row", rows), ("Column", cols)):
        table = tmp_path/f"net.{field.lower()}s.tsv"
        with open(table, newline="") as fp:
            entries = list(csv.DictReader(fp, delimiter="\t"))
        assert [int(e[field]) for e in entries] == list(range(len(axis)))
        assert [e["Parcel"] for e in entries] == list(axis.name)
        assert [int(e["Nvertices"]) for e in entries] == [
            sum(map(len, parts.values())) for parts in axis.vertices]
        assert [int(e["Nvoxels"]) for e in entries] == [len(v) for v in axis.voxels]
    assert len(list(tmp_path.glob("net.*"))) == 3
    assert (tmp_path/"net.columns.tsv").read_text() == split(tmp_path, "-parcel_table", path) + "\n"


def test_compare_mappings(tmp_path):
    """Equal lengths or names alone do not establish equal mappings."""
    a, b = parcel_axis(), parcel_axis()
    b.vertices[0]["CIFTI_STRUCTURE_CORTEX_LEFT"] = [4, 2]
    path = tmp_path/"compare.nii"
    save(path, a, b)
    assert split(tmp_path, "-same_mapping", path) == "0"
    b.vertices[0]["CIFTI_STRUCTURE_CORTEX_LEFT"] = [1, 4]
    save(path, a, b)
    assert split(tmp_path, "-same_mapping", path) == "1"
    left = models()[1]
    save(path, left, left[::-1])
    assert split(tmp_path, "-same_mapping", path) == "0"
    save(path, left, left)
    assert split(tmp_path, "-same_mapping", path) == "1"


@pytest.mark.parametrize("axis", [0, 1])
def test_dconn_seeds(tmp_path, axis):
    """Verify both seed directions against independent asymmetric matrix slices."""
    thal, left, stem, right = models()
    target = thal + left + stem + right
    source = left + stem + right
    axes = (target, source) if axis else (source, target)
    path = tmp_path/"network.dconn.nii"
    x = save(path, *axes)
    report = split(tmp_path, "-info", path)
    assert "Seed extraction only" in report and "Same mapping: no" in report
    assert split(tmp_path, "-nrow", "-ncol", "-row_type", "-col_type", "-data_bytes", path) == (
        f"{x.shape[0]}\t{x.shape[1]}\tBRAIN_MODELS\tBRAIN_MODELS\t{x.nbytes}")
    flags = [] if axis else ["-seed_axis", "0"]
    split(tmp_path, "-prefix", "seed", "-seed_index", "1",
          "-seed_vertex", "CIFTI_STRUCTURE_CORTEX_RIGHT", "1", "-seed_ijk", "0", "2", "1",
          *flags, path)
    indices = [1, 5, 3]
    names = ["CORTEX_LEFT_vertex_0", "CORTEX_RIGHT_vertex_1", "BRAIN_STEM_ijk_0_2_1"]
    expected = x[:, indices].T if axis else x[indices, :]
    check_outputs(tmp_path/"seed", expected, target, False, names)
    with open(tmp_path/"seed.seeds.tsv", newline="") as fp:
        seeds = list(csv.DictReader(fp, delimiter="\t"))
    assert [e["Label"] for e in seeds] == names
    assert [int(e["Index"]) for e in seeds] == indices
    assert [int(e["Map"]) for e in seeds] == [0, 1, 2]
    assert all(int(e["SeedAxis"]) == axis for e in seeds)
    assert [e["Vertex"] for e in seeds] == ["0", "1", "NA"]
    assert [seeds[-1][k] for k in "IJK"] == ["0", "2", "1"]


@pytest.mark.parametrize("axis", [0, 1])
def test_dconn_shared_gzip(tmp_path, axis):
    """A shared mapping does not imply symmetry. Check scaling and omitted vertices."""
    thal, left, _, _ = models()
    b = left + thal
    path = tmp_path/"shared.dconn.nii"
    x = save(path, b, b, np.int16)
    raw = bytearray(path.read_bytes())
    struct.pack_into("<dd", raw, 176, -0.25, 7)
    with gzip.open(tmp_path/"shared.nii.gz", "wb") as fp:
        fp.write(raw)
    assert split(tmp_path, "-same_mapping", "shared.nii.gz") == "1"
    split(tmp_path, "-prefix", "s", "-seed_axis", str(axis), "-seed_vertex", "CORTEX_LEFT",
          "2", "shared.nii.gz")
    expected = (x[:, 2] if axis else x[2, :]) * -0.25 + 7
    g = nib.load(tmp_path/"s.L.func.gii")
    np.testing.assert_equal(g.darrays[0].data, [expected[1], 0, expected[2], 0, expected[0], 0])
    v = nib.load(tmp_path/"s.vol.nii.gz")
    assert v.shape == SHAPE
    np.testing.assert_equal(v.get_fdata()[tuple(thal.voxel.T)], expected[3:])


def test_dconn_bad_options_and_preflight(tmp_path):
    thal, left, _, _ = models()
    path = tmp_path/"network.nii"
    save(path, left, thal + left)
    for args in [(), ("-seed_axis", "0"), ("-seed_axis", "2", "-seed_index", "1"),
                 ("-seed_index", "5"), ("-seed_index", "0", "-seed_index", "-1"),
                 ("-seed_vertex", "CORTEX_LEFT", "1"), ("-seed_vertex", "CORTEX_RIGHT", "2"),
                 ("-seed_ijk", "0", "0", "0"), ("-seed_ijk", "3", "2", "3"),
                 ("-seed_index", "2", "-tsv"), ("-seed_index", "2", "-volume_only")]:
        split(tmp_path, "-prefix", "out", path, *args, error=True)
    split(tmp_path, "-seed_index", "2", path, error=True)
    assert list(tmp_path.iterdir()) == [path]
    sidecar = tmp_path/"out.seeds.tsv"
    sidecar.write_text("keep")
    split(tmp_path, "-prefix", "out", "-seed_index", "0", path, error=True)
    assert list(tmp_path.glob("out*")) == [sidecar] and sidecar.read_text() == "keep"
    save(path, AX.ScalarAxis(NAMES), left)
    split(tmp_path, "-prefix", "out", "-seed_index", "1", path, error=True)


def test_dconn_block_scan(tmp_path):
    """Select two strided rows across block boundaries, ignoring an unrelated outlier."""
    nr, nc = 800, 700
    rows = AX.BrainModelAxis.from_surface(np.arange(nr), nr, "CortexLeft")
    cols = AX.BrainModelAxis.from_surface(np.arange(nc)[::-1], nc, "CortexRight")
    data = np.arange(nr*nc, dtype=np.float64).reshape(nr, nc)
    data[2, 4] = 1e100
    path = tmp_path/"scan.dconn.nii"
    nib.save(AX.Cifti2Image(data, header=(rows, cols)), path)
    split(tmp_path, "-seed_axis", "0", "-seed_index", "799", "-seed_index", "1",
          "-prefix", "out", path)
    g = nib.load(tmp_path/"out.R.func.gii")
    np.testing.assert_array_equal(np.stack([d.data for d in g.darrays]), data[[799, 1], ::-1])
    split(tmp_path, "-seed_axis", "0", "-seed_index", "2", "-prefix", "bad", path, error=True)
    assert not list(tmp_path.glob("bad*"))


def test_dconn_different_grids(tmp_path):
    """Interpret IJK on the seed grid, and write the other axis's shape and transform."""
    mask = np.zeros((5, 6, 7), bool)
    mask[4, 5, 6] = mask[0, 1, 2] = True
    source = AX.BrainModelAxis.from_mask(mask, "BrainStem", np.eye(4))
    target = models()[0]
    path = tmp_path/"grids.dconn.nii"
    x = save(path, target, source)
    assert split(tmp_path, "-same_mapping", path) == "0"
    split(tmp_path, "-seed_ijk", "4", "5", "6", "-prefix", "out", path)
    img = nib.load(tmp_path/"out.vol.nii.gz")
    assert img.shape == SHAPE
    np.testing.assert_array_equal(img.affine, AFFINE)
    np.testing.assert_array_equal(img.get_fdata()[tuple(target.voxel.T)], x[:, 1])


def test_connectivity_header_only(tmp_path):
    """Inspect a large shared matrix without allocating its payload."""
    n = 91282
    b = AX.BrainModelAxis.from_surface(np.arange(n), n, "CortexLeft")
    xml = AX.Cifti2Header.from_axes((b, b)).to_xml()
    hdr = nib.Nifti2Header()
    hdr.set_data_dtype(np.float32)
    hdr.set_data_shape((1, 1, 1, 1, n, n))
    hdr.set_intent(3001, allow_unknown=True)
    hdr.extensions.append(nib.nifti1.Nifti1Extension(32, xml))
    hdr.set_data_offset(544 + hdr.extensions.get_sizeondisk())
    path = tmp_path/"header.dconn.nii"
    with path.open("wb") as fp:
        hdr.write_to(fp)
    assert split(tmp_path, "-same_mapping", "-data_bytes", path) == f"1\t{4*n*n}"
    split(tmp_path, "-prefix", "out", "-seed_index", "0", path, error=True)
    # A shared mapping must fit both dimensions, even without a data read.
    hdr.set_data_shape((1, 1, 1, 1, n-1, n))
    with path.open("wb") as fp:
        hdr.write_to(fp)
    split(tmp_path, "-info", path, error=True)
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("kind", ["dpconn", "pdconn"])
@pytest.mark.parametrize("subset", [False, True])
def test_mixed_connectivity(tmp_path, kind, subset):
    """Transposed storage must yield identical dense outputs, even for different grids."""
    thal, left, stem, right = models()
    dense = thal + left + stem + right
    parcels = parcel_axis()
    parcels.name[0] = "Both L+R"
    parcels.affine = np.diag([7, 8, 9, 1])
    parcels.volume_shape = (6, 7, 8)
    x = (100*np.arange(4)[:, None] + np.arange(8)).astype(np.float32)
    x[2, 4] = np.nan
    dp = kind == "dpconn"
    axes = (parcels, dense) if dp else (dense, parcels)
    path = tmp_path/f"rest.{kind}.nii"
    nib.save(AX.Cifti2Image(x if dp else x.T, header=axes), path)

    report = split(tmp_path, path)
    assert "4 scalar maps on 8 dense locations" in report
    assert "3 voxels on 3 x 4 x 5 grid" in report
    assert split(tmp_path, "-hdr", path).splitlines()[1].split("\t")[1:] == [
        kind, "4", "8", "NA", "3"]
    layout = ["4", "8", "PARCELS", "BRAIN_MODELS"] if dp else [
        "8", "4", "BRAIN_MODELS", "PARCELS"]
    assert split(tmp_path, "-nrow", "-ncol", "-row_type", "-col_type", "-nparcel",
                 "-nmap", "-nloc", "-nsurf", "-nvert", "-nvox", "-n3", "-d3",
                 "-structures", "-parcels", "-label", "-nlabels", path).split("\t") == (
        layout + ["4", "4", "8", "2", "5", "3", "3", "4", "5", "2", "3", "4",
                  "THALAMUS_LEFT|CORTEX_LEFT|BRAIN_STEM|CORTEX_RIGHT",
                  "|".join(parcels.name), "|".join(parcels.name), "NA"])
    rows = ['0\t"Both L+R"\t3\t2', '1\t"Right"\t1\t0',
            '2\t"Nucleus"\t0\t1', '3\t"Empty"\t0\t0']
    header = "Map\tIndex\tParcel\tNvertices\tNvoxels"
    assert split(tmp_path, "-parcel_table", path).splitlines() == [
        header, *(f"{i}\t{row}" for i, row in enumerate(rows))]

    args = ["-parcel_index", "2", "-parcel_name", "Both L+R", "-parcel_name", "Nucleus"]
    order = [2, 0, 2] if subset else [0, 1, 2, 3]
    split(tmp_path, "-prefix", "maps", "-vol_labels", path, *(args if subset else []))
    check_outputs(tmp_path/"maps", x[order], dense, False, names=list(parcels.name[order]))
    assert (tmp_path/"maps.parcels.tsv").read_text().splitlines() == [
        header, *(f"{i}\t{rows[j]}" for i, j in enumerate(order))]
    assert (tmp_path/"maps.vol.structures.nii.gz").is_file()
    assert not (tmp_path/"maps.1D").exists()


@pytest.mark.parametrize("kind", ["dpconn", "pdconn"])
def test_mixed_compressed(tmp_path, kind):
    """Scale once, preserve singleton geometry and honor component filters."""
    thal, left, _, _ = models()
    dense = left + thal
    parcels = parcel_axis()
    dp = kind == "dpconn"
    path = tmp_path/"input.nii"
    x = save(path, parcels, dense, np.int16) if dp else save(path, dense, parcels, np.int16).T
    raw = bytearray(path.read_bytes())
    struct.pack_into("<dd", raw, 176, -0.25, 7)
    with gzip.open(tmp_path/"input.nii.gz", "wb") as fp:
        fp.write(raw)
    expected = x * -0.25 + 7
    split(tmp_path, "-prefix", "v", "-volume_only", "-parcel_index", "3", "input.nii.gz")
    img = nib.load(tmp_path/"v.vol.nii.gz")
    assert img.shape == SHAPE
    np.testing.assert_equal(img.get_fdata()[tuple(thal.voxel.T)], expected[3, 3:])
    assert not list(tmp_path.glob("v.*.gii"))
    split(tmp_path, "-prefix", "s", "-surface_only", "-parcel_name", "Right",
          "-parcel_index", "0", "input.nii.gz")
    arrays = nib.load(tmp_path/"s.L.func.gii").darrays
    assert [a.meta["Name"] for a in arrays] == ["Right", "Bilateral"]
    np.testing.assert_equal(np.stack([a.data[left.vertex] for a in arrays]), expected[[1, 0], :3])
    assert not list(tmp_path.glob("s.vol.*"))


def test_mixed_selection_errors(tmp_path):
    """Reject ambiguous selectors and incompatible modes before publishing any files."""
    parcels = parcel_axis()
    parcels.name[0] = "Right"
    path = tmp_path/"mixed.nii"
    save(path, parcels, models()[1])
    save(tmp_path/"other.nii", parcels, parcels)
    for args in [("-parcel_index", "-1"), ("-parcel_index", "4"), ("-parcel_index", "1.5"),
                 ("-parcel_index",), ("-parcel_name",), ("-parcel_name", "Right"),
                 ("-parcel_name", "nucleus"), ("-seed_index", "0"), ("-tsv",),
                 ("-parcel_index", "1", "-seed_index", "0")]:
        split(tmp_path, path, "-prefix", "bad", *args, error=True)
    split(tmp_path, path, "-parcel_index", "1", error=True)
    split(tmp_path, "other.nii", "-prefix", "bad", "-parcel_index", "1", error=True)
    table = tmp_path/"bad.parcels.tsv"
    table.write_text("keep")
    split(tmp_path, path, "-prefix", "bad", "-parcel_index", "0", error=True)
    assert list(tmp_path.glob("bad*")) == [table] and table.read_text() == "keep"
    split(tmp_path, path, "-prefix", "good", "-parcel_index", "1")
    assert nib.load(tmp_path/"good.L.func.gii").darrays[0].meta["Name"] == "Right"


@pytest.mark.parametrize("kind", ["dpconn", "pdconn"])
def test_mixed_block_selection(tmp_path, kind):
    """Cross both the raw read and strided gather boundaries at a nonzero offset."""
    n = 8201
    dense = models()[1] + AX.BrainModelAxis.from_surface(np.arange(n), n, "CortexRight")
    parcels = AX.ParcelsAxis([f"P{i}" for i in range(64)],
                             [np.empty((0, 3), int) for _ in range(64)],
                             [{} for _ in range(64)])
    x = np.arange(64*len(dense), dtype=np.float64).reshape(64, -1)
    x[2, -1] = 1e100  # Only the selected parcels need to fit in float32.
    dp = kind == "dpconn"
    axes = (parcels, dense) if dp else (dense, parcels)
    path = tmp_path/"blocks.nii"
    nib.save(AX.Cifti2Image(x if dp else x.T, header=axes), path)
    split(tmp_path, "-prefix", "s", "-parcel_name", "P63", "-parcel_index", "1", path)
    arrays = nib.load(tmp_path/"s.R.func.gii").darrays
    np.testing.assert_equal(np.stack([a.data for a in arrays]), x[[63, 1], -n:])
    split(tmp_path, "-prefix", "bad", "-parcel_index", "2", path, error=True)
    assert not list(tmp_path.glob("bad*"))


@pytest.mark.parametrize("tsv", [False, True])
def test_plabel_export(tmp_path, tsv):
    """Preserve per-map keys, unused labels, and RGBA without dense padding."""
    tables = [
        {-3: ('Motor "A"', (1, .125, .25, .5)), 16777217: ("Visual", (0, 1, 0, 1)),
         7: ("Unused", (.33, 0, 1, 0))},
        {-3: ("Different", (0, .75, 1, 1)), 0: ("Other", (1, 1, 1, 0))},
    ]
    labels = AX.LabelAxis(["Networks", "Groups"], tables)
    x = np.array([[-3, 16777217, -3, 16777217], [0, -3, -3, 0]], np.int32)
    path = tmp_path/"input.nii"
    nib.save(AX.Cifti2Image(x, header=(labels, parcel_axis())), path)
    assert "2 label maps x 4 parcel columns" in split(tmp_path, path)
    assert split(tmp_path, "-type", "-nmap", "-nparcel", "-label", "-nlabels", path) == (
        "plabel\t2\t4\tNetworks|Groups\t3|2")
    split(tmp_path, "-prefix", "out", path, *(["-tsv"] if tsv else []))
    matrix = tmp_path/("out.tsv" if tsv else "out.1D")
    assert set(tmp_path.iterdir()) == {path, matrix, tmp_path/"out.maps.tsv",
                                      tmp_path/"out.labels.tsv", tmp_path/"out.parcels.tsv"}
    header = matrix.read_text().splitlines()
    if tsv:
        assert header[0].split("\t") == list(parcel_axis().name)
    else:
        assert header[0] == '# ColumnLabels = "Bilateral ; Right ; Nucleus ; Empty"'
        assert header[1] == '# RowLabels = "Networks ; Groups"'
    assert header[-2:] == ["\t".join(map(str, row)) for row in x]
    assert (tmp_path/"out.maps.tsv").read_text() == 'Row\tMap\n0\t"Networks"\n1\t"Groups"\n'
    assert (tmp_path/"out.parcels.tsv").read_text() == split(tmp_path, "-parcel_table", path) + "\n"
    text = (tmp_path/"out.labels.tsv").read_text()
    assert text == split(tmp_path, "-labeltable", path) + "\n"
    rows = list(csv.DictReader(io.StringIO(text), delimiter="\t"))
    assert len(rows) == 5
    for row, (i, key) in zip(rows, [(i, k) for i, t in enumerate(tables) for k in sorted(t)]):
        assert (int(row["Map"]), int(row["Key"])) == (i, key)
        name, rgba = tables[i][key]
        assert row["Name"] == name
        assert tuple(float(row[k]) for k in ("Red", "Green", "Blue", "Alpha")) == rgba


@pytest.mark.parametrize("bad", [0.5, 2, np.nan])
def test_plabel_invalid_key(tmp_path, bad):
    """A key valid only in a different map must also fail validation."""
    labels = AX.LabelAxis(["A", "B"], [{2: ("two", (1, 0, 0, 1))}, {1: ("one", (0, 1, 0, 1))}])
    x = np.array([[2, 2, 2, 2], [1, 1, 1, bad]], np.float64)
    path = tmp_path/"bad.plabel.nii"
    nib.save(AX.Cifti2Image(x, header=(labels, parcel_axis())), path)
    assert split(tmp_path, "-type", path) == "plabel"
    split(tmp_path, "-prefix", "out", path, error=True)
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("tsv", [False, True])
def test_sdseries_export(tmp_path, tsv):
    """Each scalar is a named signal with one value per time point."""
    names = ["motion", "signal 2", 'a;b "q"|x']
    series = AX.SeriesAxis(-.25, .625, 5)
    path = tmp_path/"signals.nii"
    x = save(path, series, AX.ScalarAxis(names), np.float64)
    report = split(tmp_path, path)
    assert "5 time points x 3 signal columns" in report and "Signal 1: signal 2" in report
    assert split(tmp_path, "-type", "-nmap", "-nloc", "-nparcel", "-tr", "-tstart",
                 "-label", "-nlabels", path) == (
        'sdseries\t5\t3\tNA\t0.625\t-0.25\tmotion|signal 2|a;b "q"\\|x\tNA')
    split(tmp_path, "-prefix", "out", path, *(["-tsv"] if tsv else []))
    matrix = tmp_path/("out.tsv" if tsv else "out.1D")
    columns = tmp_path/"out.scalars.tsv"
    files = {path, matrix, columns}
    assert list(csv.reader(columns.read_text().splitlines(), delimiter="\t")) == (
        [["Column", "Scalar"]] + [[str(i), name] for i, name in enumerate(names)])
    lines = matrix.read_text().splitlines()
    if tsv:
        assert lines[0] == "motion\tsignal 2\ta%3Bb %22q%22|x"
        timing = tmp_path/"out.timing.tsv"
        files.add(timing)
        assert timing.read_text() == "StartSeconds\tTRSeconds\n-0.25\t0.625\n"
    else:
        assert lines[:3] == ['# ColumnLabels = "motion ; signal 2 ; a%3Bb %22q%22|x"',
                             '# RowTR = "0.625"', '# CIFTISeriesStart = "-0.25"']
    assert set(tmp_path.iterdir()) == files
    np.testing.assert_equal(np.loadtxt(matrix, skiprows=int(tsv)), x)
    values = subprocess.check_output(["1dcat", str(matrix) + ("[motion]" if tsv else "[0]")],
                                     text=True)
    np.testing.assert_equal(np.fromstring(values, sep=" "), x[:, 0])


def test_sdseries_restrictions(tmp_path):
    """Descending time axes are inspection-only. Spatial flags require dense data."""
    path = tmp_path/"input.sdseries.nii"
    signals = AX.ScalarAxis(["component"])
    save(path, AX.SeriesAxis(0, -1, 3), signals)
    assert "Inspection only" in split(tmp_path, path)
    split(tmp_path, "-prefix", "bad", path, error=True)
    save(path, AX.SeriesAxis(0, .5, 3), signals)
    for flag in ["-surface_only", "-volume_only", "-vol_labels"]:
        split(tmp_path, "-prefix", "bad", flag, path, error=True)
    split(tmp_path, "-parcel_table", path, error=True)
    split(tmp_path, "-labeltable", path, error=True)
    assert list(tmp_path.iterdir()) == [path]
    existing = tmp_path/"out.scalars.tsv"
    existing.write_text("keep")
    split(tmp_path, "-prefix", "out", path, error=True)
    assert list(tmp_path.glob("out*")) == [existing] and existing.read_text() == "keep"


def test_series_queries(tmp_path):
    """The generic fields report normalized units for series only."""
    left = models()[1]
    save(tmp_path/"time.nii", AX.SeriesAxis(-.5, .72, 3), left)
    save(tmp_path/"freq.nii", AX.SeriesAxis(1, .25, 3, "HERTZ"), left)
    save(tmp_path/"map.nii", AX.ScalarAxis(NAMES), left)
    result = split(tmp_path, "-hdr", "-iname", "-series_unit", "-series_start",
                   "-series_step", "-tstart", "-tr", "time.nii", "freq.nii", "map.nii")
    assert result.splitlines() == [
        "iname\tseries_unit\tseries_start\tseries_step\ttstart\ttr",
        "time.nii\tSECOND\t-0.5\t0.72\t-0.5\t0.72",
        "freq.nii\tHERTZ\t1\t0.25\tNA\tNA",
        "map.nii\tNA\tNA\tNA\tNA\tNA",
    ]


def check_coordinates(path, axis, names):
    """The sidecar keeps numeric coordinates independently of display precision."""
    with path.open(newline="") as fp:
        rows = list(csv.DictReader(fp, delimiter="\t"))
    assert [int(r["Row"]) for r in rows] == list(range(len(axis)))
    assert [r["Map"] for r in rows] == names
    assert all(r["Unit"] == axis.unit and float(r["Step"]) == axis.step for r in rows)
    np.testing.assert_allclose([float(r["Value"]) for r in rows], axis.time, rtol=1e-15)


@pytest.mark.parametrize("unit,start,step,names", [
    ("HERTZ", .01, .01, ["0.01_Hz", "0.02_Hz", "0.03_Hz"]),
    ("METER", .5, -.25, ["0.5_m", "0.25_m", "0_m"]),
    ("RADIAN", -1.5, .75, ["-1.5_rad", "-0.75_rad", "0_rad"]),
])
def test_dense_non_time_series(tmp_path, unit, start, step, names):
    """A non-time dtseries becomes a scalar bucket with matching GIFTI labels."""
    thal, left, stem, right = models()
    dense = thal + left + stem + right
    path = tmp_path/"sample.dtseries.nii"
    axis = AX.SeriesAxis(start, step, len(names), unit)
    x = save(path, axis, dense)
    report = split(tmp_path, path)
    assert "Scalar maps" in report and names[0] in report and names[-1] in report
    assert "TR " not in report and "Inspection only" not in report
    assert split(tmp_path, "-type", "-nmap", "-label", path) == "dtseries\t3\t" + "|".join(names)
    split(tmp_path, "-prefix", "out", path)
    check_outputs(tmp_path/"out", x, dense, False, names=names)
    check_coordinates(tmp_path/"out.maps.tsv", axis, names)
    g = nib.load(tmp_path/"out.L.func.gii")
    assert all(a.intent == 0 for a in g.darrays) and "TimeStart" not in g.meta
    v = nib.load(tmp_path/"out.vol.nii.gz")
    assert v.header["intent_code"] == 0 and v.header["toffset"] == 0


@pytest.mark.parametrize("tsv", [False, True])
@pytest.mark.parametrize("signals", [False, True])
def test_non_time_matrix(tmp_path, tsv, signals):
    """Coordinate labels apply to rows. Parcel or signal names stay on columns."""
    cols = AX.ScalarAxis(["A", "B"]) if signals else parcel_axis()
    axis = AX.SeriesAxis(2, -.5, 3, "HERTZ")
    path = tmp_path/"spec.nii"
    x = save(path, axis, cols, np.float64)
    names = ["2_Hz", "1.5_Hz", "1_Hz"]
    assert split(tmp_path, "-type", path) == ("sdseries" if signals else "ptseries")
    assert split(tmp_path, "-label", path) == ("A|B" if signals else "|".join(names))
    assert "3 scalar maps" in split(tmp_path, path)
    split(tmp_path, "-prefix", "spec", path, *(["-tsv"] if tsv else []))
    matrix = tmp_path/("spec.tsv" if tsv else "spec.1D")
    lines = matrix.read_text().splitlines()
    if tsv:
        assert lines[0].split("\t") == list(cols.name)
    else:
        assert lines[0] == '# ColumnLabels = "' + " ; ".join(cols.name) + '"'
        assert lines[1] == '# RowLabels = "2_Hz ; 1.5_Hz ; 1_Hz"'
        assert "RowTR" not in matrix.read_text() and "CIFTISeriesStart" not in matrix.read_text()
    np.testing.assert_equal(np.loadtxt(matrix, skiprows=int(tsv)), x)
    assert (tmp_path/("spec.scalars.tsv" if signals else "spec.parcels.tsv")).is_file()
    assert not (tmp_path/"spec.timing.tsv").exists()
    check_coordinates(tmp_path/"spec.maps.tsv", axis, names)


def test_single_non_time_exponent(tmp_path):
    """Preserve a single sample's signed step and preflight its sidecar."""
    path = tmp_path/"single.nii"
    x = save(path, AX.SeriesAxis(250, -5, 1, "HERTZ"), models()[1])
    raw = path.read_bytes().replace(b'SeriesExponent="0"', b'SeriesExponent="-2"')
    path.write_bytes(raw.replace(b'SeriesStart="250', b'SeriesStart="25', 1))
    assert split(tmp_path, "-series_start", "-series_step", "-label", path) == (
        "0.25\t-0.05\t0.25_Hz")
    table = tmp_path/"out.maps.tsv"
    table.write_text("keep")
    split(tmp_path, "-prefix", "out", path, error=True)
    assert list(tmp_path.glob("out*")) == [table] and table.read_text() == "keep"
    split(tmp_path, "-prefix", "out", "-surface_only", "-overwrite", path)
    check_coordinates(table, AX.SeriesAxis(.25, -.05, 1, "HERTZ"), ["0.25_Hz"])
    data = nib.load(tmp_path/"out.L.func.gii").darrays[0]
    assert data.meta["Name"] == "0.25_Hz"
    np.testing.assert_equal(data.data[models()[1].vertex], x[0])


@pytest.mark.parametrize("kind", ["mixed", "surface", "volume"])
def test_create_dscalar(tmp_path, kind):
    """Round-trip ordered sparse models, scalar labels and true zero samples."""
    thal, left, stem, right = models()
    axis = {"mixed": thal + left + stem + right, "surface": right + left,
            "volume": stem + thal}[kind]
    master = tmp_path/"master.dscalar.nii"
    expected = save(master, AX.ScalarAxis(NAMES), axis)
    split(tmp_path, "-prefix", "part", master)
    args = ["-create", "dscalar", "-master", master]
    if kind != "volume":
        args += ["-right", "part.R.func.gii", "-left", "part.L.func.gii"]
    if kind != "surface":
        args += ["-volume", "part.vol.nii.gz"]
    split(tmp_path, *args, "-prefix", "out")
    result = tmp_path/"out.dscalar.nii"
    rebuilt = nib.load(result)
    assert rebuilt.nifti_header["intent_code"] == 3006
    assert rebuilt.get_data_dtype() == np.float32
    assert rebuilt.header.get_axis(1) == axis
    assert list(rebuilt.header.get_axis(0).name) == NAMES
    np.testing.assert_array_equal(rebuilt.get_fdata(), expected)
    assert split(tmp_path, "-type", "-label", result) == "dscalar\t" + "|".join(NAMES)
    split(tmp_path, "-prefix", "again", result)
    check_outputs(tmp_path/"again", expected, axis, False)
    original = result.read_bytes()
    split(tmp_path, *args, "-prefix", result, error=True)
    split(tmp_path, *args, "-overwrite", "-prefix", master, error=True)
    assert result.read_bytes() == original
    split(tmp_path, *args, "-overwrite", "-prefix", result)
    assert result.read_bytes() == original


def test_create_dscalar_changed_maps(tmp_path):
    """Only read the master header. Gather new data, ignoring nonzero padding."""
    thal, left, _, _ = models()
    axis = left + thal
    master = tmp_path/"run.dtseries.nii"
    save(master, AX.SeriesAxis(.25, .72, 7), axis)
    with master.open("r+b") as fp:
        fp.truncate(int(nib.Nifti2Header.from_fileobj(fp)["vox_offset"]))
    surface = nib.gifti.GiftiImage()
    for i in range(2):
        data = np.full(6, 99, np.float32)
        data[left.vertex] = [i, np.inf, np.nan]
        surface.add_gifti_data_array(nib.gifti.GiftiDataArray(data))
    nib.save(surface, tmp_path/"new.func.gii")
    data = np.full(SHAPE + (2,), -99, np.int16)
    data[tuple(thal.voxel.T)] = [[0, 1], [2, 3]]
    vol = nib.Nifti1Image(data, AFFINE)
    vol.header.set_slope_inter(.5, -1)
    nib.save(vol, tmp_path/"new.nii.gz")
    names = ['α & β < "x" >', "a~b ]]>"]
    (tmp_path/"names").write_bytes(("\r\n".join(names)).encode())
    split(tmp_path, "-create", "dscalar", "-volume", "new.nii.gz", "-metric",
          "CORTEX_LEFT", "new.func.gii", "-master", master, "-map_names", "names",
          "-prefix", "out.dscalar.nii")
    out = nib.load(tmp_path/"out.dscalar.nii")
    assert out.header.get_axis(1) == axis
    assert list(out.header.get_axis(0).name) == names
    np.testing.assert_array_equal(out.get_fdata(),
                                  [[0, np.inf, np.nan, -1, 0],
                                   [1, np.inf, np.nan, -.5, .5]])


def test_create_dscalar_failures(tmp_path):
    """Invalid components and mixed modes must leave an existing output intact."""
    thal, left, _, _ = models()
    save(tmp_path/"in.nii", AX.ScalarAxis(NAMES), thal + left)
    split(tmp_path, "-prefix", "p", "in.nii")
    args = ["-create", "dscalar", "-master", "in.nii"]
    a = ["-left", "p.L.func.gii"]
    b = ["-volume", "p.vol.nii.gz"]
    result = tmp_path/"out.dscalar.nii"
    result.write_bytes(b"old")
    affine = AFFINE.copy()
    affine[0, 3] += 1
    for name, shape, grid in [("shift", SHAPE + (2,), affine),
                              ("count", SHAPE, AFFINE), ("size", (4, 4, 5, 2), AFFINE)]:
        nib.save(nib.Nifti1Image(np.zeros(shape, np.float32), grid), tmp_path/f"{name}.nii")
    g = nib.load(tmp_path/"p.L.func.gii")
    g.darrays[0].meta["Name"] = "conflict"
    nib.save(g, tmp_path/"conflict.func.gii")
    g.meta["AnatomicalStructurePrimary"] = "CortexRight"
    nib.save(g, tmp_path/"wrong.func.gii")
    g = nib.gifti.GiftiImage(darrays=[nib.gifti.GiftiDataArray(np.zeros(3, np.float32))])
    nib.save(g, tmp_path/"short.func.gii")
    (tmp_path/"badnames").write_text("one\n")
    (tmp_path/"badxml").write_bytes(b"one\nbad\x01name\n")
    failure = run_split(tmp_path, *args, *a, *b, "-map_names", "badxml", "-dry_run", error=True)
    assert not failure.stdout and "XML" in failure.stderr
    vector = nib.Nifti1Image(np.zeros(SHAPE + (1, 2), np.float32), AFFINE)
    vector.header.set_intent("vector")
    nib.save(vector, tmp_path/"vector.nii")
    cases = [a, b, a+a+b, a+b+["-split"], a+b+["-type"], a+b+["in.nii"],
             a+b+["-map_names", "badxml"], a+["-volume", "vector.nii"],
             a+b+["-map_names", "badnames"], a+b+["-right", "p.L.func.gii"]]
    cases.extend(a + ["-volume", f"{name}.nii"] for name in ("shift", "count", "size"))
    cases.extend(b + ["-left", f"{name}.func.gii"] for name in ("conflict", "wrong", "short"))
    for case in cases:
        split(tmp_path, *args, *case, "-overwrite", "-prefix", result, error=True)
        assert result.read_bytes() == b"old"
        assert not list(tmp_path.glob("*.tmp.*"))
    (tmp_path/"names").write_text("x\ny\n")
    split(tmp_path, *args, *b, "-left", "conflict.func.gii", "-map_names", "names",
          "-overwrite", "-prefix", result)
    assert split(tmp_path, "-label", result) == "x|y"


@pytest.mark.parametrize("form", ["sform", "qform"])
def test_create_dscalar_grid_units(tmp_path, form):
    """A single unnamed map on a rotated grid, with metre input and mm output."""
    axis = models()[0]
    angle = np.deg2rad(27)
    axis.affine = np.array([[2*np.cos(angle), -3*np.sin(angle), 0, -37.5],
                            [2*np.sin(angle), 3*np.cos(angle), 0, 28.375],
                            [0, 0, 4, 12.5], [0, 0, 0, 1]])
    master = tmp_path/"master.nii"
    save(master, AX.ScalarAxis(["unused"]), axis)
    metres = axis.affine.copy()
    metres[:3] /= 1000
    data = np.zeros(SHAPE, np.float32)
    data[tuple(axis.voxel.T)] = [np.nan, 25]
    image = nib.Nifti1Image(data, metres)
    image.header.set_xyzt_units("meter")
    image.set_qform(metres, code=int(form == "qform"))
    image.set_sform(metres, code=int(form == "sform"))
    nib.save(image, tmp_path/"vol.nii")
    args = ["-create", "dscalar", "-master", master, "-volume", "vol.nii", "-prefix", "out"]
    split(tmp_path, *args)
    rebuilt = nib.load(tmp_path/"out.dscalar.nii")
    assert list(rebuilt.header.get_axis(0).name) == ["map_0"]
    # NiBabel serializes the master affine to ten decimal places. Require
    # exact preservation of the numbers actually present in the XML.
    np.testing.assert_array_equal(rebuilt.header.get_axis(1).affine,
                                  nib.load(master).header.get_axis(1).affine)
    np.testing.assert_array_equal(rebuilt.get_fdata(), [[np.nan, 25]])
    with (tmp_path/"vol.nii").open("r+b") as fp:
        fp.truncate(360)
    split(tmp_path, *args, "-overwrite", error=True)
    np.testing.assert_array_equal(nib.load(tmp_path/"out.dscalar.nii").get_fdata(),
                                  [[np.nan, 25]])


def test_create_dtseries_and_coverage(tmp_path):
    """Check master order, fresh order and coverage independently of signal."""
    thal, left, stem, right = models()
    dense = thal + left + stem + right
    source = tmp_path/"run.dtseries.nii"
    series = AX.SeriesAxis(-.25, .72, 3)
    x = save(source, series, dense)
    split(tmp_path, "-prefix", "p", "-vol_labels", source)
    args = ["-create", "dtseries", "-right", "p.R.func.gii", "-volume", "p.vol.nii.gz",
            "-left", "p.L.func.gii"]
    split(tmp_path, *args, "-master", source, "-prefix", "same")
    same = nib.load(tmp_path/"same.dtseries.nii")
    assert same.header.get_axis(0) == series and same.header.get_axis(1) == dense
    np.testing.assert_array_equal(same.get_fdata(), x)
    assert same.nifti_header["intent_code"] == 3002

    masks = ["-right_roi", "p.R.roi.shape.gii", "-left_roi", "p.L.roi.shape.gii",
             "-vol_structures", "p.vol.structures.nii.gz", "p.vol.structures.tsv"]
    preview = split(tmp_path, *args, *masks, "-dry_run", "-prefix", "fresh")
    assert "SERIES 3 x BRAIN_MODELS 8" in preview and "step" in preview
    assert not (tmp_path/"fresh.dtseries.nii").exists()
    split(tmp_path, *args, *masks, "-prefix", "fresh")
    fresh = nib.load(tmp_path/"fresh.dtseries.nii")
    order = [3, 4, 2, 7, 6, 0, 1, 5]
    assert fresh.header.get_axis(0) == series
    assert fresh.header.get_axis(1) == dense[order]
    np.testing.assert_array_equal(fresh.get_fdata(), x[:, order])
    assert split(tmp_path, "-hdr", "-same_brain_models", source, "same.dtseries.nii",
                 "fresh.dtseries.nii") == "same_brain_models\n1\n0"
    for bad in [[], masks + ["-master", source], masks + ["-all_vertices"],
                masks[:2] + masks[4:], ["-master", source, "-series", "0", "0", "SECOND"]]:
        split(tmp_path, *args, *bad, "-prefix", "bad", error=True)
    (tmp_path/"p.vol.structures.tsv").write_text("ID\tStructure\n1\tBRAIN_STEM\n")
    split(tmp_path, *args, *masks, "-prefix", "bad", error=True)
    assert not (tmp_path/"bad.dtseries.nii").exists()


def test_create_time_units_and_conflicts(tmp_path):
    """A master never implies timing. Convert ms and reject inconsistent starts."""
    thal, left, _, _ = models()
    source = tmp_path/"in.nii"
    save(source, AX.SeriesAxis(1.5, .72, 2), thal + left)
    split(tmp_path, "-prefix", "p", source)
    vol = nib.load(tmp_path/"p.vol.nii.gz")
    vol.header.set_xyzt_units("mm", "msec")
    vol.header["pixdim"][4] = 720
    vol.header["toffset"] = 1500
    nib.save(vol, tmp_path/"ms.nii")
    args = ["-create", "dtseries", "-volume", "ms.nii", "-master", source,
            "-left", "p.L.func.gii"]
    split(tmp_path, *args, "-prefix", "ms")
    assert split(tmp_path, "-tr", "-tstart", "ms.dtseries.nii") == "0.72\t1.5"
    vol.header["toffset"] = 0
    nib.save(vol, tmp_path/"ms.nii")
    split(tmp_path, *args, "-prefix", "bad", error=True)
    split(tmp_path, *args, "-series", "-.125", "2", "HERTZ", "-prefix", "hz")
    assert nib.load(tmp_path/"hz.dtseries.nii").header.get_axis(0) == AX.SeriesAxis(2, -.125, 2, "HERTZ")
    g = nib.load(tmp_path/"p.L.func.gii")
    del g.meta["TimeStep"]
    nib.save(g, tmp_path/"missing.func.gii")
    split(tmp_path, "-create", "dtseries", "-left", "missing.func.gii", "-all_vertices",
          "-prefix", "bad", error=True)


def test_create_surface_wall(tmp_path):
    """The wall complement keeps zeros and unmasked vertices in mesh order."""
    def metric(name, data):
        a = nib.gifti.GiftiDataArray(np.asarray(data, np.float32))
        nib.save(nib.gifti.GiftiImage(darrays=[a]), tmp_path/name)

    metric("v.func.gii", [0, 3, 8, 0])
    metric("wall.shape.gii", [0, 1, 0, 1])
    args = ["-create", "dscalar", "-left", "v.func.gii"]
    split(tmp_path, *args, "-left_wall", "wall.shape.gii", "-prefix", "kept")
    kept = nib.load(tmp_path/"kept.dscalar.nii")
    np.testing.assert_array_equal(kept.header.get_axis(1).vertex, [0, 2])
    np.testing.assert_array_equal(kept.get_fdata(), [[0, 8]])
    split(tmp_path, *args, "-all_vertices", "-prefix", "full")
    assert nib.load(tmp_path/"full.dscalar.nii").shape == (1, 4)
    for mask in ([0]*4, [1, 0], [0, 1, np.nan, 1], [0, 1, -1, 0]):
        metric("bad.shape.gii", mask)
        split(tmp_path, *args, "-left_roi", "bad.shape.gii", "-prefix", "bad", error=True)


def test_masks_only_header(tmp_path):
    thal, left, _, _ = models()
    path = tmp_path/"seeds.dconn.nii"
    save(path, left, thal + left)
    with path.open("r+b") as f:
        f.truncate(nib.load(path).dataobj.offset)
    split(tmp_path, "-masks_only", "-vol_labels", "-prefix", "roi", path)
    assert sorted(p.name for p in tmp_path.glob("roi.*")) == [
        "roi.L.roi.shape.gii", "roi.vol.roi.nii.gz", "roi.vol.structures.nii.gz",
        "roi.vol.structures.tsv"]
    assert nib.load(tmp_path/"roi.vol.roi.nii.gz").get_fdata().sum() == 2


@pytest.mark.parametrize("kind", ["dconn", "pconn", "pscalar", "ptseries", "sdseries", "plabel"])
def test_matrix_creation(tmp_path, kind):
    """Check asymmetry, orientation, metadata, exact keys and row lengths."""
    parcels = parcel_axis()
    scalar = AX.ScalarAxis(NAMES)
    series = AX.SeriesAxis(.125, .25, 3)
    labels = AX.LabelAxis(NAMES, [{k: (str(k), (0, 1, 0, 1)) for k in range(100*i, 100*i+4)}
                                  for i in (0, 1)])
    axes = {"pconn": (parcels, parcels[1:3]), "pscalar": (scalar, parcels),
            "ptseries": (series, parcels), "sdseries": (series, scalar),
            "plabel": (labels, parcels), "dconn": (models()[1], models()[0])}[kind]
    source = tmp_path/f"source.{kind}.nii"
    x = save(source, *axes)
    args = ["-create", kind, "-master", source, "-matrix"]
    for ext in ("1D", "tsv"):
        if kind == "dconn":
            np.savetxt(tmp_path/f"x.{ext}", x, delimiter="\t", header="a\tb" if ext == "tsv" else "")
        else:
            split(tmp_path, "-prefix", "x", source, "-overwrite", *(["-tsv"] if ext == "tsv" else []))
        split(tmp_path, *args, f"x.{ext}", "-prefix", ext)
        actual = nib.load(tmp_path/f"{ext}.{kind}.nii")
        for i in (0, 1):
            assert actual.header.get_axis(i) == axes[i]
        np.testing.assert_array_equal(actual.get_fdata(), x)
    if kind == "dconn":
        # A TSV with space-separated data or an empty field must fail.
        for line in ("1 2", "1\t\t2"):
            (tmp_path/"bad.tsv").write_text("a\tb\n" + (line + "\n") * len(x))
            split(tmp_path, *args, "bad.tsv", "-prefix", "bad", error=True)
    else:
        lines = (tmp_path/"x.tsv").read_text().splitlines()
        lines[0] = "wrong" + lines[0]
        (tmp_path/"bad.tsv").write_text("\n".join(lines))
        split(tmp_path, *args, "bad.tsv", "-prefix", "bad", error=True)
    np.savetxt(tmp_path/"bad.1D", x[:, :-1])
    split(tmp_path, *args, "bad.1D", "-prefix", "bad", error=True)


@pytest.mark.parametrize("kind", ["pscalar", "ptseries"])
def test_matrix_1d_preamble(tmp_path, kind):
    """A comment must never disable label, column order or timing checks."""
    parcels = parcel_axis()
    axis = AX.ScalarAxis(NAMES) if kind == "pscalar" else AX.SeriesAxis(.125, .25, 3)
    source = tmp_path/f"input.{kind}.nii"
    x = save(source, axis, parcels)
    split(tmp_path, "-prefix", "p", source)
    lines = (tmp_path/"p.1D").read_text().splitlines(keepends=True)
    header, data = lines[:-len(x)], lines[-len(x):]
    path = tmp_path/"edited.1D"
    args = ["-create", kind, "-master", source, "-matrix", path]
    failure = run_split(tmp_path, *args, "-dry_run", error=True)
    assert not failure.stdout and str(path) in failure.stderr

    dest = tmp_path/f"result.{kind}.nii"
    for prefix in ("", "\n# edited\n" + "# note\n".join(header)):
        path.write_text(prefix + "".join(data))
        split(tmp_path, *args, "-overwrite", "-prefix", dest)
        result = nib.load(dest)
        assert result.header.get_axis(0) == axis
        assert result.header.get_axis(1) == parcels
        np.testing.assert_array_equal(result.get_fdata(), x)

    original = dest.read_bytes()
    swapped = header[0].replace("Bilateral ; Right", "Right ; Bilateral")
    assert swapped != header[0]
    for lead in ("", "\n", "# edited\n"):
        path.write_text(lead + swapped + "".join(header[1:]))
        with path.open("a") as fp:
            np.savetxt(fp, x[:, [1, 0, 2, 3]])
        failure = run_split(tmp_path, *args, "-overwrite", "-prefix", dest, error=True)
        assert "ColumnLabels" in failure.stderr and dest.read_bytes() == original

    for fields in (header[:1], header + header[:1], header[:1] + ['# RowLabels = "wrong"\n']):
        path.write_text("# edited\n" + "".join(fields + data))
        split(tmp_path, *args, "-dry_run", error=True)
    path.write_text("".join(data + header))
    split(tmp_path, *args, "-dry_run", error=True)
    if kind == "ptseries":
        path.write_text("\n" + "".join(lines).replace('RowTR = "0.25"', 'RowTR = "2"'))
        failure = run_split(tmp_path, *args, "-dry_run", error=True)
        assert "RowTR" in failure.stderr


@pytest.mark.parametrize("kind", ["pdconn", "dpconn"])
def test_mixed_creation(tmp_path, kind):
    thal, left, _, _ = models()
    axes = (parcel_axis(), thal + left)
    if kind == "pdconn":
        axes = axes[::-1]
    source = tmp_path/"input.nii"
    x = save(source, *axes)
    split(tmp_path, "-prefix", "p", source)
    split(tmp_path, "-create", kind, "-master", source, "-volume", "p.vol.nii.gz",
          "-left", "p.L.func.gii", "-prefix", "result")
    actual = nib.load(tmp_path/f"result.{kind}.nii")
    for i in (0, 1):
        assert actual.header.get_axis(i) == axes[i]
    np.testing.assert_array_equal(actual.get_fdata(), x)
    # A complete matrix always follows XML order, even for pdconn.
    np.savetxt(tmp_path/"matrix.1D", x)
    split(tmp_path, "-create", kind, "-master", source, "-matrix", "matrix.1D",
          "-prefix", "table")
    table = nib.load(tmp_path/f"table.{kind}.nii")
    for i in (0, 1):
        assert table.header.get_axis(i) == axes[i]
    np.testing.assert_array_equal(table.get_fdata(), x)


def test_create_labels_tsv(tmp_path):
    """Explicit single-map table, non-float32 key, and invalid definitions."""
    b = models()[1]
    table = {0: ("???", (0, 0, 0, 0)), 16777217: ('a "b"\t& c', (.123456789, 1, 0, 1))}
    axis = AX.LabelAxis(["lab"], [table])
    x = np.array([[0, 16777217, 0]], np.int32)
    source = tmp_path/"large.dlabel.nii"
    nib.save(AX.Cifti2Image(x, header=(axis, b)), source)
    split(tmp_path, "-prefix", "p", source)
    args = ["-create", "dlabel", "-left", "p.L.label.gii", "-master", source,
            "-label_table", "p.labels.tsv"]
    split(tmp_path, *args, "-prefix", "out")
    actual = nib.load(tmp_path/"out.dlabel.nii")
    assert actual.get_data_dtype() == np.int32
    assert list(actual.header.get_axis(0).name) == ["lab"]
    assert actual.header.get_axis(0).label[0] == table
    np.testing.assert_array_equal(actual.get_fdata(), x)
    path = tmp_path/"p.labels.tsv"
    original = path.read_text()
    for invalid in (original.replace("16777217", "3"), original.replace("16777217", "0"),
                    original.replace('""b""', '""q""')):
        path.write_text(invalid)
        split(tmp_path, *args, "-prefix", "bad", error=True)


def test_project_volume(tmp_path):
    """A non-axis-aligned-in-storage ramp is linear in RAS coordinates."""
    ijk = np.array([[.25, 1.5, .5], [1, 0, 2], [1.5, 2, 2.5]])
    xyz = nib.affines.apply_affine(AFFINE, ijk).astype("f4")
    pts = nib.gifti.GiftiDataArray(xyz, intent="pointset")
    mesh = nib.gifti.GiftiImage(darrays=[pts])
    mesh.meta["AnatomicalStructurePrimary"] = "CortexRight"
    nib.save(mesh, tmp_path/"mid.surf.gii")
    i, j, k, t = np.indices(SHAPE + (2,))
    v = nib.Nifti1Image((i+10*j+100*k+1000*t).astype("i2"), AFFINE)
    v.header.set_xyzt_units("mm", "sec")
    v.header["pixdim"][4] = .75
    nib.save(v, tmp_path/"v.nii")
    args = ["-project", "v.nii", "-surface", "mid.surf.gii", "-prefix", "out"]
    split(tmp_path, *args)
    g = nib.load(tmp_path/"out.func.gii")
    assert g.meta["AnatomicalStructurePrimary"] == "CortexRight"
    assert float(g.meta["TimeStep"]) == .75
    for t, da in enumerate(g.darrays):
        np.testing.assert_array_equal(da.data, ijk @ [1, 10, 100] + 1000*t)
    failure = run_split(tmp_path, "-project", "v.nii", "-surface", "out.func.gii",
                        "-prefix", "bad", error=True)
    assert "POINTSET" in failure.stderr and "out.func.gii" in failure.stderr
    bad = v.get_fdata(dtype=np.float32)
    bad[0, 0, 0, 1] = np.nan
    nib.save(nib.Nifti1Image(bad, AFFINE), tmp_path/"nan.nii")
    failure = run_split(tmp_path, "-project", "nan.nii", *args[2:], "-overwrite", error=True)
    assert "nan.nii" in failure.stderr and "brick 1, voxel 0" in failure.stderr
    pts.data[0, 0] = 1000
    nib.save(mesh, tmp_path/"mid.surf.gii")
    split(tmp_path, *args, "-overwrite", error=True)
    np.testing.assert_array_equal(nib.load(tmp_path/"out.func.gii").darrays[0].data, g.darrays[0].data)


def test_create_large_series(tmp_path):
    """Cross the 16 MiB scratch threshold and verify the short last tile."""
    shape = (128, 128, 2, 131)
    x = np.arange(np.prod(shape), dtype=np.float32).reshape(shape, order="F")
    data = nib.Nifti1Image(x, np.eye(4))
    data.header.set_xyzt_units("mm", "sec")
    data.header["pixdim"][4] = .5
    nib.save(data, tmp_path/"v.nii")
    ids = nib.Nifti1Image(np.ones(shape[:3], np.int16), np.eye(4))
    ids.header.set_xyzt_units("mm")
    nib.save(ids, tmp_path/"id.nii")
    (tmp_path/"id.tsv").write_text("ID\tStructure\n1\tOTHER\n")
    split(tmp_path, "-create", "dtseries", "-volume", "v.nii", "-vol_structures",
          "id.nii", "id.tsv", "-prefix", "long")
    result = nib.load(tmp_path/"long.dtseries.nii")
    assert result.header.get_axis(0) == AX.SeriesAxis(0, .5, shape[-1])
    np.testing.assert_array_equal(np.asanyarray(result.dataobj), x.reshape(-1, shape[-1], order="F").T)

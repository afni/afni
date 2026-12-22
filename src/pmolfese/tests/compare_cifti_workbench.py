"""Direct Workbench comparison for 3dCIFTIsplit, run separately from pytest.

Run with the AFNI and Workbench binaries on PATH, plus NumPy, NiBabel and
pytest (for the shared fixture helpers). Supply --data DIR to include the
five CIFTI-2 examples from CiftiLib_data. No downloaded files are needed
for the synthetic cases. All outputs are temporary.
"""

import argparse
import csv
from pathlib import Path
import runpy
import shutil
import subprocess
import tempfile
import xml.etree.ElementTree as ET

import nibabel as nib
import numpy as np


ROOT = Path(__file__).resolve().parents[3]
AX = nib.cifti2
CHANNELS = ("Red", "Green", "Blue", "Alpha")


def run(*command):
    """Include diagnostics on failure without printing progress for each file."""
    proc = subprocess.run(command, capture_output=True, text=True)
    if proc.returncode:
        raise RuntimeError(f"{command}\n{proc.stdout}\n{proc.stderr}")
    return proc.stdout


def synthetic(directory):
    """Reuse sparse, interleaved surface and voxel models from the AFNI suite."""
    fixtures = runpy.run_path(str(ROOT / "tests/scripts/test_3dCIFTIsplit.py"))
    thal, left, stem, right = fixtures["models"]()
    dense = thal + left + stem + right
    parcels = fixtures["parcel_axis"]()
    series = AX.SeriesAxis(.25, .72, 3)
    names = AX.ScalarAxis(fixtures["NAMES"])
    for kind, axes in [
        ("dscalar", (names, dense)), ("dtseries", (series, dense)),
        ("dpconn", (parcels, dense)), ("pdconn", (dense, parcels)),
        ("dconn", (dense, dense)), ("ptseries", (series, parcels)),
        ("pscalar", (names, parcels)), ("sdseries", (series, names)),
        ("pconn", (parcels, parcels[1:3])),
    ]:
        path = directory / f"mixed.{kind}.nii"
        fixtures["save"](path, *axes)
        yield path

    # Nontrivial slope/intercept, with exactly representable scaled values.
    path = directory / "scaled.dscalar.nii"
    fixtures["save"](path, names, dense, np.int16)
    with path.open("r+b") as fp:
        header = nib.Nifti2Header.from_fileobj(fp)
        header.set_slope_inter(.125, -7.75)
        fp.seek(0)
        fp.write(header.binaryblock)
    yield path

    oblique = dense[:]
    a = np.deg2rad(27)
    oblique.affine = np.array([[2*np.cos(a), -3*np.sin(a), 0, -37.5],
                               [2*np.sin(a), 3*np.cos(a), 0, 28.375],
                               [0, 0, 4, 12.5], [0, 0, 0, 1]])
    path = directory / "oblique.dtseries.nii"
    fixtures["save"](path, AX.SeriesAxis(.01, .01, 3, "HERTZ"), oblique)
    yield path

    # Key 3 deliberately means different things on the two maps. A merged
    # GIFTI label table cannot represent both meanings under the original key.
    tables = [
        {0: ("???", (.25, .375, .7, 0)),
         3: ("A & B", (.123456789, .45678901, .987654, .65)),
         -4: ('S <T> "quoted"', (.3, .2, .1, 1)),
         22: ("Unused", (.9, .66, .5, .4))},
        {0: ("???", (0, 0, 0, 0)), 3: ("Cortex", (.5, .6, .7, 1)),
         9: ("Test", (.58, .72, .9, .5))},
    ]
    labels = AX.LabelAxis(fixtures["NAMES"], tables)
    data = np.array([[0, 3, -4, 3, 0, -4, 3, 0],
                     [9, 0, 3, 3, 9, 3, 0, 3]], np.float32)
    for kind, axis in [("dlabel", dense), ("plabel", parcels)]:
        path = directory / f"mixed.{kind}.nii"
        nib.save(AX.Cifti2Image(data[:, :len(axis)], header=(labels, axis)), path)
        yield path


def volume(path, axis):
    """Check the physical grid, then flatten only the trailing map dimensions."""
    im = nib.load(path)
    assert im.shape[:3] == axis.volume_shape
    assert im.header.get_xyzt_units()[0] == "mm"
    np.testing.assert_array_equal(im.affine, axis.affine.astype(np.float32))
    np.testing.assert_array_equal(im.header.get_zooms()[:3],
                                  nib.affines.voxel_sizes(axis.affine).astype(np.float32))
    return np.asanyarray(im.dataobj).reshape(*im.shape[:3], -1)


def surface(path, structure, size):
    """A GIFTI metric has a full vertex list but no mesh coordinates."""
    g = nib.load(path)
    assert g.meta["AnatomicalStructurePrimary"] == structure
    data = np.column_stack([d.data for d in g.darrays])
    assert data.shape[0] == size
    return data


def table(path):
    """Read every key, including the unassigned key omitted by WB text export."""
    if path.suffix == ".gii":
        return {e.key: (e.label, e.rgba) for e in nib.load(path).labeltable.labels}
    ext, = [e for e in nib.load(path).header.extensions if e.get_code() == 30]
    root = ET.fromstring(ext.content if hasattr(ext, "content") else ext.get_content())
    return {int(e.get("Key")): (e.text, tuple(float(e.get(c)) for c in CHANNELS))
            for e in root.findall("./VolumeInformation/LabelTable/Label")}


def compare_labels(wb, path, reference, source, exported, tmp):
    """Check names, color precision and Workbench's own readback of AFNI files."""
    actual, expected = table(path), table(reference)
    assert actual.keys() == expected.keys() == source.keys()
    delta = 0.0
    for key, (name, rgba) in source.items():
        assert actual[key][0] == expected[key][0] == name
        # Both GIFTI writers and WB's Caret XML use six significant digits.
        # AFNI's volume and TSV retain the original double precision channels.
        rounded = tuple(float(format(np.float32(x), ".6g")) for x in rgba)
        assert actual[key][1] == (rounded if path.suffix == ".gii" else rgba)
        assert expected[key][1] == rounded
        delta = max(delta, max(abs(a - b) for a, b in zip(actual[key][1], expected[key][1])))
    out = tmp / "readback.txt"
    if path.suffix == ".gii":
        run(wb, "-label-export-table", path, out)
    else:
        run(wb, "-volume-label-export-table", path, "1", out)
    assert out.read_bytes() == exported.read_bytes()
    return delta


def check_sidecar(path, labels, index=None):
    """Compare per-map TSV names, signed keys and RGBA to the input XML."""
    with path.open(newline="") as fp:
        rows = list(csv.DictReader(fp, delimiter="\t"))
    for i, expected in enumerate(labels.label):
        if index is not None and index != i:
            continue
        actual = {int(r["Key"]): (r["Name"], tuple(float(r[c]) for c in CHANNELS))
                  for r in rows if int(r.get("Map", i)) == i}
        assert actual == expected


def check_created(wb, afni, path, image, tmp, args):
    """Check both axes and every sample using two independent readers."""
    kind = path.name.split(".")[-2]
    actual = tmp/f"rebuilt.{kind}.nii"
    run(afni, "-create", kind, "-master", path, "-prefix", actual, *args)
    rebuilt = nib.load(actual)
    for i in (0, 1):
        assert rebuilt.header.get_axis(i) == image.header.get_axis(i), (path.name, i)
    expected = image.get_fdata()
    np.testing.assert_array_equal(rebuilt.get_fdata(), expected)
    converted = tmp/"rebuilt.nii"
    run(wb, "-cifti-convert", "-to-nifti", actual, converted)
    # WB packs long axes into multiple spatial dimensions, padding the
    # final slab to fit NIfTI-1. Undo that packing in i-fastest order.
    packed = nib.load(converted).get_fdata().reshape((-1, image.shape[0]), order="F")
    values = packed[:image.shape[1]].T
    np.testing.assert_array_equal(values, expected)
    print(f"PASS create {path.name}  {image.shape}")
    return actual


def compare_fresh(wb, afni, path, image, tmp):
    """Compare fresh mappings by anatomical location, independent of order."""
    axis = image.header.get_axis(1)
    af = tmp/"fresh.dscalar.nii"
    ref = tmp/"fresh-wb.dscalar.nii"
    create = [afni, "-create", "dscalar"]
    other = [wb, "-cifti-create-dense-scalar", ref]
    for structure in axis.nvertices:
        side, name = ("L", "left") if structure.endswith("_LEFT") else ("R", "right")
        metric, roi = tmp/f"af.{side}.func.gii", tmp/f"af.{side}.roi.shape.gii"
        create.extend([f"-{name}", metric, f"-{name}_roi", roi])
        other.extend([f"-{name}-metric", metric, f"-roi-{name}", roi])
    if axis.volume_shape:
        vol = tmp/"af.vol.nii.gz"
        create.extend(["-volume", vol])
        caret_args = [*create, "-structure_labels", tmp/"wb.parts.nii.gz"]
        create.extend(["-vol_structures", tmp/"af.vol.structures.nii.gz",
                       tmp/"af.vol.structures.tsv"])
        other.extend(["-volume", vol, tmp/"wb.parts.nii.gz"])
    run(*create, "-prefix", af)
    run(*other)

    def ordered(img):
        spatial = img.header.get_axis(1)
        assert spatial.nvertices == axis.nvertices and spatial.volume_shape == axis.volume_shape
        if spatial.volume_shape:
            np.testing.assert_array_equal(spatial.affine, axis.affine.astype(np.float32))
        keys = list(zip(spatial.name, spatial.vertex, map(tuple, spatial.voxel)))
        indices = sorted(range(len(keys)), key=keys.__getitem__)
        return sorted(keys), img.get_fdata()[:, indices]

    locations, values = ordered(image)
    outputs = [af, ref]
    if axis.volume_shape:
        caret = tmp/"caret.dscalar.nii"
        run(*caret_args, "-prefix", caret)
        outputs.append(caret)
    for file in outputs:
        keys, data = ordered(nib.load(file))
        assert keys == locations
        np.testing.assert_array_equal(data, values)
    print(f"PASS fresh {path.name}  {len(locations)} locations")


def compare_projection(wb, afni, tmp):
    """Test an affine ramp at fractional voxel coordinates on a tetrahedron."""
    grid = np.array([[0, -3, 0, -8], [-2, 0, 0, 11], [0, 0, 4, -3], [0, 0, 0, 1]])
    ijk = np.array([[.5, 1, 1], [1, 1.25, 1], [1, 1, 1.5], [1.5, 2.25, 2]])
    xyz = nib.affines.apply_affine(grid, ijk).astype("f4")
    faces = np.array([[0, 1, 2], [0, 2, 3], [0, 3, 1], [1, 3, 2]], "i4")
    mesh = nib.gifti.GiftiImage(darrays=[
        nib.gifti.GiftiDataArray(xyz, intent="pointset"),
        nib.gifti.GiftiDataArray(faces, intent="triangle")])
    mesh.meta["AnatomicalStructurePrimary"] = "CortexLeft"
    surf, vol = tmp/"mid.surf.gii", tmp/"ramp.nii"
    nib.save(mesh, surf)
    i, j, k = np.indices((3, 4, 5))
    nib.save(nib.Nifti1Image((i+10*j+100*k).astype("f4"), grid), vol)
    actual, reference = tmp/"sampled.func.gii", tmp/"reference.func.gii"
    run(afni, "-project", vol, "-surface", surf, "-prefix", actual)
    run(wb, "-volume-to-surface-mapping", vol, surf, reference, "-trilinear")
    for file in (actual, reference):
        np.testing.assert_array_equal(nib.load(file).agg_data(), ijk @ [1, 10, 100])
    print("PASS trilinear projection")


def compare_matrix(wb, afni, path, image, tmp):
    """WB packs XML axis 1 into spatial slots and axis 0 into frames."""
    ref = tmp / "reference.nii"
    run(wb, "-cifti-convert", "-to-nifti", path, ref)
    expected = nib.load(ref).get_fdata().reshape(image.shape[::-1]).T
    np.testing.assert_array_equal(expected, image.get_fdata())
    axis = image.header.get_axis(0)
    if isinstance(axis, AX.LabelAxis):
        for i, labels in enumerate(axis.label):
            out = tmp / f"parcel{i}.txt"
            run(wb, "-cifti-label-export-table", path, str(i + 1), out)
            # Workbench text omits ??? and rounds float channels to bytes.
            lines = out.read_text().splitlines()
            actual = {}
            for name, values in zip(lines[::2], lines[1::2]):
                key, *rgba = map(int, values.split())
                actual[key] = (name, rgba)
            assert actual == {
                k: (name, np.floor(np.float32(rgba)*255 + .5).astype(int).tolist())
                for k, (name, rgba) in labels.items() if name != "???"
            }
    for suffix in ("1D", "tsv"):
        prefix = tmp / ("out" + suffix)
        run(afni, "-prefix", prefix, path, *(["-tsv"] if suffix == "tsv" else []))
        actual = np.loadtxt(f"{prefix}.{suffix}", skiprows=int(suffix == "tsv"), ndmin=2)
        np.testing.assert_array_equal(actual, expected)
        if isinstance(axis, AX.LabelAxis):
            check_sidecar(tmp / f"{prefix.name}.labels.tsv", axis)
    check_created(wb, afni, path, image, tmp, ["-matrix", tmp/"out1D.1D"])
    print(f"PASS {path.name}  1D and TSV {expected.shape}")


def compare_structures(tmp, axis):
    """Compare voxel membership by structure name, independent of numeric IDs."""
    reference = volume(tmp / "wb.parts.nii.gz", axis)
    actual = volume(tmp / "af.vol.structures.nii.gz", axis)
    with (tmp / "af.vol.structures.tsv").open() as fp:
        ids = {r["Structure"]: int(r["ID"]) for r in csv.DictReader(fp, delimiter="\t")}
    entries = table(tmp / "wb.parts.nii.gz")
    names = {v[0]: k for k, v in entries.items() if v[0] != "???"}
    assert ids.keys() == names.keys()
    for name, key in ids.items():
        np.testing.assert_array_equal(actual == key, reference == names[name])


def report_shared_table(wb, path, tmp):
    """Show how a one-pass WB split resolves key 3 on the second synthetic map."""
    merged = tmp / "combined.label.gii"
    run(wb, "-cifti-separate", path, "COLUMN", "-label", "CORTEX_LEFT", merged)
    # Left vertex 0 has key 3 on both maps, with different names.
    name = table(merged)[int(nib.load(merged).darrays[1].data[0])][0]
    af = tmp / "af.map001.L.label.gii"
    actual = table(af)[int(nib.load(af).darrays[0].data[0])][0]
    assert actual == "Cortex"
    print(f"  Second map, left vertex 0: combined WB {name!r}, per-map AFNI {actual!r}")


def check_series(tmp, axis):
    """Compare timing with the source, reporting WB defaults independently."""
    actual = nib.load(tmp / "af.vol.nii.gz").header
    ref = nib.load(tmp / "wb.vol.nii.gz").header
    g = nib.load(tmp / "af.L.func.gii")
    if axis.unit == "SECOND":
        assert actual.get_xyzt_units()[1] == "sec"
        assert actual["pixdim"][4] == np.float32(axis.step)
        assert actual["toffset"] == np.float32(axis.start)
        assert float(g.meta["TimeStep"]) == axis.step
        assert float(g.meta["TimeStart"]) == axis.start
        print(f"  NIfTI TR/start: AFNI {actual['pixdim'][4]:g}/{actual['toffset']:g}, "
              f"WB {ref['pixdim'][4]:g}/{ref['toffset']:g} seconds")
    else:
        assert actual.get_xyzt_units()[1] == "unknown"
        assert "TimeStep" not in g.meta
        assert [d.meta["Name"] for d in g.darrays] == ["0.01_Hz", "0.02_Hz", "0.03_Hz"]


def compare_dscalar_creation(wb, afni, path, image, tmp, separation, components):
    """Rebuild the same split with both writers and let WB read AFNI's result."""
    axis = image.header.get_axis(1)
    names = list(image.header.get_axis(0).name)
    actual, reference = tmp/"af.dscalar.nii", tmp/"wb.dscalar.nii"
    create = [afni, "-create", "dscalar", "-master", path, "-prefix", actual]
    template = [wb, "-cifti-create-dense-from-template", path, reference]
    for structure in axis.nvertices:
        code = structure.removeprefix("CIFTI_STRUCTURE_")
        side = {"CORTEX_LEFT": "L", "CORTEX_RIGHT": "R"}[code]
        metric = tmp/f"af.{side}.func.gii"
        create.extend(["-metric", code, metric])
        template.extend(["-metric", code, metric])
    if axis.volume_shape:
        create.extend(["-volume", tmp/"af.vol.nii.gz"])
        template.extend(["-volume-all", tmp/"af.vol.nii.gz"])
    run(*create)
    run(*template)
    expected = image.get_fdata(dtype=np.float32)
    for output in (actual, reference):
        rebuilt = nib.load(output)
        assert rebuilt.header.get_axis(1) == axis
        np.testing.assert_array_equal(rebuilt.get_fdata(), expected)
    # Workbench template creation can substitute placeholder map names.
    assert list(nib.load(actual).header.get_axis(0).name) == names
    assert run(wb, "-file-information", actual, "-only-map-names").splitlines() == names
    run(wb, "-cifti-separate", actual, "COLUMN", *separation)
    for suffix, mask, read, args in components:
        for part in (suffix, mask):
            np.testing.assert_array_equal(read(tmp/f"wb.{part}", *args),
                                          read(tmp/f"af.{part}", *args))
    print(f"PASS create {path.name}  {len(names)} maps, {len(axis)} locations")


def compare_dense(wb, afni, path, image, tmp, target):
    """Compare full surfaces, grid, coverage and data for one dense direction."""
    dense = image.header.get_axis(target)
    other = image.header.get_axis(1 - target)
    labels = isinstance(other, AX.LabelAxis)
    direction = ["ROW", "COLUMN"][target]
    options = ["-vol_labels"] if dense.volume_shape else []
    selected = list(range(len(other)))
    if isinstance(other, AX.BrainModelAxis):
        # Only use the small synthetic dconn here. Read all seeds in reverse
        # to catch both a transpose and a change in the requested output order.
        selected.reverse()
        options.extend(["-seed_axis", str(1 - target)])
        for i in selected:
            options.extend(["-seed_index", str(i)])
    run(afni, "-prefix", tmp / "af", path, *options)
    if path.name == "mixed.dlabel.nii":
        report_shared_table(wb, path, tmp)
    components = []
    separation = []
    for structure, size in dense.nvertices.items():
        code = structure.removeprefix("CIFTI_STRUCTURE_")
        side = {"CORTEX_LEFT": "L", "CORTEX_RIGHT": "R"}[code]
        suffix = f"{side}.label.gii" if labels else f"{side}.func.gii"
        mask = f"{side}.roi.shape.gii"
        separation.extend(["-label" if labels else "-metric", code, tmp / f"wb.{suffix}",
                           "-roi", tmp / f"wb.{mask}"])
        components.append((suffix, mask, surface, (code.title().replace("_", ""), size)))
    if dense.volume_shape:
        separation.extend(["-volume-all", tmp / "wb.vol.nii.gz", "-roi", tmp / "wb.vol.roi.nii.gz",
                           "-label", tmp / "wb.parts.nii.gz"])
        components.append(("vol.nii.gz", "vol.roi.nii.gz", volume, (dense,)))

    max_delta = 0.0
    for i in range(len(other) if labels else 1):
        prefix = "af"
        source = path
        if labels:
            # Workbench shares one GIFTI table across arrays. Split the CIFTI
            # first so conflicting keys are compared under their original maps.
            source = tmp / f"map{i}.dlabel.nii"
            run(wb, "-cifti-merge", source, "-cifti", path, "-index", str(i + 1))
            exported = tmp / "original.txt"
            run(wb, "-cifti-label-export-table", path, str(i + 1), exported)
            if len(other) > 1:
                prefix = f"af.map{i:03}"
            check_sidecar(tmp / f"{prefix}.labels.tsv", other, i)
        run(wb, "-cifti-separate", source, direction, *separation)
        if dense.volume_shape:
            compare_structures(tmp, dense)
            if isinstance(other, AX.SeriesAxis):
                check_series(tmp, other)
        for suffix, mask, read, args in components:
            actual, ref = tmp / f"{prefix}.{suffix}", tmp / f"wb.{suffix}"
            np.testing.assert_array_equal(read(tmp / f"af.{mask}", *args),
                                          read(tmp / f"wb.{mask}", *args))
            expected = read(ref, *args)
            if not labels:
                expected = expected[..., selected]
            np.testing.assert_array_equal(read(actual, *args), expected)
            if read is surface and isinstance(other, (AX.ScalarAxis, AX.LabelAxis)):
                names = [other.name[i]] if labels else list(other.name)
                for output in (actual, ref):
                    assert [d.meta["Name"] for d in nib.load(output).darrays] == names
            if labels:
                delta = compare_labels(wb, actual, ref, other.label[i], exported, tmp)
                max_delta = max(max_delta, delta)
    if target == 1 and isinstance(other, AX.ScalarAxis):
        compare_dscalar_creation(wb, afni, path, image, tmp, separation, components)
        compare_fresh(wb, afni, path, image, tmp)
    elif isinstance(other, AX.LabelAxis):
        check_created(wb, afni, path, image, tmp, ["-from_split", tmp/"af"])
    elif isinstance(other, AX.BrainModelAxis):
        if target == 1:
            np.savetxt(tmp/"matrix.1D", image.get_fdata())
            check_created(wb, afni, path, image, tmp, ["-matrix", tmp/"matrix.1D"])
    else:
        args, wbargs = [], []
        for structure in dense.nvertices:
            side = "L" if structure.endswith("_LEFT") else "R"
            metric = tmp/f"af.{side}.func.gii"
            args.extend(["-metric", structure, metric])
            wbargs.extend(["-metric", structure.removeprefix("CIFTI_STRUCTURE_"), metric])
        if dense.volume_shape:
            args.extend(["-volume", tmp/"af.vol.nii.gz"])
            wbargs.extend(["-volume-all", tmp/"af.vol.nii.gz"])
        if isinstance(other, AX.SeriesAxis):
            timing = [str(other.step), str(other.start)]
            if other.unit != "SECOND":
                args.extend(["-series", *timing, other.unit])
            ref = tmp/"template.dtseries.nii"
            run(wb, "-cifti-create-dense-from-template", path, ref,
                "-series", *timing, "-unit", other.unit, *wbargs)
            np.testing.assert_array_equal(nib.load(ref).get_fdata(), image.get_fdata())
        check_created(wb, afni, path, image, tmp, args)
    summary = f"PASS {path.name} {direction}  {len(other)} maps, {len(dense)} locations"
    if labels:
        summary += f", {sum(map(len, other.label))} labels, max RGBA diff {max_delta:.3g}"
    print(summary)


def main():
    if not __debug__:
        raise RuntimeError("Run without -O so comparison assertions are enabled")
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data", type=Path, help="CiftiLib_data directory")
    parser.add_argument("--wb", default="wb_command")
    parser.add_argument("--afni", default="3dCIFTIsplit")
    args = parser.parse_args()
    wb, afni = shutil.which(args.wb), shutil.which(args.afni)
    if not wb or not afni:
        parser.error("Both wb_command and 3dCIFTIsplit are required")
    print(afni, wb, run(wb, "-version").splitlines()[2])
    with tempfile.TemporaryDirectory() as directory:
        work = Path(directory)
        compare_projection(wb, afni, work)
        cases = list(synthetic(work))
        if args.data:
            for name in ["ones.dscalar.nii", "Conte69.MyelinAndCorrThickness.32k_fs_LR.dscalar.nii",
                         "Conte69.MyelinAndCorrThickness.32k_fs_LR.dtseries.nii",
                         "Conte69.MyelinAndCorrThickness.32k_fs_LR.ptseries.nii",
                         "Conte69.parcellations_VGD11b.32k_fs_LR.dlabel.nii"]:
                cases.append(args.data / name)
        for path in cases:
            image = nib.load(path)
            dense = [i for i in range(2) if isinstance(image.header.get_axis(i), AX.BrainModelAxis)]
            for target in dense or [None]:
                with tempfile.TemporaryDirectory(dir=work) as tmp:
                    if target is None:
                        compare_matrix(wb, afni, path, image, Path(tmp))
                    else:
                        compare_dense(wb, afni, path, image, Path(tmp), target)


if __name__ == "__main__":
    main()

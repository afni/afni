/* Inspect, split and create CIFTI-2 dense, parcel and connectivity data.
   Shared CIFTI mappings and matrix I/O live in thd_cifti.c.

   Reading this code for the first time? Start with the two-map example
   in thd_cifti.h. Follow main() to export_input() and split(), then
   watch fill_surface() place each sample on the mesh. For the reverse
   trip, follow create_cifti() to assemble() and gather_model(). Both
   directions use the same compact list of included vertices or voxels. */
#include "thd_cifti.h"
#include <ctype.h>
#include <errno.h>
#include <float.h>
#include <limits.h>
#include <math.h>
#include <stdint.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <nifti2_io.h>
#include "mrilib.h"
#include <gifti_io.h>
#include <sys/stat.h>
#include <unistd.h>

/* Both installed commands share the same options and implementation. */
#ifndef CIFTI_PROGRAM
# define CIFTI_PROGRAM "3dCIFTI"
#endif

static void usage_3dCIFTI(void)
{
   printf("Overview ~1~\n\n"
        "Inspect two-axis CIFTI-2 files, split dense data into surfaces and volume,\n"
        "export named matrices, or assemble a new CIFTI. Supply each\n"
        "input with -input or as a positional filename (.nii[.gz]).\n\n"
        "The XML mappings determine the file type. A conflicting known CIFTI\n"
        "intent code in the NIfTI header produces a warning on stderr.\n\n"
        "The commands 3dCIFTI and 3dCIFTIsplit accept the same options.\n\n"
        "Command usage ~1~\n\n  " CIFTI_PROGRAM " [-info] FILE [FILE ...]\n"
        "  " CIFTI_PROGRAM " [-hdr] [queries] FILE [FILE ...]\n"
        "  " CIFTI_PROGRAM " -labeltable FILE\n"
        "  " CIFTI_PROGRAM " -parcel_table FILE\n"
        "  " CIFTI_PROGRAM " [-split] -input FILE -prefix PREFIX [options]\n\n"
        "  " CIFTI_PROGRAM " -create TYPE [-master FILE] -prefix PREFIX [components]\n\n"
        "  -input FILE    Read FILE. Positional filenames are also accepted.\n"
        "  -help          Show this help.\n"
        "  -h             Same as -help.\n\n"
        "Inspection (no matrix data read or files created) ~1~\n"
        "  -info          Show axes, names or timing, structures, grid and size.\n"
        "                 This is the default when given only filenames.\n"
        "                 Connectivity summaries do not read the matrix.\n"
        "  -labeltable    Print one file's tables as TSV with zero-based map index,\n"
        "                 signed key, name and RGBA channels in [0,1].\n"
        "  -parcel_table  Show parcel indices, names and membership counts as TSV.\n"
        "                 Uses columns for pconn, the parcel axis for dpconn\n"
        "                 and pdconn. Indices and map numbers start at zero.\n"
        "\nQueries (one tab-separated row per input, in argument order) ~2~\n"
        "  -hdr           Print column names first.\n"
        "                 With no queries, use -iname -type -nmap -nloc -tr -nvox.\n"
        "  -header_line   Same as -hdr.\n"
        "  -iname         Input path as supplied on the command line.\n"
        "  -type          File type inferred from the two XML mappings.\n"
        "  -datum         Stored NIfTI datatype before scaling.\n"
        "  -nrow          Matrix length along XML axis 0.\n"
        "  -ncol          Matrix length along XML axis 1.\n"
        "  -row_type      Mapping type of axis 0 (rows in exported tables).\n"
        "  -col_type      Mapping type of axis 1 (columns in exported tables).\n"
        "  -same_mapping  1 if index mappings match, 0 if different, NA if\n"
        "                 unknown. This does not test matrix symmetry.\n"
        "  -same_brain_models REF\n"
        "                 Compare ordered dense membership and exact grid to REF.\n"
        "                 Gives 1 or 0, or NA without dense input. Use axis 1\n"
        "                 for dconn and axis 0 for pdconn.\n"
        "  -data_bytes    Uncompressed matrix bytes, excluding header and XML.\n"
        "  -nmap          Number of maps or samples (axis 0, axis 1 for pdconn).\n"
        "  -nloc          Number of locations or sdseries signals (axis 0 for pdconn).\n"
        "  -nparcel       Parcel count, using columns for pconn, or NA.\n"
        "  -parcels       Parcel names in input order separated by |, or NA.\n"
        "  -series_unit   CIFTI unit (SECOND, HERTZ, RADIAN or METER).\n"
        "  -series_start  Coordinate of the first sample in that unit.\n"
        "  -series_step   Signed interval between samples in that unit.\n"
        "                 Start and step include the CIFTI series exponent.\n"
        "                 All three fields give NA without a series axis.\n"
        "  -tr            Series step in seconds, otherwise NA.\n"
        "  -tstart        Series start in seconds, otherwise NA.\n"
        "  Dense queries use axis 1 except for pdconn, which uses axis 0.\n"
        "  -structures    Structure names separated by |, or NA.\n"
        "  -nvox          Included dense voxels, otherwise 0.\n"
        "  -nsurf         Number of dense surface models.\n"
        "  -nvert         Total included vertices across those surface models.\n"
        "  -n3            Three grid dimensions (ni, nj, nk).\n"
        "  -d3            Three positive voxel sizes in mm (di, dj, dk) from\n"
        "                 the CIFTI affine. Both grid queries give three NA\n"
        "                 values without a dense voxel model.\n"
        "  -label         Names separated by |, or NA. Gives signal names for\n"
        "                 sdseries, parcel names for dpconn and pdconn, and\n"
        "                 map names for scalar and label files. Non-time\n"
        "                 dtseries and ptseries give coordinate labels.\n"
        "  -nlabels       Entries per label table separated by |, or NA.\n"
        "  In paths and names, backslash escapes tabs, line breaks, | and itself.\n"
        "  In a multi-file table, an unreadable input keeps its row with NA\n"
        "  for all requested metadata. The command returns a nonzero status.\n\n");
   printf("Quick CIFTI primer ~1~\n"
        "  A CIFTI file stores a matrix and a description of what each row and\n"
        "  column means. Use -type to identify the contents and -datum to see\n"
        "  how the numbers are stored (e.g., FLOAT32).\n\n"
        "  Dense (d) data refer to individual surface vertices or volume voxels.\n"
        "  Each such location is called a grayordinate. A parcel (p) groups\n"
        "  vertices, voxels or both into a named region.\n\n"
        "  File suffix     What the file holds                        Export\n"
        "  .dtseries.nii   Samples at each location, e.g., BOLD       GIFTI/NIfTI\n"
        "  .dscalar.nii    Named maps such as cortical thickness      GIFTI/NIfTI\n"
        "  .dlabel.nii     Atlas keys linked to names and colors      GIFTI/NIfTI\n"
        "  .ptseries.nii   Samples per parcel, e.g., mean BOLD        1D or TSV\n"
        "  .pscalar.nii    Mean thickness or other values per parcel  1D or TSV\n"
        "  .plabel.nii     Label per parcel, e.g., network membership 1D or TSV\n"
        "  .sdseries.nii   Named signals, e.g., ICA time courses      1D or TSV\n"
        "  .pconn.nii      Connectivity between pairs of parcels      1D or TSV\n"
        "  .dconn.nii      Connectivity between pairs of locations    Seed maps\n"
        "  .dpconn.nii     Parcel rows by dense location columns      GIFTI/NIfTI\n"
        "  .pdconn.nii     Dense location rows by parcel columns      GIFTI/NIfTI\n\n"
        "  A series can sample time (SECOND), frequency (HERTZ), angle (RADIAN)\n"
        "  or distance (METER). Check -series_unit before interpreting a series.\n"
        "  For example, a dtseries can hold a power spectrum at each location.\n"
        "  A start of 0.01 Hz and step of 0.01 Hz give maps named 0.01_Hz,\n"
        "  0.02_Hz, 0.03_Hz and so on.\n\n"
        "  Each dpconn row or pdconn column gives a parcel's connectivity to\n"
        "  every dense location. With 100 parcels and 91,282 locations, either\n"
        "  layout yields 100 named scalar maps, each with 91,282 values.\n\n"
        "  For a run with 300 time points and 100 parcels, -nrow and -ncol give\n"
        "    type       nrow  ncol\n"
        "    ptseries   300   100\n"
        "    pconn      100   100\n"
        "  A ptseries column gives one parcel's signal over time. A pconn\n"
        "  column gives its connectivity to the parcels on the other axis.\n\n");
   printf("Conversion (one input) ~1~\n"
        "  -split         Export one input. Implied by -prefix.\n"
        "  -masks_only    Export only dense coverage from the header. Use with\n"
        "                 -prefix and optionally -vol_labels. Excluded vertices\n"
        "                 may reflect partial coverage or the medial wall.\n"
        "  -prefix P      Output prefix. Writes only components present.\n"
        "  -overwrite     Replace existing regular outputs. Required even if\n"
        "                 AFNI_DECONFLICT is set to OVERWRITE.\n\n"
        "  Diagnostics and AFNI traces go to stderr unless AFNI_TRACE_FILE\n"
        "  redirects tracing. Set AFNI_DONT_LOGFILE=YES to disable command\n"
        "  logging to ~/.afni.log.\n\n"
        "  Conversion skips CIFTI Matrix and NamedMap MetaData, including\n"
        "  provenance and per-map display palettes. Keep the original CIFTI\n"
        "  for these details. Map names and label tables are separate from\n"
        "  MetaData and are exported as described below.\n\n"
        "Non-time series (.dtseries, .ptseries and .sdseries) ~2~\n"
        "  Each sample becomes a scalar map labeled by its coordinate in Hz,\n"
        "  rad or m. Map i uses start + i * step, starting at i = 0. Descending\n"
        "  series keep their order. No TR or time offset is assigned.\n"
        "  Dense maps use NIfTI sub-brick labels and GIFTI array names. In 1D,\n"
        "  RowLabels identify the maps. Parcel or signal columns stay intact.\n"
        "  All formats write P.maps.tsv with zero-based row (map index), label,\n"
        "  numeric value, original unit and step. Use it for full precision.\n\n"
        "Text matrices (.ptseries, .pscalar, .plabel, .pconn and .sdseries) ~2~\n"
        "  P.1D stores one column per parcel or named signal, in input order.\n"
        "  ColumnLabels gives the names. P.parcels.tsv matches -parcel_table\n"
        "  for ptseries, pscalar and plabel.\n"
        "  Each sdseries column is a signal without a spatial mapping.\n"
        "  P.scalars.tsv gives the zero-based column and original signal name.\n"
        "  Each ptseries or sdseries row is a sample. For time series, RowTR\n"
        "  and CIFTISeriesStart give the positive step and start in seconds.\n"
        "  Each pscalar or plabel row is a map. RowLabels and P.maps.tsv give\n"
        "  the names. A plabel matrix stores exact integer keys. P.labels.tsv\n"
        "  matches -labeltable, including unused keys and RGBA values. Use both\n"
        "  the map number and key to look up a label.\n"
        "  A pconn keeps its full rectangular matrix and both parcel orders.\n"
        "  P.rows.tsv and P.columns.tsv describe axes 0 and 1 independently.\n"
        "  P.1D also has RowLabels. Values are never symmetrized.\n"
        "  -tsv           Write P.tsv with column names in the first row.\n"
        "                 For time series, P.timing.tsv records start and TR\n"
        "                 in seconds. Other series use P.maps.tsv.\n"
        "  Matrix headers percent-encode semicolons, quotes, percent signs,\n"
        "  controls and ambiguous spaces. Sidecars retain the original names.\n"
        "  The matrix is held in memory as int32 keys or double precision values.\n"
        "  No parcel expansion is performed.\n\n");
   printf("Parcel and dense connectivity (.dpconn.nii and .pdconn.nii) ~2~\n"
        "  By default, export all parcels in input order as dense scalar maps.\n"
        "  -parcel_name NAME  Select an exact, case-sensitive parcel name.\n"
        "  -parcel_index N    Select by zero-based index, including when names\n"
        "                     are ambiguous. Use -parcel_table to find indices.\n"
        "  Repeat and combine selectors to set map order. Repeats are kept.\n"
        "  P.parcels.tsv lists output map number, original parcel index, name,\n"
        "  vertex and voxel counts. Geometry and masks use the dense axis.\n"
        "  No parcel averaging or expansion is performed. Compressed pdconn\n"
        "  input buffers the selected maps in memory as float32 values.\n\n");
   printf("Dense connectivity (.dconn.nii, seed extraction only) ~2~\n"
        "  -seed_axis A   Choose seed axis 1 (default) or 0 for all seeds.\n"
        "                 Axis 1 reads contiguous vectors. Axis 0 scans the\n"
        "                 matrix in blocks. Compressed input may require\n"
        "                 decompressing earlier data even for axis 1.\n"
        "  -seed_index N  Matrix index on the seed axis.\n"
        "  -seed_vertex STRUCTURE V  Full mesh vertex, e.g. CORTEX_LEFT 123.\n"
        "  -seed_ijk I J K  Voxel in the seed axis's original grid.\n"
        "  All indices are zero based. Repeat seed options in desired map order.\n"
        "  Only included locations are valid. Each seed yields a scalar map on\n"
        "  the opposite axis. Axis 1 selects matrix[:,N], axis 0 matrix[N,:].\n"
        "  P.seeds.tsv records map labels, indices and coordinates. Memory for\n"
        "  selected values scales with seed count times target length.\n\n"
        "Dense outputs (including parcel and seed maps) ~2~\n"
        "  -surface_only  Write surface files only.\n"
        "  -volume_only   Write volume files only.\n"
        "  -vol_labels    Also write P.vol.structures.nii.gz and a matching\n"
        "                 .tsv table of voxel structure IDs (0 = background).\n"
        "\n  P.L.func.gii, P.R.func.gii or P.STRUCTURE.func.gii contain one\n"
        "  array per map or sample on the full vertex list. Supply matching\n"
        "  meshes separately for display. P.vol.nii.gz contains only the\n"
        "  original voxel data. No cortical projection or resampling is done.\n"
        "  Missing scalar and series values are zero. P.L.roi.shape.gii and\n"
        "  P.vol.roi.nii.gz mark included locations, even measured zeros.\n"
        "  Multiple scalars use an AFNI bucket (x,y,z,1,maps). A tilde in a\n"
        "  volume label becomes an underscore for AFNI compatibility.\n"
        "  Time series require a positive step in seconds. Timing uses NIfTI\n"
        "  toffset and TR, and GIFTI TimeStart and TimeStep metadata.\n"
        "  Real float32/64 and 8/16/32-bit integer inputs are scaled once.\n"
        "  Scalar and series outputs use float32 and retain NaN and Inf.\n\n"
        "Dense labels (.dlabel.nii) ~2~\n"
        "  Each map has a separate table. A single map produces P.L.label.gii,\n"
        "  P.R.label.gii (or other structures), P.vol.nii.gz and P.labels.tsv.\n"
        "  Multiple maps use P.map000, P.map001, ... in place of P. Coverage\n"
        "  masks and optional -vol_labels structure IDs are shared.\n"
        "  Keys must be exact int32 values in the corresponding table. All\n"
        "  entries are kept, including unused ones. GIFTI requires nonnegative\n"
        "  keys. Surface export warns once per map with negative keys and\n"
        "  preserves the original values and table. Padding uses the ??? key,\n"
        "  then a unique transparent key. If neither is available, a new\n"
        "  transparent key is added only when padding is needed.\n"
        "  GIFTI stores names and RGBA with up to six significant digits per\n"
        "  color channel. The TSV and NIfTI Caret extension retain full RGBA\n"
        "  precision. AFNI's VALUE_LABEL_DTABLE stores names only. AFNI may\n"
        "  use a different palette or round large keys when reading floats.\n\n");
   printf("Create CIFTI-2 files ~1~\n"
        "  -create TYPE      Use dscalar for named maps, dtseries for a regular\n"
        "                    series, or dlabel for categorical data. See below\n"
        "                    for parcel, signal and connectivity matrices.\n"
        "                    A bare -prefix gets .TYPE.nii. Use -overwrite to\n"
        "                    replace a regular file. No palettes or provenance\n"
        "                    are copied. Only the master's header is read.\n"
        "  -dry_run          Validate components and the CIFTI XML, then print\n"
        "                    axes, map names or timing and dense geometry. No\n"
        "                    file is written. Output paths are not checked and\n"
        "                    -prefix may be omitted.\n\n"
        "Dense components ~2~\n"
        "  -master FILE      Copy the exact ordered dense locations on XML axis 1\n"
        "                    (COLUMN). For dscalar and dtseries the new inputs\n"
        "                    determine the number of maps or samples.\n"
        "  -left FILE        Full left cortical GIFTI metric or label data.\n"
        "  -right FILE       Full right cortical GIFTI metric or label data.\n"
        "  -metric NAME FILE GIFTI by structure, e.g. CEREBELLUM. Repeat for\n"
        "                    different structures. Use one array per map.\n"
        "  -volume FILE      NIfTI in the reference grid. Use a 3D image, 4D\n"
        "                    stack or AFNI bucket (x,y,z,1,maps). Use the sform\n"
        "                    if present, otherwise the qform. Grid corners must\n"
        "                    agree to 0.001 mm per coordinate. Unspecified\n"
        "                    spatial units are assumed to be mm.\n"
        "  -map_names FILE   Override scalar or label names, one UTF-8 name per\n"
        "                    line. By default use matching GIFTI names and AFNI\n"
        "                    brick labels. Unnamed maps get map_0, map_1, etc.\n"
        "  -series STEP START UNIT\n"
        "                    Set dtseries coordinates explicitly, overriding\n"
        "                    component timing. Use SECOND with positive step,\n"
        "                    or HERTZ, RADIAN or METER with signed nonzero step.\n"
        "                    By default reconcile GIFTI TimeStep and TimeStart\n"
        "                    in seconds with NIfTI 4D timing in sec, ms or us.\n"
        "                    Start defaults to zero. A step is required. Never\n"
        "                    assume timing from the spatial master.\n\n"
        "  Supply every component exactly once in the same map order. Only\n"
        "  listed locations are used, including measured zeros. Check mesh\n"
        "  correspondence and registration yourself. Assembly does no sampling.\n"
        "  Use real float32/64 or 8/16/32-bit integer inputs. Numeric dense\n"
        "  components produce float32. The program loads one GIFTI or volume\n"
        "  brick at a time. Matrices over 16 MiB use temporary disk space for\n"
        "  a compact copy during assembly.\n\n");
   printf("Define new locations without -master ~2~\n"
        "  -left_roi FILE    Include positive vertices of one full-mesh GIFTI\n"
        "                    mask. All mask values must be finite and >= 0.\n"
        "  -right_roi FILE   Right cortical inclusion mask.\n"
        "  -left_wall FILE   Instead include the zeros of a left exclusion mask.\n"
        "  -right_wall FILE  Right cortical exclusion mask (e.g. medial wall).\n"
        "  -all_vertices     Keep all vertices of every supplied surface, with\n"
        "                    no ROI or wall options. Required for other meshes.\n"
        "  -vol_structures IMAGE TABLE\n"
        "                    Use the unscaled integer .vol.structures.nii.gz and\n"
        "                    ID/Structure TSV from -vol_labels. ID 0 is excluded.\n"
        "  -structure_labels IMAGE\n"
        "                    Alternatively supply a single Workbench structure\n"
        "                    label volume with a Caret table and background 0.\n"
        "  Each positive ID must have a unique CIFTI structure name and at\n"
        "  least one voxel. New order is left, right, other surfaces in input\n"
        "  order, then volume structures in TSV order (ascending ID for Caret).\n"
        "  Vertices use ascending IDs. Voxels use i fastest, then j, then k.\n"
        "  Masks cannot recover arbitrary original order. Use a master for that.\n\n"
        "Dense labels ~2~\n"
        "  -from_split P     For -create dlabel -master ATLAS, read all the\n"
        "                    P.[mapNNN.]L.label.gii, R, other surfaces and\n"
        "                    vol.nii.gz components as applicable. The master\n"
        "                    supplies per-map names and full tables. Padding\n"
        "                    outside its coverage is ignored. Alternatively use\n"
        "                    explicit components with one array or brick per map.\n"
        "  -label_table FILE Use one split labels.tsv (Key, quoted Name, Red,\n"
        "                    Green, Blue, Alpha) for a single new map. Channels\n"
        "                    are in [0,1]. A dlabel master is optional here.\n"
        "  Keys are exact int32, including negatives. All included values must\n"
        "  match the chosen table. Conflicting GIFTI or single-map Caret label\n"
        "  definitions are rejected.\n"
        "  The same key may mean different things on different maps.\n\n");
   printf("Parcel, signal and connectivity creation ~2~\n"
        "  -matrix FILE      Use both axes of a matching -master. Supply one\n"
        "                    numeric row per axis-0 index and one column per\n"
        "                    axis-1 index. Accepts whitespace-separated 1D or\n"
        "                    .tsv with a header. For parcel and signal tables,\n"
        "                    keep all 1D labels and timing as exported or omit\n"
        "                    them all. Check unlabeled data order yourself.\n"
        "                    Output is float64 or int32 labels.\n"
        "                    Use with ptseries, pscalar, plabel, sdseries,\n"
        "                    pconn, dconn, dpconn or pdconn. No symmetry or\n"
        "                    connectivity calculation is implied.\n"
        "  For dpconn or pdconn you may instead supply the complete split\n"
        "  surface and volume components in master parcel order. The dense\n"
        "  axis for pdconn is axis 0. Seed subsets cannot recreate a dconn.\n\n"
        "Project a volume onto a mesh (separate operation) ~1~\n"
        "  -project FILE     Trilinearly sample a finite 3D or 4D scalar NIfTI\n"
        "                    at the supplied points. Write PREFIX.func.gii.\n"
        "  -surface FILE     GIFTI mesh with one N by 3 point set. Supply\n"
        "                    coordinates already in the volume's RAS+ mm space,\n"
        "                    with identity transforms and within voxel centers.\n"
        "  This samples a single surface, e.g. midthickness. It does no ribbon\n"
        "  weighting, anatomical wall detection or mesh registration.\n\n");
   printf("Not yet implemented ~1~\n"
        "\n"
        "  Three-axis CIFTI-2 files\n"
        "    These store a stack of parcel connectivity matrices. Both inspection\n"
        "    and export currently require exactly two CIFTI axes.\n"
        "    .pconnscalar.nii   One matrix per named measure or condition.\n"
        "    .pconnseries.nii   One matrix per regular sample, such as a time\n"
        "                       point or frequency bin.\n\n"
        "  Specialized Workbench formats\n"
        "    .dconn.wbsparse    Sparse connections between dense locations.\n"
        "    .fiberTEMP.nii     Estimated fiber orientations.\n"
        "    .trajTEMP.wbsparse Sparse fiber trajectory data.\n"
        "    .trajMaps.wbsparse Maps of fiber trajectories.\n\n"
        "  Legacy and reserved formats\n"
        "    CIFTI-1            Earlier format for dense and parcel data.\n"
        "    .dtraj.nii         Reserved for dense trajectories. CIFTI-2 does\n"
        "                       not define a data layout for this suffix.\n\n"
        "  Export limits for supported files\n"
        "    .dconn.nii         No full dense connectivity matrix export.\n"
        "                       Select seeds to extract individual maps.\n"
        "    .ptseries.nii, .pscalar.nii, .plabel.nii and .pconn.nii\n"
        "                       No expansion of parcel values onto member\n"
        "                       vertices or voxels. Use the 1D or TSV output.\n"
        "    .dtseries.nii, .ptseries.nii and .sdseries.nii\n"
        "                       Descending time axes and unrecognized series\n"
        "                       units allow inspection only. Descending Hz,\n"
        "                       rad and m axes are supported.\n\n");
   printf("Examples ~1~\n"
        "  The filenames below assume both cortical surfaces and a volume.\n"
        "  Only structures present in the input are written. Inspection commands\n"
        "  print to the terminal without creating files.\n\n"
        "  1. Split a dense CIFTI time series into NIfTI and GIFTI files.\n"
        "     " CIFTI_PROGRAM " -split -input rest.dtseries.nii -prefix split\n\n"
        "     Writes  split.vol.nii.gz     split.L.func.gii       split.R.func.gii\n"
        "             split.vol.roi.nii.gz split.L.roi.shape.gii  split.R.roi.shape.gii\n\n"
        "  2. Include a volume of structure IDs and a table of their names.\n"
        "     " CIFTI_PROGRAM " -input rest.dtseries.nii -prefix rest -vol_labels\n\n"
        "     Writes  rest.vol.nii.gz     rest.L.func.gii       rest.R.func.gii\n"
        "             rest.vol.roi.nii.gz rest.L.roi.shape.gii  rest.R.roi.shape.gii\n"
        "             rest.vol.structures.nii.gz  rest.vol.structures.tsv\n\n"
        "  3. Export only the surface maps and coverage masks from a dense scalar.\n"
        "     " CIFTI_PROGRAM " -surface_only -prefix stats stats.dscalar.nii\n\n"
        "     Writes  stats.L.func.gii       stats.R.func.gii\n"
        "             stats.L.roi.shape.gii  stats.R.roi.shape.gii\n\n"
        "  4. Inspect the contents of a CIFTI file before splitting it.\n"
        "     " CIFTI_PROGRAM " rest.dtseries.nii\n\n"
        "     Prints the axes, timing, structures, volume grid and data size.\n\n"
        "  5. Compare dense files using the default query table.\n"
        "     " CIFTI_PROGRAM " -hdr *.d*.nii\n\n"
        "     Prints one row per file under iname, type, nmap, nloc, tr and nvox.\n\n"
        "  6. Compare surface and volume coverage, grid dimensions and voxel sizes.\n"
        "     " CIFTI_PROGRAM " -hdr -iname -nvert -nvox -n3 -d3 run*.dtseries.nii\n\n"
        "     Prints iname, nvert, nvox, ni, nj, nk, di, dj and dk for each run.\n\n"
        "  7. Get four values without a header for use in a script.\n"
        "     " CIFTI_PROGRAM " -type -nmap -tr -nvox rest.dtseries.nii\n\n"
        "     Prints file type, time point count, TR in seconds and voxel count.\n\n"
        "  8. Look up atlas labels and their colors.\n"
        "     " CIFTI_PROGRAM " -labeltable atlas.dlabel.nii\n\n"
        "     Prints map number, label key, name and RGBA values as a TSV table.\n\n"
        "  9. Split a single-map atlas and preserve its label table and colors.\n"
        "     " CIFTI_PROGRAM " -prefix atlas atlas.dlabel.nii\n\n"
        "     Writes  atlas.vol.nii.gz     atlas.L.label.gii      atlas.R.label.gii\n"
        "             atlas.vol.roi.nii.gz atlas.L.roi.shape.gii  atlas.R.roi.shape.gii\n"
        "             atlas.labels.tsv\n\n");
   printf(" 10. Compare the number of samples, parcel count and TR across runs.\n"
        "     " CIFTI_PROGRAM " -hdr -iname -nmap -nparcel -tr *.ptseries.nii\n\n"
        "     Prints one row per file under iname, nmap, nparcel and tr.\n\n"
        " 11. Identify the parcel in each time series column.\n"
        "     " CIFTI_PROGRAM " -parcel_table rest.ptseries.nii\n\n"
        "     Prints column index, parcel name, vertex count and voxel count.\n\n"
        " 12. Export parcel time series with one column per parcel.\n"
        "     " CIFTI_PROGRAM " -prefix signals rest.ptseries.nii\n\n"
        "     Writes  signals.1D  signals.parcels.tsv\n\n"
        " 13. Export parcel scalar values as a tab-separated matrix.\n"
        "     " CIFTI_PROGRAM " -tsv -prefix measures stats.pscalar.nii\n\n"
        "     Writes  measures.tsv  measures.parcels.tsv  measures.maps.tsv\n\n"
        " 14. Compare the dimensions of a time series and a connectivity matrix.\n"
        "     " CIFTI_PROGRAM " -hdr -type -nrow -ncol rest.ptseries.nii rest.pconn.nii\n\n"
        "     Prints the file type, row count and column count for each input.\n\n"
        " 15. Check whether each network uses the same parcels on both axes.\n"
        "     " CIFTI_PROGRAM " -hdr -iname -nrow -ncol -same_mapping -data_bytes \\\n"
        "         *.pconn.nii\n\n"
        "     Prints file name, dimensions, mapping agreement and matrix byte count.\n\n"
        " 16. Export a parcel connectivity matrix with row and column labels.\n"
        "     " CIFTI_PROGRAM " -prefix network rest.pconn.nii\n\n"
        "     Writes  network.1D  network.rows.tsv  network.columns.tsv\n\n"
        " 17. Find parcel names and zero-based indices for selecting maps.\n"
        "     " CIFTI_PROGRAM " -parcel_table rest.dpconn.nii\n\n"
        "     Prints map number, parcel index, name, vertex count and voxel count.\n\n"
        " 18. Export one dense connectivity map for every parcel.\n"
        "     " CIFTI_PROGRAM " -prefix all rest.dpconn.nii\n\n"
        "     Writes  all.vol.nii.gz     all.L.func.gii       all.R.func.gii\n"
        "             all.vol.roi.nii.gz all.L.roi.shape.gii  all.R.roi.shape.gii\n"
        "             all.parcels.tsv\n\n"
        " 19. Export two parcel maps in the requested order, by name then index.\n"
        "     " CIFTI_PROGRAM " -prefix pick -parcel_name 'Left V1' \\\n"
        "         -parcel_index 12 rest.pdconn.nii\n\n"
        "     Writes  pick.vol.nii.gz     pick.L.func.gii       pick.R.func.gii\n"
        "             pick.vol.roi.nii.gz pick.L.roi.shape.gii  pick.R.roi.shape.gii\n"
        "             pick.parcels.tsv\n\n"
        " 20. Extract a dense connectivity map for one seed by matrix index.\n"
        "     " CIFTI_PROGRAM " -prefix seed -seed_index 12345 rest.dconn.nii\n\n"
        "     Writes  seed.vol.nii.gz     seed.L.func.gii       seed.R.func.gii\n"
        "             seed.vol.roi.nii.gz seed.L.roi.shape.gii  seed.R.roi.shape.gii\n"
        "             seed.seeds.tsv\n\n"
        " 21. Extract seed maps for a left cortical vertex and a volume voxel.\n"
        "     " CIFTI_PROGRAM " -prefix maps -seed_vertex CORTEX_LEFT 123 \\\n"
        "         -seed_ijk 45 54 36 rest.dconn.nii\n\n"
        "     Writes  maps.vol.nii.gz     maps.L.func.gii       maps.R.func.gii\n"
        "             maps.vol.roi.nii.gz maps.L.roi.shape.gii  maps.R.roi.shape.gii\n"
        "             maps.seeds.tsv\n\n");
   printf(" 22. Export parcel labels with a color table for each map.\n"
        "     " CIFTI_PROGRAM " -prefix nets atlas.plabel.nii\n\n"
        "     Writes  nets.1D  nets.parcels.tsv  nets.maps.tsv  nets.labels.tsv\n\n"
        " 23. Export named time courses as columns in an AFNI 1D file.\n"
        "     " CIFTI_PROGRAM " -prefix components run.sdseries.nii\n\n"
        "     Writes  components.1D  components.scalars.tsv\n\n"
        " 24. Export the same time courses as TSV with a separate timing table.\n"
        "     " CIFTI_PROGRAM " -tsv -prefix ica run.sdseries.nii\n\n"
        "     Writes  ica.tsv  ica.scalars.tsv  ica.timing.tsv\n\n"
        " 25. Compare the sampling axes of a time course and a power spectrum.\n"
        "     " CIFTI_PROGRAM " -hdr -iname -series_unit -series_start -series_step \\\n"
        "         rest.dtseries.nii power.dtseries.nii\n\n"
        "     Prints each filename, unit, first coordinate and signed step.\n\n"
        " 26. Split a HERTZ series into one dense scalar map per frequency.\n"
        "     " CIFTI_PROGRAM " -prefix freq power.dtseries.nii\n\n"
        "     Writes  freq.vol.nii.gz     freq.L.func.gii       freq.R.func.gii\n"
        "             freq.vol.roi.nii.gz freq.L.roi.shape.gii  freq.R.roi.shape.gii\n"
        "             freq.maps.tsv\n\n"
        " 27. Export parcel spectra with a frequency label on each row.\n"
        "     " CIFTI_PROGRAM " -prefix spectra power.ptseries.nii\n\n"
        "     Writes  spectra.1D  spectra.parcels.tsv  spectra.maps.tsv\n\n"
        " 28. Export named signals sampled at angles in radians as TSV.\n"
        "     " CIFTI_PROGRAM " -tsv -prefix phase angle.sdseries.nii\n\n"
        "     Writes  phase.tsv  phase.scalars.tsv  phase.maps.tsv\n\n"
        " 29. Reassemble scalar maps after splitting stats.dscalar.nii with\n"
        "     -prefix stats. Only specify components present in the master.\n"
        "     " CIFTI_PROGRAM " -create dscalar -master stats.dscalar.nii \\\n"
        "         -left stats.L.func.gii -right stats.R.func.gii \\\n"
        "         -volume stats.vol.nii.gz -prefix rebuilt.dscalar.nii\n");
   printf("\n 30. Reassemble a time series using timing from the components.\n"
        "     " CIFTI_PROGRAM " -create dtseries -master rest.dtseries.nii \\\n"
        "         -left rest.L.func.gii -right rest.R.func.gii \\\n"
        "         -volume rest.vol.nii.gz -prefix restored\n\n"
        " 31. Define a new mapping using the masks from -split -vol_labels.\n"
        "     " CIFTI_PROGRAM " -create dtseries -prefix fresh \\\n"
        "         -left rest.L.func.gii -left_roi rest.L.roi.shape.gii \\\n"
        "         -right rest.R.func.gii -right_roi rest.R.roi.shape.gii \\\n"
        "         -volume rest.vol.nii.gz \\\n"
        "         -vol_structures rest.vol.structures.nii.gz rest.vol.structures.tsv\n\n"
        " 32. Rebuild all maps of a split atlas with separate label tables.\n"
        "     " CIFTI_PROGRAM " -create dlabel -master atlas.dlabel.nii \\\n"
        "         -from_split atlas -prefix rebuilt\n\n"
        " 33. Replace a parcel matrix while keeping its two mappings.\n"
        "     " CIFTI_PROGRAM " -create pconn -master network.pconn.nii \\\n"
        "         -matrix edited.1D -prefix updated\n\n"
        " 34. Sample a volume at left midthickness vertices, then assemble.\n"
        "     " CIFTI_PROGRAM " -project contrast.nii -surface mid.L.surf.gii -prefix L\n"
        "     " CIFTI_PROGRAM " -create dscalar -left L.func.gii -left_roi L.roi.shape.gii \\\n"
        "         -prefix left_contrast\n");
   PRINT_COMPILE_DATE;
}

/* ---------------------- Command options ------------------------- */

typedef enum {
   INAME, TYPE, NMAP, NLOC, TR, TSTART, DATUM, STRUCTURE_LIST, NVOX,
   NSURF, NVERT, N3, D3, LABEL, NLABELS, NPARCEL, PARCELS,
   NROW, NCOL, ROW_TYPE, COL_TYPE, SAME_MAPPING, DATA_BYTES,
   SERIES_UNIT, SERIES_START, SERIES_STEP, SAME_BRAIN_MODELS, NQUERY
} Query;

typedef struct {
   enum { SEED_INDEX, SEED_VERTEX, SEED_IJK } kind;
   const char *structure;
   int coord[3];          /* index, full-mesh vertex or voxel IJK */
} Seed;

typedef struct {
   const char *name;      /* NULL selects by zero-based index */
   int index;
} ParcelChoice;

typedef struct {
   const char *structure, *path;
} MetricInput;

typedef struct {
   int help, info, labeltable, parcels, header, split;
   const char **inputs;   /* filenames and option strings borrow argv */
   int ninputs, nfields;
   Query *fields;
   const char *prefix;
   int surface_only, volume_only, labels, overwrite, tsv;
   int seed_axis, nseeds;
   Seed *seeds;
   int nchoices;
   ParcelChoice *choices;
   const char *create, *master, *volume, *map_names;
   const char *roi[2], *structures, *structure_table, *reference;
   const char *matrix, *from_split, *label_table, *project, *surface;
   const char *step, *start, *unit;
   int all_vertices, invert[2], masks_only, dry_run;
   int nmetrics;
   MetricInput *metrics;
} Options;

static const char *const queries[NQUERY] = {
   [INAME] = "-iname", [TYPE] = "-type", [NMAP] = "-nmap", [NLOC] = "-nloc",
   [TR] = "-tr", [TSTART] = "-tstart", [DATUM] = "-datum",
   [SERIES_UNIT] = "-series_unit", [SERIES_START] = "-series_start",
   [SERIES_STEP] = "-series_step",
   [STRUCTURE_LIST] = "-structures", [NVOX] = "-nvox", [NSURF] = "-nsurf",
   [NVERT] = "-nvert", [N3] = "-n3", [D3] = "-d3",
   [LABEL] = "-label", [NLABELS] = "-nlabels",
   [NPARCEL] = "-nparcel", [PARCELS] = "-parcels",
   [NROW] = "-nrow", [NCOL] = "-ncol", [ROW_TYPE] = "-row_type", [COL_TYPE] = "-col_type",
   [SAME_BRAIN_MODELS] = "-same_brain_models",
   [SAME_MAPPING] = "-same_mapping", [DATA_BYTES] = "-data_bytes"
};

static const Query default_fields[] = { INAME, TYPE, NMAP, NLOC, TR, NVOX };

static int parse_options(int argc, char **argv, Options *opt);
static int check_options(Options *opt);
static int inspect_inputs(const Options *opt);
static int export_input(CiftiReader *r, Options *opt);
static int create_cifti(const Options *opt);

int main(int argc, char *argv[])
{
   Options opt = {0};
   int ok;
#ifdef USE_TRACING
   /* mainENTRY falls back to stdout on open failure. Select the stream
      here and consume the setting so it won't reopen the file. */
   const char *trace_file = getenv("AFNI_TRACE_FILE");
   if (trace_file) {
      DBG_fp = fopen(trace_file, "w");
      unsetenv("AFNI_TRACE_FILE");
   }
   if (!DBG_fp) DBG_fp = stderr;
#endif
   mainENTRY(CIFTI_PROGRAM " main");
   machdep();
   if (argc == 1 && !THD_get_quiet_overwrite()) {
      usage_3dCIFTI();
      RETURN(0);
   }
   AFNI_logger(CIFTI_PROGRAM, argc, argv);

   /* Parse and check the entire command before opening any inputs. */
   ok = parse_options(argc, argv, &opt);
   if (ok && !opt.help) ok = check_options(&opt);

   /* Keep version banners out of inspection and query output. */
   if (ok) {
      if (opt.help) {
         usage_3dCIFTI();
      } else if (opt.create || opt.project) {
         PRINT_VERSION(CIFTI_PROGRAM);
         ok = create_cifti(&opt);
      } else if (opt.prefix) {
         CiftiReader *reader;
         PRINT_VERSION(CIFTI_PROGRAM);
         reader = cifti_open(opt.inputs[0]);
         ok = reader && export_input(reader, &opt) && !ferror(stdout);
         cifti_close(reader);
      } else {
         ok = inspect_inputs(&opt);
      }
   }

   /* Release argument arrays even on a partial parse. */
   free(opt.fields);
   free(opt.seeds);
   free(opt.choices);
   free(opt.metrics);
   free(opt.inputs);
   RETURN(ok ? 0 : 1);
}

/* Parse one complete zero-based index, rejecting overflow and trailing text. */
static int parse_index(const char *s, int *index)
{
   char *end;
   long n;
   errno = 0;
   n = strtol(s, &end, 10);
   if (end == s || errno || n < 0 || n > INT_MAX) return 0;
   while (isspace((unsigned char)*end)) end++;
   if (*end) return 0;
   *index = (int)n;
   return 1;
}

/* Consume one seed selector. Resolve it only after the global axis and
   the complete input mapping are known. */
static int parse_seed(Seed *seed, int argc, char **argv, int *pos)
{
   const char *flag = argv[*pos];
   int i, n = 1;
   if (!strcmp(flag, "-seed_vertex")) {
      seed->kind = SEED_VERTEX;
      if (++*pos >= argc) return 0;
      seed->structure = argv[*pos];
      if (!strncmp(seed->structure, "CIFTI_STRUCTURE_", 16)) seed->structure += 16;
      if (!*seed->structure || *seed->structure == '-') return 0;
   } else if (!strcmp(flag, "-seed_ijk")) {
      seed->kind = SEED_IJK;
      n = 3;
   } else seed->kind = SEED_INDEX;
   for (i = 0; i < n; i++) {
      const char *s;
      if (++*pos >= argc) return 0;
      s = argv[*pos];
      if (!parse_index(s, seed->coord+i)) return 0;
   }
   return 1;
}

/* Reserve at most one slot per argument for each repeatable option.
   The caller frees all arrays, including on failure or help. */
static int parse_options(int argc, char **argv, Options *opt)
{
   ENTRY("parse_options");
   int i, j;
   /* Options taking a single string and no additional action. */
   struct { const char *name; const char **dest; } args[] = {
      {"-create", &opt->create}, {"-master", &opt->master},
      {"-structure_labels", &opt->structures}, {"-volume", &opt->volume},
      {"-map_names", &opt->map_names},
      {"-matrix", &opt->matrix}, {"-from_split", &opt->from_split},
      {"-label_table", &opt->label_table},
      {"-project", &opt->project}, {"-surface", &opt->surface}, {NULL, NULL}
   };

   opt->inputs = calloc(argc, sizeof(*opt->inputs));
   opt->fields = calloc(argc, sizeof(*opt->fields));
   opt->seeds = calloc(argc, sizeof(*opt->seeds));
   opt->choices = calloc(argc, sizeof(*opt->choices));
   opt->metrics = calloc(argc, sizeof(*opt->metrics));
   if (!opt->inputs || !opt->fields || !opt->seeds || !opt->choices || !opt->metrics) {
      ERROR_message("Cannot allocate command arguments");
      RETURN(0);
   }
   /* mainENTRY consumes -overwrite and sets this flag. An environment
      setting of AFNI_DECONFLICT alone must not permit replacement. */
   opt->overwrite = THD_get_quiet_overwrite();
   opt->seed_axis = -1;
   for (i = 1; i < argc; i++) {
      const char *s = argv[i];
      if (!strcmp(s, "-h") || !strcmp(s, "-help")) { opt->help = 1; RETURN(1); }
      if (!strcmp(s, "-info")) opt->info = 1;
      else if (!strcmp(s, "-split")) opt->split = 1;
      else if (!strcmp(s, "-hdr") || !strcmp(s, "-header_line")) opt->header = 1;
      else if (!strcmp(s, "-labeltable")) opt->labeltable = 1;
      else if (!strcmp(s, "-parcel_table")) opt->parcels = 1;
      else if (!strcmp(s, "-tsv")) opt->tsv = 1;
      else if (!strcmp(s, "-vol_labels")) opt->labels = 1;
      else if (!strcmp(s, "-surface_only")) opt->surface_only = 1;
      else if (!strcmp(s, "-volume_only")) opt->volume_only = 1;
      else if (!strcmp(s, "-masks_only")) opt->masks_only = 1;
      else if (!strcmp(s, "-dry_run")) opt->dry_run = 1;
      else if (!strcmp(s, "-all_vertices")) opt->all_vertices = 1;
      else if (!strcmp(s, "-series")) {
         if (opt->step || i+3 >= argc) {
            ERROR_message("Supply -series STEP START UNIT once");
            RETURN(0);
         }
         opt->step = argv[++i];
         opt->start = argv[++i];
         opt->unit = argv[++i];
      } else if (!strcmp(s, "-vol_structures")) {
         if (opt->structures || i+2 >= argc || argv[i+1][0] == '-' || argv[i+2][0] == '-') {
            ERROR_message("Supply -vol_structures IMAGE TABLE once");
            RETURN(0);
         }
         opt->structures = argv[++i];
         opt->structure_table = argv[++i];
      } else if (!strcmp(s, "-left_roi") || !strcmp(s, "-right_roi") ||
                 !strcmp(s, "-left_wall") || !strcmp(s, "-right_wall")) {
         int side = s[1] == 'r';
         if (opt->roi[side] || ++i >= argc || argv[i][0] == '-') {
            ERROR_message("Supply one ROI or wall mask per side");
            RETURN(0);
         }
         opt->roi[side] = argv[i];
         opt->invert[side] = strstr(s, "_wall") != NULL;
      } else if (!strcmp(s, "-left") || !strcmp(s, "-right") || !strcmp(s, "-metric")) {
         MetricInput *metric = opt->metrics + opt->nmetrics++;
         if (!strcmp(s, "-metric")) {
            if (++i >= argc || !*argv[i] || argv[i][0] == '-') {
               ERROR_message("Supply a structure and filename for -metric");
               RETURN(0);
            }
            metric->structure = argv[i];
            if (!strncmp(metric->structure, "CIFTI_STRUCTURE_", 16)) metric->structure += 16;
         } else metric->structure = !strcmp(s, "-left") ? "CORTEX_LEFT" : "CORTEX_RIGHT";
         if (++i >= argc || !*argv[i] || argv[i][0] == '-') {
            ERROR_message("Supply a GIFTI metric for %s", s);
            RETURN(0);
         }
         metric->path = argv[i];
      } else if (!strcmp(s, "-parcel_name") || !strcmp(s, "-parcel_index")) {
         ParcelChoice *choice = opt->choices + opt->nchoices++;
         const char *value = ++i < argc ? argv[i] : "";
         if (!strcmp(s, "-parcel_name")) {
            if (!*value) {
               ERROR_message("Supply a name for -parcel_name");
               RETURN(0);
            }
            choice->name = value;
         } else if (!parse_index(value, &choice->index)) {
            ERROR_message("Invalid or missing argument for %s", s);
            RETURN(0);
         }
      } else if (!strcmp(s, "-seed_axis")) {
         if (opt->seed_axis >= 0 || ++i == argc || (strcmp(argv[i], "0") && strcmp(argv[i], "1"))) {
            ERROR_message("Supply -seed_axis once with 0 or 1");
            RETURN(0);
         }
         opt->seed_axis = argv[i][0]-'0';
      } else if (!strcmp(s, "-seed_index") || !strcmp(s, "-seed_vertex") ||
                 !strcmp(s, "-seed_ijk")) {
         if (!parse_seed(opt->seeds+opt->nseeds, argc, argv, &i)) {
            ERROR_message("Invalid or missing arguments for %s. See -help.", s);
            RETURN(0);
         }
         opt->nseeds++;
      } else if (!strcmp(s, "-input") || !strcmp(s, "-prefix")) {
         int prefix = !strcmp(s, "-prefix");
         if ((prefix && opt->prefix) || ++i == argc || argv[i][0] == '-' || !*argv[i]) {
            ERROR_message("Supply one value for %s", s);
            RETURN(0);
         }
         if (prefix) opt->prefix = argv[i];
         else opt->inputs[opt->ninputs++] = argv[i];
      } else if (*s && *s != '-') opt->inputs[opt->ninputs++] = s;
      else {
         for (j = 0; args[j].name && strcmp(s, args[j].name); j++) {}
         if (args[j].name) {
            if (*args[j].dest || ++i >= argc || !*argv[i] || argv[i][0] == '-') {
               ERROR_message("Supply one value for %s", s);
               RETURN(0);
            }
            *args[j].dest = argv[i];
            continue;
         }
         for (j = 0; j < NQUERY && strcmp(s, queries[j]); j++) {}
         if (j == NQUERY) {
            ERROR_message("Unexpected argument '%.4096s'. See -help.", s);
            if (*s == '-') suggest_best_prog_option(argv[0], argv[i]);
            RETURN(0);
         }
         if (j == SAME_BRAIN_MODELS) {
            if (opt->reference || ++i >= argc || !*argv[i] || argv[i][0] == '-') {
               ERROR_message("Supply one reference for %s", s);
               RETURN(0);
            }
            opt->reference = argv[i];
         }
         opt->fields[opt->nfields++] = (Query)j;
      }
   }
   RETURN(1);
}

/* Check modes before opening any component. A matrix replaces values
   on two fixed axes. Component creation constructs its own map axis. */
static int check_creation(const Options *opt)
{
   int fresh = opt->all_vertices || opt->roi[0] || opt->roi[1] || opt->structures;
   int components = opt->volume || opt->nmetrics;
   if (opt->project || opt->surface) {
      if (opt->project && opt->surface && opt->prefix && !opt->create && !opt->master &&
          !components && !fresh && !opt->matrix && !opt->from_split && !opt->map_names &&
          !opt->label_table && !opt->step && !opt->dry_run) return 1;
      ERROR_message("Use -project VOLUME -surface MESH -prefix METRIC separately");
      return 0;
   }
   if (!opt->prefix && !opt->dry_run) {
      ERROR_message("Supply -prefix or use -dry_run");
      return 0;
   }
   if (opt->matrix) {
      if (opt->master && !components && !fresh && !opt->step && !opt->map_names &&
          !opt->label_table && !opt->from_split) return 1;
      ERROR_message("Use -matrix with a matching -master and no components");
      return 0;
   }
   if (opt->from_split) {
      if (!strcmp(opt->create, "dlabel") && opt->master && !components && !fresh &&
          !opt->label_table && !opt->step && !opt->map_names) return 1;
      ERROR_message("Use -from_split PREFIX with -create dlabel and a dlabel -master");
      return 0;
   }
   if (strcmp(opt->create, "dscalar") && strcmp(opt->create, "dtseries") &&
       strcmp(opt->create, "dlabel") && strcmp(opt->create, "dpconn") &&
       strcmp(opt->create, "pdconn")) {
      ERROR_message("Unsupported component type. Use -master and -matrix for matrix input");
      return 0;
   }
   if (!components || (opt->all_vertices && !opt->nmetrics) || (opt->master && fresh) ||
       (!opt->master && (!!opt->volume != !!opt->structures)) ||
       (opt->all_vertices && (opt->roi[0] || opt->roi[1]))) {
      ERROR_message("Supply components and either -master or explicit surface/volume coverage");
      return 0;
   }
   if ((opt->step && strcmp(opt->create, "dtseries")) ||
       (opt->map_names && strcmp(opt->create, "dscalar") && strcmp(opt->create, "dlabel")) ||
       (opt->label_table && strcmp(opt->create, "dlabel")) ||
       (!strcmp(opt->create, "dlabel") && !opt->label_table && !opt->master) ||
       ((!strcmp(opt->create, "dpconn") || !strcmp(opt->create, "pdconn")) && !opt->master)) {
      ERROR_message("Check -master, -series, -map_names and -label_table against -create type");
      return 0;
   }
   return 1;
}

/* Resolve defaults and reject incompatible inspection and export options. */
static int check_options(Options *opt)
{
   ENTRY("check_options");
   int query = opt->header || opt->nfields;
   int inspect = opt->info + opt->labeltable + opt->parcels + query;
   int modes = inspect + (opt->prefix != NULL);
   if (opt->create || opt->project) {
      if (inspect || opt->masks_only || opt->ninputs || opt->split || opt->tsv || opt->labels ||
          opt->volume_only || opt->surface_only || opt->seed_axis >= 0 ||
          opt->nseeds || opt->nchoices) {
         ERROR_message("Do not mix creation or projection with inspection, split options or positional inputs");
         RETURN(0);
      }
      int valid = check_creation(opt);
      RETURN(valid);
   }
   if (opt->master || opt->nmetrics || opt->volume || opt->map_names || opt->dry_run ||
       opt->roi[0] || opt->roi[1] || opt->all_vertices || opt->structures || opt->matrix ||
       opt->step || opt->from_split || opt->label_table || opt->surface) {
      ERROR_message("Creation options require -create");
      RETURN(0);
   }
   if (opt->masks_only && (!opt->prefix || opt->nseeds || opt->nchoices || opt->tsv)) {
      ERROR_message("Use -masks_only with -prefix and no map selections");
      RETURN(0);
   }
   if (opt->split && !opt->prefix) {
      ERROR_message("-split requires -prefix");
      RETURN(0);
   }
   if ((opt->seed_axis >= 0 && !opt->nseeds) || (opt->nseeds && !opt->prefix)) {
      ERROR_message("Seed extraction requires -prefix and at least one seed");
      RETURN(0);
   }
   if (opt->nchoices && (!opt->prefix || opt->nseeds)) {
      ERROR_message("Parcel selection requires -prefix and cannot be combined with seeds");
      RETURN(0);
   }
   if (opt->seed_axis < 0) opt->seed_axis = 1;
   if (!opt->ninputs || modes > 1 ||
       (opt->surface_only && (opt->volume_only || opt->labels)) ||
       (!opt->prefix && (opt->tsv || opt->overwrite || opt->labels ||
                         opt->volume_only || opt->surface_only))) {
      ERROR_message("Supply input and choose -info, -labeltable, -parcel_table, queries or -prefix. See -help.");
      RETURN(0);
   }
   if ((opt->prefix || opt->labeltable || opt->parcels) && opt->ninputs != 1) {
      ERROR_message("%s requires exactly one input",
                    opt->prefix ? "-prefix" : opt->parcels ? "-parcel_table" : "-labeltable");
      RETURN(0);
   }
   RETURN(1);
}

/* -------------------------- Inspection -------------------------- */

/* Use concise labels for ordinary coordinates, with more digits if
   adjacent values would round together. The caller supplies the buffer
   for generated names. Existing scalar and label names remain borrowed. */
enum { COORD_NAME_SIZE = 64 };
static const char *map_name(const CiftiInfo *c, int index, char *buffer)
{
   double value;
   int precision;
   if (c->names) return c->names[index];
   value = cifti_series_coordinate(c, index);
   precision = fabs(c->step) <= fabs(value)*1e-11 ? 17 : 12;
   snprintf(buffer, COORD_NAME_SIZE, "%.*g_%s", precision, value == 0 ? 0.0 : value,
            cifti_series_suffix(c));
   return buffer;
}

/* Report a dense domain and return its expanded size per map. */
static double show_domain(const CiftiAxis *c)
{
   int i, j;
   double expanded = 0;
   for (i = 0; i < c->nmodels; i++) {
      const CiftiModel *m = &c->models[i];
      printf("%s: offset %d, %d", m->structure, m->offset, m->count);
      if (m->vertices) printf(" of %d vertices\n", m->vertices);
      else printf(" voxels\n");
      expanded += m->vertices;
   }
   if (c->nvoxels) {
      printf("Volume: %d voxels on %d x %d x %d grid\nIJK to RAS+ (mm):\n",
             c->nvoxels, c->dims[0], c->dims[1], c->dims[2]);
      expanded += c->dims[0]*c->dims[1]*c->dims[2];
      for (i = 0; i < 4; i++) {
         for (j = 0; j < 4; j++) printf(" %12.8g", c->affine[i][j]);
         putchar('\n');
      }
   }
   return expanded;
}

/* Report XML mappings without reading the matrix. */
static void show_info(const CiftiInfo *c)
{
   ENTRY("show_info");
   int i;
   double expanded;
   int axis = cifti_mixed_parcel_axis(c);
   printf("CIFTI-2 %s\n", c->type);
   for (i = 0; i < 2; i++)
      printf("Axis %d: %s (%d)\n", i, c->axis[i], c->size[i]);
   printf("Stored datatype: %s\n", nifti_datatype_string(c->datatype));
   printf("Matrix payload: %" PRId64 " bytes (%.3f MiB uncompressed)\n",
          c->data_bytes, c->data_bytes/1048576.0);
   if (axis >= 0) {
      printf("Parcels: %d on axis %d (use -parcel_table for names and membership counts)\n",
             c->size[axis], axis);
      expanded = show_domain(c->mapping[1-axis]);
      if (c->can_split)
         printf("Export: %d scalar maps on %d dense locations, one map per parcel.\n"
                "Uncompressed data: %.3f MiB (float32, all parcels, excluding masks)\n",
                c->size[axis], c->size[1-axis], expanded*c->size[axis]*sizeof(float)/1048576.0);
      else printf("Inspection only. Unsupported datatype.\n");
      EXRETURN;
   }
   if (!strcmp(c->type, "pconn") || !strcmp(c->type, "dconn")) {
      printf("Matrix: %d rows x %d columns\nSame mapping: %s\n", c->size[0], c->size[1],
             c->same_mapping < 0 ? "unknown" : c->same_mapping ? "yes" : "no");
      if (c->parcels) {
         printf("Export: labeled 1D or TSV, plus row and column parcel tables.\n");
      } else {
         for (i = 0; i < 2; i++) {
            printf("Axis %d (%s):\n", i, i ? "columns" : "rows");
            expanded = show_domain(c->mapping[i]);
            printf("Target size per seed on axis %d: %.3f MiB (float32, excluding masks)\n",
                   1-i, expanded*sizeof(float)/1048576.0);
         }
         printf("Seed extraction only. Use -seed_index, -seed_vertex or -seed_ijk.\n"
                "Default seed axis 1 reads contiguous maps. Axis 0 scans the matrix.\n");
      }
      EXRETURN;
   }
   if (cifti_time_series(c))
      printf("Series: start %.12g s, TR %.12g s\n", c->start, c->step);
   else if (c->unit)
      printf("Series: start %.12g  step %.12g %s\n", c->start, c->step, c->unit);
   if (cifti_series_suffix(c) && c->can_split) {
      char first[COORD_NAME_SIZE], last[COORD_NAME_SIZE];
      printf("Scalar maps: %s through %s (see P.maps.tsv for coordinates)\n",
             map_name(c, 0, first), map_name(c, c->size[0]-1, last));
   }
   if (c->names)
      for (i = 0; i < c->size[0]; i++) {
         printf("Map %d: %s", i, c->names[i]);
         if (c->tables) printf(" (%d labels)", c->tables[i].count);
         putchar('\n');
      }
   if (!strcmp(c->type, "sdseries"))
      for (i = 0; i < c->size[1]; i++)
         printf("Signal %d: %s\n", i, c->mapping[1]->names[i]);
   expanded = show_domain(c->mapping[1]);
   if (c->parcels)
      printf("Parcels: %d (use -parcel_table for names and membership counts)\n", c->nparcels);
   if (!c->can_split)
      printf("Inspection only. Unsupported mapping or series timing. See -help.\n");
   else if (c->parcels)
      printf("Matrix: %d %s x %d parcel columns\n", c->size[0],
             cifti_time_series(c) ? "time points" : c->tables ? "label maps" : "scalar maps",
             c->nparcels);
   else if (!strcmp(c->type, "sdseries"))
      printf("Matrix: %d %s x %d signal columns\n", c->size[0],
             cifti_time_series(c) ? "time points" : "scalar maps", c->size[1]);
   else
      printf("Uncompressed data: %.3f MiB (%s, excluding masks)\n",
             expanded * c->size[0] * sizeof(float) / 1048576.0,
             c->tables ? "int32" : "float32");
   EXRETURN;
}

/* Column i of the affine is the displacement for a unit step on that
   grid axis. Its length in mm is also the split NIfTI's voxel size. */
static double voxel_size(const CiftiAxis *c, int i)
{
   return hypot(hypot(c->affine[0][i], c->affine[1][i]), c->affine[2][i]);
}

/* Keep filenames and map names in one TSV cell, even when they contain
   control characters or the list delimiter. */
static void print_field_text(const char *s)
{
   for (; *s; s++) {
      switch (*s) {
         case '\t': fputs("\\t", stdout); break;
         case '\r': fputs("\\r", stdout); break;
         case '\n': fputs("\\n", stdout); break;
         case '|': case '\\': putchar('\\'); putchar(*s); break;
         default: putchar(*s);
      }
   }
}

/* Ordinary tables and dense files use axis 1 for locations. In mixed
   connectivity the opposite axis from the parcels is always dense. */
static CiftiAxis *location_mapping(const CiftiInfo *info, int parcel_axis)
{
   return info->mapping[parcel_axis >= 0 ? 1-parcel_axis : 1];
}

/* Print one query. Grid queries always occupy three columns, including
   on a surface-only file or a failed input in a multi-file table. */
static void show_field(const CiftiInfo *c, const char *path, Query field, const CiftiAxis *ref)
{
   int i, count = 0, axis;
   const CiftiAxis *dense, *parcels;
   if (!c && field != INAME) {
      fputs(field == N3 || field == D3 ? "NA\tNA\tNA" : "NA", stdout);
      return;
   }
   /* Keep raw matrix queries in XML order. Mixed connectivity exports
      maps on the dense domain whichever way the matrix is stored. */
   axis = c ? cifti_mixed_parcel_axis(c) : -1;
   dense = c ? location_mapping(c, axis) : NULL;
   parcels = c ? c->mapping[axis >= 0 ? axis : 1] : NULL;
   if (axis >= 0 && field == LABEL) field = PARCELS;
   switch (field) {
      case INAME: print_field_text(path); break;
      case TYPE: printf("%s", c->type); break;
      case DATUM: printf("%s", nifti_datatype_string(c->datatype)); break;
      case NMAP: printf("%d", axis >= 0 ? parcels->length : c->size[0]); break;
      case NLOC: printf("%d", dense->length); break;
      case NROW: printf("%d", c->size[0]); break;
      case NCOL: printf("%d", c->size[1]); break;
      case ROW_TYPE: printf("%s", c->axis[0]); break;
      case COL_TYPE: printf("%s", c->axis[1]); break;
      case SAME_BRAIN_MODELS:
         if (dense->nmodels) printf("%d", cifti_same_mapping(dense, ref));
         else printf("NA");
         break;
      case SAME_MAPPING:
         if (c->same_mapping < 0) printf("NA");
         else printf("%d", c->same_mapping);
         break;
      case DATA_BYTES: printf("%" PRId64, c->data_bytes); break;
      case NPARCEL:
         if (parcels->parcels) printf("%d", parcels->nparcels);
         else printf("NA");
         break;
      case PARCELS:
         if (!parcels->parcels) printf("NA");
         for (i = 0; i < parcels->nparcels; i++) {
            if (i) putchar('|');
            print_field_text(parcels->parcels[i].name);
         }
         break;
      case SERIES_UNIT:
         print_field_text(c->unit ? c->unit : "NA");
         break;
      case SERIES_START:
      case SERIES_STEP:
      case TR:
      case TSTART:
         if (!c->unit || ((field == TR || field == TSTART) && !cifti_time_series(c)))
            printf("NA");
         else printf("%.12g", field == TR || field == SERIES_STEP ? c->step : c->start);
         break;
      case STRUCTURE_LIST:
         if (!dense->nmodels) printf("NA");
         for (i = 0; i < dense->nmodels; i++)
            printf("%s%s", i ? "|" : "", dense->models[i].structure);
         break;
      case NVOX: printf("%d", dense->nvoxels); break;
      case NSURF:
      case NVERT:
         if (!dense->nmodels) { printf("NA"); break; }
         for (i = 0; i < dense->nmodels; i++)
            if (dense->models[i].vertices)
               count += field == NSURF ? 1 : dense->models[i].count;
         printf("%d", count);
         break;
      case N3:
      case D3:
         for (i = 0; i < 3; i++) {
            if (i) putchar('\t');
            if (!dense->nvoxels) printf("NA");
            else if (field == N3) printf("%d", dense->dims[i]);
            else printf("%.12g", voxel_size(dense, i));
         }
         break;
      case LABEL:
      case NLABELS: {
         const CiftiAxis *maps = c->mapping[!strcmp(c->type, "sdseries") ? 1 : 0];
         if (field == LABEL && !maps->names && cifti_series_suffix(c) &&
             isfinite(cifti_series_coordinate(c, c->size[0]-1))) {
            char buffer[COORD_NAME_SIZE];
            for (i = 0; i < c->size[0]; i++)
               printf("%s%s", i ? "|" : "", map_name(c, i, buffer));
         } else if (!maps->names || (field == NLABELS && !maps->tables)) printf("NA");
         else for (i = 0; i < maps->length; i++) {
            if (i) putchar('|');
            if (field == LABEL) print_field_text(maps->names[i]);
            else printf("%d", maps->tables[i].count);
         }
         break;
      }
      case NQUERY: break;
   }
}

/* A NULL path requests the header. Preserve the user's column order. */
static void show_row(const Query *fields, int n, const char *path, const CiftiInfo *c,
                     const CiftiAxis *ref)
{
   ENTRY("show_row");
   int i;
   for (i = 0; i < n; i++) {
      Query q = fields[i];
      if (i) putchar('\t');
      if (path) show_field(c, path, q, ref);
      else if (q == N3) fputs("ni\tnj\tnk", stdout);
      else if (q == D3) fputs("di\tdj\tdk", stdout);
      else fputs(queries[q]+1, stdout);
   }
   putchar('\n');
   EXRETURN;
}

/* Quote raw metadata so embedded delimiters and quotes round-trip. */
static void tsv_text(FILE *fp, const char *name)
{
   const char *s;
   fputc('"', fp);
   for (s = name; *s; s++) {
      if (*s == '"') fputc('"', fp);
      fputc(*s, fp);
   }
   fputc('"', fp);
}

/* Use normalized channels and keep their precision across applications. */
static void label_tsv_row(FILE *fp, const CiftiLabel *e)
{
   fprintf(fp, "%d\t", e->key);
   tsv_text(fp, e->name);
   fprintf(fp, "\t%.17g\t%.17g\t%.17g\t%.17g\n",
           e->rgba[0], e->rgba[1], e->rgba[2], e->rgba[3]);
}

static const char *label_columns = "Key\tName\tRed\tGreen\tBlue\tAlpha\n";

/* Report the original tables before any padding key is introduced. */
static int write_label_tables(FILE *fp, const CiftiInfo *c)
{
   int i, j;
   if (!c->tables) {
      ERROR_message("No label tables on axis 0 of %s input", c->type);
      return 0;
   }
   fprintf(fp, "Map\t%s", label_columns);
   for (i = 0; i < c->size[0]; i++) {
      for (j = 0; j < c->tables[i].count; j++) {
         fprintf(fp, "%d\t", i);
         label_tsv_row(fp, c->tables[i].entries + j);
      }
   }
   return !ferror(fp);
}

/* Mixed connectivity keeps both output map and original parcel index.
   With no selection this also provides the complete -parcel_table. */
static int parcel_table(FILE *fp, const CiftiInfo *info, int axis,
                        const int *indices, int count)
{
   int i, mixed = cifti_mixed_parcel_axis(info);
   const CiftiAxis *c = info->mapping[mixed >= 0 ? mixed : axis];
   if (!c->parcels) {
      ERROR_message("No parcel mapping on axis %d of %s input", axis, info->type);
      return 0;
   }
   if (!indices) count = c->nparcels;
   fprintf(fp, "%s\tParcel\tNvertices\tNvoxels\n",
           mixed >= 0 ? "Map\tIndex" : axis ? "Column" : "Row");
   for (i = 0; i < count; i++) {
      int index = indices ? indices[i] : i;
      const CiftiParcel *p = c->parcels + index;
      if (mixed >= 0) fprintf(fp, "%d\t", i);
      fprintf(fp, "%d\t", index);
      tsv_text(fp, p->name);
      fprintf(fp, "\t%d\t%d\n", p->nvertices, p->nvoxels);
   }
   return !ferror(fp);
}

/* A failed input must not shift subsequent query rows when scripts omit the filename column. */
static int inspect_inputs(const Options *opt)
{
   ENTRY("inspect_inputs");
   const Query *columns = opt->fields;
   int i, n = opt->nfields, ok = 1;
   CiftiReader *reference = NULL;
   const CiftiAxis *ref = NULL;
   if (opt->reference) {
      const CiftiInfo *info;
      reference = cifti_open(opt->reference);
      if (!reference) RETURN(0);
      info = cifti_info(reference);
      ref = location_mapping(info, cifti_mixed_parcel_axis(info));
      if (!ref->nmodels) {
         ERROR_message("Reference has no dense mapping");
         cifti_close(reference);
         RETURN(0);
      }
   }
   if (opt->header && !n) {
      columns = default_fields;
      n = sizeof(default_fields)/sizeof(default_fields[0]);
   }
   if (opt->header) show_row(columns, n, NULL, NULL, ref);
   for (i = 0; i < opt->ninputs; i++) {
      const char *path = opt->inputs[i];
      CiftiReader *r = cifti_open(path);
      const CiftiInfo *info;
      if (!r) {
         if (n && opt->ninputs > 1) show_row(columns, n, path, NULL, ref);
         ok = 0;
         continue;
      }
      info = cifti_info(r);
      if (opt->labeltable) ok = write_label_tables(stdout, info);
      else if (opt->parcels) ok = parcel_table(stdout, info, 1, NULL, 0);
      else if (n) show_row(columns, n, path, info, ref);
      else {
         if (opt->ninputs > 1) printf("%sFile: %s\n", i ? "\n" : "", path);
         show_info(info);
      }
      cifti_close(r);
   }
   cifti_close(reference);
   RETURN(ok && !ferror(stdout));
}

/* ---------------------- Component export ------------------------ */

typedef enum {
   METRIC, SURFACE_ROI, VOL_DATA, VOL_ROI, STRUCTURES, TABLE, LABEL_TSV,
   MATRIX_DATA, PARCEL_TABLE, SCALAR_TABLE, MAP_TABLE, TIMING_TABLE,
   ROW_TABLE, COLUMN_TABLE, SEED_TABLE
} Kind;

static int add_number(giiMetaData *meta, const char *name, double value)
{
   char buf[64];
   snprintf(buf, sizeof(buf), "%.15g", value);
   return gifti_add_to_meta(meta, name, buf, 1) == 0;
}

/* Return an allocated GIFTI name, e.g. CortexLeft for CORTEX_LEFT. */
static char *anatomical_name(const char *structure)
{
   char *name = strdup(structure), *dest = name;
   int initial = 1;
   if (!name) return NULL;
   while (*structure) {
      if (*structure == '_') initial = 1;
      else {
         *dest++ = initial ? *structure : tolower((unsigned char)*structure);
         initial = 0;
      }
      structure++;
   }
   *dest = '\0';
   return name;
}

/* The reader retains its original axes. The borrowed export view may
   instead treat seeds or parcels as maps over dense locations. split()
   owns the optional sample cache and borrows the parcel selection. */
typedef struct {
   CiftiReader *reader;
   const CiftiInfo *info;
   float *selected;        /* cached dconn seeds or compressed pdconn maps */
   const int *parcels;     /* NULL for all parcels in input order */
} DenseSource;

/* Read count locations in export order. The caller supplies space for
   count * maps floats, with all maps for each location contiguous. */
static int dense_locations(const DenseSource *src, int first, int count, float *out)
{
   size_t maps = src->info->size[0];
   if (!src->selected) {
      if (cifti_mixed_parcel_axis(cifti_info(src->reader)) >= 0)
         return cifti_read_parcel_maps(src->reader, src->parcels, (int)maps, first, count, out);
      return cifti_read_rows(src->reader, first, count, out);
   }
   memcpy(out, src->selected + first*maps, count*maps*sizeof(float));
   return 1;
}

/* Transpose short blocks from location-major input to GIFTI DataArrays.
   gifti_create_image zero-fills omitted vertices. Keep only one surface
   in memory at a time. */
static int fill_surface(const DenseSource *src, const CiftiModel *m, gifti_image *g)
{
   int start, i, t, nmap = g->numDA;
   int block_locations = 1048576 / nmap;  /* target 4 MiB of floats */
   float *block;
   if (block_locations < 1) block_locations = 1;
   if (block_locations > m->count) block_locations = m->count;
   block = calloc(block_locations, nmap * sizeof(float));
   if (!block) return 0;
   for (start = 0; start < m->count; ) {
      int n = m->count - start;
      if (n > block_locations) n = block_locations;
      if (!dense_locations(src, m->offset + start, n, block)) {
         free(block);
         return 0;
      }
      /* Scatter into the full mesh. For [4,0,2] in thd_cifti.h the
         second location supplies vertex 0 in each map. See gather_model. */
      for (t = 0; t < nmap; t++) {
         float *values = g->darray[t]->data;
         for (i = 0; i < n; i++)
            values[m->index[start+i]] = block[(size_t)i*nmap+t];
      }
      start += n;
   }
   free(block);
   return 1;
}

/* The bundled GIFTI writer does not propagate every stream error. Check
   that it wrote the closing tag before publishing a staged file. */
static int gifti_complete(const char *path)
{
   char tail[64] = {0};
   FILE *fp = fopen(path, "rb");
   int ok;
   if (!fp) return 0;
   ok = !fseek(fp, -63, SEEK_END) && fread(tail, 1, 63, fp) == 63 &&
        strstr(tail, "</GIFTI>") != NULL;
   fclose(fp);
   return ok;
}

/* GIFTI and AFNI use one label table per dataset. A separate output
   for each map preserves conflicting keys, even when names coincide. */
typedef struct {
   int map, count;
   const char *name;
   const CiftiLabelTable *table;
   const int32_t *keys;    /* first sample of this map, stride size[0] */
   int32_t background;
   CiftiLabel extra;
} LabelMap;

/* Prefer the Workbench unassigned name, then a unique transparent key.
   With no clear background, reserve the first unused nonnegative key
   only if the selected components actually have holes. */
static void prepare_map(LabelMap *out, const CiftiInfo *c, int map,
                        const int32_t *keys, int padding)
{
   int i, transparent = 0;
   int32_t unused = 0;
   out->table = c->tables + map;
   out->name = c->names[map];
   out->count = out->table->count;
   out->keys = keys + map;
   if (!padding) return;
   for (i = 0; i < out->count; i++) {
      const CiftiLabel *e = out->table->entries + i;
      if (!strcmp(e->name, "???")) {
         out->background = e->key;
         return;
      }
      if (e->rgba[3] == 0) {
         out->background = e->key;
         transparent++;
      }
      if (e->key == unused) unused++;
   }
   if (transparent == 1) return;
   out->background = out->extra.key = unused;
   out->extra.name = "???";
   out->count++;
   INFO_message("Map %d: adding transparent key %d for padding", map, unused);
}

static const CiftiLabel *map_entry(const LabelMap *map, int i)
{
   return i < map->table->count ? map->table->entries + i : &map->extra;
}

/* Scatter matrix locations to int32 output, preserving sparse signed
   keys. A NULL surface selects all voxel models in the original grid. */
static void fill_labels(const CiftiInfo *c, const LabelMap *map,
                        const CiftiModel *surface, int32_t *data, int length)
{
   int i, j;
   for (i = 0; i < length; i++) data[i] = map->background;
   for (i = 0; i < c->nmodels; i++) {
      const CiftiModel *m = c->models + i;
      if (surface ? m != surface : m->vertices != 0) continue;
      for (j = 0; j < m->count; j++)
         data[m->index[j]] = map->keys[(size_t)(m->offset + j)*c->size[0]];
   }
}

/* gifti_io wraps names in CDATA. Split any embedded terminator across
   adjacent CDATA sections so XML readers recover the original text.
   The caller owns the returned copy. */
static char *gifti_text(const char *text)
{
   const char *end = strstr(text, "]]>");
   char *out = NULL;
   size_t len = 0;
   int ok;
   FILE *fp;
   if (!end) return strdup(text);
   fp = open_memstream(&out, &len);
   if (!fp) return NULL;
   do {
      fwrite(text, 1, end - text, fp);
      fputs("]]]]><![CDATA[>", fp);
      text = end + 3;
      end = strstr(text, "]]>");
   } while (end);
   fputs(text, fp);
   ok = !ferror(fp);
   if (fclose(fp) || !ok) { free(out); return NULL; }
   return out;
}

/* Copy all entries, including unused labels and any padding key, into
   an empty GIFTI table. The image owns the arrays and label strings.
   Only the GIFTI copy uses float RGBA. Keys stay signed integers. */
static int set_gifti_labels(giiLabelTable *table, const LabelMap *map)
{
   int i, j;
   table->key = calloc(map->count, sizeof(*table->key));
   table->label = calloc(map->count, sizeof(*table->label));
   /* gifti_free_LabelTable frees these arrays only as a pair. */
   if (!table->key || !table->label) {
      free(table->key);
      free(table->label);
      table->key = NULL;
      table->label = NULL;
      return 0;
   }
   table->length = map->count;
   table->rgba = calloc(map->count, 4*sizeof(float));
   if (!table->rgba) return 0;
   for (i = 0; i < map->count; i++) {
      const CiftiLabel *e = map_entry(map, i);
      table->key[i] = e->key;
      table->label[i] = gifti_text(e->name);
      if (!table->label[i]) return 0;
      for (j = 0; j < 4; j++) table->rgba[(size_t)i*4+j] = (float)e->rgba[j];
   }
   return 1;
}

/* Write a full-mesh metric, single label map or coverage mask. TimeStep
   is in seconds at the image level, where AFNI and SUMA read it. */
static int write_surface(const DenseSource *src, const CiftiModel *m, int roi,
                         const LabelMap *map, const char *path)
{
   ENTRY("write_surface");
   const CiftiInfo *c = src->info;
   int n = roi || map ? 1 : c->size[0], t, ok;
   int intent = roi ? NIFTI_INTENT_SHAPE : map ? NIFTI_INTENT_LABEL :
                cifti_time_series(c) ? NIFTI_INTENT_TIME_SERIES : NIFTI_INTENT_NONE;
   gifti_image *g;
   char *name;
   if (m->vertices > INT_MAX / (int)sizeof(float)) RETURN(0);
   g = gifti_create_image(n, intent, map ? DT_INT32 : DT_FLOAT32, 1, &m->vertices, 1);
   if (!g) RETURN(0);
   name = anatomical_name(m->structure);
   ok = name && !gifti_add_to_meta(&g->meta, "AnatomicalStructurePrimary", name, 1);
   free(name);
   if (ok && !roi && cifti_time_series(c))
      ok = add_number(&g->meta, "TimeStep", c->step) &&
           add_number(&g->meta, "TimeStart", c->start);
   for (t = 0; ok && t < n; t++) {
      giiDataArray *da = g->darray[t];
      da->encoding = GIFTI_ENCODING_B64GZ;
      if (roi || !cifti_time_series(c)) {
         char buffer[COORD_NAME_SIZE];
         const char *label = roi ? "coverage" : map ? map->name : map_name(c, t, buffer);
         name = gifti_text(label);
         ok = name && !gifti_add_to_meta(&da->meta, "Name", name, 1);
         free(name);
      } else ok = add_number(&da->meta, "Name", c->start + t*c->step);
   }
   if (ok && map) {
      ok = set_gifti_labels(&g->labeltable, map);
      if (ok) fill_labels(c, map, m, g->darray[0]->data, m->vertices);
   } else if (ok && roi) {
      float *mask = g->darray[0]->data;
      for (t = 0; t < m->count; t++) mask[m->index[t]] = 1;
   } else if (ok) ok = fill_surface(src, m, g);
   if (ok) ok = !gifti_write_image(g, path, 1) && gifti_complete(path);
   gifti_free_image(g);
   RETURN(ok);
}

/* AFNI stores one serialized NIML table inside a quoted XML attribute
   value. The inner table therefore requires two passes of escaping. */
static void xml_string(FILE *fp, const char *s, int brick_name)
{
   for (; *s; s++) {
      switch (*s) {
         case '&': fputs("&amp;", fp); break;
         case '<': fputs("&lt;", fp); break;
         case '>': fputs("&gt;", fp); break;
         case '"': fputs("&quot;", fp); break;
         case '~':
            if (brick_name) {
               INFO_message("Replacing AFNI label separator '~' with '_'");
               fputc('_', fp);
            } else fputc(*s, fp);
            break;
         default: fputc(*s, fp);
      }
   }
}

/* Return a caller-owned AFNI key/name dictionary. Color information
   belongs in the accompanying Caret extension, not the two-string table. */
static char *value_label_dtable(const LabelMap *map)
{
   int i, ok;
   char *text = NULL;
   size_t size = 0;
   FILE *fp = open_memstream(&text, &size);
   if (!fp) return NULL;
   fprintf(fp, "<VALUE_LABEL_DTABLE ni_type=\"2*String\" ni_dimen=\"%d\">\n", map->count);
   for (i = 0; i < map->count; i++) {
      const CiftiLabel *e = map_entry(map, i);
      fprintf(fp, " \"%d\" \"", e->key);
      xml_string(fp, e->name, 0);
      fputs("\"\n", fp);
   }
   fputs("</VALUE_LABEL_DTABLE>", fp);
   ok = !ferror(fp);
   if (fclose(fp) || !ok) { free(text); return NULL; }
   return text;
}

/* The Caret NIfTI extension uses a GIFTI-style label table. Keep
   enough digits here for a double round trip, as in the TSV. */
static void label_table_xml(FILE *fp, const LabelMap *map)
{
   int i;
   fputs("<LabelTable>\n", fp);
   for (i = 0; i < map->count; i++) {
      const CiftiLabel *e = map_entry(map, i);
      fprintf(fp, "<Label Key=\"%d\" Red=\"%.17g\" Green=\"%.17g\" "
                  "Blue=\"%.17g\" Alpha=\"%.17g\">", e->key,
              e->rgba[0], e->rgba[1], e->rgba[2], e->rgba[3]);
      xml_string(fp, e->name, 0);
      fputs("</Label>\n", fp);
   }
   fputs("</LabelTable>\n", fp);
}

/* Caret extension 30, with a single zero-based volume index.
   See workbench/src/Files/CaretVolumeExtension.cxx. */
static void caret_xml(FILE *fp, const LabelMap *map)
{
   fputs("<CaretExtension><VolumeInformation Index=\"0\"><GuiLabel>", fp);
   xml_string(fp, map->name, 0);
   fputs("</GuiLabel>\n", fp);
   label_table_xml(fp, map);
   fputs("<VolumeType>Label</VolumeType>\n"
         "</VolumeInformation></CaretExtension>\n", fp);
}

/* A scalar bucket carries all map names. Each label volume carries one
   name and two complementary representations of its label table. */
static int add_label_extension(nifti_image *nim, const CiftiInfo *c,
                               const LabelMap *map, int code)
{
   char *xml = NULL;
   size_t len = 0;
   FILE *fp = open_memstream(&xml, &len);
   int i, ok = 1;
   if (!fp) return 0;
   fputs("<?xml version='1.0' ?>\n", fp);
   if (code == NIFTI_ECODE_CARET) caret_xml(fp, map);
   else {
      fputs("<AFNI_attributes ni_form=\"ni_group\">\n"
            "<AFNI_atr ni_type=\"String\" ni_dimen=\"1\" atr_name=\"BRICK_LABS\">\n \"", fp);
      for (i = 0; i < (map ? 1 : c->size[0]); i++) {
         char buffer[COORD_NAME_SIZE];
         xml_string(fp, map ? map->name : map_name(c, i, buffer), 1);
         fputc('~', fp);
      }
      fputs("\"\n</AFNI_atr>\n", fp);
      if (map) {
         char *dt = value_label_dtable(map);
         ok = dt != NULL;
         fputs("<AFNI_atr ni_type=\"String\" ni_dimen=\"1\" atr_name=\"VALUE_LABEL_DTABLE\">\n \"", fp);
         if (dt) xml_string(fp, dt, 0);
         free(dt);
         fputs("\"\n</AFNI_atr>\n"
               "<AFNI_atr ni_type=\"int\" ni_dimen=\"1\" atr_name=\"INT_CMAP\">1</AFNI_atr>\n", fp);
      }
      fputs("</AFNI_attributes>\n", fp);
   }
   ok = ok && !ferror(fp);
   if (fclose(fp) || len > INT_MAX - 32) ok = 0;
   if (ok) ok = !nifti_add_extension(nim, xml, (int)len+1, code);
   free(xml);
   return ok;
}

/* Write all keys for one dense map, including any extra padding key. */
static int write_labels_tsv(const LabelMap *map, const char *path)
{
   int i, ok;
   FILE *fp = fopen(path, "w");
   if (!fp) return 0;
   fputs(label_columns, fp);
   for (i = 0; i < map->count; i++) label_tsv_row(fp, map_entry(map, i));
   ok = !ferror(fp);
   return !fclose(fp) && ok;
}

/* AFNI's 1D reader splits labels at semicolons and normalizes whitespace.
   Escape delimiters and ambiguous whitespace in both matrix headers.
   The companion tables always contain the original XML names. */
static void matrix_label(FILE *fp, const char *name)
{
   const unsigned char *s = (const unsigned char *)name;
   for (; *s; s++) {
      if (strchr(";\"%", *s) || *s < ' ' ||
          (*s == ' ' && (s == (const unsigned char *)name || !s[1] || s[1] == ' ')))
         fprintf(fp, "%%%02X", (unsigned)*s);
      else fputc(*s, fp);
   }
}

/* Keep split and import checks identical, including escaped labels. */
static void matrix_header(FILE *fp, const CiftiInfo *c, int tsv)
{
   const CiftiAxis *columns = c->mapping[1];
   int col, row, ncol = columns->length;
   if (!tsv) fputs("# ColumnLabels = \"", fp);
   for (col = 0; col < ncol; col++) {
      if (col) fputs(tsv ? "\t" : " ; ", fp);
      matrix_label(fp, columns->parcels ? columns->parcels[col].name : columns->names[col]);
   }
   fputs(tsv ? "\n" : "\"\n", fp);
   if (!tsv && cifti_time_series(c))
      fprintf(fp, "# RowTR = \"%.17g\"\n# CIFTISeriesStart = \"%.17g\"\n", c->step, c->start);
   if (!tsv && !cifti_time_series(c)) {
      fputs("# RowLabels = \"", fp);
      for (row = 0; row < c->size[0]; row++) {
         char buffer[COORD_NAME_SIZE];
         if (row) fputs(" ; ", fp);
         matrix_label(fp, c->mapping[0]->parcels ? c->mapping[0]->parcels[row].name
                                                  : map_name(c, row, buffer));
      }
      fputs("\"\n", fp);
   }
}

/* Each axis-1 column is contiguous on disk. Transpose during printing.
   Keep exact, validated int32 label keys and use doubles for other data. */
static int write_text_matrix(FILE *fp, CiftiReader *r, int tsv)
{
   const CiftiInfo *c = cifti_info(r);
   const CiftiAxis *columns = c->mapping[1];
   size_t rows = c->size[0];
   int col, row, ncol = columns->length;
   double *data = NULL;
   int32_t *keys = NULL;
   if (c->tables) {
      if ((uint64_t)ncol * rows > SIZE_MAX / sizeof(*keys)) return 0;
      keys = calloc(rows * ncol, sizeof(*keys));
      if (!keys || !cifti_read_label_rows(r, 0, ncol, keys)) {
         free(keys);
         return 0;
      }
   } else {
      if ((uint64_t)ncol * rows > SIZE_MAX / sizeof(*data)) return 0;
      data = calloc(rows * ncol, sizeof(*data));
      if (!data || !cifti_read_double_rows(r, 0, ncol, data)) {
         free(data);
         return 0;
      }
   }
   matrix_header(fp, c, tsv);
   for (row = 0; row < c->size[0] && !ferror(fp); row++) {
      for (col = 0; col < ncol; col++) {
         if (col) fputc('\t', fp);
         if (keys) fprintf(fp, "%" PRId32, keys[col*rows + row]);
         else fprintf(fp, "%.17g", data[col*rows + row]);
      }
      fputc('\n', fp);
   }
   free(keys);
   free(data);
   return !ferror(fp);
}

/* Keep the numeric columns identical between formats. TSV has no
   comment header, so series timing is stored separately in that case. */
static int write_matrix_file(CiftiReader *r, Kind kind, int tsv, const char *path,
                             const int *indices, int count)
{
   ENTRY("write_matrix_file");
   const CiftiInfo *c = cifti_info(r);
   int i, ok = 1;
   FILE *fp = fopen(path, "w");
   if (!fp) RETURN(0);
   if (kind == MATRIX_DATA) ok = write_text_matrix(fp, r, tsv);
   else if (kind == PARCEL_TABLE || kind == COLUMN_TABLE || kind == ROW_TABLE)
      ok = parcel_table(fp, c, kind == ROW_TABLE ? 0 : 1, indices, count);
   else if (kind == LABEL_TSV)
      ok = write_label_tables(fp, c);
   else if (kind == TIMING_TABLE)
      fprintf(fp, "StartSeconds\tTRSeconds\n%.17g\t%.17g\n", c->start, c->step);
   else if (kind == MAP_TABLE && cifti_series_suffix(c)) {
      /* Preserve the signed step even for a single sample. Row zero
         records the series start. The human-readable labels can round. */
      char buffer[COORD_NAME_SIZE];
      fputs("Row\tMap\tValue\tUnit\tStep\n", fp);
      for (i = 0; i < c->size[0] && !ferror(fp); i++) {
         fprintf(fp, "%d\t", i);
         tsv_text(fp, map_name(c, i, buffer));
         fprintf(fp, "\t%.17g\t%s\t%.17g\n", cifti_series_coordinate(c, i), c->unit, c->step);
      }
   } else {
      const CiftiAxis *axis = c->mapping[kind == SCALAR_TABLE ? 1 : 0];
      fputs(kind == SCALAR_TABLE ? "Column\tScalar\n" : "Row\tMap\n", fp);
      for (i = 0; i < axis->length; i++) {
         fprintf(fp, "%d\t", i);
         tsv_text(fp, axis->names[i]);
         fputc('\n', fp);
      }
   }
   ok = ok && !ferror(fp);
   RETURN(!fclose(fp) && ok);
}

/* Preserve the complete affine in the sform, including shear. There is
   no template identifier or independent qform in the CIFTI volume map.
   Follow AFNI's singleton time dimension convention for scalar buckets. */
static nifti_image *volume_header(const CiftiInfo *c, Kind kind, const LabelMap *map,
                                  const char *path)
{
   int i, series = kind == VOL_DATA && cifti_time_series(c);
   int maps = kind == VOL_DATA && !map ? c->size[0] : 1;
   int64_t dims[8] = {series ? 4 : maps > 1 ? 5 : 3,
                      c->dims[0], c->dims[1], c->dims[2],
                      series ? maps : 1, series ? 1 : maps, 1, 1};
   int dtype = kind == VOL_ROI ? DT_UINT8 : (kind == STRUCTURES || map) ? DT_INT32 : DT_FLOAT32;
   nifti_image *nim = nifti_make_new_nim(dims, dtype, 0);
   if (!nim) return NULL;
   nim->nifti_type = NIFTI_FTYPE_NIFTI1_1;
   for (i = 1; i <= dims[0]; i++)
      if (dims[i] > INT16_MAX) nim->nifti_type = NIFTI_FTYPE_NIFTI2_1;
   nim->sform_code = NIFTI_XFORM_ALIGNED_ANAT;
   nim->qform_code = 0;
   nim->xyz_units = NIFTI_UNITS_MM;
   memcpy(nim->sto_xyz.m, c->affine, sizeof(c->affine));
   nim->sto_ijk = nifti_dmat44_inverse(nim->sto_xyz);
   for (i = 0; i < 3; i++)
      nim->pixdim[i+1] = voxel_size(c->mapping[1], i);
   nim->dx = nim->pixdim[1];
   nim->dy = nim->pixdim[2];
   nim->dz = nim->pixdim[3];
   if (series) {
      if (c->step > FLT_MAX || c->step < FLT_MIN || fabs(c->start) > FLT_MAX)
         nim->nifti_type = NIFTI_FTYPE_NIFTI2_1;
      nim->time_units = NIFTI_UNITS_SEC;
      nim->dt = nim->pixdim[4] = c->step;
      nim->toffset = c->start;
      nim->intent_code = NIFTI_INTENT_TIME_SERIES;
   }
   if (kind == STRUCTURES || map) nim->intent_code = NIFTI_INTENT_LABEL;
   if ((kind == VOL_DATA && !series && !add_label_extension(nim, c, map, NIFTI_ECODE_AFNI)) ||
       (map && !add_label_extension(nim, c, map, NIFTI_ECODE_CARET)) ||
       nifti_set_filenames(nim, path, 0, 1)) {
      nifti_image_free(nim);
      return NULL;
   }
   return nim;
}

/* Scatter one 3D brick at a time. Label maps use the prevalidated
   int32 matrix, while other data need only the included voxels. */
static int write_volume(const DenseSource *src, Kind kind, const LabelMap *map,
                        const char *path)
{
   ENTRY("write_volume");
   const CiftiInfo *c = src->info;
   int i, j, t, nmap = c->size[0], ok = 1;
   int nxyz = c->dims[0]*c->dims[1]*c->dims[2];
   float *values = NULL;
   void *brick;
   znzFile fp = NULL;
   nifti_image *nim = volume_header(c, kind, map, path);
   if (!nim) RETURN(0);
   brick = calloc(nxyz, nim->nbyper);
   if (kind == VOL_DATA && !map) {
      size_t voxel = 0;
      values = calloc(c->nvoxels, nmap*sizeof(float));
      ok = values != NULL;
      for (i = 0; ok && i < c->nmodels; i++) {
         const CiftiModel *m = &c->models[i];
         if (m->vertices) continue;
         ok = dense_locations(src, m->offset, m->count, values + voxel*nmap);
         voxel += m->count;
      }
   }
   /* Mode 2 writes header and extensions and leaves the data stream open. */
   if (ok && brick) fp = nifti_image_write_hdr_img(nim, 2, "wb");
   ok = fp != NULL;
   if (ok && map) {
      size_t bytes = (size_t)nxyz*sizeof(int32_t);
      fill_labels(c, map, NULL, brick, nxyz);
      ok = znzwrite(brick, 1, bytes, fp) == bytes;
   }
   for (t = 0; ok && !map && t < (kind == VOL_DATA ? nmap : 1); t++) {
      size_t voxel = 0, bytes = (size_t)nxyz*nim->nbyper;
      int id = 0;
      for (i = 0; i < c->nmodels; i++) {
         const CiftiModel *m = &c->models[i];
         if (m->vertices) continue;
         id++;
         for (j = 0; j < m->count; j++, voxel++) {
            int k = m->index[j];
            if (kind == VOL_ROI) ((uint8_t *)brick)[k] = 1;
            else if (kind == STRUCTURES) ((int32_t *)brick)[k] = id;
            else ((float *)brick)[k] = values[voxel*nmap+t];
         }
      }
      ok = znzwrite(brick, 1, bytes, fp) == bytes;
   }
   if (fp && znzclose(fp)) ok = 0;
   free(brick);
   free(values);
   nifti_image_free(nim);
   RETURN(ok);
}

/* Pair the consecutive, one-based IDs in the structure volume with
   their model names. Zero is reserved for voxels outside all models. */
static int write_table(const CiftiInfo *c, const char *path)
{
   int i, id = 0, ok;
   FILE *fp = fopen(path, "w");
   if (!fp) return 0;
   fprintf(fp, "ID\tStructure\n");
   for (i = 0; i < c->nmodels; i++)
      if (!c->models[i].vertices)
         fprintf(fp, "%d\t%s\n", ++id, c->models[i].structure);
   ok = !ferror(fp);
   return !fclose(fp) && ok;
}

typedef struct {
   Kind kind;
   const CiftiModel *surface;
   const LabelMap *map;
   char *path, *staged;
} Output;

/* On success rewrite seed in place with anatomical coordinates and
   a borrowed structure name. Return its index on the seed axis and
   allocate a label for the caller. Return 0 if unresolved. */
static int resolve_seed(const CiftiAxis *axis, Seed *seed, int *index, char **label)
{
   const int *dims = axis->dims;
   int i, j, value = seed->coord[0];
   if (seed->kind == SEED_IJK) {
      for (i = 0; i < 3; i++) if (seed->coord[i] >= dims[i]) return 0;
      value += dims[0]*(seed->coord[1] + dims[1]*seed->coord[2]);
   }
   for (i = 0; i < axis->nmodels; i++) {
      const CiftiModel *m = axis->models + i;
      size_t length;
      if (seed->kind == SEED_INDEX) {
         j = value - m->offset;
         if (j < 0 || j >= m->count) continue;
      } else {
         if (seed->kind == SEED_VERTEX && (!m->vertices || strcmp(m->structure, seed->structure)))
            continue;
         if (seed->kind == SEED_IJK && m->vertices) continue;
         for (j = 0; j < m->count && m->index[j] != value; j++) {}
         if (j == m->count) continue;
      }
      *index = m->offset+j;
      seed->structure = m->structure;
      length = strlen(m->structure) + 64;
      *label = malloc(length);
      if (!*label) return 0;
      value = m->index[j];
      if (m->vertices) {
         seed->kind = SEED_VERTEX;
         seed->coord[0] = value;
         snprintf(*label, length, "%s_vertex_%d", m->structure, value);
      } else {
         seed->kind = SEED_IJK;
         seed->coord[0] = value % dims[0];
         seed->coord[1] = (value/dims[0]) % dims[1];
         seed->coord[2] = value/dims[0]/dims[1];
         snprintf(*label, length, "%s_ijk_%d_%d_%d", m->structure,
                  seed->coord[0], seed->coord[1], seed->coord[2]);
      }
      return 1;
   }
   return 0;
}

/* Record the mapping from output map number to input seed location. */
static int write_seeds(const Options *opt, const int *indices,
                       char **names, const char *path)
{
   int i, ok;
   FILE *fp = fopen(path, "w");
   if (!fp) return 0;
   fputs("Map\tSeedAxis\tIndex\tStructure\tVertex\tI\tJ\tK\tLabel\n", fp);
   for (i = 0; i < opt->nseeds; i++) {
      const Seed *s = opt->seeds+i;
      fprintf(fp, "%d\t%d\t%d\t%s\t", i, opt->seed_axis, indices[i], s->structure);
      if (s->kind == SEED_VERTEX) fprintf(fp, "%d\tNA\tNA\tNA", s->coord[0]);
      else fprintf(fp, "NA\t%d\t%d\t%d", s->coord[0], s->coord[1], s->coord[2]);
      fprintf(fp, "\t%s\n", names[i]);
   }
   ok = !ferror(fp);
   return !fclose(fp) && ok;
}

/* All files share one staging directory. Each entry owns both paths
   and borrows its surface and label metadata through publication. */
typedef struct {
   const Options *opt;
   const char *dir;
   Output *files;
   int count, capacity;
   int output_groups;   /* zero for masks, one per dlabel map, else one */
   int padding;         /* an exported mesh or grid has omitted locations */
} SplitPlan;

/* Reserve the entry before allocating paths so cleanup also covers a
   partially planned file. Keep the suffix in staging because the file
   format libraries use it to choose compression. */
static int plan_output(SplitPlan *plan, Kind kind, const CiftiModel *surface,
                       const LabelMap *map)
{
   const Options *opt = plan->opt;
   const char *dir = plan->dir;
   Output *out;
   int i;
   const char *suffix[] = {
      [METRIC] = map ? ".label.gii" : ".func.gii", [SURFACE_ROI] = ".roi.shape.gii",
      [VOL_DATA] = ".nii.gz", [VOL_ROI] = ".roi.nii.gz", [STRUCTURES] = ".structures.nii.gz",
      [TABLE] = ".structures.tsv", [LABEL_TSV] = ".tsv",
      [MATRIX_DATA] = opt->tsv ? "tsv" : "1D", [PARCEL_TABLE] = "parcels.tsv",
      [SCALAR_TABLE] = "scalars.tsv", [MAP_TABLE] = "maps.tsv", [TIMING_TABLE] = "timing.tsv",
      [ROW_TABLE] = "rows.tsv", [COLUMN_TABLE] = "columns.tsv", [SEED_TABLE] = "seeds.tsv"
   };
   const char *part = surface ? surface->structure : kind == LABEL_TSV ? "labels" : "vol";
   char tag[32] = "";
   struct stat st;
   size_t len, path_len, staged_len;

   if (plan->count >= plan->capacity) {
      ERROR_message("Too many split outputs");
      return 0;
   }
   out = plan->files + plan->count++;
   if (kind >= MATRIX_DATA) part = "";
   if (map && plan->output_groups > 1) snprintf(tag, sizeof(tag), "map%03d.", map->map);
   if (!strcmp(part, "CORTEX_LEFT")) part = "L";
   if (!strcmp(part, "CORTEX_RIGHT")) part = "R";
   len = strlen(tag) + strlen(part) + strlen(suffix[kind]) + 2;
   out->kind = kind;
   out->surface = surface;
   out->map = map;
   path_len = strlen(opt->prefix) + len;
   staged_len = strlen(dir) + len;
   out->path = malloc(path_len);
   if (!out->path) return 0;
   out->staged = malloc(staged_len);
   if (!out->staged) return 0;
   snprintf(out->path, path_len, "%s.%s%s%s", opt->prefix, tag, part, suffix[kind]);
   snprintf(out->staged, staged_len, "%s/%s%s%s", dir, tag, part, suffix[kind]);
   for (i = 0; i < plan->count-1; i++)
      if (!strcmp(out->path, plan->files[i].path)) {
         ERROR_message("Duplicate output path %.4096s", out->path);
         return 0;
      }
   if (!lstat(out->path, &st)) {
      struct stat input;
      if (!opt->overwrite || !S_ISREG(st.st_mode) || stat(opt->inputs[0], &input) ||
          (st.st_dev == input.st_dev && st.st_ino == input.st_ino)) {
         ERROR_message("Refusing to replace %.4096s", out->path);
         return 0;
      }
   } else if (errno != ENOENT) {
      ERROR_message("%.4096s: %s", out->path, strerror(errno));
      return 0;
   }
   return 1;
}

/* Tables need descriptions of both axes. A pconn has two independent
   parcel lists. A 1D time series carries its timing in the header. */
static int plan_text_outputs(SplitPlan *plan, const CiftiInfo *view)
{
   int pconn = !strcmp(view->type, "pconn");
   Kind columns = !strcmp(view->type, "sdseries") ? SCALAR_TABLE :
                  pconn ? COLUMN_TABLE : PARCEL_TABLE;
   if (!plan_output(plan, MATRIX_DATA, NULL, NULL) ||
       !plan_output(plan, columns, NULL, NULL)) return 0;
   if (pconn) return plan_output(plan, ROW_TABLE, NULL, NULL);
   if (view->names && !plan_output(plan, MAP_TABLE, NULL, NULL)) return 0;
   if (plan->opt->tsv && cifti_time_series(view) &&
       !plan_output(plan, TIMING_TABLE, NULL, NULL)) return 0;
   if (view->tables && !plan_output(plan, LABEL_TSV, NULL, NULL)) return 0;
   return 1;
}

/* All maps share coverage. Each label map needs its own key table and
   data files. Scalar and series maps share one file per mesh or grid. */
static int plan_dense_outputs(SplitPlan *plan, const CiftiInfo *view, LabelMap *maps)
{
   const Options *opt = plan->opt;
   int volume = !opt->surface_only && view->nvoxels;
   int i, j;
   for (i = 0; !opt->volume_only && i < view->nmodels; i++) {
      const CiftiModel *m = view->models+i;
      if (!m->vertices) continue;
      if (m->count < m->vertices) plan->padding = 1;
      if (!plan_output(plan, SURFACE_ROI, m, NULL)) return 0;
   }
   if (volume) {
      const int *dims = view->dims;
      if (view->nvoxels < dims[0]*dims[1]*dims[2]) plan->padding = 1;
      if (!plan_output(plan, VOL_ROI, NULL, NULL)) return 0;
      if (opt->labels && (!plan_output(plan, STRUCTURES, NULL, NULL) ||
                          !plan_output(plan, TABLE, NULL, NULL))) return 0;
   }

   for (j = 0; j < plan->output_groups; j++) {
      LabelMap *map = maps ? maps+j : NULL;
      if (map) {
         map->map = j;
         if (!plan_output(plan, LABEL_TSV, NULL, map)) return 0;
      }
      for (i = 0; !opt->volume_only && i < view->nmodels; i++) {
         const CiftiModel *m = view->models+i;
         if (m->vertices && !plan_output(plan, METRIC, m, map)) return 0;
      }
      if (volume && !plan_output(plan, VOL_DATA, NULL, map)) return 0;
   }
   return 1;
}

/* input describes the file on disk. view describes what we export,
   possibly just selected seeds or parcels. Preflight every path, write
   the full set in private, then publish each complete file in turn. */
static int split(CiftiReader *r, const Options *opt, const CiftiInfo *view, const int *indices)
{
   ENTRY("split");
   DenseSource src = {r, view, NULL, NULL};
   const CiftiInfo *input = cifti_info(r);
   int mixed = cifti_mixed_parcel_axis(input);
   int text_matrix = view->parcels || !strcmp(view->type, "sdseries");
   SplitPlan plan = {.opt = opt};
   int i, j, ok;
   int64_t capacity;
   LabelMap *maps = NULL;
   int32_t *keys = NULL;
   size_t dir_len = strlen(opt->prefix) + sizeof(".tmp.XXXXXX");
   char *dir;
   if (!view->can_split) {
      ERROR_message("Cannot export %s with this mapping or series timing. Try -info.", view->type);
      RETURN(0);
   }
   if (text_matrix && (opt->surface_only || opt->volume_only || opt->labels)) {
      ERROR_message("Surface and volume options require dense input");
      RETURN(0);
   }
   if (opt->tsv && !text_matrix) {
      ERROR_message("-tsv requires ptseries, sdseries, pscalar, plabel or pconn input");
      RETURN(0);
   }
   if ((opt->volume_only || opt->labels) && !view->nvoxels) {
      ERROR_message("Input has no voxels");
      RETURN(0);
   }
   if (opt->surface_only && view->nvoxels == view->size[1]) {
      ERROR_message("Input has no surfaces");
      RETURN(0);
   }
   if (!opt->masks_only && !cifti_check_payload(r)) {
      ERROR_message("Incomplete CIFTI payload in %.4096s", opt->inputs[0]);
      RETURN(0);
   }

   /* A plabel needs at most four paths. For dense data allow one
      file per model plus volume and label table per group, a shared
      coverage group, and room for the structure and selection tables. */
   plan.output_groups = opt->masks_only ? 0 : 1;
   if (!opt->masks_only && !text_matrix && view->tables) plan.output_groups = view->size[0];
   capacity = text_matrix ? 4 : ((int64_t)view->nmodels + 2)*(plan.output_groups + 1LL) + 3;
   if (capacity > INT_MAX) {
      ERROR_message("Too many split output paths");
      RETURN(0);
   }
   plan.capacity = (int)capacity;
   plan.files = calloc(plan.capacity, sizeof(*plan.files));
   dir = malloc(dir_len);
   if (!plan.files || !dir) {
      ERROR_message("Cannot allocate split output paths");
      free(plan.files);
      free(dir);
      RETURN(0);
   }
   snprintf(dir, dir_len, "%s.tmp.XXXXXX", opt->prefix);
   if (!mkdtemp(dir)) {
      ERROR_message("%.4096s: %s", dir, strerror(errno));
      free(plan.files);
      free(dir);
      RETURN(0);
   }
   plan.dir = dir;
   if (text_matrix)
      ok = plan_text_outputs(&plan, view);
   else {
      ok = 1;
      if (view->tables && plan.output_groups) {
         maps = calloc(plan.output_groups, sizeof(*maps));
         ok = maps != NULL;
         if (!ok) ERROR_message("Cannot allocate label map descriptions");
      }
      if (ok) ok = plan_dense_outputs(&plan, view, maps);
   }
   if (ok && cifti_series_suffix(view))
      ok = plan_output(&plan, MAP_TABLE, NULL, NULL);
   if (ok && !opt->masks_only && mixed >= 0) {
      src.parcels = indices;
      ok = plan_output(&plan, PARCEL_TABLE, NULL, NULL);
   } else if (ok && opt->nseeds)
      ok = plan_output(&plan, SEED_TABLE, NULL, NULL);

   /* Cache dconn seeds to avoid rescanning the matrix. On compressed
      pdconn each new dense block would rewind the stream across parcels.
      Other mixed inputs are read on demand in dense_locations. */
   if (ok && !opt->masks_only && (opt->nseeds || (mixed == 1 && cifti_is_compressed(r)))) {
      int count = view->size[0], targets = view->size[1];
      if ((uint64_t)targets*count <= SIZE_MAX/sizeof(float))
         src.selected = calloc(targets, (size_t)count*sizeof(float));
      ok = src.selected != NULL;
      if (ok && opt->nseeds)
         ok = cifti_read_seeds(r, opt->seed_axis, indices, count, src.selected);
      else if (ok)
         ok = cifti_read_parcel_maps(r, indices, count, 0, targets, src.selected);
      if (!ok) ERROR_message("Failed to read selected %s maps", input->type);
   }
   if (ok && maps) {
      /* Validate the dense label matrix once before producing any files. */
      keys = calloc(view->size[1], (size_t)plan.output_groups*sizeof(*keys));
      ok = keys && cifti_read_label_rows(r, 0, view->size[1], keys);
      for (j = 0; ok && j < plan.output_groups; j++) {
         prepare_map(maps+j, view, j, keys, plan.padding);
         /* Each surface gets the full sorted table, including unused keys.
            Warn once per map even when writing both hemispheres. */
         if (!opt->volume_only && view->nvoxels < view->size[1] &&
             maps[j].table->entries[0].key < 0)
            WARNING_message("Map %d: preserving negative label keys "
                            "in GIFTI. Readers requiring nonnegative keys may reject them.", j);
      }
   }
   for (i = 0; ok && i < plan.count; i++) {
      Output *f = plan.files+i;
      if (f->kind == SEED_TABLE) ok = write_seeds(opt, indices, view->names, f->staged);
      else if (text_matrix || f->kind == PARCEL_TABLE || f->kind == MAP_TABLE)
         ok = write_matrix_file(r, f->kind, opt->tsv, f->staged, indices, view->size[0]);
      else if (f->surface)
         ok = write_surface(&src, f->surface, f->kind == SURFACE_ROI, f->map, f->staged);
      else if (f->kind == TABLE) ok = write_table(view, f->staged);
      else if (f->kind == LABEL_TSV) ok = write_labels_tsv(f->map, f->staged);
      else ok = write_volume(&src, f->kind, f->map, f->staged);
      if (!ok) ERROR_message("Failed to create %.4096s", f->path);
   }

   /* Each publication is atomic. With -overwrite, a later failure cannot
      restore destinations that were already replaced. */
   for (i = 0; ok && i < plan.count; i++) {
      Output *f = plan.files+i;
      /* A link refuses a new collision even after the preflight check. */
      if (opt->overwrite ? rename(f->staged, f->path) : link(f->staged, f->path)) {
         ERROR_message("%.4096s: %s", f->path, strerror(errno));
         ok = 0;
         if (!opt->overwrite)
            for (j = 0; j < i; j++) unlink(plan.files[j].path);
      }
   }
   for (i = 0; i < plan.count; i++) {
      if (ok) INFO_message("Wrote %.4096s", plan.files[i].path);
      if (plan.files[i].staged) unlink(plan.files[i].staged);
      free(plan.files[i].path);
      free(plan.files[i].staged);
   }
   free(keys);
   free(src.selected);
   free(maps);
   rmdir(dir);
   free(dir);
   free(plan.files);
   RETURN(ok);
}

/* Names must identify one parcel. Index selection remains available
   even if two parcels share a name. */
static int resolve_parcel(const CiftiAxis *axis, const ParcelChoice *choice, int *index)
{
   int i;
   if (!choice->name) {
      if (choice->index < 0 || choice->index >= axis->nparcels) {
         ERROR_message("Parcel index %d outside 0..%d", choice->index, axis->nparcels-1);
         return 0;
      }
      *index = choice->index;
      return 1;
   }
   *index = -1;
   for (i = 0; i < axis->nparcels; i++) {
      if (strcmp(axis->parcels[i].name, choice->name)) continue;
      if (*index >= 0) {
         ERROR_message("Ambiguous parcel '%.4096s'. Use -parcel_index.", choice->name);
         return 0;
      }
      *index = i;
   }
   if (*index >= 0) return 1;
   ERROR_message("Unknown parcel '%.4096s'. See -parcel_table.", choice->name);
   return 0;
}

/* Resolve connectivity maps before planning files. The temporary scalar
   axis borrows parcel names, owns seed labels and uses the opposite
   mapping for geometry. NULL indices select every parcel in input order. */
static int export_input(CiftiReader *r, Options *opt)
{
   ENTRY("export_input");
   CiftiInfo output;
   CiftiAxis maps = {0};
   const CiftiInfo *info = cifti_info(r);
   int axis = cifti_mixed_parcel_axis(info);
   int dconn = !strcmp(info->type, "dconn");
   int i, ok, *indices = NULL;
   if (opt->masks_only) {
      CiftiAxis *dense = location_mapping(info, axis);
      if (!dense->nmodels) {
         ERROR_message("Coverage requires a dense axis");
         RETURN(0);
      }
      maps.type = "SCALARS";
      maps.length = 1;
      cifti_scalar_view(&output, &maps, dense);
      ok = split(r, opt, &output, NULL);
      RETURN(ok);
   }
   if (opt->nchoices && axis < 0) {
      ERROR_message("Parcel selection requires dpconn or pdconn input");
      RETURN(0);
   }
   if (opt->nseeds && !dconn) {
      ERROR_message("Seed options require dconn input");
      RETURN(0);
   }
   if (!dconn && axis < 0) {
      ok = split(r, opt, info, NULL);
      RETURN(ok);
   }
   if (!info->can_read) {
      ERROR_message("Cannot read %s datatype %d", info->type, info->datatype);
      RETURN(0);
   }
   if (dconn && !opt->nseeds) {
      ERROR_message("dconn requires -seed_index, -seed_vertex or -seed_ijk. "
                      "Use -info to inspect the mappings.");
      RETURN(0);
   }
   if (dconn) axis = opt->seed_axis;
   maps.length = dconn ? opt->nseeds : opt->nchoices;
   if (maps.length) {
      indices = calloc(maps.length, sizeof(int));
      if (!indices) {
         ERROR_message("Cannot allocate map indices");
         RETURN(0);
      }
   } else maps.length = info->size[axis];
   maps.type = "SCALARS";
   maps.names = calloc(maps.length, sizeof(char *));
   ok = maps.names != NULL;
   if (!ok) ERROR_message("Cannot allocate map names");
   for (i = 0; ok && i < maps.length; i++) {
      const CiftiAxis *source = info->mapping[axis];
      if (dconn) {
         ok = resolve_seed(source, opt->seeds+i, indices+i, maps.names+i);
         if (!ok) ERROR_message("Cannot resolve seed %d on axis %d. "
                                 "Only included vertices and voxels are available.", i, axis);
      } else {
         if (indices) ok = resolve_parcel(source, opt->choices+i, indices+i);
         if (ok) maps.names[i] = source->parcels[indices ? indices[i] : i].name;
      }
   }
   if (ok) {
      cifti_scalar_view(&output, &maps, info->mapping[1-axis]);
      ok = split(r, opt, &output, indices);
   }
   if (dconn && maps.names)
      for (i = 0; i < maps.length; i++) free(maps.names[i]);
   free(maps.names);
   free(indices);
   RETURN(ok);
}

/* ---------------------- Component import ------------------------ */

/* The first component sets the map count. Subsequent components must
   agree on count, names and any inferred timing. assemble() releases
   the working storage after the writer has finished borrowing it. */
typedef struct {
   const CiftiAxis *locations;  /* borrowed dense mapping in output order */
   int nmap;
   char **names;                /* owned strings, NULL entries until named */
   CiftiMatrix matrix;          /* owned samples in map-major order */
   void *buffer;                /* owned workspace for one model */
   CiftiLabelTable *tables;     /* borrowed, one per label map */
   int ntables, single_map;     /* >=0 when loading separate dlabel files */
   int series, explicit_series, have_step, have_start;
   double step, start;
} ComponentMaps;

/* Parse a finite number, including signed coordinates, without silently
   accepting a partially numeric string. */
static int number(const char *s, double *value)
{
   char *end;
   errno = 0;
   *value = strtod(s, &end);
   if (end == s || errno || !isfinite(*value)) return 0;
   while (isspace((unsigned char)*end)) end++;
   return !*end;
}

/* Compare in seconds. Allow a few float32 ulps for NIfTI-1 fields and
   time-unit conversion. Preserve the first (usually GIFTI) precision. */
static int timing(ComponentMaps *out, int step, double value)
{
   double *prev = step ? &out->step : &out->start;
   int *have = step ? &out->have_step : &out->have_start;
   if (!isfinite(value) || (step && value <= 0) ||
       (*have && fabs(value-*prev) > 4*FLT_EPSILON*fmax(fabs(value),fabs(*prev)))) {
      ERROR_message("Invalid or conflicting series %s. Check inputs or specify -series",
                    step ? "step" : "start");
      return 0;
   }
   if (!*have) *prev = value;
   *have = 1;
   return 1;
}

/* GIFTI timing may be declared on the image or on a DataArray.
   Merge supplied values in seconds and reject conflicting declarations. */
static int metric_timing(ComponentMaps *out, const giiMetaData *meta)
{
   const char *step = gifti_get_meta_value(meta, "TimeStep");
   const char *start = gifti_get_meta_value(meta, "TimeStart");
   double v;
   return (!step || (number(step, &v) && timing(out, 1, v))) &&
          (!start || (number(start, &v) && timing(out, 0, v)));
}

/* Unknown units convey no timing, even if pixdim[4] defaults to one. */
static int volume_timing(ComponentMaps *out, const nifti_image *nim)
{
   double scale;
   if (nim->ndim != 4 || nim->time_units == NIFTI_UNITS_UNKNOWN) return 1;
   switch (nim->time_units) {
      case NIFTI_UNITS_SEC: scale = 1; break;
      case NIFTI_UNITS_MSEC: scale = .001; break;
      case NIFTI_UNITS_USEC: scale = .000001; break;
      default: return 0;
   }
   return timing(out, 1, nim->dt*scale) && timing(out, 0, nim->toffset*scale);
}

/* A spatial template never supplies timing. Explicit series coordinates
   supersede all component metadata, including non-temporal data. */
static int series_axis(const Options *opt, const ComponentMaps *maps, CiftiAxis *map_axis)
{
   map_axis->type = "SERIES";
   map_axis->unit = (char *)(opt->unit ? opt->unit : "SECOND");
   map_axis->step = maps->step;
   map_axis->start = maps->start;
   if (opt->step && (!number(opt->step, &map_axis->step) || !number(opt->start, &map_axis->start)))
      return 0;
   if (!map_axis->step || (!strcmp(map_axis->unit, "SECOND") ? map_axis->step < 0 :
       strcmp(map_axis->unit, "HERTZ") && strcmp(map_axis->unit, "METER") && strcmp(map_axis->unit, "RADIAN")))
      return 0;
   return isfinite(map_axis->start + (map_axis->length-1)*map_axis->step);
}

/* Convert one native-endian sample. Apply NIfTI scaling only at the
   caller, so integer labels and masks never pass through float32. */
static int sample_value(const void *data, int datatype, int k, double *v)
{
   switch (datatype) {
      case DT_FLOAT32: *v = ((const float *)data)[k]; break;
      case DT_FLOAT64: *v = ((const double *)data)[k]; break;
      case DT_UINT8:   *v = ((const uint8_t *)data)[k]; break;
      case DT_INT8:    *v = ((const int8_t *)data)[k]; break;
      case DT_UINT16:  *v = ((const uint16_t *)data)[k]; break;
      case DT_INT16:   *v = ((const int16_t *)data)[k]; break;
      case DT_UINT32:  *v = ((const uint32_t *)data)[k]; break;
      case DT_INT32:   *v = ((const int32_t *)data)[k]; break;
      default: return 0;
   }
   return 1;
}

/* Convert sform (preferred) or qform to a nonsingular RAS+ mm grid.
   Bound dimensions so every flattened voxel ID fits a CiftiModel. */
static int volume_grid(const nifti_image *nim, CiftiAxis *a)
{
   nifti_dmat44 mat = nim->sform_code > 0 ? nim->sto_xyz : nim->qto_xyz;
   double scale = 1;
   int i, j, n = 1;
   if (nim->sform_code <= 0 && nim->qform_code <= 0) return 0;
   switch (nim->xyz_units) {
      case NIFTI_UNITS_METER: scale = 1000; break;
      case NIFTI_UNITS_MICRON: scale = .001; break;
      case NIFTI_UNITS_MM: break;
      case NIFTI_UNITS_UNKNOWN: WARNING_message("Assuming volume units are mm"); break;
      default: return 0;
   }
   for (i = 0; i < 3; i++) {
      if (nim->dim[i+1] < 1 || nim->dim[i+1] > INT_MAX/n) return 0;
      a->dims[i] = (int)nim->dim[i+1];
      n *= a->dims[i];
      for (j = 0; j < 4; j++) {
         double v = mat.m[i][j]*scale;
         if (!isfinite(v) || fabs(v) > FLT_MAX) return 0;
         a->affine[i][j] = v;
      }
   }
   a->affine[3][3] = 1;
   return nifti_dmat44_inverse(mat).m[3][3] != 0;
}
/* The explicit table (or dlabel master) owns names and colors. Reject
   conflicting GIFTI definitions while allowing padding-only extra keys.
   gifti_io rounds each color to six significant digits on export. */
static int check_metric_labels(const giiLabelTable *g, const CiftiLabelTable *table)
{
   int i, j;
   for (i = 0; i < g->length; i++) {
      const CiftiLabel *e = cifti_find_label(table, g->key[i]);
      if (!e) continue;
      if (!g->label[i] || strcmp(g->label[i], e->name)) return 0;
      if (g->rgba)
         for (j = 0; j < 4; j++)
            if (!(fabs(g->rgba[4*i+j]-e->rgba[j]) <= 6e-7)) return 0;
   }
   return 1;
}

/* A split label volume carries a single Caret table. Check shared
   definitions just as for GIFTI, ignoring keys used only for padding. */
static int check_volume_labels(const nifti_image *nim, const CiftiLabelTable *table)
{
   int i, j, k, ok = 1;
   CiftiLabelTable source = {0};
   for (i = 0; ok && i < nim->num_ext; i++) {
      const nifti1_extension *ext = nim->ext_list+i;
      if (ext->ecode != NIFTI_ECODE_CARET) continue;
      ok = cifti_read_caret_table(ext->edata, ext->esize-8, &source);
      for (j = 0; ok && j < source.count; j++) {
         const CiftiLabel *e = source.entries+j;
         const CiftiLabel *expected = cifti_find_label(table, e->key);
         if (!expected) continue;
         if (strcmp(e->name, expected->name)) ok = 0;
         for (k = 0; k < 4; k++)
            if (fabs(e->rgba[k]-expected->rgba[k]) > 6e-7) ok = 0;
      }
   }
   if (!ok) ERROR_message("Invalid or conflicting volume label table");
   cifti_clear_table(&source);
   return ok;
}

/* Read a single split labels.tsv, including doubled quotes, tabs and
   newlines in the quoted label field. The caller owns partial results. */
static int read_label_table(const char *path, CiftiLabelTable *table)
{
   FILE *fp = fopen(path, "r");
   char *line = NULL, *end;
   size_t size = 0;
   int i, ch, ok;
   if (!fp) return 0;
   ok = getline(&line, &size, fp) > 0 && !strcmp(line, "Key\tName\tRed\tGreen\tBlue\tAlpha\n");
   while (ok && getdelim(&line, &size, '\t', fp) >= 0) {
      long key;
      CiftiLabel *entry;
      FILE *name;
      size_t len = 0;
      errno = 0;
      key = strtol(line, &end, 10);
      if (errno || end == line || key < INT32_MIN || key > INT32_MAX ||
          strcmp(end, "\t") || fgetc(fp) != '"' || table->count == INT_MAX) {
         ok = 0;
         break;
      }
      entry = realloc(table->entries, (table->count+1ULL)*sizeof(*entry));
      if (!entry) { ok = 0; break; }
      table->entries = entry;
      entry += table->count++;
      *entry = (CiftiLabel){.key=(int32_t)key};
      name = open_memstream(&entry->name, &len);
      if (!name) { ok = 0; break; }
      while ((ch = fgetc(fp)) > 0) {
         if (ch == '"' && (ch = fgetc(fp)) != '"') break;
         fputc(ch, name);
      }
      ok = !ferror(name) && ch == '\t';
      if (fclose(name)) ok = 0;
      for (i = 0; ok && i < 4; i++) {
         int delim = i == 3 ? '\n' : '\t';
         ssize_t n = getdelim(&line, &size, delim, fp);
         ok = n > 0 && (line[n-1] == delim || i == 3) &&
              number(line, entry->rgba+i) && entry->rgba[i] >= 0 && entry->rgba[i] <= 1;
      }
   }
   ok = ok && !ferror(fp) && table->count;
   fclose(fp);
   free(line);
   return ok && cifti_sort_table(table);
}

/* Allocate once on the first component, then enforce a common count.
   A split dlabel supplies one file at a time after initial allocation. */
static int set_map_count(ComponentMaps *out, int count)
{
   if (count < 1) return 0;
   if (out->single_map >= 0) return count == 1;
   if (out->tables && count != out->ntables) {
      ERROR_message("Expected %d label maps", out->ntables);
      return 0;
   }
   if (out->nmap) {
      if (count == out->nmap) return 1;
      ERROR_message("Component has %d maps, expected %d", count, out->nmap);
      return 0;
   }
   out->names = calloc(count, sizeof(char *));
   out->buffer = calloc(out->locations->length, sizeof(float));
   if (!out->names || !out->buffer ||
       !cifti_matrix_init(&out->matrix, count, out->locations->length, out->tables ? DT_INT32 : DT_FLOAT32)) {
      ERROR_message("Cannot allocate %d maps by %d locations", count, out->locations->length);
      return 0;
   }
   out->nmap = count;
   return 1;
}

/* A name mismatch may mean the components use different map orders.
   The splitter substitutes underscores for tildes in AFNI labels only. */
static int accept_map_name(ComponentMaps *out, int t, const char *name, int volume)
{
   const char *p = out->names[t];
   if (!name || !*name) return 1;
   if (!p) {
      out->names[t] = strdup(name);
      return out->names[t] != NULL;
   }
   while (*p && (*p == *name || (volume && *p == '~' && *name == '_'))) {
      p++;
      name++;
   }
   if (!*p && !*name) return 1;
   ERROR_message("Conflicting names for map %d. Check map order or supply -map_names", t);
   return 0;
}

/* Set missing defaults or read an explicit complete list. Preserve spaces
   in names and accept both Unix and DOS line endings. */
static int finish_map_names(ComponentMaps *out, const char *path)
{
   int i, ok = 1;
   FILE *fp = path ? fopen(path, "r") : NULL;
   char *line = NULL;
   size_t capacity = 0;
   if (path && !fp) {
      ERROR_message("Cannot read %.4096s", path);
      return 0;
   }
   for (i = 0; ok && i < out->nmap; i++) {
      if (fp) {
         ssize_t n = getline(&line, &capacity, fp);
         if (n <= 0 || memchr(line, 0, n)) { ok = 0; break; }
         while (n && (line[n-1] == '\n' || line[n-1] == '\r')) line[--n] = 0;
         ok = n && accept_map_name(out, i, line, 0);
      } else if (!out->names[i]) {
         char name[32];
         snprintf(name, sizeof(name), "map_%d", i);
         ok = accept_map_name(out, i, name, 0);
      }
   }
   if (fp) {
      if (fgetc(fp) != EOF || ferror(fp)) ok = 0;
      if (fclose(fp)) ok = 0;
      if (!ok) ERROR_message("Expected %d nonempty lines in -map_names", out->nmap);
   }
   free(line);
   return ok;
}

/* Invert fill_surface's scatter. With vertex list [4,0,2], read
   vertices 4, 0 and 2 into consecutive locations starting at m->offset.
   A voxel model uses flat IJK indices instead. Both GIFTI and NIfTI
   buffers are native endian here. Scale in double before narrowing,
   retaining nonfinite samples and never interpreting zero as padding. */
static int gather_model(ComponentMaps *out, const CiftiModel *m, int t,
                        const void *data, int datatype, double slope, double inter)
{
   int j;
   for (j = 0; j < m->count; j++) {
      int k = m->index[j];
      double v, scaled;
      if (!sample_value(data, datatype, k, &v)) {
         ERROR_message("Unsupported component datatype %d", datatype);
         return 0;
      }
      scaled = slope ? v*slope + inter : v;
      if (isfinite(v) && (!isfinite(scaled) || fabs(scaled) > FLT_MAX)) {
         ERROR_message("Map %d exceeds float32 range", t);
         return 0;
      }
      if (out->tables) {
         const CiftiLabel *label = cifti_find_label(out->tables+t, scaled);
         if (!label) {
            ERROR_message("Invalid or unknown label %.17g in map %d", scaled, t);
            return 0;
         }
         ((int32_t *)out->buffer)[j] = label->key;
      } else ((float *)out->buffer)[j] = (float)scaled;
   }
   return cifti_matrix_put(&out->matrix, t, m->offset, m->count, out->buffer);
}

/* Vector, mesh and label arrays cannot be interpreted as scalar maps,
   even when a vector file has the same 5D shape as an AFNI bucket. */
static int scalar_intent(int intent)
{
   switch (intent) {
      case NIFTI_INTENT_LABEL: case NIFTI_INTENT_NODE_INDEX:
      case NIFTI_INTENT_POINTSET: case NIFTI_INTENT_TRIANGLE:
      case NIFTI_INTENT_VECTOR: case NIFTI_INTENT_DISPVECT:
      case NIFTI_INTENT_GENMATRIX: case NIFTI_INTENT_SYMMATRIX:
      case NIFTI_INTENT_RGB_VECTOR: case NIFTI_INTENT_RGBA_VECTOR:
         return 0;
      default: return 1;
   }
}

/* Require one dense array per map, in full mesh vertex order. */
static int gather_metric(ComponentMaps *out, const CiftiModel *m,
                         const char *path, int use_names)
{
   gifti_image *g = gifti_read_image(path, 1);
   char *expected = anatomical_name(m->structure);
   const char *actual = g ? gifti_get_meta_value(&g->meta, "AnatomicalStructurePrimary") : NULL;
   int t, ok = g && expected && g->darray && set_map_count(out, g->numDA);
   if (ok && actual && strcmp(actual, expected)) {
      ERROR_message("Expected %.128s, found %.128s", expected, actual);
      ok = 0;
   }
   if (ok && out->series && !out->explicit_series) ok = metric_timing(out, &g->meta);
   for (t = 0; ok && t < g->numDA; t++) {
      int map = out->single_map >= 0 ? out->single_map : t;
      giiDataArray *da = g->darray[t];
      if (!da || !da->data || da->dims[0] != m->vertices || da->nvals != m->vertices ||
          !(scalar_intent(da->intent) || (out->tables && da->intent == NIFTI_INTENT_LABEL))) {
         ERROR_message("Expected one scalar per vertex (%d) in map %d", m->vertices, t);
         ok = 0;
         break;
      }
      actual = gifti_get_meta_value(&da->meta, "AnatomicalStructurePrimary");
      if (actual && strcmp(actual, expected)) {
         ERROR_message("Map %d expects %.128s, found %.128s", t, expected, actual);
         ok = 0;
         break;
      }
      if (out->series && !out->explicit_series) ok = metric_timing(out, &da->meta);
      if (ok && out->tables && !check_metric_labels(&g->labeltable, out->tables+map)) {
         ERROR_message("Conflicting surface label definitions in map %d", map);
         ok = 0;
      }
      if (ok && use_names) ok = accept_map_name(out, map, gifti_get_meta_value(&da->meta, "Name"), 0);
      if (ok) ok = gather_model(out, m, map, da->data, da->datatype, 1, 0);
   }
   if (!ok) ERROR_message("Cannot use GIFTI metric %.4096s", path);
   if (g) gifti_free_image(g);
   free(expected);
   return ok;
}

/* Compare all eight corner voxel centers in RAS+ mm. The tolerance
   accommodates rounding an oblique double affine to a NIfTI-1 sform.
   Include one step even on singleton axes to check their basis vectors. */
static int matching_grid(const CiftiAxis *axis, const nifti_image *nim)
{
   const double tolerance_mm = 0.001;
   CiftiAxis grid = {0};
   int i, j, corner;
   if (!volume_grid(nim, &grid) || memcmp(grid.dims, axis->dims, sizeof(grid.dims))) return 0;
   for (corner = 0; corner < 8; corner++)
      for (i = 0; i < 3; i++) {
         double delta = grid.affine[i][3] - axis->affine[i][3];
         for (j = 0; j < 3; j++) {
            int last = axis->dims[j] > 1 ? axis->dims[j]-1 : 1;
            if (corner & (1<<j)) delta += last*(grid.affine[i][j] - axis->affine[i][j]);
         }
         if (!isfinite(delta) || fabs(delta) > tolerance_mm) return 0;
      }
   return 1;
}

/* Use AFNI's header reader for BRICK_LABS only. It sets a process-wide
   nifti_clib flag, which must not affect subsequent matrix reads. */
static int volume_names(ComponentMaps *out, const char *path, const nifti_image *nim)
{
   int i, ok, shift;
   THD_3dim_dataset *dset;
   for (i = 0; i < nim->num_ext; i++)
      if (nim->ext_list[i].ecode == NIFTI_ECODE_AFNI) break;
   if (i == nim->num_ext) return 1;
   shift = nifti_get_alter_cifti();
   dset = THD_open_nifti((char *)path);
   nifti_set_alter_cifti(shift);
   if (!dset) return 0;
   ok = DSET_NVALS(dset) == out->nmap;
   for (i = 0; ok && i < out->nmap; i++) {
      const char *label = DSET_BRICK_LABEL(dset, i);
      if (label && strcmp(label, NO_LAB_FLAG)) ok = accept_map_name(out, i, label, 1);
   }
   DSET_deletepp(dset);
   return ok;
}

/* Read one brick at a time in file order. Raw reads avoid replacing
   NaN/Inf with zero and let us apply the NIfTI slope exactly once. */
static int gather_volume(ComponentMaps *out, const char *path, int use_names)
{
   nifti_image *nim = NULL;
   znzFile fp = nifti_image_open(path, "rb", &nim);
   const CiftiAxis *a = out->locations;
   int nxyz = a->dims[0]*a->dims[1]*a->dims[2], i, t, ok = 0;
   int64_t count;
   size_t bytes;
   void *brick = NULL;
   if (!fp || !nim || nim->nbyper <= 0 || nim->ndim < 3 || nim->ndim > 5 ||
       (nim->ndim == 5 && nim->nt != 1) ||
       !(scalar_intent(nim->intent_code) || (out->tables && nim->intent_code == NIFTI_INTENT_LABEL)) ||
       nim->iname_offset < 0 || !matching_grid(a, nim)) {
      ERROR_message("Expected a scalar volume matching the master grid and affine");
      goto cleanup;
   }
   count = nim->ndim == 5 ? nim->nu : nim->ndim == 4 ? nim->nt : 1;
   if (count < 1 || count > INT_MAX || nim->nvox != count*nxyz ||
       (size_t)nxyz > SIZE_MAX/nim->nbyper || !set_map_count(out, (int)count) ||
       (out->series && !out->explicit_series && !volume_timing(out, nim)) ||
       (use_names && !volume_names(out, path, nim))) goto cleanup;
   if (out->tables && count == 1 &&
       !check_volume_labels(nim, out->tables + (out->single_map >= 0 ? out->single_map : 0)))
      goto cleanup;
   bytes = (size_t)nxyz*nim->nbyper;
   brick = malloc(bytes);
   if (!brick || znzseek(fp, nim->iname_offset, SEEK_SET) < 0 ||
       znztell(fp) != nim->iname_offset) goto cleanup;
   ok = 1;
   for (t = 0; ok && t < count; t++) {
      if (znzread(brick, 1, bytes, fp) != bytes) {
         ERROR_message("Cannot read brick %d from %.4096s", t, path);
         ok = 0;
         break;
      }
      if (nim->nbyper > 1 && nim->byteorder != nifti_short_order())
         nifti_swap_Nbytes(nxyz, nim->nbyper, brick);
      for (i = 0; ok && i < a->nmodels; i++)
         if (!a->models[i].vertices)
            ok = gather_model(out, a->models+i, out->single_map >= 0 ? out->single_map : t,
                              brick, nim->datatype,
                              nim->scl_slope, nim->scl_inter);
   }
cleanup:
   free(brick);
   if (fp && znzclose(fp)) ok = 0;
   if (nim) nifti_image_free(nim);
   if (!ok) ERROR_message("Cannot use volume %.4096s", path);
   return ok;
}

/* Match by structure, independently of flag order. Every master model
   must be supplied, and extra inputs would silently discard data. */
static int gather_components(const Options *opt, ComponentMaps *out)
{
   int i, j, used = 0;
   int names = !out->series && !opt->map_names && (!out->tables || opt->label_table);
   const CiftiAxis *axis = out->locations;
   if ((axis->nvoxels > 0) != (opt->volume != NULL)) {
      ERROR_message("Supply -volume exactly when the master contains voxels");
      return 0;
   }
   for (i = 0; i < axis->nmodels; i++) {
      const CiftiModel *m = axis->models+i;
      if (!m->vertices) continue;
      for (j = 0; j < opt->nmetrics; j++)
         if (!strcmp(m->structure, opt->metrics[j].structure)) break;
      if (j == opt->nmetrics) {
         ERROR_message("Missing metric for %.128s", m->structure);
         return 0;
      }
      if (!gather_metric(out, m, opt->metrics[j].path, names)) return 0;
      used++;
   }
   if (used != opt->nmetrics) {
      ERROR_message("Duplicate metric or surface absent from master");
      return 0;
   }
   if (opt->volume && !gather_volume(out, opt->volume, names)) return 0;
   return 1;
}

/* ----------------------- New brain models ----------------------- */

/* Use CIFTI structure names (as accepted by wb_command), never arbitrary
   strings from a TSV in an XML attribute or a split filename. */
static int known_structure(const char *s)
{
   static const char *names[] = {
      "CORTEX_LEFT","CORTEX_RIGHT","CEREBELLUM","ACCUMBENS_LEFT","ACCUMBENS_RIGHT",
      "ALL_GREY_MATTER","ALL_WHITE_MATTER","AMYGDALA_LEFT","AMYGDALA_RIGHT","BRAIN_STEM",
      "CAUDATE_LEFT","CAUDATE_RIGHT","CEREBELLAR_WHITE_MATTER_LEFT",
      "CEREBELLAR_WHITE_MATTER_RIGHT","CEREBELLUM_LEFT","CEREBELLUM_RIGHT",
      "CEREBRAL_WHITE_MATTER_LEFT","CEREBRAL_WHITE_MATTER_RIGHT","CORTEX",
      "DIENCEPHALON_VENTRAL_LEFT","DIENCEPHALON_VENTRAL_RIGHT","HIPPOCAMPUS_LEFT",
      "HIPPOCAMPUS_RIGHT","HIPPOCAMPUS_DENTATE_LEFT","HIPPOCAMPUS_DENTATE_RIGHT",
      "OTHER","OTHER_GREY_MATTER","OTHER_WHITE_MATTER","PALLIDUM_LEFT","PALLIDUM_RIGHT",
      "PUTAMEN_LEFT","PUTAMEN_RIGHT","THALAMUS_LEFT","THALAMUS_RIGHT",NULL
   };
   int i;
   for (i = 0; names[i]; i++) if (!strcmp(s, names[i])) return 1;
   return 0;
}

/* The axis owns the new model even if later population fails. */
static CiftiModel *append_model(CiftiAxis *a, const char *name, int vertices)
{
   CiftiModel *m;
   int i;
   if (!known_structure(name)) return NULL;
   for (i = 0; i < a->nmodels; i++)
      if (!strcmp(a->models[i].structure, name) && !!a->models[i].vertices == !!vertices)
         return NULL;
   m = realloc(a->models, (a->nmodels+1ULL)*sizeof(*m));
   if (!m) return NULL;
   a->models = m;
   m += a->nmodels++;
   *m = (CiftiModel){0};
   m->vertices = vertices;
   m->structure = strdup(name);
   return m->structure ? m : NULL;
}

/* Positive ROI values include a vertex. A wall mask has the opposite
   meaning. Signal values never determine inclusion, even at zero. */
static int surface_model(CiftiAxis *a, const MetricInput *input, const char *mask, int invert)
{
   gifti_image *g = gifti_read_image(mask ? mask : input->path, mask != NULL);
   giiDataArray *da = g && g->numDA && g->darray ? g->darray[0] : NULL;
   char *expected = anatomical_name(input->structure);
   int i, n = da ? da->dims[0] : 0, ok = 0;
   CiftiModel *m;
   if (!da || !expected || n <= 0 || da->nvals != n) goto cleanup;
   if (mask) {
      const char *name = gifti_get_meta_value(&g->meta, "AnatomicalStructurePrimary");
      const char *side = gifti_get_meta_value(&da->meta, "AnatomicalStructurePrimary");
      if (g->numDA != 1 || !da->data || !scalar_intent(da->intent) ||
          (name && strcmp(name, expected)) || (side && strcmp(side, expected))) goto cleanup;
   }
   m = append_model(a, input->structure, n);
   if (!m || !(m->index = calloc(n, sizeof(int)))) goto cleanup;
   m->offset = a->length;
   for (i = 0; i < n; i++) {
      double v = 1;
      if (mask && (!sample_value(da->data, da->datatype, i, &v) || !isfinite(v) || v < 0))
         goto cleanup;
      if ((v > 0) != invert) m->index[m->count++] = i;
   }
   if (!m->count || m->count > INT_MAX - a->length) goto cleanup;
   a->length += m->count;
   ok = 1;
cleanup:
   if (!ok) ERROR_message("Invalid or empty surface coverage for %.128s", input->structure);
   if (g) gifti_free_image(g);
   free(expected);
   return ok;
}

/* Read the splitter's ID-to-structure table. IDs need not be consecutive.
   The table order determines volume model order. */
static int structure_ids(CiftiAxis *a, const char *path, int **ids)
{
   FILE *fp = fopen(path, "r");
   char *line = NULL;
   size_t size = 0;
   int i, n = 0, ok;
   if (!fp) return 0;
   ok = getline(&line, &size, fp) > 0 && (!strcmp(line, "ID\tStructure\n") ||
        !strcmp(line, "ID\tStructure\r\n"));
   while (ok && getline(&line, &size, fp) >= 0) {
      char *end;
      long key;
      int *tmp;
      line[strcspn(line, "\r\n")] = 0;
      errno = 0;
      key = strtol(line, &end, 10);
      if (errno || key <= 0 || key > INT_MAX || *end != '\t') { ok = 0; break; }
      for (i = 0; i < n; i++) if ((*ids)[i] == key) break;
      if (i < n || !append_model(a, end+1, 0)) { ok = 0; break; }
      tmp = realloc(*ids, (n+1ULL)*sizeof(int));
      if (!tmp) { ok = 0; break; }
      *ids = tmp;
      tmp[n++] = (int)key;
   }
   ok = ok && n && !ferror(fp);
   free(line);
   fclose(fp);
   return ok;
}

/* Workbench structure label volumes use extension 30. The zero key
   is unassigned. Positive IDs occur in ascending key order. */
static int caret_structure_ids(CiftiAxis *a, const nifti_image *nim, int **ids)
{
   CiftiLabelTable table = {0};
   int i, n = 0, ok = 0;
   for (i = 0; i < nim->num_ext; i++) {
      const nifti1_extension *ext = nim->ext_list+i;
      if (ext->ecode == NIFTI_ECODE_CARET &&
          !cifti_read_caret_table(ext->edata, ext->esize-8, &table)) goto cleanup;
   }
   if (!table.count || !(*ids = calloc(table.count, sizeof(int)))) goto cleanup;
   for (i = 0; i < table.count; i++) {
      CiftiLabel *e = table.entries+i;
      if (e->key == 0) continue;
      if (e->key < 0 || !append_model(a, e->name, 0)) goto cleanup;
      (*ids)[n++] = e->key;
   }
   ok = n > 0;
cleanup:
   cifti_clear_table(&table);
   return ok;
}

/* Count and fill in two passes to avoid a full grid per structure.
   Each voxel belongs to at most one model. Zero is unassigned. */
static int volume_models(CiftiAxis *a, const Options *opt)
{
   nifti_image *nim = nifti_image_read(opt->structures, 0);
   int first = a->nmodels, *ids = NULL, i, j, n, ok = 0;
   if (!nim || nim->ndim < 3 || !volume_grid(nim, a) ||
       nim->nvox != a->dims[0]*a->dims[1]*a->dims[2] ||
       (nim->scl_slope && (nim->scl_slope != 1 || nim->scl_inter != 0)) ||
       (nim->datatype != DT_UINT8 && nim->datatype != DT_INT8 &&
        nim->datatype != DT_UINT16 && nim->datatype != DT_INT16 &&
        nim->datatype != DT_INT32 && nim->datatype != DT_UINT32) ||
       nifti_image_load(nim)) goto cleanup;
   if (opt->structure_table) {
      if (!structure_ids(a, opt->structure_table, &ids)) goto cleanup;
   } else if (!caret_structure_ids(a, nim, &ids)) goto cleanup;
   n = a->nmodels - first;
   for (i = 0; i < nim->nvox; i++) {
      double id;
      if (!sample_value(nim->data, nim->datatype, i, &id)) goto cleanup;
      if (!id) continue;
      for (j = 0; j < n && id != ids[j]; j++) {}
      if (j == n) goto cleanup;
      a->models[first+j].count++;
   }
   for (j = first; j < a->nmodels; j++) {
      CiftiModel *m = a->models+j;
      if (!m->count || m->count > INT_MAX-a->length) goto cleanup;
      m->index = calloc(m->count, sizeof(int));
      if (!m->index) goto cleanup;
      m->offset = a->length;
      a->length += m->count;
      a->nvoxels += m->count;
      m->count = 0;
   }
   for (i = 0; i < nim->nvox; i++) {
      double id;
      CiftiModel *m;
      if (!sample_value(nim->data, nim->datatype, i, &id)) goto cleanup;
      if (!id) continue;
      for (j = 0; j < n && id != ids[j]; j++) {}
      m = a->models+first+j;
      m->index[m->count++] = i;
   }
   ok = 1;
cleanup:
   if (!ok) ERROR_message("Invalid structure volume or ID table. Check IDs, names and grid");
   free(ids);
   if (nim) nifti_image_free(nim);
   return ok;
}

/* Fresh cortical models are always left then right. Other explicitly
   requested full meshes follow in command order, then voxel structures. */
static int build_geometry(CiftiAxis *a, const Options *opt)
{
   int pass, j;
   a->type = strdup("BRAIN_MODELS");
   if (!a->type) return 0;
   for (pass = 0; pass < 3; pass++) {
      const char *mask = pass < 2 ? opt->roi[pass] : NULL;
      int used = 0;
      for (j = 0; j < opt->nmetrics; j++) {
         const MetricInput *m = opt->metrics+j;
         int side = !strcmp(m->structure,"CORTEX_LEFT") ? 0 :
                    !strcmp(m->structure,"CORTEX_RIGHT") ? 1 : 2;
         if (side != pass) continue;
         if (!mask && !opt->all_vertices) {
            ERROR_message("Supply a matching ROI or -all_vertices for %.128s", m->structure);
            return 0;
         }
         if (!surface_model(a, m, mask, mask && opt->invert[pass])) return 0;
         used++;
      }
      if (mask && !used) {
         ERROR_message("Unused surface ROI");
         return 0;
      }
   }
   return !opt->structures || volume_models(a, opt);
}

/* ---------------------- Volume projection ----------------------- */

/* Interpret the mesh coordinates directly in RAS+ mm. Require an identity
   transform and in-grid vertices to avoid silently sampling another space
   or extrapolating outside the image. xyz stores three contiguous vectors. */
static int mesh_indices(const giiDataArray *da, const CiftiAxis *grid, float *xyz)
{
   nifti_dmat44 mat;
   int i, j, k, n = da->dims[0];
   memcpy(mat.m, grid->affine, sizeof(mat.m));
   mat = nifti_dmat44_inverse(mat);
   for (k = 0; k < da->numCS; k++)
      for (i = 0; i < 4; i++)
         for (j = 0; j < 4; j++)
            if (da->coordsys[k]->xform[i][j] != (i == j)) return 0;
   for (k = 0; k < n; k++) {
      double ras[3];
      for (j = 0; j < 3; j++) {
         int idx = da->ind_ord == GIFTI_IND_ORD_COL_MAJOR ? n*j+k : 3*k+j;
         if (!sample_value(da->data, da->datatype, idx, ras+j)) return 0;
      }
      for (i = 0; i < 3; i++) {
         double v = mat.m[i][3];
         for (j = 0; j < 3; j++) v += mat.m[i][j]*ras[j];
         if (!isfinite(v) || v < 0 || v > grid->dims[i]-1) return 0;
         xyz[i*n+k] = (float)v;
      }
   }
   return 1;
}

/* Separate point sampling from assembly. Use AFNI's trilinear interpolator
   and read only one native NIfTI brick at a time, with no reorientation. */
static int project_volume(const Options *opt, const char *stage)
{
   nifti_image *nim = NULL;
   znzFile fp = nifti_image_open(opt->project, "rb", &nim);
   gifti_image *mesh = NULL, *g = NULL;
   giiDataArray *points = NULL;
   CiftiAxis grid = {0};
   ComponentMaps timing_info = {0};
   MRI_IMAGE *im = NULL;
   const char *side;
   float *xyz = NULL;
   void *brick = NULL;
   int i, t, n, nxyz, nt, ok = 0;
   size_t bytes;
   if (!fp || !nim) {
      ERROR_message("Cannot open -project volume %.4096s", opt->project);
      goto cleanup;
   }
   if (nim->nbyper <= 0 || !scalar_intent(nim->intent_code) ||
       nim->ndim < 3 || nim->ndim > 4 || nim->nt > INT_MAX ||
       !volume_grid(nim, &grid) || !volume_timing(&timing_info, nim)) {
      ERROR_message("Expected a 3D or 4D scalar volume with valid grid and timing in %.4096s",
                    opt->project);
      goto cleanup;
   }
   mesh = gifti_read_image(opt->surface, 1);
   if (!mesh) {
      ERROR_message("Cannot read -surface %.4096s", opt->surface);
      goto cleanup;
   }
   for (i = 0; i < mesh->numDA; i++)
      if (mesh->darray[i]->intent == NIFTI_INTENT_POINTSET) {
         if (points) {
            ERROR_message("Multiple POINTSET arrays in %.4096s", opt->surface);
            goto cleanup;
         }
         points = mesh->darray[i];
      }
   if (!points || !points->data || points->num_dim != 2 || points->dims[1] != 3 ||
       points->dims[0] < 1 || points->dims[0] > INT_MAX/3 ||
       points->nvals != 3*points->dims[0]) {
      ERROR_message("Expected an N x 3 POINTSET in %.4096s", opt->surface);
      goto cleanup;
   }
   n = points->dims[0];
   xyz = calloc((size_t)3*n, sizeof(float));
   if (!xyz || !mesh_indices(points, &grid, xyz)) {
      ERROR_message("Expected in-grid RAS+ mm coordinates with identity transform in %.4096s",
                    opt->surface);
      goto cleanup;
   }
   nxyz = grid.dims[0]*grid.dims[1]*grid.dims[2];
   nt = nim->ndim == 4 ? nim->nt : 1;
   if (nt < 1 || nim->nvox != (int64_t)nxyz*nt || nim->iname_offset < 0 ||
       (size_t)nxyz > SIZE_MAX/nim->nbyper || znzseek(fp, nim->iname_offset, SEEK_SET) < 0) {
      ERROR_message("Invalid dimensions or data offset in %.4096s", opt->project);
      goto cleanup;
   }
   bytes = (size_t)nxyz*nim->nbyper;
   brick = malloc(bytes);
   im = mri_new_vol(grid.dims[0],grid.dims[1],grid.dims[2],MRI_float);
   g = gifti_create_image(nt, timing_info.have_step ? NIFTI_INTENT_TIME_SERIES : NIFTI_INTENT_NONE,
                          DT_FLOAT32, 1, &n, 1);
   if (!brick || !im || !g) goto cleanup;
   side = gifti_get_meta_value(&mesh->meta, "AnatomicalStructurePrimary");
   if (!side) side = gifti_get_meta_value(&points->meta, "AnatomicalStructurePrimary");
   if (side && gifti_add_to_meta(&g->meta, "AnatomicalStructurePrimary", side, 1)) goto cleanup;
   if (timing_info.have_step && (!add_number(&g->meta, "TimeStep", timing_info.step) ||
       !add_number(&g->meta, "TimeStart", timing_info.start))) goto cleanup;
   for (t = 0; t < nt; t++) {
      if (znzread(brick, 1, bytes, fp) != bytes) {
         ERROR_message("Cannot read brick %d from %.4096s", t, opt->project);
         goto cleanup;
      }
      if (nim->nbyper > 1 && nim->byteorder != nifti_short_order())
         nifti_swap_Nbytes(nxyz, nim->nbyper, brick);
      for (i = 0; i < nxyz; i++) {
         double v;
         if (!sample_value(brick, nim->datatype, i, &v)) {
            ERROR_message("Unsupported datatype %d in %.4096s", nim->datatype, opt->project);
            goto cleanup;
         }
         if (nim->scl_slope) v = v*nim->scl_slope + nim->scl_inter;
         if (!isfinite(v) || fabs(v) > FLT_MAX) {
            ERROR_message("Invalid float32 value %.17g in %.4096s at brick %d, voxel %d",
                          v, opt->project, t, i);
            goto cleanup;
         }
         MRI_FLOAT_PTR(im)[i] = (float)v;
      }
      g->darray[t]->encoding = GIFTI_ENCODING_B64GZ;
      GA_interp_linear(im, n, xyz, xyz+n, xyz+2*n, g->darray[t]->data);
   }
   ok = !gifti_write_image(g, stage, 1) && gifti_complete(stage);
cleanup:
   if (fp && znzclose(fp)) ok = 0;
   if (nim) nifti_image_free(nim);
   if (mesh) gifti_free_image(mesh);
   if (g) gifti_free_image(g);
   if (im) mri_free(im);
   free(xyz);
   free(brick);
   return ok;
}

/* ------------------------ CIFTI assembly ------------------------ */

/* Protect explicit inputs and all generated split filenames from aliases. */
static int distinct_input(const char *dest, const char *src)
{
   struct stat a, b;
   if (!dest || !src || stat(dest, &a)) return 1;
   return !stat(src, &b) && (a.st_dev != b.st_dev || a.st_ino != b.st_ino);
}

/* Permit a new file or an explicitly requested regular-file overwrite.
   Compare device and inode so a second name cannot hide an input. */
static int output_allowed(const Options *opt, const char *path)
{
   struct stat dest;
   const char *files[] = {opt->master, opt->volume, opt->map_names, opt->matrix,
      opt->roi[0], opt->roi[1], opt->structures, opt->structure_table,
      opt->label_table, opt->project, opt->surface};
   int i;
   if (lstat(path, &dest)) return errno == ENOENT;
   if (!opt->overwrite || !S_ISREG(dest.st_mode)) return 0;
   for (i = 0; i < sizeof(files)/sizeof(files[0]); i++)
      if (!distinct_input(path, files[i])) return 0;
   for (i = 0; i < opt->nmetrics; i++)
      if (!distinct_input(path, opt->metrics[i].path)) return 0;
   return 1;
}

/* Split label files have one map per file, with independent key spaces.
   Discard padding by gathering only at the master's listed locations. */
static int gather_split(const char *prefix, const char *dest, ComponentMaps *out)
{
   int i, t, ok = set_map_count(out, out->ntables);
   for (t = 0; ok && t < out->nmap; t++) {
      char tag[32] = "";
      out->single_map = t;
      if (out->nmap > 1) snprintf(tag, sizeof(tag), "map%03d.", t);
      for (i = 0; ok && i <= out->locations->nmodels; i++) {
         const CiftiModel *m = i < out->locations->nmodels ? out->locations->models+i : NULL;
         const char *part = m ? m->structure : "vol";
         char *path;
         if (m ? !m->vertices : !out->locations->nvoxels) continue;
         if (!strcmp(part, "CORTEX_LEFT")) part = "L";
         if (!strcmp(part, "CORTEX_RIGHT")) part = "R";
         path = malloc(strlen(prefix)+strlen(part)+strlen(tag)+32);
         if (!path) return 0;
         sprintf(path, "%s.%s%s%s", prefix, tag, part, m ? ".label.gii" : ".nii.gz");
         ok = distinct_input(dest, path) &&
              (m ? gather_metric(out, m, path, 0) : gather_volume(out, path, 0));
         free(path);
      }
   }
   return ok;
}

/* Compare only the fields the splitter writes. AFNI tools may add
   unrelated comments anywhere. The expected values borrow storage from
   the in-memory header, including quotes and escaped label characters. */
typedef struct {
   const char *name;
   char *expected;
   int seen;
} MatrixField;

/* Identify an AFNI declaration after '#'. Ignore spacing around '='.
   A recognized name with no '=' is malformed and has a NULL value. */
static MatrixField *matrix_field(MatrixField *fields, char *line, char **value)
{
   char *name, *end;
   size_t len;
   *value = NULL;
   name = line + 1;
   name += strspn(name, " \t");
   len = strcspn(name, " \t=\r\n");
   while (fields->name &&
          (strlen(fields->name) != len || strncmp(name, fields->name, len))) fields++;
   if (!fields->name) return NULL;
   end = name + len;
   end += strspn(end, " \t");
   if (*end == '=') {
      end++;
      *value = end + strspn(end, " \t");
      end = *value + strlen(*value);
      while (end > *value && isspace((unsigned char)end[-1])) *--end = '\0';
   }
   return fields;
}

/* Use the exporter's own spelling and precision for both text formats.
   The caller frees *text even on failure. TSV has one required line. */
static int expected_header(const CiftiInfo *c, int tsv, MatrixField *fields, char **text)
{
   size_t len = 0;
   FILE *fp = open_memstream(text, &len);
   char *line, *next, *value;
   int ok;
   if (!fp) return 0;
   matrix_header(fp, c, tsv);
   ok = !ferror(fp);
   if (fclose(fp) || !ok) return 0;
   for (line = *text; line && *line; line = next) {
      MatrixField *field;
      next = strchr(line, '\n');
      if (next) *next++ = '\0';
      if (tsv) break;
      field = matrix_field(fields, line, &value);
      if (!field || !value) return 0;
      field->expected = value;
   }
   return 1;
}

/* Parse one text row (axis 0 fixed). Label keys must belong to this
   map's table. Return the first bad column, or cols for a complete row. */
static int matrix_values(char *p, int tsv, int cols, const CiftiLabelTable *table,
                         void *data)
{
   int j;
   for (j = 0; j < cols; j++) {
      char *end;
      double v;
      if (tsv) {
         p += strspn(p, " ");
         if (*p == '\t') return j;
      }
      errno = 0;
      v = strtod(p, &end);
      if (end == p || errno || (*end && !isspace((unsigned char)*end))) return j;
      if (table) {
         const CiftiLabel *entry = cifti_find_label(table, v);
         if (!entry) return j;
         ((int32_t *)data)[j] = entry->key;
      } else ((double *)data)[j] = v;
      p = end;
      if (tsv) {
         p += strspn(p, " ");
         if (j+1 < cols) {
            if (*p != '\t') return j;
            p++;
         } else if (*p == '\t') return j;
      }
   }
   while (isspace((unsigned char)*p)) p++;
   return *p ? cols-1 : cols;
}

/* Text rows select axis 0, which varies fastest in NIfTI. Preserve
   both axes in master order, even for a square connectivity matrix.
   A numeric 1D file may omit all metadata. Once any field appears we
   require the entire matching set before the first sample. */
static int read_matrix(const char *path, const CiftiInfo *c, CiftiMatrix *matrix)
{
   MatrixField fields[] = {
      {"ColumnLabels", NULL, 0}, {"RowLabels", NULL, 0},
      {"RowTR", NULL, 0}, {"CIFTISeriesStart", NULL, 0}, {NULL, NULL, 0}
   };
   int rows = c->size[0], cols = c->size[1], i = 0, j;
   int tsv = STRING_HAS_SUFFIX(path, ".tsv");
   int named = !c->mapping[0]->nmodels && !c->mapping[1]->nmodels && c->can_split;
   size_t size = 0;
   char *line = NULL, *expected = NULL;
   FILE *fp = fopen(path, "r");
   void *data = NULL;
   int have_fields = 0, ok = 0;

   if (!fp) {
      ERROR_message("Cannot open -matrix %.4096s: %s", path, strerror(errno));
      return 0;
   }
   data = calloc(cols, c->tables ? sizeof(int32_t) : sizeof(double));
   if (!data || !cifti_matrix_init(matrix, rows, cols, c->tables ? DT_INT32 : DT_FLOAT64)) {
      ERROR_message("Cannot allocate %d x %d matrix for %.4096s", rows, cols, path);
      goto cleanup;
   }
   if (named && !expected_header(c, tsv, fields, &expected)) {
      ERROR_message("Cannot prepare master header for %.4096s", path);
      goto cleanup;
   }
   if (tsv) {
      if (getline(&line, &size, fp) < 0) {
         ERROR_message("Missing TSV header in %.4096s", path);
         goto cleanup;
      }
      line[strcspn(line, "\r\n")] = '\0';
      if (named && strcmp(line, expected)) {
         ERROR_message("TSV column labels in %.4096s differ from master", path);
         goto cleanup;
      }
   }
   while (getline(&line, &size, fp) >= 0) {
      char *p = line, *value;
      MatrixField *field;
      while (isspace((unsigned char)*p)) p++;
      if (!*p) continue;
      if (*p == '#') {
         if (tsv || !named) continue;
         field = matrix_field(fields, p, &value);
         if (!field) continue;
         if (i || field->seen || !field->expected || !value || strcmp(field->expected, value)) {
            ERROR_message("%s in %.4096s must occur once before data and match the master",
                          field->name, path);
            goto cleanup;
         }
         have_fields = field->seen = 1;
         continue;
      }
      if (i == 0 && have_fields)
         for (field = fields; field->name; field++)
            if (field->expected && !field->seen) {
               ERROR_message("Missing %s in %.4096s", field->name, path);
               goto cleanup;
            }
      if (i >= rows) {
         ERROR_message("Expected only %d rows in %.4096s", rows, path);
         goto cleanup;
      }
      j = matrix_values(line, tsv, cols, c->tables ? c->tables+i : NULL, data);
      if (j != cols) {
         ERROR_message("Invalid row %d near column %d in %.4096s (expected %d values)",
                       i+1, j+1, path, cols);
         goto cleanup;
      }
      if (!cifti_matrix_put(matrix, i, 0, cols, data)) {
         ERROR_message("Cannot store row %d from %.4096s", i+1, path);
         goto cleanup;
      }
      i++;
   }
   ok = feof(fp) && !ferror(fp) && i == rows;
   if (!ok) ERROR_message("Expected %d x %d matrix in %.4096s", rows, cols, path);
cleanup:
   free(expected);
   free(data);
   free(line);
   fclose(fp);
   return ok;
}

/* Summarize actual output order after all components have been checked. */
static void report_creation(const CiftiAxis *axis0, const CiftiAxis *axis1)
{
   int i, j;
   const CiftiAxis *a = axis1->nmodels ? axis1 : axis0;
   printf("%s %d x %s %d\n", axis0->type, axis0->length, axis1->type, axis1->length);
   if (axis0->unit) printf("start %.17g step %.17g %s\n", axis0->start, axis0->step, axis0->unit);
   if (axis0->names)
      for (i = 0; i < axis0->length; i++) printf("map %d %s\n", i, axis0->names[i]);
   for (i = 0; i < a->nmodels; i++)
      printf("%s offset %d count %d\n", a->models[i].structure, a->models[i].offset, a->models[i].count);
   if (a->nvoxels) {
      printf("grid %d %d %d (IJK to RAS+ mm)\n", a->dims[0], a->dims[1], a->dims[2]);
      for (i = 0; i < 3; i++)
         for (j = 0; j < 4; j++) printf("%.17g%c", a->affine[i][j], j == 3 ? '\n' : ' ');
   }
}

/* A dlabel map has its own key space. Borrow tables from the master,
   or read one explicit table into storage owned by assemble(). */
static int select_label_tables(const Options *opt, const CiftiInfo *info,
                               ComponentMaps *maps, CiftiLabelTable *table)
{
   if (opt->label_table) {
      if (!read_label_table(opt->label_table, table)) {
         ERROR_message("Expected unique signed keys and RGBA in %.4096s", opt->label_table);
         return 0;
      }
      maps->tables = table;
      maps->ntables = 1;
   } else if (info && info->tables) {
      maps->tables = info->tables;
      maps->ntables = info->size[0];
   } else {
      ERROR_message("Supply -label_table or a dlabel -master");
      return 0;
   }
   return 1;
}

/* Build axis 0 after gathering the components. Scalar names and series
   timing may come from the data. A master's label names travel with
   its label tables unless overridden. The axis borrows all strings. */
static int make_map_axis(const Options *opt, const CiftiInfo *info,
                         ComponentMaps *maps, CiftiAxis *axis)
{
   axis->length = maps->nmap;
   if (maps->series) {
      if (series_axis(opt, maps, axis)) return 1;
      ERROR_message("Missing or invalid series timing. Supply -series STEP START UNIT");
      return 0;
   }
   axis->type = maps->tables ? "LABELS" : "SCALARS";
   axis->tables = maps->tables;
   if (maps->tables && !opt->label_table && !opt->map_names)
      axis->names = info->names;
   else {
      if (!finish_map_names(maps, opt->map_names)) return 0;
      axis->names = maps->names;
   }
   return 1;
}

/* Mixed connectivity needs one complete dense map per master parcel.
   A name mismatch would assign connectivity to the wrong parcel. */
static int gather_parcel_maps(const Options *opt, const CiftiAxis *parcels,
                              ComponentMaps *maps)
{
   int i;
   if (!gather_components(opt, maps)) return 0;
   if (maps->nmap != parcels->length) {
      ERROR_message("Expected %d parcel maps", parcels->length);
      return 0;
   }
   for (i = 0; i < maps->nmap; i++)
      if (maps->names[i] && strcmp(maps->names[i], parcels->parcels[i].name)) {
         ERROR_message("Parcel name mismatch at map %d", i);
         return 0;
      }
   return 1;
}

/* Keep all borrowed axes alive through the write. Only a fresh dense
   mapping needs an independent free. A NULL stage requests validation. */
static int assemble(const Options *opt, const char *stage, const char *dest)
{
   CiftiReader *master = opt->master ? cifti_open(opt->master) : NULL;
   const CiftiInfo *info = master ? cifti_info(master) : NULL;
   CiftiAxis *fresh = NULL, new_maps = {0};
   const CiftiAxis *axis0, *axis1;
   CiftiLabelTable table = {0};
   ComponentMaps maps = {.single_map = -1};
   int mixed = !strcmp(opt->create, "pdconn") || !strcmp(opt->create, "dpconn");
   int i, locations_first = 0, ok = 0;
   if (opt->master && !master) return 0;

   if (opt->matrix || mixed) {
      /* Both axes are fixed. Text already follows the master's axes.
         Components always arrive one parcel at a time, even in pdconn
         where the dense locations occupy the fast axis. */
      if (!info || strcmp(opt->create, info->type) || !strcmp(info->type, "other")) {
         ERROR_message("Matrix or connectivity creation requires a matching master type");
         goto cleanup;
      }
      axis0 = info->mapping[0];
      axis1 = info->mapping[1];
      if (opt->matrix) {
         if (!read_matrix(opt->matrix, info, &maps.matrix)) goto cleanup;
      } else {
         int parcel_axis = cifti_mixed_parcel_axis(info);
         locations_first = parcel_axis == 1;
         maps.locations = location_mapping(info, parcel_axis);
         if (!gather_parcel_maps(opt, info->mapping[parcel_axis], &maps)) goto cleanup;
      }
   } else {
      /* Dense scalar, series or label data. Establish the location order
         first, gather samples, then describe the resulting map axis. */
      if (!master) {
         fresh = calloc(1, sizeof(*fresh));
         if (!fresh || !build_geometry(fresh, opt)) goto cleanup;
      }
      maps.locations = fresh ? fresh : info->mapping[1];
      if (!maps.locations->nmodels) {
         ERROR_message("Expected dense locations on master axis 1");
         goto cleanup;
      }
      maps.series = !strcmp(opt->create, "dtseries");
      maps.explicit_series = opt->step != NULL;
      if (!strcmp(opt->create, "dlabel") && !select_label_tables(opt, info, &maps, &table))
         goto cleanup;
      if (opt->from_split) {
         if (!gather_split(opt->from_split, dest, &maps)) goto cleanup;
      } else if (!gather_components(opt, &maps)) goto cleanup;
      if (!make_map_axis(opt, info, &maps, &new_maps)) goto cleanup;
      axis0 = &new_maps;
      axis1 = maps.locations;
   }

   ok = cifti_write_matrix(stage, axis0, axis1, &maps.matrix, locations_first);
   if (ok && opt->dry_run) {
      report_creation(axis0, axis1);
      ok = !ferror(stdout);
   }
cleanup:
   cifti_clear_table(&table);
   for (i = 0; i < maps.nmap; i++) free(maps.names[i]);
   free(maps.names);
   free(maps.buffer);
   cifti_matrix_clear(&maps.matrix);
   cifti_free_axis(fresh);
   cifti_close(master);
   return ok;
}

/* Stage beside the destination so failures cannot publish a partial file. */
static int create_cifti(const Options *opt)
{
   ENTRY("create_cifti");
   char suffix[32];
   size_t len;
   char *path, *dir, *stage;
   int ok = 0;
   if (opt->dry_run) {
      ok = assemble(opt, NULL, NULL);
      RETURN(ok);
   }
   if (opt->project) strcpy(suffix, ".func.gii");
   else if (snprintf(suffix, sizeof(suffix), ".%s.nii", opt->create) >= sizeof(suffix) ||
            strspn(opt->create, "abcdefghijklmnopqrstuvwxyz") != strlen(opt->create)) {
      ERROR_message("Invalid creation type");
      RETURN(0);
   }
   len = strlen(opt->prefix) + sizeof(suffix);
   path = malloc(len);
   dir = malloc(len+sizeof(".tmp.XXXXXX"));
   stage = malloc(len+sizeof(".tmp.XXXXXX/out")+sizeof(suffix));
   if (!path || !dir || !stage) goto cleanup;
   strcpy(path, opt->prefix);
   if (!STRING_HAS_SUFFIX(path, suffix)) {
      if (PREFIX_IS_NIFTI(path) || STRING_HAS_SUFFIX(path, ".gii")) {
         ERROR_message("Supply a bare prefix or a %s filename", suffix);
         goto cleanup;
      }
      strcat(path, suffix);
   }
   if (!output_allowed(opt, path)) {
      ERROR_message("Refusing to replace %.4096s", path);
      goto cleanup;
   }
   sprintf(dir, "%s.tmp.XXXXXX", path);
   if (!mkdtemp(dir)) {
      ERROR_message("Cannot stage %.4096s: %s", path, strerror(errno));
      goto cleanup;
   }
   sprintf(stage, "%s/out%s", dir, suffix);
   ok = opt->project ? project_volume(opt, stage) : assemble(opt, stage, path);
   if (!ok) ERROR_message("Cannot create %.4096s", path);
   else if (opt->overwrite ? rename(stage, path) : link(stage, path)) {
      ERROR_message("%.4096s: %s", path, strerror(errno));
      ok = 0;
   }
   unlink(stage);
   rmdir(dir);
   if (ok) INFO_message("Wrote %.4096s", path);
cleanup:
   free(path);
   free(dir);
   free(stage);
   RETURN(ok);
}

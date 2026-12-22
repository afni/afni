#ifndef THD_CIFTI_H
#define THD_CIFTI_H

#include <stdint.h>
#include <stdio.h>

/* CIFTI-2 matrix reader. Compile thd_cifti.c with -DCIFTI_READER_ONLY
   and link nifti2, znz, Expat and libm to use without the program or GIFTI.
   In that build diagnostics go directly to stderr and there is no AFNI
   tracing or command logging. Neither build resamples the input. */
typedef struct CiftiReader CiftiReader;

/* How to read a CIFTI matrix

   The NIfTI header gives the dimensions. The XML extension tells us
   what each index means. In a dscalar, axis 0 selects a named map and
   axis 1 selects a grayordinate (one included vertex or voxel).

   The text exporter uses this orientation for the tables it supports.

                     location 0    location 1    location 2
            map A        A0            A1            A2
            map B        B0            B1            B2

   Axis 0 (NIfTI dim[5]) varies fastest on disk, followed by axis 1
   (dim[6]). The six samples above are stored as A0 B0 A1 B1 A2 B2.
   cifti_read_rows(reader, 1, 1, out) returns A1 B1.
   Creation gathers one map at a time, A0 A1 A2 then B0 B1 B2.

   Suppose a six-vertex surface has offset 0 and vertex list [4,0,2].
   Then location 1 belongs at vertex 0. Splitting scatters A1 there.
   Creation gathers it back from vertex 0. The ROI distinguishes an
   omitted vertex from an included vertex whose measured value is zero.

   Layouts recognized by matrix_type() in thd_cifti.c

       file type    axis 0          axis 1
       dscalar      SCALARS         BRAIN_MODELS
       dtseries     SERIES          BRAIN_MODELS
       dlabel       LABELS          BRAIN_MODELS
       pscalar      SCALARS         PARCELS
       ptseries     SERIES          PARCELS
       plabel       LABELS          PARCELS
       sdseries     SERIES          SCALARS
       dpconn       PARCELS         BRAIN_MODELS
       pdconn       BRAIN_MODELS    PARCELS
       dconn        BRAIN_MODELS    BRAIN_MODELS
       pconn        PARCELS         PARCELS

   For dpconn and pdconn we can export each parcel as a map over dense
   locations. For dconn and pconn each axis has its own spatial meaning.
   Equal lengths alone never establish that two mappings agree. */

/* One BrainModel covers a contiguous interval of a dense axis. For
   0 <= j < count, dense location offset+j maps to index[j] in the
   full mesh or volume. Indices may be sparse and unsorted. */
typedef struct {
   char *structure;       /* CIFTI name without CIFTI_STRUCTURE_ */
   int offset, count;     /* zero-based start and length on this axis */
   int vertices;          /* full surface size, zero for a voxel model */
   int *index;            /* vertex or i + nx*(j + ny*k), in matrix order */
} CiftiModel;

/* A parcel can span multiple surfaces and the volume. Membership is
   independent of the single matrix index assigned to the parcel. */
typedef struct {
   char *structure;       /* surface name without CIFTI_STRUCTURE_, NULL for voxels */
   int vertices;          /* full surface size, zero for voxels */
   int count;
   int *index;            /* vertex or i + nx*(j + ny*k), in XML order */
} CiftiParcelPart;

typedef struct {
   char *name;
   int nvertices, nvoxels; /* included locations, summed over all parts */
   int nparts;
   CiftiParcelPart *parts;
} CiftiParcel;

typedef struct {
   int32_t key;
   char *name;
   double rgba[4];        /* red, green, blue, opacity in [0,1] */
} CiftiLabel;

typedef struct {
   int count;
   CiftiLabel *entries;   /* sorted by signed key, including unused labels */
} CiftiLabelTable;

typedef struct {
   char *name;
   int vertices;
} CiftiParcelSurface;

/* One MatrixIndicesMap. Its type selects the relevant fields below.
   A reader owns its mappings. A fresh heap axis built from components
   owns its arrays and strings and is released with cifti_free_axis().
   Temporary stack views may borrow arrays, strings or literals. Never
   pass those views or a borrowed reader mapping to cifti_free_axis(). */
typedef struct {
   char *type;            /* without CIFTI_INDEX_TYPE_ */
   int length;
   int nsurfaces;
   CiftiParcelSurface *surfaces; /* parcel surface declarations */
   char **names;          /* length map names for scalars and labels, else NULL */
   CiftiLabelTable *tables; /* one per map for LABELS, otherwise NULL */
   double start, step;    /* series values after applying SeriesExponent */
   char *unit;            /* NULL unless this axis is a series */
   int nmodels, nvoxels;  /* dense model count and included dense voxels */
   CiftiModel *models;
   int nparcels;
   CiftiParcel *parcels;  /* parcels in matrix order, otherwise NULL */
   int dims[3];           /* original volume dimensions, zero if absent */
   double affine[4][4];   /* IJK to RAS+ millimeters */
} CiftiAxis;

/* A metadata view with no sample buffer. Use mapping[0] and mapping[1]
   for the original axes of a reader. A scalar view instead describes
   the export order and leaves the source reader unchanged. All pointer
   fields are borrowed by users of this struct. */
typedef struct {
   int size[2];           /* XML matrix dimensions 0 and 1, first varies fastest */
   char *axis[2];         /* type without CIFTI_INDEX_TYPE_ */
   const char *type;      /* dtseries, dscalar, dlabel, etc. */
   int datatype;          /* NIfTI code for the stored values */
   CiftiAxis *mapping[2]; /* may reference the same shared XML mapping */
   int64_t data_bytes;    /* uncompressed matrix payload, excluding header */
   int same_mapping;      /* 1 equal, 0 different, -1 unknown mapping type */
   int can_read;          /* numeric matrix access, independent of export */
   int can_split;         /* whole dataset export, false for dconn */

   /* Convenience views retained for scalar, label and series clients.
      Map attributes come from axis 0, spatial attributes from axis 1.
      For sdseries, signal names are in mapping[1]->names. */
   char **names;          /* size[0] map names for scalars and labels, else NULL */
   CiftiLabelTable *tables; /* one per map for LABELS, otherwise NULL */
   double start, step;    /* series values after applying SeriesExponent */
   char *unit;            /* NULL unless axis 0 is a series */
   int nmodels, nvoxels;  /* dense model count and included dense voxels on axis 1 */
   CiftiModel *models;
   int nparcels;
   CiftiParcel *parcels;  /* axis 1 parcels in column order, otherwise NULL */
   int dims[3];           /* original volume dimensions, zero if absent */
   double affine[4][4];   /* IJK to RAS+ millimeters */
} CiftiInfo;

/* Read metadata only. On failure return NULL and report to stderr.
   A conflicting known CIFTI intent warns on stderr. XML determines type.
   Serialize open with other changes to nifti_clib's global CIFTI flag.
   The reader owns all metadata. Treat it as read-only until close. */
CiftiReader *cifti_open(const char *path);
const CiftiInfo *cifti_info(const CiftiReader *reader);
void cifti_close(CiftiReader *reader);

/* A compressed payload can only be checked during reading. For plain
   files check that the entire declared payload fits before allocating
   export buffers. Neither call reads samples or changes the file position. */
int cifti_is_compressed(const CiftiReader *reader);
int cifti_check_payload(const CiftiReader *reader);

/* Compare mappings in matrix order. Return 1 for equal, 0 for unequal
   and -1 when the mapping type is unknown. */
int cifti_same_mapping(const CiftiAxis *a, const CiftiAxis *b);

/* Return the parcel axis for dpconn/pdconn, or -1 for other layouts. */
int cifti_mixed_parcel_axis(const CiftiInfo *info);

/* Axis-0 series helpers. The suffix is NULL unless the series has a
   supported non-time unit. Coordinates include the XML series exponent. */
int cifti_time_series(const CiftiInfo *info);
const char *cifti_series_suffix(const CiftiInfo *info);
double cifti_series_coordinate(const CiftiInfo *info, int index);

/* Initialize a temporary dense scalar view for selected connectivity
   maps. Both axes and all their arrays are borrowed. The caller supplies
   a SCALARS axis and a BRAIN_MODELS axis and owns their lifetimes. */
void cifti_scalar_view(CiftiInfo *view, CiftiAxis *maps, CiftiAxis *locations);

/* Here "rows" means contiguous vectors on disk. Each vector contains
   all of axis 0 at one fixed axis-1 index (a column in a text export).
   Read count such vectors starting at first, zero based. Caller supplies
   count * size[0] floats. Sample (i0, i1) lands at
   out[(i1 - first) * size[0] + i0]. Requires can_read and non-label data.
   Applies scaling once. Return 1 on success or 0 on error (discard partial
   output). The file position is shared, so serialize reads per handle. */
int cifti_read_rows(CiftiReader *reader, int first, int count, float *out);

/* Same contract as cifti_read_rows, retaining double precision. */
int cifti_read_double_rows(CiftiReader *reader, int first, int count, double *out);

/* Read selected dconn seeds, preserving request order. axis is 0 or 1.
   Each index is zero-based on that axis. Caller provides target length
   times count floats, indexed as out[target * count + seed]. Axis 1
   uses contiguous reads. Axis 0 scans the matrix in bounded blocks.
   Return 1 on success or 0 on error (discard partial results). */
int cifti_read_seeds(CiftiReader *reader, int axis, const int *indices,
                     int count, float *out);

/* Read dpconn or pdconn as scalar maps on the dense axis. Supply count
   zero-based parcel indices in output order, or NULL with count equal to
   the number of parcels for all maps. Read nloc locations starting at
   first (zero based). Caller provides nloc * count floats. Output is
   out[relative_location * count + map]. Returns 0 on error, 1 on success. */
int cifti_read_parcel_maps(CiftiReader *reader, const int *indices, int count,
                           int first, int nloc, float *out);

/* Same layout and return convention as cifti_read_rows for dlabel and
   plabel. Each scaled value must be an exact int32 key in its map's table. */
int cifti_read_label_rows(CiftiReader *reader, int first, int count, int32_t *out);

/* Sort in place by signed key. Return 0 for an empty table or duplicate keys. */
int cifti_sort_table(CiftiLabelTable *table);

/* Look up an exact signed int32 key before any float32 conversion.
   Returns a borrowed entry or NULL for an invalid or missing key. */
const CiftiLabel *cifti_find_label(const CiftiLabelTable *table, double value);

/* Parse a single-volume Caret extension into an empty table. Return 1
   on success. Clear owned entries on either success or failure. */
int cifti_read_caret_table(const char *xml, int len, CiftiLabelTable *table);
void cifti_clear_table(CiftiLabelTable *table);

/* Release an independently allocated mapping, never a borrowed reader axis. */
void cifti_free_axis(CiftiAxis *axis);

#ifndef CIFTI_READER_ONLY
/* Working order is map * locations + location. For full text input
   "map" means the axis-0 row and "location" the axis-1 column, even
   for connectivity. For components they refer to maps and grayordinates.
   Zero initialize before init, then fill every location of each map
   once with native DT_FLOAT32, DT_FLOAT64 or DT_INT32 samples.
   Large matrices spill to an anonymous temporary file. Clear after use
   even on failure. Init and put return 1 on success, 0 on error. */
typedef struct {
   int maps, locations, datatype, width;
   unsigned char *data;   /* owned in-memory samples for small matrices */
   FILE *scratch;         /* owned temporary file when data is NULL */
} CiftiMatrix;

int cifti_matrix_init(CiftiMatrix *m, int maps, int locations, int datatype);

/* Copy count native samples into one map starting at location first.
   The caller retains values and can reuse the buffer immediately. */
int cifti_matrix_put(CiftiMatrix *m, int map, int first, int count, const void *values);
void cifti_matrix_clear(CiftiMatrix *m);

/* Write validated axes and samples to a private .nii staging path.
   A NULL path validates the shape, datatype and XML in memory only.
   Maps occupy axis 0 unless locations_first is true. Labels require
   DT_INT32. Return 1 on success or 0 on failure. The caller removes
   any partial file and retains ownership of both axes and the matrix. */
int cifti_write_matrix(const char *path, const CiftiAxis *axis0, const CiftiAxis *axis1,
                       const CiftiMatrix *matrix, int locations_first);
#endif

#endif

#ifndef AFNI_CIFTI_SPLIT_H
#define AFNI_CIFTI_SPLIT_H

#include <stdint.h>

/* CIFTI-2 matrix reader. Compile 3dCIFTIsplit.c with -DCIFTI_READER_ONLY
   and link nifti2, znz, Expat and libm to use without the program or GIFTI.
   In that build diagnostics go directly to stderr and there is no AFNI
   tracing or command logging. Neither build resamples the input. */
typedef struct CiftiReader CiftiReader;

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

/* One XML mapping, independent of which matrix dimension uses it. */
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

/* Read count consecutive axis-1 indices starting at first (zero based).
   Requires can_read and non-label data. Caller supplies count *
   size[0] floats, indexed as out[location * size[0] + map] with location
   relative to first. Applies scaling once. Returns 1 on
   success or 0 on error (discard partial output). Uses a shared file
   position, so serialize reads on the same handle. */
int cifti_read_rows(CiftiReader *reader, int first, int count, float *out);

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

#endif

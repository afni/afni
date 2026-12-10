#include "mrilib.h"
#define DONT_INCLUDE_ANALYZE_STRUCT
#include "nifti2_io.h"
#include <float.h>
#include <limits.h>

/* Validate sizes before passing dimensions to AFNI's int-sized dataset API.
   The return value is the number of voxels in one spatial brick. */
static int brick_size(nifti_image *nim)
{
   int64_t nxyz, nt = MAX(nim->nt, 1);
   if (nim->nifti_type != NIFTI_FTYPE_NIFTI1_1 &&
       nim->nifti_type != NIFTI_FTYPE_NIFTI2_1)
      ERROR_exit("Expected a single-file NIfTI image");
   if (nim->ndim < 3 || nim->ndim > 4 || nifti_looks_like_cifti(nim) ||
       nim->intent_code == NIFTI_INTENT_VECTOR ||
       nim->intent_code == NIFTI_INTENT_DISPVECT)
      ERROR_exit("Expected a scalar 3D image or 4D time series");
   if (nim->datatype != DT_FLOAT32 && nim->datatype != DT_FLOAT64)
      ERROR_exit("Only float32 and float64 input are supported");
   if (nim->nx < 1 || nim->ny < 1 || nim->nz < 1 || nt > INT_MAX ||
       nim->nx > INT_MAX / nim->ny || nim->nx * nim->ny > INT_MAX / nim->nz)
      ERROR_exit("Input dimensions exceed AFNI dataset limits");
   nxyz = nim->nx * nim->ny * nim->nz;
   if (nxyz * nt != nim->nvox || (uint64_t)nxyz > SIZE_MAX / nim->nbyper)
      ERROR_exit("Invalid input voxel count");
   return (int)nxyz;
}

/* Read exactly one brick in NIfTI storage order. Return physical values in
   an owned float array for EDIT_substitute_brick. Raw I/O avoids libnifti's
   nonfinite-to-zero pass. Byte swapping precedes interpretation and scaling. */
static float *read_brick(znzFile fp, nifti_image *nim, int nxyz, int brick,
                         void *raw)
{
   float *out;
   int i;
   size_t nbytes = (size_t)nxyz * nim->nbyper;
   if (znzread(raw, 1, nbytes, fp) != nbytes)
      ERROR_exit("Incomplete NIfTI payload at sub-brick %d", brick);
   if (nim->byteorder != nifti_short_order())
      nifti_swap_Nbytes(nxyz, nim->nbyper, raw);

   out = (float *)malloc((size_t)nxyz * sizeof(float));
   if (!out) ERROR_exit("Cannot allocate sub-brick %d", brick);
   for (i = 0; i < nxyz; i++) {
      double stored = nim->datatype == DT_FLOAT32 ? ((float *)raw)[i]
                                                  : ((double *)raw)[i];
      double value = stored;
      if (nim->scl_slope != 0.0)
         value = stored * nim->scl_slope + nim->scl_inter;
      if (isfinite(stored) && (!isfinite(value) || fabs(value) > FLT_MAX))
         ERROR_exit("Float32 overflow at sub-brick %d, voxel %d", brick, i);
      out[i] = (float)value;
   }
   return out;
}

int main(int argc, char **argv)
{
   THD_3dim_dataset *header, *out;
   nifti_image *nim = NULL;
   znzFile fp;
   char *prefix, *input;
   void *raw;
   int nxyz, brick;

   if (argc == 1 || !strcmp(argv[1], "-help") || !strcmp(argv[1], "-h")) {
      printf("Usage: 3dNIFTItoAFNI -prefix PREFIX input.nii[.gz]\n"
             "Convert a single-file scalar 3D or 4D float32/float64 NIfTI-1 or\n"
             "NIfTI-2 image to native float32 HEAD/BRIK, preserving NaNs,\n"
             "infinities and genuine zero observations. Scaling is applied once;\n"
             "zero slope disables scaling. Float64 values round to float32.\n"
             "Example: 3dNIFTItoAFNI -prefix sub01_bold sub01_bold.nii.gz\n"
             "Use AFNI_FLOATSCAN=NO when reading the BRIK to retain NaNs.\n");
      PRINT_COMPILE_DATE;
      return 0;
   }
   mainENTRY("3dNIFTItoAFNI"); machdep(); AFNI_logger("3dNIFTItoAFNI",argc,argv);
   if (argc != 4 || strcmp(argv[1], "-prefix"))
      ERROR_exit("Usage: 3dNIFTItoAFNI -prefix PREFIX input.nii[.gz]");
   prefix = argv[2]; input = argv[3];
   if (!THD_filename_ok(prefix) || strlen(prefix) >= THD_MAX_PREFIX ||
       has_known_non_afni_extension(prefix))
      ERROR_exit("Expected a native AFNI output prefix: %s", prefix);
   if (!STRING_HAS_SUFFIX(input, ".nii") && !STRING_HAS_SUFFIX(input, ".nii.gz"))
      ERROR_exit("Expected a .nii or .nii.gz input");

   fp = nifti_image_open(input, "rb", &nim);
   if (znz_isnull(fp)) ERROR_exit("Cannot open %s", input);
   nxyz = brick_size(nim);
   if (nim->iname_offset < (nim->nifti_type == NIFTI_FTYPE_NIFTI1_1 ? 352 : 544) ||
       (znz_off_t)nim->iname_offset != nim->iname_offset ||
       znzseek(fp, (znz_off_t)nim->iname_offset, SEEK_SET) < 0 ||
       znztell(fp) != nim->iname_offset)
      ERROR_exit("Invalid image data offset in %s", input);

   header = THD_open_nifti(input);  /* header and AFNI extensions only */
   if (!header || DSET_NX(header) != nim->nx || DSET_NY(header) != nim->ny ||
       DSET_NZ(header) != nim->nz || DSET_NVALS(header) != MAX(nim->nt,1))
      ERROR_exit("NIfTI and AFNI dataset dimensions disagree for %s", input);
   out = EDIT_empty_copy(header);
   EDIT_dset_items(out, ADN_prefix, prefix, ADN_none);
   if (DSET_STORAGE_MODE(out) != STORAGE_BY_BRICK)
      ERROR_exit("Output must be a native HEAD/BRIK dataset");
   if (!THD_ok_overwrite() && THD_is_ondisk(DSET_HEADNAME(out)))
      ERROR_exit("Output already exists: %s", DSET_HEADNAME(out));
   if (!THD_copy_labeltable_atr(out->dblk, header->dblk))
      ERROR_exit("Failed to copy label table from %s", input);
   tross_Copy_History(header, out);
   tross_Make_History("3dNIFTItoAFNI", argc, argv, out);

   raw = malloc((size_t)nxyz * nim->nbyper);
   if (!raw) ERROR_exit("Cannot allocate input buffer");
   for (brick = 0; brick < DSET_NVALS(out); brick++) {
      float *values = read_brick(fp, nim, nxyz, brick, raw);
      EDIT_substitute_brick(out, brick, MRI_float, values);
      DSET_BRICK_FACTOR(out, brick) = 0.0f;  /* physical values already */
   }
   free(raw);
   znzclose(fp);
   nifti_image_free(nim);
   if (!DSET_write(out)) ERROR_exit("Failed to write %s", DSET_HEADNAME(out));
   INFO_message("Wrote %s", DSET_HEADNAME(out));
   DSET_delete(out);
   DSET_delete(header);
   return 0;
}

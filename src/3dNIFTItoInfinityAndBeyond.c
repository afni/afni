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

/* Fill the caller's raw buffer with one brick in native byte order, or fail
   on a short read. Direct I/O avoids libnifti's nonfinite-to-zero pass. */
static void read_raw_brick(znzFile fp, nifti_image *nim, int nxyz, int brick,
                           void *raw)
{
   size_t nbytes = (size_t)nxyz * nim->nbyper;
   if (znzread(raw, 1, nbytes, fp) != nbytes)
      ERROR_exit("Incomplete NIfTI payload at sub-brick %d", brick);
   if (nim->byteorder != nifti_short_order())
      nifti_swap_Nbytes(nxyz, nim->nbyper, raw);
}

/* Return scaled values in an owned float array for EDIT_substitute_brick.
   Finite input that cannot be represented in float32 is an error. */
static float *read_brick(znzFile fp, nifti_image *nim, int nxyz, int brick,
                         void *raw, int zero_nan)
{
   float *out;
   int i;
   read_raw_brick(fp, nim, nxyz, brick, raw);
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
      /* [2026.12.10] Apply -zero_nan in output units so a nonzero NIfTI
         intercept cannot turn a replacement zero into another value. */
      out[i] = (zero_nan && isnan(stored)) ? 0.0f : (float)value;
   }
   return out;
}

/* Intersect the caller's byte mask with this brick's stored-value validity.
   Start the mask at all ones. Inspect float64 directly: finite values outside
   float32 range are still valid, and neither scaling nor rounding is needed. */
static void update_mask(znzFile fp, nifti_image *nim, int nxyz, int brick,
                         void *raw, byte *mask)
{
   int i;
   read_raw_brick(fp, nim, nxyz, brick, raw);
   for (i = 0; i < nxyz; i++) {
      double stored = nim->datatype == DT_FLOAT32 ? ((float *)raw)[i]
                                                  : ((double *)raw)[i];
      if (!isfinite(stored)) mask[i] = 0;
   }
}

int main(int argc, char **argv)
{
   THD_3dim_dataset *header, *out;
   nifti_image *nim = NULL;
   znzFile fp;
   char *prefix = NULL, *input;
   void *raw;
   int nxyz, brick, arg, zero_nan = 0, mask_mode = 0, invert = 0;

   if (argc == 1 || !strcmp(argv[1], "-help") || !strcmp(argv[1], "-h")) {
      printf("Usage: 3dNIFTItoInfinityAndBeyond [-zero_nan] -prefix PREFIX input.nii[.gz]\n"
             "       3dNIFTItoInfinityAndBeyond -mask [-invert] -prefix PREFIX input.nii[.gz]\n"
             "       3dNIFTItoInfinityAndBeyond -mask_all [-invert] -prefix PREFIX input.nii[.gz]\n"
             "\n"
             "Handle non-finite values (NaN and +/-Inf) in floating-point NIfTI data.\n"
             "Use 3dcopy for routine NIfTI-to-AFNI conversion.\n"
             "\n"
             "Use this program when you need to:\n"
             "  * Write a validity mask excluding non-finite voxels.\n"
             "  * Exclude voxels with non-finite values at any TR.\n"
             "  * Preserve NaN and Inf when writing an AFNI dataset.\n"
             "  * Explicitly replace NaN values with zero during conversion.\n"
             "\n"
             "INPUT AND OUTPUT\n"
             "  Supply one single-file NIfTI-1 or NIfTI-2 image (.nii or .nii.gz).\n"
             "  Input can be a scalar 3D volume or a 4D time series stored as\n"
             "  float32 or float64. Conversion writes float32 AFNI HEAD/BRIK.\n"
             "  Mask modes write only a single byte-valued 3D HEAD/BRIK mask,\n"
             "  preserving the input's spatial grid and orientation.\n"
             "\n"
             "MASK OPTIONS\n"
             "  -mask            Write a validity mask for a single 3D volume.\n"
             "                   1 = finite input; 0 = NaN, +Inf, or -Inf.\n"
             "                   For multiple TRs, use -mask_all.\n"
             "  -mask_all        Write one 3D validity mask across all input TRs.\n"
             "                   1 = finite at EVERY TR.\n"
             "                   0 = NaN, +Inf, or -Inf at ANY TR.\n"
             "                   A single non-finite sample excludes that voxel\n"
             "                   from the mask used across the entire time series.\n"
             "                   A single-volume input is also accepted.\n"
             "  -invert          Reverse the output of -mask or -mask_all.\n"
             "                   With -mask, 1 marks NaN, +Inf, or -Inf.\n"
             "                   With -mask_all, 1 marks a voxel with any such TR.\n"
             "                   All other voxels receive 0.\n"
             "  Choose one mask mode. Neither mode accepts -zero_nan.\n"
             "  Finite zeros count as finite. Mask mode writes only the mask.\n"
             "  Masks test stored values before NIfTI scaling or float32 conversion.\n"
             "  AFNI_FLOATSCAN does not affect the mask. Input files are unchanged.\n"
             "\n"
             "OPTIONS\n"
             "  -prefix PREFIX   Required. Give the output dataset name, e.g.,\n"
             "                   sub01_bold. AFNI supplies the view and file suffixes.\n"
             "  -zero_nan        Write each input NaN as 0.0 in the output BRIK.\n"
             "                   By default, NaNs are preserved. Finite values and\n"
             "                   infinities follow the usual NIfTI scaling with\n"
             "                   or without -zero_nan.\n"
             "  -overwrite       Allow replacement of an existing output dataset.\n"
             "  -help, -h        Show this help and the compile date.\n"
             "\n"
             "NOTES\n"
             "* Conversion reads the voxel values directly from the NIfTI file.\n"
             "  Only -zero_nan enables NaN replacement during conversion.\n"
             "  AFNI_FLOATSCAN has no effect on this choice.\n"
             "* On a later BRIK read, AFNI_FLOATSCAN=YES can replace NaN and Inf\n"
             "  with zero in memory. Set AFNI_FLOATSCAN=NO for 3dInSync when its\n"
             "  -missing policy should see those values. Other programs may also\n"
             "  apply their own checks after loading.\n"
             "* During conversion, NIfTI scaling is applied once\n"
             "  (stored value * slope + intercept).\n"
             "  A zero slope disables scaling, including the intercept. Float64\n"
             "  values round to float32. A finite input that overflows the output\n"
             "  range produces an error. With a negative slope, infinities change sign.\n"
             "* For an N x 1 x 1 grid, set AFNI_WRITE_1D_AS_PREFIX=YES during\n"
             "  conversion or masking to request native HEAD/BRIK output.\n"
             "\n"
             "EXAMPLES\n"
             "  To infinity and beyond! For this mask, we'll stick to finite values.\n"
             "  Create a validity mask from a 3D image\n"
             "    3dNIFTItoInfinityAndBeyond -mask -prefix valid_3D image.nii.gz\n"
             "\n"
             "  Buzz checks for infinity. Woody checks every TR.\n"
             "  Exclude voxels with a non-finite value at any TR\n"
             "    3dNIFTItoInfinityAndBeyond -mask_all -prefix valid_all_TRs bold.nii.gz\n"
             "\n"
             "  The Claw chooses the non-finite ones!\n"
             "    3dNIFTItoInfinityAndBeyond -mask_all -invert -prefix any_bad_TR bold.nii.gz\n"
             "\n"
             "  Convert one subject's time series while preserving NaN and Inf\n"
             "    3dNIFTItoInfinityAndBeyond -prefix sub01_bold sub01_bold.nii.gz\n"
             "\n"
             "  For 3dInSync, convert each subject and put each resulting .HEAD\n"
             "  file in the InputFile column of subjects.txt. Then run\n"
             "    env AFNI_FLOATSCAN=NO 3dInSync -missing pairwise -prefix isc \\\n"
             "        -dataTableFile subjects.txt\n"
             "\n"
             "  To store zeros at the input NaN locations, use\n"
             "    3dNIFTItoInfinityAndBeyond -zero_nan -prefix sub01_zero sub01_bold.nii.gz\n"
             "\n"
             "See also: 3dcopy for routine conversion; 3dAFNItoNIFTI for NIfTI output.\n"
             "\n"
             "You've got a friend in -help.\n");
      PRINT_COMPILE_DATE;
      return 0;
   }
   mainENTRY("3dNIFTItoInfinityAndBeyond"); machdep(); AFNI_logger("3dNIFTItoInfinityAndBeyond",argc,argv);
   for (arg = 1; arg < argc && argv[arg][0] == '-'; arg++) {
      if (!strcmp(argv[arg], "-zero_nan"))
         zero_nan = 1;
      else if (!strcmp(argv[arg], "-invert"))
         invert = 1;
      else if (!strcmp(argv[arg], "-mask") || !strcmp(argv[arg], "-mask_all")) {
         if (mask_mode) ERROR_exit("Supply only one of -mask and -mask_all");
         mask_mode = !strcmp(argv[arg], "-mask") ? 1 : 2;
      }
      else if (!strcmp(argv[arg], "-prefix")) {
         if (prefix || ++arg >= argc || argv[arg][0] == '-')
            ERROR_exit("Supply -prefix once with an output dataset name");
         prefix = argv[arg];
      } else
         ERROR_exit("Unknown option: %s", argv[arg]);
   }
   if (!prefix || arg != argc - 1)
      ERROR_exit("Usage: 3dNIFTItoInfinityAndBeyond [-zero_nan | (-mask | -mask_all) [-invert]] "
                 "-prefix PREFIX input.nii[.gz]");
   if (invert && !mask_mode)
      ERROR_exit("-invert requires -mask or -mask_all");
   if (mask_mode && zero_nan)
      ERROR_exit("Cannot combine -zero_nan with -mask or -mask_all");
   input = argv[arg];
   if (!THD_filename_ok(prefix) || strlen(prefix) >= THD_MAX_PREFIX ||
       has_known_non_afni_extension(prefix))
      ERROR_exit("Expected a native AFNI output prefix: %s", prefix);
   if (!STRING_HAS_SUFFIX(input, ".nii") && !STRING_HAS_SUFFIX(input, ".nii.gz"))
      ERROR_exit("Expected a .nii or .nii.gz input");

   fp = nifti_image_open(input, "rb", &nim);
   if (znz_isnull(fp)) ERROR_exit("Cannot open %s", input);
   nxyz = brick_size(nim);
   if (mask_mode == 1 && MAX(nim->nt, 1) != 1)
      ERROR_exit("-mask requires a single 3D volume; use -mask_all for multiple TRs");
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
   if (!mask_mode && !THD_copy_labeltable_atr(out->dblk, header->dblk))
      ERROR_exit("Failed to copy label table from %s", input);
   tross_Copy_History(header, out);
   tross_Make_History("3dNIFTItoInfinityAndBeyond", argc, argv, out);

   raw = malloc((size_t)nxyz * nim->nbyper);
   if (!raw) ERROR_exit("Cannot allocate input buffer");
   if (mask_mode) {
      byte *mask = (byte *)malloc((size_t)nxyz);
      const char *label = mask_mode == 1 ? "finite_mask" : "finite_all_TRs";
      if (!mask) ERROR_exit("Cannot allocate validity mask");
      memset(mask, 1, (size_t)nxyz);
      for (brick = 0; brick < MAX(nim->nt, 1); brick++)
         update_mask(fp, nim, nxyz, brick, raw, mask);
      if (invert) {
         int i;
         /* Complement the intersection so a single non-finite TR selects the voxel. */
         for (i = 0; i < nxyz; i++) mask[i] = !mask[i];
         label = mask_mode == 1 ? "nonfinite_mask" : "nonfinite_any_TR";
      }
      /* The result is one spatial mask, with no inherited time or statistics. */
      EDIT_dset_items(out, ADN_nvals, 1, ADN_ntt, 0,
                     ADN_type, HEAD_FUNC_TYPE, ADN_func_type, FUNC_FIM_TYPE,
                     ADN_none);
      EDIT_substitute_brick(out, 0, MRI_byte, mask);
      EDIT_BRICK_TO_NOSTAT(out, 0);
      EDIT_BRICK_LABEL(out, 0, label);
      DSET_BRICK_FACTOR(out, 0) = 0.0f;
   } else {
      for (brick = 0; brick < DSET_NVALS(out); brick++) {
         float *values = read_brick(fp, nim, nxyz, brick, raw, zero_nan);
         EDIT_substitute_brick(out, brick, MRI_float, values);
         DSET_BRICK_FACTOR(out, brick) = 0.0f;  /* physical values already */
      }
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

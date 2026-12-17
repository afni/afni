/* 3dFindDelay: integer-TR, mean-padded reference correlation search.
   Version 1.1, 2026-12-17. See thd_finddelay.h for numerical helper docs. */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <float.h>
#include <limits.h>
#include <stdint.h>
#include <sys/stat.h>
#include "debugtrace.h"
#include "mrilib.h"
#include "thd_finddelay.h"

#ifdef USE_OMP
#include <omp.h>
#endif

/* Cached, read-only AFNI brick information; no AFNI calls in worker threads. */
typedef struct {
   const void *data;
   int        kind;
   double     factor;
} FDLY_input_brick;

/* Print command help to stdout.
   Inputs: none. Outputs: help text. Return: none. */
static void usage_3dFindDelay(void)
{
   PARAMS_finddelay defaults = set_finddelay_defaults();
   const char *sign_default;

   if( defaults.do_apply_sign )
      sign_default = "Yes";
   else
      sign_default = "No";

   printf(
"\n"
"Overview ~1~\n"
"\n"
"Find one optimal reference shift per voxel or surface node. Test integer\n"
"TR shifts and select the largest ABSOLUTE Pearson correlation over the\n"
"entire time series, retaining the sign of the winning correlation.\n"
"\n"
"A positive shift delays the reference: shifted[t] = reference[t-shift].\n"
"Samples outside the reference are filled with its ORIGINAL mean. There\n"
"is no circular wrap, interpolation, detrending, or overlap-only scoring.\n"
"The padded samples participate in each full-length Pearson correlation.\n"
"\n"
"---------------------------------------------------------------------------\n"
"\n"
"Command usage and option list ~1~\n"
"\n"
"  3dFindDelay {-shift_list S0 S1 ... | -shift_linspace START STOP N}\n"
"              -input DSET -ref REF.1D -prefix OUTPUT\\\n"
"              ...\\\n"
"\n"
"Options:\n"
"\n"
"  -input DSET      :(req) time series dataset, volume or surface.\n"
"                    Each sub-brick is one time point; at least 2 needed.\n"
"\n"
"  -ref REF.1D      :(req) text file with exactly as many numbers as\n"
"                    input time points. Whitespace separates numbers;\n"
"                    '#' starts a comment. Use a single row or column.\n"
"\n"
" Specify exactly one of the two '-shift_* ..' options:\n"
"\n"
"  -shift_list ...  :explicit space-separated integer TR shifts, e.g.:\n"
"                    -shift_list -3 -1 0 2 5\n"
"\n"
"  -shift_linspace START STOP N\n"
"                   :inclusive, evenly spaced shifts, like NumPy linspace.\n"
"                    All arguments and every resulting shift MUST be\n"
"                    integers. N >= 1; N=1 tests START only. Examples:\n"
"                    -shift_linspace -4 4 9   -> -4,-3,...,3,4\n"
"                    -shift_linspace  0 4 4   -> ERROR (fractional TRs).\n"
"\n"
"  -mask MASK       :optional single-brick mask on the same grid/node\n"
"                    ordering. Finite nonzero mask values are included.\n"
"\n"
"  -automask        :exclude time series that are zero at EVERY time\n"
"                    point. This is not anatomical/intensity automasking.\n"
"                    May be combined with -mask (intersection).\n"
"\n"
"  -prefix OUTPUT   :(req) output with two (float) sub-bricks:\n"
"                    [0] 'Delay_TR': winning integer shift, in TRs;\n"
"                    [1] 'PearsonR': signed correlation at that shift.\n"
"\n"
"  -prefix_ref OUTR :output shifted reference time series, which has same\n"
"                    length as input. Default: insert '_ref' before the\n"
"                    extension in OUTPUT (x.nii.gz -> x_ref.nii.gz).\n"
"                    Use .niml.dset/.gii prefixes for surface outputs.\n"
"\n"
"  -do_apply_sign YN :if enabled, and a voxel's winning correlation is <0,\n"
"                    multiply that voxel's shifted output reference by -1,\n"
"                    including mean-padded samples (flip about zero).\n"
"                    This affects only the reference time series output;\n"
"                    the delay and signed correlation map are unchanged.\n"
"                    Allowed values are: Yes, 1, No, 0\n"
"                    (def: %s/%d)\n"
"\n"
"  -verb LEVEL      :verbosity 0, 1 or 2\n"
"                    (def: %d)\n"
"\n"
"  -help            :show this help.\n"
"\n"
"---------------------------------------------------------------------------\n"
"\n"
"Outputs and special cases ~1~\n"
"\n"
"The reference output is not fitted or amplitude-scaled. Use\n"
"'-do_apply_sign No' to preserve the original sign and mean. Use\n"
"'-do_apply_sign Yes' to flip the shifted reference about zero when\n"
"the winning correlation is negative.\n"
"\n"
"Exact ties in absolute correlation use the smallest tested shift.\n"
"\n"
"Constant shifted references have undefined r and are omitted, with a\n"
"warning; an entirely invalid search is an error. Constant, all-zero, or\n"
"nonfinite input series have zero values in BOTH outputs, as do excluded\n"
"locations. Such zeros are placeholders, not estimated zero delays.\n"
"\n"
"The reference output preserves the input time axis when present. The\n"
"two-brick map is a bucket, with no time axis. Correlations are descriptive\n"
"maxima over the searched shifts; no single-test p-value is assigned.\n"
"\n"
"OpenMP ~1~\n"
"\n"
"Build with AFNI's OpenMP settings. Set OMP_NUM_THREADS before running\n"
"to control the thread count. A serial build is also supported.\n"
"\n"
"---------------------------------------------------------------------------\n"
"\n"
"Examples ~1~\n"
"\n"
"  3dFindDelay\\\n"
"      -input       bold.nii.gz\\\n"
"      -ref         reference.1D\\\n"
"      -shift_list  -4 -2 -1 0 1 2 4\\\n"
"      -mask        mask.nii.gz\\\n"
"      -prefix      delay.nii.gz\n"
"\n"
"  3dFindDelay\\\n"
"      -input           lh.bold.niml.dset\\\n"
"      -ref             reference.1D \\\n"
"      -shift_linspace  -6 6 13\\\n"
"      -automask\\\n"
"      -prefix          lh.delay.niml.dset\\\n"
"      -prefix_ref      lh.reference.niml.dset\n"
"\n",
   sign_default, defaults.do_apply_sign, defaults.verb);
}

/* Store an owned copy of a command-line string, rejecting repeats.
   Inputs: value, option label. Output: *dest. Return: none; errors exit. */
static void set_finddelay_string(char **dest, const char *value,
                                 const char *option)
{
   if( *dest )
      ERROR_exit("Option '%s' was supplied more than once", option);

   *dest = fdly_calloc(strlen(value)+1, 1);

   if( !*dest )
      ERROR_exit("Cannot allocate option '%s'", option);

   strcpy(*dest, value);
}

/* Parse and validate all options before dataset processing begins.
   Inputs: argc, argv. Output: owned, complete options in *opts, initially
   set to defaults. Return: none; help exits 0 and invalid arguments exit 1. */
static void parse_finddelay_options(int argc, char **argv,
                                    PARAMS_finddelay *opts)
{
   int iarg = 1;

   while( iarg < argc ) {
      const char *option = argv[iarg++];
      char **dest = NULL;

      if( !strcmp(option, "-help") || !strcmp(option, "-h") ) {
         usage_3dFindDelay();
         exit(0);
      }

      if( !strcmp(option, "-input") )
         dest = &opts->inset;

      else if( !strcmp(option, "-ref") )
         dest = &opts->ref_name;

      else if( !strcmp(option, "-mask") )
         dest = &opts->mask_name;

      else if( !strcmp(option, "-prefix") )
         dest = &opts->prefix;

      else if( !strcmp(option, "-prefix_ref") )
         dest = &opts->prefix_ref;

      if( dest ) {
         if( iarg >= argc || !*argv[iarg] || argv[iarg][0] == '-' )
            ERROR_exit("Need a filename after '%s'", option);

         set_finddelay_string(dest, argv[iarg++], option);
         continue;
      }

      if( !strcmp(option, "-automask") ) {
         opts->automask = 1;
         continue;
      }

      if( !strcmp(option, "-do_apply_sign") ) {
         if( iarg >= argc ||
             !fdly_parse_bool(argv[iarg++], &opts->do_apply_sign) )
            ERROR_exit("-do_apply_sign needs 1/yes or 0/no");

         continue;
      }

      if( !strcmp(option, "-verb") ) {
         if( iarg >= argc || !fdly_parse_int(argv[iarg++], &opts->verb) ||
             opts->verb < 0 || opts->verb > 2 )
            ERROR_exit("-verb needs 0, 1, or 2");

         continue;
      }

      if( !strcmp(option, "-shift_list") ) {
         int first = iarg, value, k;

         if( opts->shift_list )
            ERROR_exit("Specify exactly one shift option");

         while( iarg < argc && fdly_parse_int(argv[iarg], &value) )
            iarg++;

         opts->nshift = iarg-first;

         if( !opts->nshift )
            ERROR_exit("-shift_list needs integer TR shifts");

         opts->shift_list = fdly_calloc((size_t)opts->nshift, sizeof(int));

         if( !opts->shift_list )
            ERROR_exit("Cannot allocate shift list");

         for( k=0; k<opts->nshift; k++ )
            fdly_parse_int(argv[first+k], &opts->shift_list[k]);

         continue;
      }

      if( !strcmp(option, "-shift_linspace") ) {
         int start, stop, n, status;

         if( opts->shift_list )
            ERROR_exit("Specify exactly one shift option");

         if( argc-iarg < 3 || !fdly_parse_int(argv[iarg], &start) ||
             !fdly_parse_int(argv[iarg+1], &stop) ||
             !fdly_parse_int(argv[iarg+2], &n) || n < 1 )
            ERROR_exit("-shift_linspace needs int START STOP N, with N >= 1");

         status = fdly_integer_linspace(start, stop, n, &opts->shift_list);

         if( status == 0 )
            ERROR_exit("-shift_linspace %d %d %d produces fractional TR "
                       "shifts; choose values yielding integers throughout",
                       start, stop, n);
         if( status < 0 )
            ERROR_exit("Cannot allocate linspace shift list");

         opts->nshift = n;
         iarg += 3;
         continue;
      }

      ERROR_message("Invalid option or noninteger shift '%s'", option);
      suggest_best_prog_option(argv[0], (char *)option);
      exit(1);
   }

   if( !opts->inset || !opts->ref_name || !opts->prefix )
      ERROR_exit("Required: -input DSET -ref REF.1D -prefix OUTPUT");

   if( !opts->shift_list )
      ERROR_exit("Specify -shift_list or -shift_linspace");

   opts->nshift = fdly_sort_unique_shifts(opts->shift_list, opts->nshift);

   if( !opts->prefix_ref )
      opts->prefix_ref = fdly_reference_prefix(opts->prefix);

   if( !opts->prefix_ref )
      ERROR_exit("Cannot allocate reference output name");

   if( !THD_filename_ok(opts->prefix) || !THD_filename_ok(opts->prefix_ref) )
      ERROR_exit("Illegal output prefix");
}

/* Open a dataset and load its data, using AFNI error handling.
   Input: name. Output/return: owned, loaded dataset; invalid inputs exit. */
static THD_3dim_dataset *load_finddelay_dataset(char *name)
{
   THD_3dim_dataset *dset = THD_open_dataset(name);

   if( !dset )
      ERROR_exit("Cannot open dataset '%s'", name);

   DSET_load(dset);
   CHECK_LOAD_ERROR(dset);

   return dset;
}

/* Check an explicit mask, including surface node-index correspondence.
   Inputs: loaded input and single-brick mask. Output: none.
   Return: none; grid, node-order, or mask-length mismatches exit. */
static void check_finddelay_mask(THD_3dim_dataset *input,
                                 THD_3dim_dataset *mask)
{
   int i;

   if( DSET_NVALS(mask) != 1 )
      ERROR_exit("Mask must have 1 sub-brick (can use '[0]', if needed)");

   if( THD_dataset_mismatch(input, mask) ||
       DSET_NVOX(input) != DSET_NVOX(mask) )
      ERROR_exit("Input and mask grids do not match");

   if( (input->dblk->node_list == NULL) != (mask->dblk->node_list == NULL) )
      ERROR_exit("Input and mask must have matching surface node indices");

   if( input->dblk->node_list ) {
      if( input->dblk->nnodes != mask->dblk->nnodes )
         ERROR_exit("Input and mask surface node counts do not match");

      for( i=0; i<input->dblk->nnodes; i++ )
         if( input->dblk->node_list[i] != mask->dblk->node_list[i] )
            ERROR_exit("Input and mask surface node order differs: row %d", i);
   }
}

/* Build an inclusion array, using every location if no explicit mask.
   Inputs: input, opts. Output/return: owned byte[DSET_NVOX(input)].
   Mask values must be finite and nonzero; empty masks exit. The all-zero
   time-series automask is applied later in the fitting loop. */
static byte *make_finddelay_mask(THD_3dim_dataset *input,
                                const PARAMS_finddelay *opts)
{
   int i, nvox = DSET_NVOX(input), included = 0;
   byte *mask = fdly_calloc((size_t)nvox, sizeof(*mask));
   THD_3dim_dataset *dset = NULL;

   if( !mask )
      ERROR_exit("Cannot allocate mask");

   if( opts->mask_name ) {
      dset = load_finddelay_dataset(opts->mask_name);
      check_finddelay_mask(input, dset);
   }

   for( i=0; i<nvox; i++ ) {
      double value = 1.0;

      if( dset )
         value = THD_get_voxel(dset, i, 0);

      mask[i] = isfinite(value) && value != 0.0;
      included += mask[i];
   }

   if( dset ) {
      DSET_delete(dset);
      free(dset);
   }

   if( !included )
      ERROR_exit("Mask is empty");

   if( opts->verb )
      INFO_message("Search includes %d / %d locations", included, nvox);

   return mask;
}

/* Cache loaded brick pointers/types/scales before entering OpenMP.
   Input: input. Output/return: owned array of DSET_NVALS(input) descriptors;
   the referenced data remain owned by input. Unsupported datatypes exit. */
static FDLY_input_brick *cache_finddelay_bricks(THD_3dim_dataset *input)
{
   int t, ntime = DSET_NVALS(input);
   FDLY_input_brick *bricks = fdly_calloc((size_t)ntime, sizeof(*bricks));

   if( !bricks )
      ERROR_exit("Cannot allocate input brick descriptors");

   for( t=0; t<ntime; t++ ) {
      int kind = DSET_BRICK_TYPE(input, t);

      if( kind != MRI_byte && kind != MRI_short && kind != MRI_int &&
          kind != MRI_float && kind != MRI_double )
         ERROR_exit("Input brick %d has an unsupported datatype (need real scalars)", t);

      bricks[t].kind = kind;
      bricks[t].data = DSET_ARRAY(input, t);
      bricks[t].factor = DSET_BRICK_FACTOR(input, t);

      if( !bricks[t].data || !isfinite(bricks[t].factor) )
         ERROR_exit("Invalid data/scale in input brick %d", t);

      if( bricks[t].factor == 0.0 )
         bricks[t].factor = 1.0;
   }

   return bricks;
}

/* Extract a scaled float time series without AFNI calls or allocation.
   Inputs: cached bricks[ntime], ntime, voxel/node row iv.
   Output: caller-owned ts[ntime]. Return: none. Safe in worker threads. */
static void extract_finddelay_series(const FDLY_input_brick *bricks,
                                     int ntime, int iv, float *ts)
{
   int t;

   for( t=0; t<ntime; t++ ) {
      double value = 0.0;

      switch( bricks[t].kind ) {
         case MRI_byte:
            value = ((const byte *)bricks[t].data)[iv];
            break;

         case MRI_short:
            value = ((const short *)bricks[t].data)[iv];
            break;

         case MRI_int:
            value = ((const int *)bricks[t].data)[iv];
            break;

         case MRI_float:
            value = ((const float *)bricks[t].data)[iv];
            break;

         case MRI_double:
            value = ((const double *)bricks[t].data)[iv];
            break;
      }

      value *= bricks[t].factor;

      if( isfinite(value) && fabs(value) <= FLT_MAX )
         ts[t] = (float)value;
      else
         ts[t] = NAN;
   }
}

/* Create empty output metadata from input, retaining spatial/node geometry.
   Inputs: input, prefix, nvals; is_map selects bucket versus reference series.
   Output/return: owned dataset header. Clear inherited statistical metadata;
   the map has no time axis and the reference retains the input time axis. */
static THD_3dim_dataset *make_finddelay_output(THD_3dim_dataset *input,
                                              char *prefix, int nvals,
                                              int is_map)
{
   int t;
   THD_3dim_dataset *out = EDIT_empty_copy(input);

   if( !out )
      ERROR_exit("Cannot allocate output dataset");

   EDIT_dset_items(out, ADN_prefix, prefix, ADN_nvals, nvals,
                   ADN_datum_all, MRI_float, ADN_none);

   if( is_map )
      EDIT_dset_items(out, ADN_ntt, 0, ADN_type, HEAD_FUNC_TYPE,
                      ADN_func_type, FUNC_BUCK_TYPE, ADN_none);

   ZERO_STAT_AUX(out);

   for( t=0; t<nvals; t++ ) {
      EDIT_BRICK_FACTOR(out, t, 0.0);
      THD_store_datablock_stataux(out->dblk, t, 0, 0, NULL);

      if( !is_map ) {
         char label[64];

         snprintf(label, sizeof(label), "ShiftedRef_%04d", t);
         EDIT_BRICK_LABEL(out, t, label);
      }
   }

   if( is_map ) {
      EDIT_BRICK_LABEL(out, 0, "Delay_TR");
      EDIT_BRICK_LABEL(out, 1, "PearsonR");
   }

   return out;
}

/* Compare output paths, resolving parent-directory aliases and hard
   links.  Inputs: a, b filenames. Output/return: 1 same target, 0
   different targets.  Errors resolving existing parent directories
   exit. No files are changed. */
static int same_finddelay_target(const char *a, const char *b)
{
   struct stat sa, sb;
   char *copy[2], *parent[2], *base[2];
   const char *names[2] = {a, b};
   int i, same;

   if( !stat(a, &sa) && !stat(b, &sb) &&
       sa.st_dev == sb.st_dev && sa.st_ino == sb.st_ino )
      return 1;

   for( i=0; i<2; i++ ) {
      copy[i] = fdly_calloc(strlen(names[i])+1, 1);

      if( !copy[i] )
         ERROR_exit("Cannot allocate output path");

      strcpy(copy[i], names[i]);
      base[i] = strrchr(copy[i], '/');

      if( base[i] ) {
         *base[i]++ = '\0';

         if( *copy[i] )
            parent[i] = realpath(copy[i], NULL);
         else
            parent[i] = realpath("/", NULL);
      } else {
         base[i] = copy[i];
         parent[i] = realpath(".", NULL);
      }

      if( !parent[i] )
         ERROR_exit("Cannot resolve output directory for '%s'", names[i]);
   }

   same = !strcmp(parent[0], parent[1]) && !strcmp(base[0], base[1]);

   for( i=0; i<2; i++ ) {
      free(parent[i]);
      free(copy[i]);
   }

   return same;
}

/* Check both output targets before allocating/calculating output
   data.  Inputs: map and reference output headers. Outputs:
   none. Return: none; colliding targets or existing files without
   AFNI overwrite permission exit. */
static void check_finddelay_outputs(THD_3dim_dataset *map,
                                     THD_3dim_dataset *ref)
{
   if( same_finddelay_target(DSET_HEADNAME(map), DSET_HEADNAME(ref)) )
      ERROR_exit("Map and reference outputs must have different filenames");

   if( !THD_ok_overwrite() ) {
      if( THD_is_ondisk(DSET_HEADNAME(map)) )
         ERROR_exit("Cannot overwrite '%s'", DSET_HEADNAME(map));

      if( THD_is_ondisk(DSET_HEADNAME(ref)) )
         ERROR_exit("Cannot overwrite '%s'", DSET_HEADNAME(ref));
   }
}

/* Fit all included time series, in parallel when USE_OMP is defined.
   Inputs: opts, cached bricks, inclusion mask[nvox], immutable bank, nvox.
   Outputs: zero-initialized delays[nvox], correlations[nvox], and
   refs[bank->ntime][nvox] are populated for valid series; reference sign
   adjustment follows opts->do_apply_sign. Return: none.
   Workspaces are allocated before parallel execution; each worker writes
   distinct locations and performs no AFNI, allocation, or logging calls. */
static void calc_finddelay(const PARAMS_finddelay *opts,
                           const FDLY_input_brick *bricks, const byte *mask,
                           const FDLY_reference_bank *bank, int nvox,
                           float *delays, float *correlations, float **refs)
{
   int nthreads = 1, iv;
   int nfit = 0, nzero = 0, nconstant = 0, nnonfinite = 0;
   size_t count;
   float *series;
   double *scratch;

#ifdef USE_OMP
   AFNI_SETUP_OMP(0);
   nthreads = omp_get_max_threads();
   if( nthreads > nvox )
      nthreads = nvox;
#endif

   if( (size_t)nthreads > SIZE_MAX / (size_t)bank->ntime )
      ERROR_exit("Thread workspace dimensions overflow");

   count = (size_t)nthreads * bank->ntime;
   series = fdly_calloc(count, sizeof(*series));
   scratch = fdly_calloc(count, sizeof(*scratch));

   if( !series || !scratch )
      ERROR_exit("Cannot allocate thread workspaces");

   if( opts->verb )
      INFO_message("Searching %d shifts using %d thread(s)",
                   bank->nvalid, nthreads);

#ifdef USE_OMP
#pragma omp parallel num_threads(nthreads) reduction(+:nfit,nzero,nconstant,nnonfinite)
#endif
   {
      int thread = 0;
      float *ts;
      double *unit;

#ifdef USE_OMP
      thread = omp_get_thread_num();
#endif

      ts = series + (size_t)thread*bank->ntime;
      unit = scratch + (size_t)thread*bank->ntime;

#ifdef USE_OMP
#pragma omp for schedule(static)
#endif
      for( iv=0; iv<nvox; iv++ ) {
         int best;
         double r;
         FDLY_series_status status;

         if( !mask[iv] )
            continue;

         extract_finddelay_series(bricks, bank->ntime, iv, ts);
         status = fdly_find_best_shift(ts, bank, unit, &best, &r);

         if( status == FDLY_ALL_ZERO ) {
            nzero++;
            continue;
         }

         if( status == FDLY_CONSTANT ) {
            nconstant++;
            continue;
         }

         if( status == FDLY_NONFINITE ) {
            nnonfinite++;
            continue;
         }

         delays[iv] = (float)bank->shifts[best];
         correlations[iv] = (float)r;
         fdly_store_shifted_reference(bank, best, r, opts->do_apply_sign, 
                                      iv, refs);
         nfit++;
      }
   }

   free(series);
   free(scratch);

   if( nconstant || nnonfinite || (nzero && !opts->automask) )
      WARNING_message("Zero outputs for undefined correlations: %d all-zero, "
                      "%d other constant, %d nonfinite time series",
                      nzero, nconstant, nnonfinite);

   if( opts->verb ) {
      if( opts->automask )
         INFO_message("-automask excluded %d all-zero series", nzero);

      INFO_message("Estimated delays at %d locations", nfit);
   }

   if( !nfit )
      WARNING_message("No time series had a defined corr; outputs are zero");
}

/* Write one completed dataset with history and statistics.
   Inputs : out, original input for history, argc/argv, verbosity.
   Output : dataset on disk. Return: none; a failed write exits nonzero. 
*/
static void write_finddelay_output(THD_3dim_dataset *out,
                                    THD_3dim_dataset *input,
                                    int argc, char **argv, int verb)
{
   tross_Copy_History(input, out);
   tross_Make_History("3dFindDelay", argc, argv, out);
   THD_load_statistics(out);
   THD_reset_write_error_count();

   if( !THD_write_3dim_dataset(NULL, NULL, out, True) ||
       THD_get_write_error_count() )
      ERROR_exit("Failed writing output '%s'", DSET_HEADNAME(out));

   if( verb )
      INFO_message("Wrote '%s'", DSET_HEADNAME(out));
}

/* Report the actual search shifts in ascending order, at any verbosity.
   Input  : bank with at least one valid reference row. 
   Output : one INFO_message beginning 'Using shift values: '; 
            constant/omitted rows are excluded.
   Return : none; allocation or formatting errors exit. */
static void report_finddelay_shifts(const FDLY_reference_bank *bank)
{
   int k;
   size_t width = sizeof(int)*CHAR_BIT+2, used = 0, capacity;
   char *values = fdly_calloc((size_t)bank->nvalid, width);

   if( !values )
      ERROR_exit("Cannot allocate shift report");

   capacity = (size_t)bank->nvalid*width;

   for( k=0; k<bank->nshift; k++ ) {
      int written;
      const char *separator = "";

      if( !bank->valid[k] )
         continue;

      if( used )
         separator = " ";

      written = snprintf(values+used, capacity-used, "%s%d",
                          separator, bank->shifts[k]);

      if( written < 0 || (size_t)written >= capacity-used )
         ERROR_exit("Cannot format shift report");

      used += (size_t)written;
   }

   INFO_message("Using shift values: %s", values);
   free(values);
}

/* Run the complete processing flow using already validated options.
   Inputs: opts, argc/argv for output history. Outputs: two datasets on disk.
   Return: 0 success; fatal errors exit. All successful allocations are freed.
*/
static int run_finddelay(const PARAMS_finddelay *opts, int argc, char **argv)
{
   THD_3dim_dataset *input, *map, *refout;
   FDLY_input_brick *bricks;
   FDLY_reference_bank bank = {0};
   byte *mask;
   float *reference, *delays, *correlations, **refs;
   int ntime, nvox, t, k;
   char error[512];

   input = load_finddelay_dataset(opts->inset);
   ntime = DSET_NVALS(input);
   nvox = DSET_NVOX(input);

   if( ntime < 2 || nvox < 1 )
      ERROR_exit("Need at least 2 time points and 1 location");

   mask = make_finddelay_mask(input, opts);
   bricks = cache_finddelay_bricks(input);

   reference = fdly_calloc((size_t)ntime, sizeof(*reference));

   if( !reference )
      ERROR_exit("Cannot allocate reference");

   if( !fdly_read_reference(opts->ref_name, ntime, reference, error, sizeof(error)) )
      ERROR_exit("%s", error);

   if( !fdly_build_reference_bank(reference, ntime, opts->shift_list, opts->nshift,
                                 &bank, error, sizeof(error)) )
      ERROR_exit("%s", error);

   free(reference);

   for( k=0; k<bank.nshift; k++ ) {
      if( !bank.valid[k] )
         WARNING_message("Omitting shift %d TRs: shifted ref is constant", 
                         bank.shifts[k]);
      else if( (double)(float)bank.shifts[k] != (double)bank.shifts[k] )
         ERROR_exit("Shift %d cannot be stored exactly in a FLOAT delay map", 
                    bank.shifts[k]);

      if( opts->verb > 1 ) {
         if( bank.valid[k] )
            INFO_message("Shift[%d] = %d TRs", k, bank.shifts[k]);
         else
            INFO_message("Shift[%d] = %d TRs (omitted)", k, bank.shifts[k]);
      }
   }

   report_finddelay_shifts(&bank);

   map = make_finddelay_output(input, opts->prefix, 2, 1);
   refout = make_finddelay_output(input, opts->prefix_ref, ntime, 0);
   check_finddelay_outputs(map, refout);

   delays = fdly_calloc((size_t)nvox, sizeof(*delays));
   correlations = fdly_calloc((size_t)nvox, sizeof(*correlations));
   refs = fdly_calloc((size_t)ntime, sizeof(*refs));

   if( !delays || !correlations || !refs )
      ERROR_exit("Cannot allocate output arrays");

   for( t=0; t<ntime; t++ ) {
      refs[t] = fdly_calloc((size_t)nvox, sizeof(**refs));

      if( !refs[t] )
         ERROR_exit("Cannot allocate reference output brick %d", t);
   }

   calc_finddelay(opts, bricks, mask, &bank, nvox, delays, correlations, refs);

   EDIT_substitute_brick(map, 0, MRI_float, delays);
   EDIT_substitute_brick(map, 1, MRI_float, correlations);

   for( t=0; t<ntime; t++ )
      EDIT_substitute_brick(refout, t, MRI_float, refs[t]);

   /* Dataset structures now own all output brick arrays. */
   free(refs);
   free(bricks);
   free(mask);
   fdly_free_reference_bank(&bank);

   write_finddelay_output(map, input, argc, argv, opts->verb);
   write_finddelay_output(refout, input, argc, argv, opts->verb);

   DSET_delete(map);
   free(map);

   DSET_delete(refout);
   free(refout);

   DSET_delete(input);
   free(input);

   return 0;
}

/* Program entry point.
   Inputs  : argc/argv. 
   Outputs : help or requested datasets. 
   Return  : exit status.
*/
int main(int argc, char **argv)
{
   PARAMS_finddelay opts = set_finddelay_defaults();
   int status;

   mainENTRY("3dFindDelay");
   machdep();

   if( argc == 1 ) {
      usage_3dFindDelay();
      return 0;
   }

   parse_finddelay_options(argc, argv, &opts);
   status = run_finddelay(&opts, argc, argv);
   free_finddelay_options(&opts);

   return status;
}

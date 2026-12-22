#ifndef THD_FINDDELAY_INCLUDED
#define THD_FINDDELAY_INCLUDED

#include <stddef.h>

/* All filenames and shift_list are owned by this options structure. */
typedef struct {
   char *inset;
   char *ref_name;
   char *mask_name;
   char *prefix;
   char *prefix_ref;
   int  *shift_list;                 /* ascending unique TRs after parsing */
   int  nshift;
   int  automask;                    /* exclude all-zero time series */
   int  do_apply_sign;               /* flip output reference when r < 0 */
   int  verb;
} PARAMS_finddelay;

/* Read-only during fitting. Arrays have nshift rows of ntime elements. */
typedef struct {
   int    ntime, nshift, nvalid;
   float  mean;
   int    *shifts;
   float  *shifted;                  /* original amplitude, mean padded */
   double *unit;                     /* each row centered, unit L2 norm */
   unsigned char *valid;
} FDLY_reference_bank;

typedef enum {
   FDLY_NONFINITE = -1,
   FDLY_CONSTANT  = 0,
   FDLY_OK        = 1,
   FDLY_ALL_ZERO  = 2
} FDLY_series_status;

/* Return the configured options, including their default values.
   Inputs: none. Output: a new options value; no memory is allocated.
*/
PARAMS_finddelay set_finddelay_defaults(void);

/* Free owned option members and reset opts to defaults.
   Input/output: opts; NULL is allowed. Return: none. */
void free_finddelay_options(PARAMS_finddelay *opts);

/* Allocate n zeroed elements of size bytes, checking size_t overflow.
   Inputs: n and size (both positive). Output: owned buffer, or NULL.
*/
void *fdly_calloc(size_t n, size_t size);

/* Parse a complete base-10 integer token, including optional sign.
   Input: text. Output: *value on success. Return: 1 success, 0 invalid.
*/
int fdly_parse_int(const char *text, int *value);

/* Parse 1/yes or 0/no; words are case-insensitive.
   Input: text. Output: *value (0 or 1) on success, unchanged on failure.
   Return: 1 success, 0 invalid. */
int fdly_parse_bool(const char *text, int *value);

/* Sort shifts in ascending order and remove duplicates in place.
   Inputs: shifts[nshift], nshift. Output: shifts[0..return_value-1] holds
   the normalized list; unused trailing elements are unspecified.
   Return: number of unique shifts, or 0 for NULL/empty input. No allocation.
*/
int fdly_sort_unique_shifts(int *shifts, int nshift);

/* Build inclusive linspace(start, stop, count) in integer TR units.
   Inputs: integer endpoints and count >= 1; count==1 returns start.
   Output: *shifts owns count ints on success, NULL on failure.
   Return: 1 success, 0 fractional spacing/invalid count, -1 allocation error.
*/
int fdly_integer_linspace(int start, int stop, int count, int **shifts);

/* Read exactly ntime finite float-representable numbers from a text file.
   Inputs: path, ntime, caller-owned ref[ntime], err[errlen]. Whitespace
   separates numbers; '#' starts a comment. Rows/columns are flattened.
   Outputs: ref, or an explanatory err string. Return: 1 success, 0 error.
*/
int fdly_read_reference(const char *path, int ntime, float *ref,
                        char *err, size_t errlen);

/* Mean-pad and shift a reference: out[t] = ref[t-shift], or mean outside.
   Inputs: ref[ntime], ntime, integer shift, original reference mean.
   Output: caller-owned out[ntime], which must not alias ref. Return: none.
*/
void fdly_shift_reference(const float *ref, int ntime, int shift,
                          float mean, float *out);

/* Center and normalize a time series for a Pearson dot product.
   Inputs: x[ntime], ntime >= 2. Output: unit[ntime] if FDLY_OK.
   Return: FDLY_OK, FDLY_ALL_ZERO, FDLY_CONSTANT, or FDLY_NONFINITE.
   No memory is allocated; the input is unchanged. */
FDLY_series_status fdly_unit_series(const float *x, int ntime, double *unit);

/* Precompute shifted references and normalized rows once for all voxels.
   Inputs: ref[ntime], shifts[nshift], sizes; caller-provided err[errlen].
   Output: bank owns its arrays on success. Initialize bank to {0} before
   first use; free it before reuse. Constant shifted rows are marked invalid.
   Return: 1 success, 0 invalid input/no valid rows/allocation error.
*/
int fdly_build_reference_bank(const float *ref, int ntime,
                              const int *shifts, int nshift,
                              FDLY_reference_bank *bank,
                              char *err, size_t errlen);

/* Free bank arrays and reset the structure to zero.
   Input/output: bank; NULL is allowed. Return: none.
*/
void fdly_free_reference_bank(FDLY_reference_bank *bank);

/* Find the largest absolute Pearson correlation, retaining its sign.
   Inputs: x[bank->ntime], immutable bank, scratch[bank->ntime] doubles.
   Outputs: *best_index (bank row), *best_r (signed r), set to -1/0 on
   invalid series. Exact ties keep the first valid row in input order.
   Return: series status. Thread-safe with separate scratch/results.
*/
FDLY_series_status fdly_find_best_shift(const float *x,
                                        const FDLY_reference_bank *bank,
                                        double *scratch,
                                        int *best_index, double *best_r);

/* Store a winning reference at one spatial location in the 4D output.
   Inputs: immutable bank, valid winning row best_index, signed best_r,
   do_apply_sign (0 or 1), location iv, and out[bank->ntime] brick pointers.
   Each out[t] must contain location iv. Output: out[t][iv] is the shifted
   reference, multiplied by -1 when do_apply_sign==1 and best_r<0 (including
   padded samples). Other locations, bank, and best_r are unchanged.
   Return: none. Thread-safe when workers write distinct locations.
*/
void fdly_store_shifted_reference(const FDLY_reference_bank *bank, 
                                  int best_index,
                                  double best_r, int do_apply_sign,
                                  int iv, float **out);

/* Insert '_ref' before a recognized dataset extension or AFNI view suffix.
   Input: map output prefix (e.g., result.nii.gz or result.niml.dset).
   Output: owned new string (result_ref.nii.gz), or NULL on error.
*/
char *fdly_reference_prefix(const char *prefix);

#endif

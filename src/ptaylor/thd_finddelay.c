/* Numerical and option helpers for 3dFindDelay; no AFNI dependency. */
#include <ctype.h>
#include <errno.h>
#include <float.h>
#include <limits.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include "thd_finddelay.h"

PARAMS_finddelay set_finddelay_defaults(void)
{
   PARAMS_finddelay opts = {0};

   opts.do_apply_sign = 0;
   opts.verb = 1;

   return opts;
}

void free_finddelay_options(PARAMS_finddelay *opts)
{
   if( !opts )
      return;

   free(opts->inset);
   free(opts->ref_name);
   free(opts->mask_name);
   free(opts->prefix);
   free(opts->prefix_ref);
   free(opts->shift_list);

   *opts = set_finddelay_defaults();
}

void *fdly_calloc(size_t n, size_t size)
{
   if( !n || !size || n > SIZE_MAX / size )
      return NULL;

   return calloc(n, size);
}

int fdly_parse_int(const char *text, int *value)
{
   char *end;
   long parsed;
   const char *p = text;

   if( !p || !*p )
      return 0;
   if( *p == '-' || *p == '+' )
      p++;
   if( !*p )
      return 0;

   for( ; *p; p++ )
      if( !isdigit((unsigned char)*p) )
         return 0;

   errno = 0;
   parsed = strtol(text, &end, 10);

   if( errno || *end || parsed < INT_MIN || parsed > INT_MAX )
      return 0;

   *value = (int)parsed;

   return 1;
}

int fdly_parse_bool(const char *text, int *value)
{
   if( !text )
      return 0;

   if( !strcmp(text, "1") || !strcasecmp(text, "yes") ) {
      *value = 1;
      return 1;
   }

   if( !strcmp(text, "0") || !strcasecmp(text, "no") ) {
      *value = 0;
      return 1;
   }

   return 0;
}

/* Compare integer shift values without subtraction overflow.
   Inputs: a and b point to ints. Output/return: -1, 0, or 1 for a vs b.
*/
static int compare_finddelay_shifts(const void *a, const void *b)
{
   int aa = *(const int *)a, bb = *(const int *)b;

   if( aa < bb )
      return -1;

   if( aa > bb )
      return 1;

   return 0;
}

int fdly_sort_unique_shifts(int *shifts, int nshift)
{
   int i, count = 1;

   if( !shifts || nshift < 1 )
      return 0;

   qsort(shifts, (size_t)nshift, sizeof(*shifts), compare_finddelay_shifts);

   for( i=1; i<nshift; i++ )
      if( shifts[i] != shifts[count-1] )
         shifts[count++] = shifts[i];

   return count;
}

int fdly_integer_linspace(int start, int stop, int count, int **shifts)
{
   int i;
   int64_t delta = (int64_t)stop - start, step = 0;

   *shifts = NULL;

   if( count < 1 )
      return 0;

   if( count > 1 ) {
      if( delta % (count-1) )
         return 0;

      step = delta / (count-1);
   }

   *shifts = fdly_calloc((size_t)count, sizeof(**shifts));

   if( !*shifts )
      return -1;

   for( i=0; i<count; i++ )
      (*shifts)[i] = (int)(start + i*step);

   return 1;
}

int fdly_read_reference(const char *path, int ntime, float *ref,
                      char *err, size_t errlen)
{
   FILE *fp;
   char token[256], *end;
   int c, used = 0;
   size_t len;
   double value;

   fp = fopen(path, "r");
   if( !fp ) {
      snprintf(err, errlen, "Cannot open reference file '%s'", path);
      return 0;
   }

   while( (c=fgetc(fp)) != EOF ) {
      if( isspace((unsigned char)c) )
         continue;

      if( c == '#' ) {
         while( (c=fgetc(fp)) != EOF && c != '\n' ) {
            /* Skip the comment. */
         }

         continue;
      }

      len = 0;
      do {
         if( len+1 >= sizeof(token) ) {
            snprintf(err, errlen, "Reference contains an overlong token");
            fclose(fp);
            return 0;
         }

         token[len++] = (char)c;
         c = fgetc(fp);
      } while( c != EOF && !isspace((unsigned char)c) && c != '#' );

      token[len] = '\0';

      if( c == '#' ) {
         while( (c=fgetc(fp)) != EOF && c != '\n' ) {
            /* Skip the comment after this number. */
         }
      }

      errno = 0;
      value = strtod(token, &end);

      if( *end || end == token || errno == ERANGE || !isfinite(value) ||
          fabs(value) > FLT_MAX ) {
         snprintf(err, errlen, "Invalid reference number '%s'", token);
         fclose(fp);
         return 0;
      }

      if( used >= ntime ) {
         snprintf(err, errlen, "Reference has more than %d time points", 
                  ntime);
         fclose(fp);
         return 0;
      }

      ref[used++] = (float)value;
      if( value != 0.0 && ref[used-1] == 0.0f ) {
         snprintf(err, errlen, "Reference number '%s' underflows FLOAT", 
                  token);
         fclose(fp);
         return 0;
      }
   }

   if( ferror(fp) ) {
      snprintf(err, errlen, "Error reading reference file '%s'", path);
      fclose(fp);
      return 0;
   }

   fclose(fp);

   if( used != ntime ) {
      snprintf(err, errlen, "Reference has %d time points; input has %d",
               used, ntime);
      return 0;
   }

   return 1;
}

void fdly_shift_reference(const float *ref, int ntime, int shift,
                        float mean, float *out)
{
   int t;

   for( t=0; t<ntime; t++ ) {
      int64_t source = (int64_t)t - shift;

      if( source >= 0 && source < ntime )
         out[t] = ref[source];
      else
         out[t] = mean;
   }
}

FDLY_series_status fdly_unit_series(const float *x, int ntime, double *unit)
{
   int t, all_zero = 1, constant = 1;
   double mean = 0.0, ss = 0.0, norm;

   for( t=0; t<ntime; t++ ) {
      if( !isfinite(x[t]) )
         return FDLY_NONFINITE;

      if( x[t] != 0.0f )
         all_zero = 0;

      if( x[t] != x[0] )
         constant = 0;

      mean += ((double)x[t]-mean) / (t+1);
   }

   if( all_zero )
      return FDLY_ALL_ZERO;

   if( constant || ntime < 2 )
      return FDLY_CONSTANT;

   for( t=0; t<ntime; t++ ) {
      unit[t] = (double)x[t] - mean;
      ss += unit[t]*unit[t];
   }

   if( !(ss > 0.0) )
      return FDLY_CONSTANT;

   norm = sqrt(ss);

   for( t=0; t<ntime; t++ )
      unit[t] /= norm;

   return FDLY_OK;
}

int fdly_build_reference_bank(const float *ref, int ntime,
                             const int *shifts, int nshift,
                             FDLY_reference_bank *bank,
                             char *err, size_t errlen)
{
   int k, t;
   double mean = 0.0;
   size_t count;

   if( ntime < 2 || nshift < 1 ||
       (size_t)nshift > SIZE_MAX / (size_t)ntime ) {
      snprintf(err, errlen, "Invalid reference bank dimensions");
      return 0;
   }

   for( t=0; t<ntime; t++ ) {
      if( !isfinite(ref[t]) ) {
         snprintf(err, errlen, "Reference contains a nonfinite value");
         return 0;
      }

      mean += ((double)ref[t]-mean) / (t+1);
   }

   count = (size_t)nshift * ntime;
   bank->ntime   = ntime;
   bank->nshift  = nshift;
   bank->mean    = (float)mean;
   bank->shifts  = fdly_calloc((size_t)nshift, sizeof(*bank->shifts));
   bank->shifted = fdly_calloc(count, sizeof(*bank->shifted));
   bank->unit    = fdly_calloc(count, sizeof(*bank->unit));
   bank->valid   = fdly_calloc((size_t)nshift, sizeof(*bank->valid));

   if( !bank->shifts || !bank->shifted || !bank->unit || !bank->valid ) {
      snprintf(err, errlen, "Cannot allocate reference bank");
      fdly_free_reference_bank(bank);
      return 0;
   }

   memcpy(bank->shifts, shifts, (size_t)nshift*sizeof(*shifts));

   for( k=0; k<nshift; k++ ) {
      size_t offset = (size_t)k*ntime;

      fdly_shift_reference(ref, ntime, shifts[k], bank->mean,
                           bank->shifted+offset);
      bank->valid[k] = fdly_unit_series(bank->shifted+offset, ntime,
                                        bank->unit+offset) == FDLY_OK;
      bank->nvalid += bank->valid[k];
   }

   if( !bank->nvalid ) {
      snprintf(err, errlen, "All shifted references are constant: check the "
               "reference and shift range");
      fdly_free_reference_bank(bank);
      return 0;
   }

   return 1;
}

void fdly_free_reference_bank(FDLY_reference_bank *bank)
{
   if( !bank )
      return;

   free(bank->shifts);
   free(bank->shifted);
   free(bank->unit);
   free(bank->valid);

   memset(bank, 0, sizeof(*bank));
}

FDLY_series_status fdly_find_best_shift(const float *x,
                                        const FDLY_reference_bank *bank,
                                        double *scratch,
                                        int *best_index, double *best_r)
{
   int k, t;
   double best_abs = -1.0;
   FDLY_series_status status;

   *best_index = -1;
   *best_r = 0.0;

   status = fdly_unit_series(x, bank->ntime, scratch);

   if( status != FDLY_OK )
      return status;

   for( k=0; k<bank->nshift; k++ ) {
      const double *row;
      double r = 0.0;

      if( !bank->valid[k] )
         continue;

      row = bank->unit + (size_t)k*bank->ntime;

      for( t=0; t<bank->ntime; t++ )
         r += scratch[t]*row[t];

      if( r > 1.0 )
         r = 1.0;

      if( r < -1.0 )
         r = -1.0;

      if( fabs(r) > best_abs ) {
         best_abs = fabs(r);
         *best_index = k;
         *best_r = r;
      }
   }

   return FDLY_OK;
}

void fdly_store_shifted_reference(const FDLY_reference_bank *bank,
                                  int best_index,
                                  double best_r, int do_apply_sign,
                                  int iv, float **out)
{
   int t;
   const float *row = bank->shifted + (size_t)best_index*bank->ntime;
   float sign = 1.0f;

   if( do_apply_sign && best_r < 0.0 )
      sign = -1.0f;

   for( t=0; t<bank->ntime; t++ )
      out[t][iv] = sign*row[t];
}

char *fdly_reference_prefix(const char *prefix)
{
   static const char *extensions[] = {
      ".niml.dset", ".nii.gz", ".niml", ".gii", ".nii", ".1D.dset", ".1D"
   };
   size_t n, cut, i;
   char *out;

   if( !prefix || !*prefix )
      return NULL;

   n = strlen(prefix);
   cut = n;

   for( i=0; i<sizeof(extensions)/sizeof(extensions[0]); i++ ) {
      size_t e = strlen(extensions[i]);

      if( n >= e && !strcmp(prefix+n-e, extensions[i]) ) {
         cut = n-e;
         break;
      }
   }

   if( cut == n && n >= 5 &&
       (!strcmp(prefix+n-5, "+orig") || !strcmp(prefix+n-5, "+tlrc")) )
      cut = n-5;

   if( n > SIZE_MAX-5 )
      return NULL;

   out = malloc(n+5);
   if( !out )
      return NULL;

   memcpy(out, prefix, cut);
   memcpy(out+cut, "_ref", 4);
   memcpy(out+cut+4, prefix+cut, n-cut+1);

   return out;
}

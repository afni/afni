/* Non-installed C1 adapter. stdin: n p q nzx nzy px py tol, then row-major
   float X Y Zx Zy. --inference additionally reads np exact and np*dx indices.
   --inference-state then reads a complete numeric fit copy for cross-build
   inference parity with IDENTICAL bases, not just identical integer maps.
   Emit owned state before/after scoring and optional candidate inference. */
#include "thd_cca.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static float *read_matrix(int n, int p)
{
   float *out;
   size_t i, count = (size_t)n*p;
   if (!p) return NULL;
   out = calloc(count, sizeof(float));
   if (!out) return NULL;
   for (i = 0; i < count; i++)
      if (scanf("%f", out+i) != 1) { free(out); return NULL; }
   return out;
}

static void vector(const char *name, const double *x, size_t count)
{
   size_t i;
   printf("\"%s\":[", name);
   for (i = 0; i < count; i++) {
      if (i) putchar(',');
      if (isfinite(x[i])) printf("%.17g", x[i]);
      else if (isinf(x[i])) fputs(x[i] > 0 ? "\"inf\"" : "\"-inf\"", stdout);
      else fputs("null", stdout);
   }
   putchar(']');
}

/* Include all numerical state so the audit can detect score-call mutation. */
static void state(const THD_cca_separate *f)
{
   int side, j;
   printf("{\"basis_algorithm\":\"" THD_CCA_SEPARATE_BASIS "\","
          "\"n\":%d,\"k\":%d,\"union_dimension\":%d,\"forced\":%d,\"rank_tol\":%.17g,",
          f->n, f->k, f->union_dimension, f->forced, f->rank_tol);
   vector("rho", f->rho, f->k);
   printf(",\"flags\":[");
   for (j = 0; j < f->k; j++) printf("%s%d", j ? "," : "", f->flags[j]);
   putchar(']');
   for (side = 0; side < 2; side++) {
      const THD_cca_separate_block *b = side ? &f->y : &f->x;
      printf(",\"%s\":{\"p\":%d,\"nz\":%d,\"nuisance_rank\":%d,\"d\":%d,"
             "\"rank\":%d,\"retained\":%d,\"pca\":%d,",
             side ? "y" : "x", b->p, b->nz, b->nuisance_rank, b->d, b->rank, b->retained, b->pca);
      vector("basis", b->basis, (size_t)f->n*b->d); putchar(',');
      vector("coordinates", b->coordinates, (size_t)b->d*b->p); putchar(',');
      vector("sd", b->sd, b->p); putchar(',');
      vector("weight", b->weight, (size_t)b->p*f->k); putchar(',');
      vector("loading", b->loading, (size_t)b->p*f->k);
      putchar('}');
   }
   putchar('}');
}

/* Test-only import of an exact owned fit produced by the other build. Validate
   shapes against this fit's allocations before reading its numeric arrays.
   This is not a production model-loading/projection API or basis alignment. */
static int read_state(THD_cca_separate *fit)
{
   int n,k,side,i,p,d,rank,retained;
   size_t j;
   if (scanf("%d%d%d%d%lf",&n,&k,&fit->union_dimension,&fit->forced,&fit->rank_tol)!=5 ||
       n!=fit->n || k!=fit->k) return 0;
   for (i=0;i<k;i++) if (scanf("%lf",fit->rho+i)!=1) return 0;
   for (i=0;i<k;i++) if (scanf("%d",fit->flags+i)!=1) return 0;
   for (side=0;side<2;side++) {
      THD_cca_separate_block *b=side ? &fit->y : &fit->x;
      double *arrays[]={b->basis,b->coordinates,b->weight,b->sd,b->loading};
      size_t sizes[]={(size_t)n*b->d,(size_t)b->d*b->p,(size_t)b->p*k,(size_t)b->p,(size_t)b->p*k};
      if (scanf("%d%d%d%d",&p,&d,&rank,&retained)!=4 || p!=b->p || d!=b->d ||
          rank!=b->rank || retained!=b->retained) return 0;
      for (i=0;i<5;i++) for (j=0;j<sizes[i];j++)
         if (scanf("%lf",arrays[i]+j)!=1 || (i<4 && !isfinite(arrays[i][j]))) return 0;
   }
   return 1;
}

int main(int argc, char **argv)
{
   int n, p, q, nzx, nzy, px, py, ok = 0, np = 0, exact = 0, *rows = NULL, *saved_rows = NULL;
   size_t i, count;
   double tol, *xs = NULL, *ys = NULL, *again = NULL;
   float *x = NULL, *y = NULL, *zx = NULL, *zy = NULL;
   THD_cca_separate *fit = NULL;
   THD_cca_null *test = NULL, *repeat = NULL;
   char err[512] = "invalid adapter input";
   if (argc > 2 || (argc == 2 && strcmp(argv[1],"--inference") && strcmp(argv[1],"--inference-state"))) goto cleanup;
   if (scanf("%d%d%d%d%d%d%d%lf", &n, &p, &q, &nzx, &nzy, &px, &py, &tol) != 8 ||
       n < 1 || n > 512 || p < 1 || p > 512 || q < 1 || q > 512 ||
       nzx < 0 || nzx > 512 || nzy < 0 || nzy > 512) goto cleanup;
   x = read_matrix(n, p); y = read_matrix(n, q);
   zx = read_matrix(n, nzx); zy = read_matrix(n, nzy);
   if (!x || !y || (nzx && !zx) || (nzy && !zy)) goto cleanup;
   fit = THD_cca_separate_fit(x, y, zx, zy, n, p, q, nzx, nzy, px, py, tol, err, sizeof(err));
   if (!fit) goto cleanup;
   if (argc == 2) {
      if (scanf("%d%d",&np,&exact) != 2 || np < 1 || np > 100000 ||
          (size_t)np > THD_CCA_TEST_LIMIT/sizeof(int)/(size_t)fit->x.d) goto cleanup;
      count = (size_t)np*fit->x.d;
      rows = calloc(count,sizeof(int)); saved_rows = calloc(count,sizeof(int));
      if (!rows || !saved_rows) goto cleanup;
      for (i = 0; i < count; i++) if (scanf("%d",rows+i) != 1) goto cleanup;
      memcpy(saved_rows,rows,count*sizeof(int));
      if (!strcmp(argv[1],"--inference-state") && !read_state(fit)) goto cleanup;
   }
   /* Destroy caller buffers before scoring to test ownership. */
   free(x); x = NULL; free(y); y = NULL;
   free(zx); zx = NULL; free(zy); zy = NULL;
   xs = calloc((size_t)n*fit->k, sizeof(double));
   ys = calloc((size_t)n*fit->k, sizeof(double));
   again = calloc((size_t)n*fit->k*2, sizeof(double));
   if (!xs || !ys || !again) goto cleanup;
   printf("{\"before\":"); state(fit);
   if (!THD_cca_separate_scores(fit, xs, ys, err, sizeof(err)) ||
       !THD_cca_separate_scores(fit, again, again+(size_t)n*fit->k, err, sizeof(err))) goto cleanup;
   if (memcmp(xs, again, (size_t)n*fit->k*sizeof(double)) ||
       memcmp(ys, again+(size_t)n*fit->k, (size_t)n*fit->k*sizeof(double))) {
      snprintf(err, sizeof(err), "repeated scores changed"); goto cleanup;
   }
   if (argc == 2) {
      test = THD_cca_separate_test(fit,np,rows,exact,err,sizeof(err));
      if (!test) goto cleanup;
      repeat = THD_cca_separate_test(fit,np,rows,exact,err,sizeof(err));
      if (!repeat || memcmp(rows,saved_rows,(size_t)np*fit->x.d*sizeof(int)) ||
          memcmp(test->statistics,repeat->statistics,(size_t)np*fit->k*sizeof(double)) ||
          memcmp(test->count,repeat->count,(size_t)fit->k*sizeof(int)) ||
          memcmp(test->test_flags,repeat->test_flags,(size_t)fit->k*sizeof(int))) {
         snprintf(err,sizeof(err),"inference changed maps or repeated result"); goto cleanup;
      }
   }
   printf(",\"after\":"); state(fit); putchar(',');
   vector("xs", xs, (size_t)n*fit->k); putchar(',');
   vector("ys", ys, (size_t)n*fit->k);
   /* Inference owns its results independently of fit and input maps. */
   THD_cca_separate_free(fit); fit = NULL;
   free(rows); rows = NULL;
   if (test) {
      printf(",\"test\":{\"np\":%d,\"exact\":%d,",test->nperm,test->is_exact);
      vector("rho",test->rho,test->k); putchar(',');
      vector("statistics",test->statistics,(size_t)test->k*test->nperm); putchar(',');
      vector("p",test->p,test->k); putchar(','); vector("pfwer",test->p_fwer,test->k);
      printf(",\"count\":[");
      for (i=0;i<(size_t)test->k;i++) printf("%s%d",i ? "," : "",test->count[i]);
      printf("],\"flags\":[");
      for (i=0;i<(size_t)test->k;i++) printf("%s%d",i ? "," : "",test->test_flags[i]);
      printf("],\"mode_flags\":[");
      for (i=0;i<(size_t)test->k;i++) printf("%s%d",i ? "," : "",test->mode_flags[i]);
      printf("]}");
   }
   puts("}");
   ok = 1;
cleanup:
   if (!ok) fprintf(stderr, "%s\n", err);
   free(x); free(y); free(zx); free(zy); free(xs); free(ys); free(again);
   free(rows); free(saved_rows); THD_cca_null_free(test); THD_cca_null_free(repeat);
   THD_cca_separate_free(fit);
   return ok ? 0 : 1;
}

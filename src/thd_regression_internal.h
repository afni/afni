#ifndef THD_REGRESSION_INTERNAL_H
#define THD_REGRESSION_INTERNAL_H

/* Internal shared Cholesky solve for banded ridge and LDA. a[d][d] supplies
   the lower triangle of an SPD matrix; b[d][q] supplies RHS columns. Both
   compact row-major buffers are overwritten (factor and solution). Returns
   0 on a nonpositive/nonfinite pivot; callers retain their own error text.
   Valid dimensions and buffers are the caller's responsibility. */
int THD_regression_spd_solve(double *a, double *b, int d, int q);

/* 2026-12-08: Shared primal squared-loss margin solver for SVM/SVR convergence.
   Exactly one of xf/xd supplies a
   finite, row-major [n][p] design. Non-NULL classes selects one-vs-rest SVM
   (positive_class versus all others); otherwise y[i*y_stride] is the finite
   SVR response. Both objectives penalize the appended intercept with weight 1.
   The caller validates data and C/epsilon. Scratch is private to each worker,
   O(maxn+maxp), and reused without allocations during fitting. */
typedef struct THD_margin_workspace THD_margin_workspace;
typedef struct {
   const float *xf;
   const double *xd, *y;
   const int *classes;
   int n, p, positive_class, y_stride;
   double cost, epsilon;
} THD_margin_problem;
typedef struct {
   const double *weight; /* borrowed until next fit; [p+1], intercept last;
                           NULL on failure */
   int iterations;
   double residual;      /* maximum absolute (projected for SVM) dual KKT */
} THD_margin_result;
THD_margin_workspace *THD_margin_alloc(int maxn, int maxp);
void THD_margin_free(THD_margin_workspace *w);
/* Cold-start Newton-CG with Armijo backtracking. Success requires an explicit
   dual KKT check <= tol on weights reconstructed from feasible dual variables,
   not merely a small primal gradient/step. maxiter bounds Newton updates. */
int THD_margin_fit(THD_margin_workspace *w, const THD_margin_problem *problem,
   double tol, int maxiter, THD_margin_result *result, char *err, int nerr);

/* Private thin SVD shared by fractional regression and nuisance projection.
   Compact row-major thin factors; columns retain the same unsorted order.
   Preparation calls the existing EISPACK routine without changing its source
   or global SVD settings. Fits use only immutable factors. */
typedef struct {
   int n, p, r, rank;
   double *u, *s, *v, cutoff;
} THD_numeric_svd;
THD_numeric_svd *THD_numeric_svd_prepare(const double *x, int n, int p,
                                         double rank_tol, char *err, int nerr);
void THD_numeric_svd_free(THD_numeric_svd *s);

#endif

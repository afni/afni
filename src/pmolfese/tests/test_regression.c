/* Standalone solver contracts: deliberately links only thd_regression and libm.
   MVPA's existing numerical and integration fixtures remain in place. */
#include "thd_regression.h"
#include "thd_regression_internal.h"
#include <math.h>
#include <stdio.h>
#include <string.h>
#include <stdint.h>

#define CHECK(test, message) do { if(!(test)) { \
   fprintf(stderr,"FAIL line %d: %s\n",__LINE__,message);return 1; \
} } while(0)
#define CLOSE(a,b) (fabs((a)-(b)) < 1e-9)

/* The caller owns allocation/cleanup, including when an assertion fails. */
static int ridge_contract(THD_ridge_workspace *w)
{
   char err[256];THD_regression_state s;
   float x[]={0,1,3},y[]={1,7,3,7,7,7},out[6];
   double coef[2],intercept[2],saved[2],lambda[]={2,4};int j;
   CHECK(!THD_ridge_get_state(w,&s,err,sizeof(err)),"unfitted ridge view rejected");
   CHECK(!s.coef && !s.n,"failed view cleared");
   CHECK(THD_ridge_fit(w,x,y,3,1,2,2,THD_RIDGE_PRIMAL,err,sizeof(err)),err);
   CHECK(THD_ridge_get_state(w,&s,err,sizeof(err)),err);
   CHECK(s.n==3 && s.p==1 && s.q==2 && !s.group && !s.ngroup,"active dimensions and no groups");
   CHECK(s.xm[0]==4.0/3 && s.ym[0]==11.0/3 && s.ym[1]==7,"training means");
   CHECK(s.xm[0]!=(double)(float)s.xm[0],"view preserves double precision");
   /* Sxx=14/3, Sxy=28/3: slope=7/5, intercept=9/5. */
   CHECK(CLOSE(s.coef[0],1.4) && s.coef[1]==0,"analytic ridge coefficients");
   CHECK(THD_ridge_coefficients(w,coef,intercept,err,sizeof(err)),err);
   CHECK(CLOSE(intercept[0],1.8) && intercept[1]==7,"unpenalized intercept");
   CHECK(!memcmp(coef,s.coef,sizeof(coef)),"export preserves doubles");
   memcpy(saved,coef,sizeof(saved));coef[0]=999;
   CHECK(s.coef[0]==saved[0],"export buffers are caller-owned");
   CHECK(THD_ridge_predict(w,x,3,out,err,sizeof(err)),err);
   CHECK(s.coef[0]==saved[0],"prediction does not modify the borrowed state");
   CHECK(THD_ridge_fit(w,x,y,3,1,2,2,THD_RIDGE_DUAL,err,sizeof(err)),err);
   CHECK(THD_ridge_get_state(w,&s,err,sizeof(err)),err);
   for(j=0;j<2;j++)CHECK(CLOSE(saved[j],s.coef[j]),"primal/dual agreement");
   CHECK(THD_ridge_fit_response_lambda(w,x,y,3,1,2,lambda,THD_RIDGE_AUTO,err,sizeof(err)),err);
   CHECK(THD_ridge_get_state(w,&s,err,sizeof(err)),err);
   CHECK(CLOSE(s.coef[0],1.4) && s.coef[1]==0,"per-response penalties");
   CHECK(!THD_ridge_fit(w,x,y,3,1,2,0,THD_RIDGE_AUTO,err,sizeof(err)),"bad refit rejected");
   CHECK(!THD_ridge_get_state(w,&s,err,sizeof(err)) && !s.coef && !s.n,"failed refit invalidates view");
   CHECK(!THD_ridge_predict(w,x,3,out,err,sizeof(err)),"failed refit invalidates prediction");
   CHECK(THD_ridge_fit(w,x,y,3,1,1,2,THD_RIDGE_AUTO,err,sizeof(err)),err);
   CHECK(THD_ridge_get_state(w,&s,err,sizeof(err)) && s.q==1,"refit updates active stride");
   CHECK(!THD_ridge_get_state(w,NULL,err,sizeof(err)),"NULL view rejected");
   return 0;
}

static int regression_contract(THD_regression *m,int method)
{
   char err[256];THD_regression_state s;
   float x[]={0,1,3},y[]={1,7,3,7,7,7},out[6];
   double coef[2],intercept[2],saved[2];int i,o;
   CHECK(!THD_regression_get_state(m,&s,err,sizeof(err)) && !s.coef,"unfitted view rejected");
   CHECK(!THD_regression_diagnostics(m),"unfitted diagnostics rejected");
   CHECK(THD_regression_fit(m,x,y,3,1,2,0,err,sizeof(err)),err);
   CHECK(THD_regression_get_state(m,&s,err,sizeof(err)),err);
   CHECK(s.n==3 && s.p==1 && s.q==2,"active regression dimensions");
   CHECK(s.ym[0]==11.0/3 && s.ym[1]==7,"training response means for every method");
   CHECK(s.xm[0]==(method==THD_REG_SVR?0:4.0/3),"documented centering offset");
   if(method==THD_REG_BANDED_RIDGE)
      CHECK(s.ngroup==1 && s.group && s.group[0]==0,"copied feature groups");
   else CHECK(!s.group && !s.ngroup,"groups only for banded ridge");
   CHECK(THD_regression_coefficients(m,coef,intercept,err,sizeof(err)),err);
   CHECK(!memcmp(coef,s.coef,sizeof(coef)),"coefficient export agrees with view");
   memcpy(saved,coef,sizeof(saved));coef[0]=999;
   CHECK(s.coef[0]==saved[0],"export does not alias solver storage");
   CHECK(THD_regression_predict(m,x,3,out,err,sizeof(err)),err);
   for(i=0;i<3;i++)for(o=0;o<2;o++)
      CHECK(out[i*2+o]==(float)(intercept[o]+x[i]*s.coef[o]),"prediction reconstructed from exported state");
   CHECK(THD_regression_diagnostics(m),"fitted diagnostics available");
   if(method==THD_REG_PLS)CHECK(CLOSE(s.coef[0],2),"rank-one PLS recovers exact slope");
   if(method==THD_REG_ELASTIC_NET)
      CHECK(CLOSE(s.coef[0],1.4),"rho=0 uses n*alpha ridge penalty units");
   if(method==THD_REG_BANDED_RIDGE)
      CHECK(CLOSE(s.coef[0],1.4),"banded penalty uses unnormalized ridge units");
   /* Zero predictors expose the SVR distinction between mean and intercept. */
   memset(x,0,sizeof(x));
   CHECK(THD_regression_fit(m,x,y,3,1,2,0,err,sizeof(err)),err);
   CHECK(THD_regression_get_state(m,&s,err,sizeof(err)),err);
   CHECK(THD_regression_coefficients(m,coef,intercept,err,sizeof(err)),err);
   CHECK(s.ym[1]==7,"constant response mean retained");
   if(method==THD_REG_SVR){
      /* C=1, epsilon=.2: b=2*n*C*(7-epsilon)/(1+2*n*C). */
      CHECK(CLOSE(intercept[1],6*6.8/7),"analytic SVR penalized intercept");
      CHECK(s.ym[1]!=intercept[1],"SVR baseline mean is not its intercept");
   }else CHECK(intercept[1]==7,"centered estimators preserve constant response");
   x[0]=NAN;
   CHECK(!THD_regression_fit(m,x,y,3,1,2,0,err,sizeof(err)),"nonfinite refit rejected");
   CHECK(!THD_regression_get_state(m,&s,err,sizeof(err)) && !s.coef && !s.n,"failed refit invalidates state");
   CHECK(!THD_regression_diagnostics(m),"failed refit invalidates diagnostics");
   CHECK(!THD_regression_predict(m,x,3,out,err,sizeof(err)),"failed refit invalidates predictions");
   x[0]=0;
   CHECK(THD_regression_fit(m,x,y,3,1,1,0,err,sizeof(err)),err);
   CHECK(THD_regression_get_state(m,&s,err,sizeof(err)) && s.q==1,"successful refit restores state");
   CHECK(!THD_regression_get_state(m,NULL,err,sizeof(err)),"NULL view rejected");
   return 0;
}

static int spd_contract(void)
{
   double a[]={4,0,2,3},b[]={8,2,8,-2},bad[]={-1};
   CHECK(THD_regression_spd_solve(a,b,2,2),"SPD multiple RHS solve");
   CHECK(CLOSE(b[0],1) && CLOSE(b[1],1.25) && CLOSE(b[2],2) && CLOSE(b[3],-1.5),"known SPD solution");
   CHECK(!THD_regression_spd_solve(bad,b,1,1),"nonpositive pivot rejected");
   bad[0]=NAN;
   CHECK(!THD_regression_spd_solve(bad,b,1,1),"nonfinite pivot rejected");
   return 0;
}

/* A path callback checks each warm solution against a separately cold solve.
   Duplicate columns make coefficient uniqueness inappropriate for lasso;
   compare fitted values and objectives as well as full KKT residuals. */
typedef struct {
   THD_elastic_workspace *cold;
   const double *x, *y, *lambda;
   int calls;
} ElasticCheck;
static int elastic_check_path(void *context, int candidate,
   const THD_elastic_result *r, char *err, int nerr)
{
   ElasticCheck *c = context;
   const THD_elastic_result *cold;
   double lambda[2] = {c->lambda[candidate], c->lambda[candidate]};
   int i, j, o;
   if (!THD_elastic_fit(c->cold, c->y, r->q, lambda, 0, err, nerr))
      return 0;
   cold = THD_elastic_get_result(c->cold);
   for (o = 0; o < r->q; o++) {
      if (r->diagnostic[o].solver.residual > 1e-11 ||
          fabs(r->diagnostic[o].solver.objective -
               cold->diagnostic[o].solver.objective) > 1e-9)
         return 0;
      for (i = 0; i < r->n; i++) {
         double delta = 0;
         for (j = 0; j < r->p; j++)
            delta += c->x[i * r->p + j] *
               (r->coef[j * r->q + o] - cold->coef[j * r->q + o]);
         if (fabs(delta) > 1e-8) return 0;
      }
   }
   c->calls++;
   return 1;
}
static int elastic_reject(void *context, int candidate,
   const THD_elastic_result *r, char *err, int nerr)
{
   (void)context; (void)candidate; (void)r; (void)err; (void)nerr;
   return 0;
}
static int prepared_elastic_contract(void)
{
   char err[256];
   double x[] = {1,1,0, 2,2,0, -1,-1,0, 3,3,0};
   double y[] = {2,0, 4,0, -2,0, 6,0}, grid[] = {10,1,.1};
   double lambda[] = {.1,.1}, bad[] = {NAN,.1};
   int scaled, endpoint;
   for (scaled = 0; scaled < 2; scaled++)
      for (endpoint = 0; endpoint < 3; endpoint++) {
         THD_elastic_config cfg = {endpoint * .5, 1e-11, 100000, scaled};
         THD_elastic_design *d = THD_elastic_prepare(x,4,3,&cfg,err,256);
         THD_elastic_workspace *w, *cold;
         ElasticCheck check;
         CHECK(d,err);
         CHECK(THD_elastic_scales(d)[2] == 1,"zero column scale");
         w = THD_elastic_workspace_alloc(d,2,err,256);
         cold = THD_elastic_workspace_alloc(d,2,err,256);
         CHECK(w && cold,err);
         check = (ElasticCheck){cold,x,y,grid,0};
         CHECK(!THD_elastic_fit(w,y,2,lambda,1,err,256),
               "warm start needs fitted state");
         CHECK(THD_elastic_path(w,y,2,grid,3,elastic_check_path,&check,
                                err,256),err);
         CHECK(check.calls == 3,"all path steps visited");
         CHECK(THD_elastic_get_result(w)->diagnostic[1].solver.nonzero == 0,
               "zero response stays zero");
         CHECK(!THD_elastic_fit(w,y,2,bad,0,err,256),"nonfinite lambda");
         CHECK(!THD_elastic_get_result(w),"failure invalidates result");
         CHECK(!THD_elastic_fit(w,y,2,lambda,1,err,256),
               "failure invalidates warm state");
         CHECK(THD_elastic_fit(w,y,2,lambda,0,err,256),err);
         CHECK(!THD_elastic_path(w,y,2,grid,3,elastic_reject,NULL,err,256),
               "callback rejection aborts");
         CHECK(!THD_elastic_get_result(w),"aborted path has no result");
         CHECK(THD_elastic_fit(w,y,1,lambda,0,err,256),err);
         THD_elastic_workspace_free(w);
         THD_elastic_workspace_free(cold);
         THD_elastic_design_free(d);
      }
   {
      /* No implicit centering: one constant predictor is penalized unless
         the caller has explicitly removed its span as nuisance. */
      double ones[] = {1,1,1}, response[] = {3,3,3}, penalty[] = {1};
      THD_elastic_config cfg = {1,1e-12,100,0};
      THD_elastic_design *d = THD_elastic_prepare(ones,3,1,&cfg,err,256);
      THD_elastic_workspace *w = THD_elastic_workspace_alloc(d,1,err,256);
      CHECK(w && THD_elastic_fit(w,response,1,penalty,0,err,256),err);
      CHECK(CLOSE(THD_elastic_get_result(w)->coef[0],2),"analytic lasso");
      CHECK(CLOSE(THD_elastic_get_result(w)->diagnostic[0].lambda_max,3),
            "analytic all-zero threshold");
      penalty[0] = 3;
      CHECK(THD_elastic_fit(w,response,1,penalty,0,err,256),err);
      CHECK(THD_elastic_get_result(w)->coef[0] == 0,"lambda_max is zero");
      THD_elastic_workspace_free(w);
      THD_elastic_design_free(d);
   }
   return 0;
}

/* Prepared and legacy wrappers must agree after explicitly reproducing only
   legacy centering and n*lambda conversion. Both primal and dual cases run;
   independent augmented least-squares checks live in the Python CLI tests. */
static int prepared_banded_contract(void)
{
   int wide, i, j, o, c;
   char err[256];
   for (wide = 0; wide < 2; wide++) {
      int n = wide ? 4 : 9, p = wide ? 7 : 3, q = 3;
      float x[63], y[27];
      double xd[63], yd[27], mean;
      int group[7];
      double penalty[] = {.2, 1.3, 2.1, .15};
      double legacy_pen[] = {n * .2, n * 1.3, n * 2.1, n * .15},
             params[] = {1, 0, 1, 0};
      THD_banded_config cfg = {2, 2, group, penalty};
      THD_banded_design *d;
      THD_banded_workspace *w;
      THD_regression_config old = {
          THD_REG_BANDED_RIDGE, 2, 2, p, 100, 1e-9, params, group, legacy_pen};
      THD_regression *legacy;
      const THD_banded_result *result;
      THD_regression_state state;
      double indices[] = {0, 1, 0}, saved[21];
      for (j = 0; j < p; j++)
         group[j] = j % 2;
      for (i = 0; i < n; i++) {
         for (j = 0; j < p; j++)
            x[i * p + j] = (float)(sin(i * 1.3 + j * .7) + i * .03 * j);
         for (o = 0; o < q; o++)
            y[i * q + o] = (float)(cos(i * .8 + o) + i * .2);
      }
      for (j = 0; j < p; j++) {
         mean = 0;
         for (i = 0; i < n; i++)
            mean += x[i * p + j];
         mean /= n;
         for (i = 0; i < n; i++)
            xd[i * p + j] = x[i * p + j] - mean;
      }
      for (o = 0; o < q; o++) {
         mean = 0;
         for (i = 0; i < n; i++)
            mean += y[i * q + o];
         mean /= n;
         for (i = 0; i < n; i++)
            yd[i * q + o] = y[i * q + o] - mean;
      }
      legacy = THD_regression_alloc(n, p, q, &old, err, sizeof(err));
      CHECK(legacy, err);
      d = THD_banded_prepare(xd, n, p, &cfg, err, sizeof(err));
      CHECK(d, err);
      w = THD_banded_workspace_alloc(d, q, err, sizeof(err));
      CHECK(w, err);
      /* Prepared state owns these inputs. Mutating them must not affect fit. */
      penalty[0] = NAN;
      group[0] = -1;
      xd[0] = NAN;
      CHECK(THD_banded_fit(w, yd, q, indices, err, sizeof(err)), err);
      result = THD_banded_get_result(w);
      CHECK(result, "banded result available");
      for (j = 0; j < p * q; j++)
         saved[j] = result->coef[j];
      for (c = 0; c < 2; c++) {
         CHECK(THD_regression_fit(legacy, x, y, n, p, q, c, err, sizeof(err)),
               err);
         CHECK(THD_regression_get_state(legacy, &state, err, sizeof(err)), err);
         for (o = 0; o < q; o++)
            if (indices[o] == c)
               for (j = 0; j < p; j++)
                  CHECK(fabs(saved[j * q + o] - state.coef[j * q + o]) < 1e-11,
                        "prepared/legacy banded units and centering parity");
      }
      indices[0] = .5;
      CHECK(!THD_banded_fit(w, yd, q, indices, err, sizeof(err)) &&
                !THD_banded_get_result(w),
            "invalid index invalidates result");
      indices[0] = 0;
      yd[0] = NAN;
      CHECK(!THD_banded_fit(w, yd, q, indices, err, sizeof(err)) &&
                !THD_banded_get_result(w),
            "nonfinite invalidates banded result");
      THD_banded_workspace_free(w);
      THD_banded_design_free(d);
      THD_regression_free(legacy);
   }
   return 0;
}

/* With epsilon=0, SVR is ridge on [X,1] with a PENALIZED intercept. Compare
   the tall/offset fit to a separate dense normal-equation solution, including
   two response strides and a duplicate column. Small C also lets the old
   dual route serve as an independent reference by padding X with zeros. */
/* Independent dense active-set EN and epsilon=0 SVR solutions. Binary target
   rescalings preserve float data exactly; EN penalties preserve L2 and scale L1.
   Exercise both SVR algorithms and an exactly zero response in the same fit. */
static int target_unit_tolerance_contract(void)
{
   enum {N=16,P=3,Q=2,D=4};
   int method,wide,si,i,j,k,o;int exponents[]={0,-20,12};char err[512];
   float x[N*N],y[N*Q];double coef[N*Q],bias[Q],a[D*D],b[D];
   for(method=THD_REG_ELASTIC_NET;method<=THD_REG_SVR;method+=3)
   for(wide=0;wide<=(method==THD_REG_SVR);wide++)for(si=0;si<3;si++){
      int p=wide?N:P,d=method==THD_REG_SVR?D:P;
      double scale=ldexp(1.,exponents[si]),l1=.01*scale,l2=.1,parameter[2];
      THD_regression_config cfg={method,1,0,0,10000,1e-7,parameter,NULL,NULL};
      THD_regression *m;const THD_regression_diagnostic *dg;
      parameter[0]=method==THD_REG_SVR?.1:l1+l2;
      parameter[1]=method==THD_REG_SVR?0:l1/(l1+l2);
      memset(x,0,sizeof(x));memset(a,0,sizeof(a));memset(b,0,sizeof(b));
      for(i=0;i<N;i++){
         x[i*p]=i%2?1:-1;x[i*p+1]=.9f*x[i*p]+.1f*(i%4<2?-1:1);x[i*p+2]=i%8<4?-1:1;
         y[i*Q]=(float)(scale*(2.76*x[i*p]-1.8*x[i*p+1]+(method==THD_REG_SVR?.3:0)));
         y[i*Q+1]=0;
      }
      /* Solve the two active EN coordinates; its third, orthogonal feature
         satisfies the inactive L1 KKT condition. SVR includes penalized bias. */
      if(method==THD_REG_ELASTIC_NET)d=2;
      for(j=0;j<d;j++){
         a[j*d+j]=method==THD_REG_SVR?1:l2;
         b[j]=method==THD_REG_SVR?0:-l1;
         for(i=0;i<N;i++){
            double z=j==P?1:x[i*p+j],weight=method==THD_REG_SVR?.2:1./N;
            b[j]+=weight*z*y[i*Q];
            for(k=0;k<=j;k++)a[j*d+k]+=weight*z*(k==P?1:x[i*p+k]);
         }
      }
      CHECK(THD_regression_spd_solve(a,b,d,1),"unit-scaling oracle SPD solve");
      m=THD_regression_alloc(N,p,Q,&cfg,err,sizeof(err));CHECK(m,err);
      CHECK(THD_regression_fit(m,x,y,N,p,Q,0,err,sizeof(err)),err);
      CHECK(THD_regression_coefficients(m,coef,bias,err,sizeof(err)),err);
      dg=THD_regression_diagnostics(m);
      for(j=0;j<P;j++)CHECK(fabs(coef[j*Q]/scale-(j<d?b[j]/scale:0))<3e-6,"default solver tolerance matches scale-adjusted dense optimum");
      CHECK(fabs(bias[0]/scale-(method==THD_REG_SVR?b[P]/scale:0))<3e-6,"scale-adjusted intercept matches oracle");
      if(method==THD_REG_ELASTIC_NET)CHECK(coef[0]>0 && coef[Q]>0 && coef[2*Q]==0,"small targets preserve known elastic-net support");
      for(o=0;o<Q;o++){
         double initial=0;
         if(method==THD_REG_SVR){for(i=0;i<N;i++)initial=fmax(initial,fabs(y[i*Q+o]));}
         else for(j=0;j<p;j++){
            double covariance=0;for(i=0;i<N;i++)covariance+=x[i*p+j]*y[i*Q+o]/N;
            initial=fmax(initial,fabs(covariance));
         }
         CHECK(dg[o].residual<=cfg.tolerance*(initial>0?fmin(1,initial):1),"raw residual meets response-scaled threshold");
      }
      CHECK(bias[1]==0,"zero target intercept remains exact");
      for(j=0;j<p;j++)CHECK(coef[j*Q+1]==0,"zero target coefficients remain exact");
      THD_regression_free(m);
   }
   return 0;
}

static int svr_primal_contract(void)
{
   enum { N=100, P=8, Q=2, D=P+1, WIDE=2*N+1 };
   float x[N*P],y[N*Q],wide[N*WIDE],prediction[N*Q];
   double a[D*D],b[D*Q],coef[P*Q],bias[Q],saved[P*Q];
   double parameter[]={1,0};
   THD_regression_config cfg={THD_REG_SVR,1,0,0,10000,1e-8,parameter,NULL,NULL};
   THD_regression *m=NULL,*dual=NULL;THD_regression_state state;
   const THD_regression_diagnostic *dg;
   int i,j,k,o;
   char err[512];
   for(i=0;i<N;i++){
      for(j=0;j<P-1;j++)x[i*P+j]=(float)(3+sin((i+1)*(j+1)*1.234)+.4*cos(i*.71));
      x[i*P+P-1]=x[i*P];
      y[i*Q]=(float)(2+cos(i*.9)+.7*x[i*P+2]);y[i*Q+1]=2;
   }
   m=THD_regression_alloc(N,WIDE,Q,&cfg,err,sizeof(err));CHECK(m,err);
   CHECK(THD_regression_fit(m,x,y,N,P,Q,0,err,sizeof(err)),err);
   CHECK(THD_regression_coefficients(m,coef,bias,err,sizeof(err)),err);
   memset(a,0,sizeof(a));memset(b,0,sizeof(b));
   for(j=0;j<D;j++)a[j*D+j]=1;
   for(i=0;i<N;i++)for(j=0;j<D;j++){
      double z=j==P?1:x[i*P+j];
      for(k=0;k<=j;k++)a[j*D+k]+=2*z*(k==P?1:x[i*P+k]);
      for(o=0;o<Q;o++)b[j*Q+o]+=2*z*y[i*Q+o];
   }
   CHECK(THD_regression_spd_solve(a,b,D,Q),"SVR reference system is SPD");
   for(j=0;j<P*Q;j++)CHECK(fabs(coef[j]-b[j])<1e-7,"offset/rank-deficient SVR coefficients match quadratic optimum");
   for(o=0;o<Q;o++)CHECK(fabs(bias[o]-b[P*Q+o])<1e-7,"SVR retains penalized intercept and response stride");
   dg=THD_regression_diagnostics(m);CHECK(dg,"primal SVR diagnostics available");
   for(o=0;o<Q;o++){
      double objective=.5*bias[o]*bias[o];
      for(j=0;j<P;j++)objective+=.5*coef[j*Q+o]*coef[j*Q+o];
      for(i=0;i<N;i++){
         double r=y[i*Q+o]-bias[o];
         for(j=0;j<P;j++)r-=x[i*P+j]*coef[j*Q+o];
         objective+=r*r;
      }
      CHECK(dg[o].residual<=cfg.tolerance && dg[o].iterations<100,
            "tall SVR certifies unchanged absolute dual tolerance promptly");
      CHECK(fabs(dg[o].objective-objective)<1e-10,"SVR diagnostic objective describes published weights");
   }
   memcpy(saved,coef,sizeof(saved));
   CHECK(THD_regression_fit(m,x,y,N,P,Q,0,err,sizeof(err)),err);
   CHECK(THD_regression_coefficients(m,coef,bias,err,sizeof(err)),err);
   CHECK(!memcmp(saved,coef,sizeof(saved)),"repeated primal SVR resets all fit scratch");
   /* 2026.12.11: Padding with zero features leaves the quadratic optimum
      unchanged while exercising the near-square SVR route. */
   memset(wide,0,sizeof(wide));
   for(i=0;i<N;i++)memcpy(wide+i*(N+3),x+i*P,P*sizeof(float));
   CHECK(THD_regression_fit(m,wide,y,N,N+3,Q,0,err,sizeof(err)),err);
   CHECK(THD_regression_get_state(m,&state,err,sizeof(err)),err);
   for(j=0;j<P*Q;j++)CHECK(fabs(saved[j]-state.coef[j])<1e-7,"near-square SVR matches the dense reference");
   CHECK(THD_regression_diagnostics(m)[0].iterations<100,"near-square SVR converges promptly");
   memset(wide,0,sizeof(wide));
   for(i=0;i<N;i++)memcpy(wide+i*WIDE,x+i*P,P*sizeof(float));
   CHECK(THD_regression_fit(m,wide,y,N,WIDE,Q,0,err,sizeof(err)),err);
   CHECK(THD_regression_get_state(m,&state,err,sizeof(err)),err);
   dg=THD_regression_diagnostics(m);
   CHECK(dg[0].iterations>256 && dg[0].iterations<=320,"wide SVR charges dual and Newton steps to one budget");
   for(j=0;j<P*Q;j++)CHECK(fabs(saved[j]-state.coef[j])<1e-7,"wide SVR preserves both response fits");
   THD_regression_free(m);m=NULL;

   cfg.max_iterations=1;cfg.tolerance=1e-12;
   m=THD_regression_alloc(N,P,Q,&cfg,err,sizeof(err));CHECK(m,err);
   CHECK(!THD_regression_fit(m,x,y,N,P,Q,0,err,sizeof(err)) && strstr(err,"did not converge"),
         "primal SVR respects iteration cap without publishing unfinished fits");
   CHECK(!THD_regression_predict(m,x,N,prediction,err,sizeof(err)) && !THD_regression_diagnostics(m),
         "failed primal SVR has no predictions or diagnostics");
   THD_regression_free(m);m=NULL;

   cfg.max_iterations=10000;cfg.tolerance=1e-10;parameter[0]=.001;parameter[1]=.1;
   m=THD_regression_alloc(N,N,Q,&cfg,err,sizeof(err));
   dual=THD_regression_alloc(N,WIDE,Q,&cfg,err,sizeof(err));CHECK(m && dual,err);
   memset(wide,0,sizeof(wide));
   for(i=0;i<N;i++)for(j=0;j<P;j++)wide[i*WIDE+j]=x[i*P+j];
   CHECK(THD_regression_fit(m,x,y,N,P,Q,0,err,sizeof(err)),err);
   CHECK(THD_regression_fit(dual,wide,y,N,WIDE,Q,0,err,sizeof(err)),err);
   CHECK(THD_regression_coefficients(m,coef,bias,err,sizeof(err)),err);
   CHECK(THD_regression_get_state(dual,&state,err,sizeof(err)),err);
   for(j=0;j<P*Q;j++)CHECK(fabs(coef[j]-state.coef[j])<1e-8,"primal/dual SVR agree with a nonzero epsilon tube");
   CHECK(THD_regression_predict(m,x,N,prediction,err,sizeof(err)),err);
   {float reference[N*Q];
    CHECK(THD_regression_predict(dual,wide,N,reference,err,sizeof(err)),err);
    for(i=0;i<N*Q;i++)CHECK(fabs(prediction[i]-reference[i])<1e-6,"primal/dual SVR predictions agree");}
   THD_regression_free(m);THD_regression_free(dual);m=dual=NULL;

   /* +/-1 residuals lie inside the epsilon tube; only +/-2 are active.
      Ten copies each give w=140/161 at C=1, epsilon=.25; symmetry gives b=0. */
   parameter[0]=1;parameter[1]=.25;
   m=THD_regression_alloc(40,1,1,&cfg,err,sizeof(err));CHECK(m,err);
   for(i=0;i<40;i++)x[i]=y[i]=(float)(i%4<2?i%4-2:i%4-1);
   CHECK(THD_regression_fit(m,x,y,40,1,1,0,err,sizeof(err)),err);
   CHECK(THD_regression_coefficients(m,coef,bias,err,sizeof(err)),err);
   CHECK(fabs(coef[0]-140.0/161)<1e-9 && fabs(bias[0])<1e-9,"SVR crosses tube edges to analytic active-set solution");
   for(i=0;i<40;i++)y[i]=.25f;
   CHECK(THD_regression_fit(m,x,y,40,1,1,0,err,sizeof(err)),err);
   CHECK(THD_regression_coefficients(m,coef,bias,err,sizeof(err)),err);
   CHECK(coef[0]==0 && bias[0]==0,"response on epsilon boundary has exact zero solution");
   x[0]=NAN;
   CHECK(!THD_regression_fit(m,x,y,40,1,1,0,err,sizeof(err)),"primal route still rejects nonfinite inputs");
   THD_regression_free(m);
   return 0;
}

/* 2026-12-08: Duplicate predictors have equal analytic ridge slopes even when
   a positive Cholesky pivot hides severe coefficient error at tiny lambda. */
static int ridge_conditioning_contract(void)
{
   char err[256];float x[64],y[16];double b[16],intercept[2];
   double scales[]={0x1p-30,1,0x1p30};int shape,h,form,i,j,o;
   THD_ridge_workspace *w=THD_ridge_alloc(8,8,2,err,sizeof(err));
   CHECK(w,err);
   for(shape=0;shape<2;shape++)for(h=0;h<3;h++){
      int n=shape?4:8,p=shape?8:4;double scale=scales[h],ss=0;
      double penalties[]={1e-12*scale*scale,.5*scale*scale};
      for(i=0;i<n;i++){
         double u=i-(n-1)*.5;ss+=u*u;
         for(j=0;j<p;j++)x[i*p+j]=(float)(scale*(u+4));
         y[i*2]=(float)(2+3*u);y[i*2+1]=(float)(5-2*u);
      }
      for(form=THD_RIDGE_AUTO;form<=THD_RIDGE_DUAL;form++){
         CHECK(THD_ridge_fit_response_lambda(w,x,y,n,p,2,penalties,form,err,sizeof(err)),err);
         CHECK(THD_ridge_coefficients(w,b,intercept,err,sizeof(err)),err);
         for(j=0;j<p;j++)for(o=0;o<2;o++){
            double expected=(o?-2:3)*ss/(p*ss+(o?.5:1e-12));
            CHECK(fabs(b[j*2+o]*scale-expected)<1e-11,"tiny ridge equal duplicate slopes, shapes, forms and units");
         }
         CHECK(THD_ridge_fit(w,x,y,n,p,2,penalties[0],form,err,sizeof(err)),err);
         CHECK(THD_ridge_coefficients(w,b,intercept,err,sizeof(err)),err);
         CHECK(fabs(intercept[0]-(2-4*p*b[0]*scale))<1e-10,"SVD ridge retains training-centered intercept");
      }
   }
   /* 2026-12-08: Resolve a small, nonzero singular direction without replacing
      the requested penalty. Orthogonal +/-1 contrasts give a closed form. */
   for(i=0;i<8;i++){
      double u=i%2?1:-1,v=i%4<2?1:-1;
      x[i*2]=(float)(u+0x1p-16*v);x[i*2+1]=(float)(u-0x1p-16*v);
      y[i]=(float)(3*u+v);
   }
   CHECK(THD_ridge_fit(w,x,y,8,2,1,1e-12,THD_RIDGE_AUTO,err,sizeof(err)),err);
   CHECK(THD_ridge_coefficients(w,b,intercept,err,sizeof(err)),err);
   for(j=0;j<2;j++){
      double expected=24/(16+1e-12)+(j?-1:1)*8*0x1p-16/(16*0x1p-32+1e-12);
      CHECK(fabs(b[j]-expected)<1e-8*fabs(expected),"ridge resolves near-collinear direction at requested lambda");
   }
   /* 2026.12.11: Refit Y on cached factors, then change X in the same
      buffer. Only the slope of the sign-reversed predictor should flip. */
   {
      double first[2]={b[0],b[1]};
      for(i=0;i<8;i++)y[i]=2*y[i]+3;
      CHECK(THD_ridge_fit(w,x,y,8,2,1,1e-12,THD_RIDGE_AUTO,err,sizeof(err)),err);
      CHECK(THD_ridge_coefficients(w,b,intercept,err,sizeof(err)),err);
      for(j=0;j<2;j++)CHECK(fabs(b[j]-2*first[j])<1e-7,"cached ridge factors use the new response");
      CHECK(CLOSE(intercept[0],3),"cached ridge fit refreshes the intercept");
      for(i=0;i<8;i++)x[i*2]=-x[i*2];
      CHECK(THD_ridge_fit(w,x,y,8,2,1,1e-12,THD_RIDGE_AUTO,err,sizeof(err)),err);
      CHECK(THD_ridge_coefficients(w,b,intercept,err,sizeof(err)),err);
      CHECK(fabs(b[0]+2*first[0])<1e-7 && fabs(b[1]-2*first[1])<1e-7,
            "refilled predictor buffer invalidates cached singular vectors");
   }
   x[0]=NAN;
   CHECK(!THD_ridge_fit(w,x,y,8,2,1,1e-12,THD_RIDGE_AUTO,err,sizeof(err)),"bad SVD refit rejected");
   CHECK(!THD_ridge_coefficients(w,b,intercept,err,sizeof(err)),"bad SVD refit invalidates state");
   THD_ridge_free(w);return 0;
}

/* 2026-12-08: A wide small-alpha fit must respect its total sweep cap, certify
   all KKT conditions, and reproduce its answer after another candidate fits. */
static int elastic_small_alpha_contract(void)
{
   enum {N=40,P=500};float x[N*P],y[N],prediction[N];
   double b[P],saved[P],intercept[1],means[P],ym=0,scale=0,kkt=0;
   double parameter[]={.003,.1,.1,.5};uint32_t seed=2;
   THD_regression_config cfg={THD_REG_ELASTIC_NET,2,0,0,10000,1e-7,parameter,NULL,NULL};
   THD_regression *m;char err[256];int i,j,k;
   for(i=0;i<N;i++){
      double target=0;
      for(j=0;j<P;j++){
         double value=0;
         for(k=0;k<12;k++){seed=1664525u*seed+1013904223u;value+=(seed>>8)*0x1p-24;}
         x[i*P+j]=(float)(value-6);
         if(j<5)target+=x[i*P+j];
      }
      seed=1664525u*seed+1013904223u;
      y[i]=(float)(target+(seed>>8)*0x1p-23-1);ym+=y[i]/(double)N;
   }
   m=THD_regression_alloc(N,P,1,&cfg,err,sizeof(err));CHECK(m,err);
   CHECK(THD_regression_fit(m,x,y,N,P,1,0,err,sizeof(err)),err);
   CHECK(THD_regression_diagnostics(m)[0].warm_sweeps>0 && THD_regression_diagnostics(m)[0].warm_sweeps<=1000,
         "EN continuation leaves 90 percent of the budget for the target");
   CHECK(THD_regression_diagnostics(m)[0].iterations<=10000,"EN path shares the total sweep cap");
   CHECK(THD_regression_coefficients(m,b,intercept,err,sizeof(err)),err);
   for(j=0;j<P;j++){
      double covariance=0;means[j]=0;
      for(i=0;i<N;i++)means[j]+=x[i*P+j]/(double)N;
      for(i=0;i<N;i++)covariance+=(x[i*P+j]-means[j])*(y[i]-ym)/N;
      scale=fmax(scale,fabs(covariance));
   }
   for(j=0;j<P;j++){
      double gradient=.003*.9*b[j];
      for(i=0;i<N;i++){
         double residual=y[i]-ym;
         for(k=0;k<P;k++)residual-=(x[i*P+k]-means[k])*b[k];
         gradient-=(x[i*P+j]-means[j])*residual/N;
      }
      kkt=fmax(kkt,b[j]?fabs(gradient+copysign(.0003,b[j])):fmax(0,fabs(gradient)-.0003));
   }
   CHECK(kkt<=1e-7*fmin(1,scale)*1.00001,"requested-alpha all-feature KKT independently recomputed");
   memcpy(saved,b,sizeof(b));
   CHECK(THD_regression_fit(m,x,y,N,P,1,1,err,sizeof(err)),err);
   CHECK(THD_regression_fit(m,x,y,N,P,1,0,err,sizeof(err)),err);
   CHECK(THD_regression_coefficients(m,b,intercept,err,sizeof(err)),err);
   CHECK(!memcmp(saved,b,sizeof(b)),"EN path does not inherit another candidate's state");
   THD_regression_free(m);cfg.max_iterations=1;
   m=THD_regression_alloc(N,P,1,&cfg,err,sizeof(err));CHECK(m,err);
   CHECK(!THD_regression_fit(m,x,y,N,P,1,0,err,sizeof(err)),"unfinished EN path rejects fit");
   CHECK(!THD_regression_predict(m,x,N,prediction,err,sizeof(err)),"unfinished path cannot publish predictions");
   THD_regression_free(m);
   /* One predictor needs exactly one sweep at the requested penalty. */
   float simple_x[]={-1,1},simple_y[]={-2,2};
   m=THD_regression_alloc(2,1,1,&cfg,err,sizeof(err));CHECK(m,err);
   CHECK(THD_regression_fit(m,simple_x,simple_y,2,1,1,0,err,sizeof(err)),err);
   CHECK(THD_regression_diagnostics(m)[0].warm_sweeps==0,"one-sweep fit skips continuation");
   THD_regression_free(m);return 0;
}

int main(void)
{
   char err[256];int failed=0,method;THD_regression_state s;
   THD_ridge_workspace *w=THD_ridge_alloc(3,3,2,err,sizeof(err));
   CHECK(w,err);
   failed+=ridge_contract(w);THD_ridge_free(w);
   CHECK(!THD_ridge_get_state(NULL,&s,err,sizeof(err)) && !s.coef,"NULL ridge rejected");
   CHECK(!THD_regression_get_state(NULL,&s,err,sizeof(err)) && !s.coef,"NULL regression rejected");
   for(method=THD_REG_ELASTIC_NET;method<=THD_REG_SVR;method++){
      double parameter[]={method==THD_REG_ELASTIC_NET?2.0/3:1,method==THD_REG_SVR?.2:0};
      double penalty[]={2};int group[]={0};
      THD_regression_config cfg={method,1,1,1,100000,1e-11,parameter,group,penalty};
      THD_regression *m=THD_regression_alloc(3,1,2,&cfg,err,sizeof(err));
      CHECK(m,err);
      /* Allocated models must not borrow the caller's configuration arrays. */
      parameter[0]=NAN;penalty[0]=NAN;group[0]=-1;
      failed+=regression_contract(m,method);THD_regression_free(m);
   }
   failed+=spd_contract();
   failed+=prepared_elastic_contract();
   failed+=prepared_banded_contract();
   failed+=svr_primal_contract();
   failed+=target_unit_tolerance_contract();
   failed+=ridge_conditioning_contract();
   failed+=elastic_small_alpha_contract();
   if(failed)return 1;
   puts("PASS standalone regression state, ownership, precision, units, and failure contracts");
   return 0;
}

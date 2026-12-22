#include "thd_rsa.h"

#include <math.h>
#include <float.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

static int closef( float aa, float bb )
{
   return fabsf(aa-bb)<1.0e-5f ;
}

static int condition_rdm_test( void )
{
   float raw[6]={1,10, 3,14, 5,16} ;
   float centered[6],want[6]={-2,-10.0f/3.0f, 0,2.0f/3.0f, 2,8.0f/3.0f} ;
   float euclid[6] ; THD_simmat *sm=NULL ; char err[256] ; int ii,fail=0 ;

   memcpy(centered,raw,sizeof(raw)) ;
   if( !THD_rsa_center_condition_patterns(3,2,centered,err,sizeof(err)) ){
     fprintf(stderr,"FAIL condition centering: %s\n",err) ; return 1 ;
   }
   for( ii=0 ; ii<6 ; ii++ ) if( !closef(centered[ii],want[ii]) ){
     fprintf(stderr,"FAIL centered pattern %d: got %.9g, wanted %.9g\n",
             ii,centered[ii],want[ii]) ; fail=1 ;
   }

   memcpy(euclid,raw,sizeof(raw)) ;
   sm=THD_rsa_condition_rdm(3,2,euclid,SIM_EUCLID,1,err,sizeof(err)) ;
   if( sm==NULL ){
     fprintf(stderr,"FAIL Euclidean condition RDM: %s\n",err) ; fail=1 ;
   } else {
     if( memcmp(euclid,raw,sizeof(raw))!=0 ){
       fprintf(stderr,"FAIL Euclidean condition centering was not an exact no-op\n") ; fail=1 ;
     }
     if( !sm->is_dist || !closef(sm->mat[1],sqrtf(20.0f)) ||
         !closef(sm->mat[2],sqrtf(52.0f)) ){
       fprintf(stderr,"FAIL Euclidean condition RDM values\n") ; fail=1 ;
     }
     THD_simmat_free(sm) ;
   }
   return fail ;
}

static THD_simmat * triangle_matrix( const float tri[3], int is_dist )
{
   THD_simmat *sm=THD_simmat_new(3) ;
   if( sm==NULL ) return NULL ;
   THD_tri_to_simmat(3,(float *)tri,sm) ; sm->is_dist=is_dist ; return sm ;
}

static int second_order_test( void )
{
   const float s0[3]={1.0f,0.5f,0.0f} ;
   const float s1[3]={1.0f,0.0f,-1.0f} ;
   const float s2[3]={0.5f,0.5f,0.5f} ;
   const float *src[3]={s0,s1,s2} ;
   float all[9],tri[3],meanwant[3] ;
   THD_simmat *inner[3]={NULL,NULL,NULL},*outer=NULL,*outer_sim=NULL,*mean=NULL ;
   THD_rsa_rdm_workspace *ws=NULL ; char err[256]={0} ; int ss,aa,fail=0 ;

   ws=THD_rsa_rdm_workspace_new(4,5) ;
   if( ws==NULL || !THD_rsa_rdm_workspace_reset(ws,3,3,err,sizeof(err)) ){
     fprintf(stderr,"FAIL RSA RDM workspace: %s\n",err) ; fail=1 ; goto done ;
   }
   for( ss=0 ; ss<3 ; ss++ ){
     inner[ss]=triangle_matrix(src[ss],0) ;
     if( inner[ss]==NULL ||
         !THD_rsa_simmat_to_triangle(inner[ss],tri,1,err,sizeof(err)) ||
         !THD_rsa_rdm_workspace_store(ws,ss,inner[ss],1,err,sizeof(err)) ){
       fprintf(stderr,"FAIL storing subject RDM %d: %s\n",ss+1,err) ; fail=1 ; goto done ;
     }
     for( aa=0 ; aa<3 ; aa++ ){
       float want=1.0f-src[ss][aa] ;
       if( !closef(tri[aa],want) ){
         fprintf(stderr,"FAIL canonical distance subject %d entry %d\n",ss+1,aa+1) ;
         fail=1 ;
       }
       all[ss*3+aa]=src[ss][aa] ;
     }
   }
   outer=THD_rsa_second_order_rdm(ws,SIM_EUCLID,err,sizeof(err)) ;
   if( outer==NULL ){
     fprintf(stderr,"FAIL second-order RDM: %s\n",err) ; fail=1 ;
   } else if( !closef(outer->mat[1],sqrtf(1.25f)) ||
              !closef(outer->mat[2],sqrtf(0.5f)) ||
              !closef(outer->mat[5],sqrtf(2.75f)) ){
     fprintf(stderr,"FAIL second-order Euclidean geometry: %.9g %.9g %.9g\n",
             outer->mat[1],outer->mat[2],outer->mat[5]) ; fail=1 ;
   }

   if( !THD_rsa_rdm_workspace_reset(ws,3,3,err,sizeof(err)) ){
     fprintf(stderr,"FAIL resetting RSA RDM workspace: %s\n",err) ; fail=1 ;
   } else {
     for( ss=0 ; ss<3 ; ss++ )
       if( !THD_rsa_rdm_workspace_store(ws,ss,inner[ss],0,err,sizeof(err)) ){
         fprintf(stderr,"FAIL storing similarity RDM %d: %s\n",ss+1,err) ; fail=1 ;
       }
     outer_sim=THD_rsa_second_order_rdm(ws,SIM_EUCLID,err,sizeof(err)) ;
     if( outer_sim==NULL || !closef(outer_sim->mat[1],sqrtf(1.25f)) ||
         !closef(outer_sim->mat[2],sqrtf(0.5f)) ||
         !closef(outer_sim->mat[5],sqrtf(2.75f)) ){
       fprintf(stderr,"FAIL reusable similarity-to-distance scratch conversion\n") ; fail=1 ;
     }
   }

   for( aa=0 ; aa<3 ; aa++ )
     meanwant[aa]=(s0[aa]+s1[aa]+s2[aa])/3.0f ;
   mean=THD_rsa_mean_subject_rdms(3,3,all,0,err,sizeof(err)) ;
   if( mean==NULL ){
     fprintf(stderr,"FAIL mean subject RDM: %s\n",err) ; fail=1 ;
   } else {
     THD_simmat_to_tri(mean,tri) ;
     if( mean->is_dist ){
       fprintf(stderr,"FAIL mean subject RDM changed similarity sense\n") ; fail=1 ;
     }
     for( aa=0 ; aa<3 ; aa++ ) if( !closef(tri[aa],meanwant[aa]) ){
       fprintf(stderr,"FAIL mean subject RDM entry %d\n",aa+1) ; fail=1 ;
     }
   }

done:
   for( ss=0 ; ss<3 ; ss++ ) THD_simmat_free(inner[ss]) ;
   THD_simmat_free(outer) ; THD_simmat_free(outer_sim) ; THD_simmat_free(mean) ;
   THD_rsa_rdm_workspace_free(ws) ; return fail ;
}

static int masked_rdm_test( void )
{
   char in[]="/tmp/afni_masked_rdm_in_XXXXXX",out[]="/tmp/afni_masked_rdm_out_XXXXXX" ;
   int fd1=mkstemp(in),fd2=mkstemp(out),fail=0 ; FILE *fp ;
   THD_simmat *sm=NULL,*back=NULL ; THD_rdm_ws *ws=NULL ;
   float neural[6]={0.0f,1.0f,9.0f,1.0f,9.0f,9.0f},r ; int perm[4]={1,2,3,0} ;
   if( fd1<0 || fd2<0 ){ fprintf(stderr,"FAIL masked RDM temp files\n") ; return 1 ; }
   close(fd1) ; close(fd2) ;
   unlink(out) ;  /* The writer refuses existing files unless overwrite is set. */
   fp=fopen(in,"w") ;
   fprintf(fp,"0 0 1 .\n0 0 1 .\n1 1 0 .\n. . . 0\n") ; fclose(fp) ;
   sm=THD_simmat_read_1D(in,4) ;
   if( sm==NULL || !THD_simmat_has_missing(sm) || THD_simmat_nvalid(sm)!=3 ){
     fprintf(stderr,"FAIL reading dot-masked RDM\n") ; fail=1 ; goto done ;
   }
   ws=THD_rdm_ws_new(4,1) ; r=THD_simmat_corr_triangle(neural,sm,NULL,CMP_PEARSON,ws) ;
   if( !closef(r,1.0f) ){
     fprintf(stderr,"FAIL masked RDM finite-pair correlation: %.9g\n",r) ; fail=1 ;
   }
   r=THD_simmat_corr_triangle(neural,sm,perm,CMP_PEARSON,ws) ;
   if( !closef(r,-0.5f) ){
     fprintf(stderr,"FAIL masked RDM row/column relabeling: %.9g\n",r) ; fail=1 ;
   }
   if( !THD_simmat_write_1D(out,sm) ){
     fprintf(stderr,"FAIL writing dot-masked RDM\n") ; fail=1 ; goto done ;
   }
   back=THD_simmat_read_1D(out,4) ;
   if( back==NULL || THD_simmat_nvalid(back)!=3 || !isnan(back->mat[3]) ||
       !isnan(back->mat[12]) ){
     fprintf(stderr,"FAIL dot-masked RDM round trip\n") ; fail=1 ;
   }
done:
   THD_simmat_free(sm) ; THD_simmat_free(back) ; THD_rdm_ws_free(ws) ;
   unlink(in) ; unlink(out) ; return fail ;
}

static int noise_failure_test( void )
{
   float valid[4]={1,2,-1,-2}, zero[4]={0,0,0,0};
   float nanres[4]={1,NAN,-1,-2}, infres[4]={1,INFINITY,-1,-2};
   float tiny[4]={1.e-43f,2.e-43f,-1.e-43f,-2.e-43f};
   float w[2],W[4],alpha ; int rank,ii,fail=0 ;
   float *bad[4]={zero,nanres,infres,tiny};
   int want[4]={THD_NOISE_ZERO_VARIANCE,THD_NOISE_NONFINITE,
                THD_NOISE_NONFINITE,THD_NOISE_NONFINITE};

   /* A positive, rank-one covariance is valid. Zero covariance is not.
      Prime the same output buffers before each failure to exercise reuse. */
   for( ii=0 ; ii<4 ; ii++ ){
     if( THD_noise_wdiag(2,2,valid,w)!=THD_NOISE_OK ||
         THD_noise_whalf(2,2,valid,W,&alpha,&rank)!=THD_NOISE_OK ||
         !isfinite(W[0]) || !closef(w[0],0.5f) || !closef(w[1],0.5f) ){
       fprintf(stderr,"FAIL positive rank-deficient residual covariance\n"); fail=1;
     }
     if( THD_noise_wdiag(2,2,bad[ii],w)!=want[ii] ||
         THD_noise_whalf(2,2,bad[ii],W,&alpha,&rank)!=want[ii] ){
       fprintf(stderr,"FAIL noise normalization failure status, case %d\n",ii); fail=1;
     }
   }
   if( THD_noise_wdiag(2,0,valid,w)!=THD_NOISE_BAD_INPUT ||
       THD_noise_whalf(2,0,valid,W,NULL,NULL)!=THD_NOISE_BAD_INPUT ){
     fprintf(stderr,"FAIL empty residual matrix status\n"); fail=1;
   }
   return fail ;
}

/* With one nonzero spatial feature, every nonconstant pattern is collinear.
   Pearson entries must be exact +/-1 ties before the rank comparison. Vary
   feature count and location to exercise different accumulation orders. */
static int pearson_tie_precision_test( void )
{
   const float amp[15]={-1.01f,-.78f,-.57f,-.37f,-.21f,-.11f,-.03f,0,
                        .03f,.11f,.21f,.37f,.57f,.78f,1.01f} ;
   const int sizes[3]={37,63,72} ;
   float patterns[15*72],tri[105],model[105],sc1[105],sc2[105] ;
   float expected[105],r,want ; double dot=0.0 ;
   int nn,loc,nf,pos,i,j,k,neg=0,zero=0,positive=0,fail=0 ;
   char err[256] ; THD_simmat *sm ;

   for( k=0,i=0 ; i<15 ; i++ ) for( j=i+1 ; j<15 ; j++,k++ ){
     expected[k]=(float)(((amp[i]>0)-(amp[i]<0))*((amp[j]>0)-(amp[j]<0))) ;
     model[k]=(i/5==j/5) ? 1.0f : 0.0f ;
     if( expected[k]<0 ) neg++ ;
     else if( expected[k]>0 ) positive++ ; else zero++ ;
   }
   /* Analytic average ranks: 75 between-run and 30 within-run model pairs.
      Neural ranks follow the counts of negative, zero, and positive pairs. */
   for( k=0 ; k<105 ; k++ ){
     double nr=(expected[k]<0) ? (neg+1)/2.0
              : (expected[k]==0) ? neg+(zero+1)/2.0
              : neg+zero+(positive+1)/2.0 ;
     double mr=model[k] ? 90.5 : 38.0 ;
     dot+=(nr-53.0)*(mr-53.0) ;
   }
   want=(float)(12.0*dot/(105.0*(105.0*105.0-1.0))) ;
   for( nn=0 ; nn<3 ; nn++ ) for( loc=0 ; loc<3 ; loc++ ){
     nf=sizes[nn] ; pos=(loc==0) ? 0 : (loc==1) ? nf/2 : nf-1 ;
     memset(patterns,0,sizeof(patterns)) ;
     for( i=0 ; i<15 ; i++ ) patterns[i*nf+pos]=amp[i] ;
     sm=THD_rsa_condition_rdm(15,nf,patterns,SIM_PEARSON,1,err,sizeof(err)) ;
     if( sm==NULL ){
       fprintf(stderr,"FAIL sparse Pearson RDM: %s\n",err) ; return 1 ;
     }
     THD_simmat_to_tri(sm,tri) ;
     for( k=0 ; k<105 ; k++ ) if( tri[k]!=expected[k] ){
       fprintf(stderr,"FAIL exact Pearson tie nfeat=%d pos=%d pair=%d: %.9g != %.9g\n",
               nf,pos,k,tri[k],expected[k]) ; fail=1 ; break ;
     }
     r=THD_tri_corr(105,tri,model,CMP_RHOA,sc1,sc2) ;
     if( r!=want ){
       fprintf(stderr,"FAIL sparse Pearson rho-a nfeat=%d pos=%d: %.9g != %.9g\n",
               nf,pos,r,want) ; fail=1 ;
     }
     THD_simmat_free(sm) ;
   }
   return fail ;
}

/* Alternating series remain exactly collinear after every circular shift.
   Include nonzero means and a constant series; an unused lag stays untouched. */
static int pearson_lag_precision_test( void )
{
   const float amp[7]={-1.01f,-.78f,-.57f,.37f,.21f,.11f,0.0f} ;
   float F[7*64],prep[7*64],norm[7],table[21*64] ;
   unsigned char need[21*64] ;
   THD_simmat *sm ; int variant,i,j,t,k,fail=0 ;
   for( variant=0 ; variant<2 ; variant++ ){
     for( i=0 ; i<7 ; i++ ) for( t=0 ; t<64 ; t++ )
       F[i*64+t]=(variant ? (float)(i+1)*10.0f : 0.0f)
                 + ((t%2) ? -amp[i] : amp[i]) ;
     for( k=0 ; k<21*64 ; k++ ){ table[k]=99.0f ; need[k]=(k%64!=17) ; }
     sm=THD_simmat_from_features(7,64,F,SIM_PEARSON) ;
     if( sm==NULL || THD_simmat_lag_table(7,64,F,SIM_PEARSON,need,table,prep,norm) ){
       THD_simmat_free(sm) ; fprintf(stderr,"FAIL Pearson lag construction\n") ; return 1 ;
     }
     for( k=0,i=0 ; i<7 ; i++ ) for( j=i+1 ; j<7 ; j++,k++ ){
       float sign=(float)(((amp[i]>0)-(amp[i]<0))*((amp[j]>0)-(amp[j]<0))) ;
       for( t=0 ; t<64 ; t++ ){
         float want=(t==17) ? 99.0f : ((t%2) ? -sign : sign) ;
         if( table[k*64+t]!=want ){
           fprintf(stderr,"FAIL Pearson lag tie offset=%d pair=%d lag=%d: %.9g != %.9g\n",
                   variant,k,t,table[k*64+t],want) ; fail=1 ; break ;
         }
       }
       if( table[k*64]!=sm->mat[i*7+j] ){
         fprintf(stderr,"FAIL Pearson lag zero differs from observed matrix\n") ; fail=1 ;
       }
     }
     THD_simmat_free(sm) ;
   }
   return fail ;
}

static int participant_outcome_test( void )
{
   float tri[9]={-1,0,1, -1,1,0, 1,0,-1},sc1[3],sc2[3];
   float bad[3]={1,1,1},p[6]={1,1, 1,2, 2,3};
   float centered_bad[6]={1,2, 1,2, 1,2};
   float zero[6]={0,0, 1,2, 2,3};
   THD_simmat *sm; int fail=0;
   float endpoint=atanhf(0.999999f);
   /* Pair correlations are +.5, -1, -.5: only the clipped -1 remains
      after summing the Fisher transforms. */
   if(!closef(THD_rsa_fisher_corr(3,tri,tri,CMP_PEARSON,sc1,sc2),endpoint) ||
      !closef(THD_rsa_fisher_corr(3,tri,tri+6,CMP_PEARSON,sc1,sc2),-endpoint) ||
      !closef(THD_rsa_repeat_stability(3,3,tri,CMP_PEARSON,sc1,sc2),-endpoint/3)) fail=1;
   if(!closef(THD_rsa_repeat_stability(3,3,tri,CMP_SPEARMAN,sc1,sc2),-endpoint/3)) fail=1;
   if(!isnan(THD_rsa_fisher_corr(3,tri,bad,CMP_PEARSON,sc1,sc2)) ||
      !isnan(THD_rsa_repeat_stability(1,3,tri,CMP_PEARSON,sc1,sc2))) fail=1;
   tri[8]=NAN;
   if(!isnan(THD_rsa_repeat_stability(3,3,tri,CMP_PEARSON,sc1,sc2))) fail=1;
   /* Strictness is opt-in: ordinary construction still permits a constant
      Pearson pattern, whereas participant outcomes must be undefined. */
   sm=THD_rsa_condition_rdm(3,2,p,SIM_PEARSON,0,NULL,0);
   if(!sm) fail=1;
   THD_simmat_free(sm);
   sm=THD_rsa_condition_rdm_checked(3,2,p,SIM_PEARSON,0);
   if(sm) fail=1;
   THD_simmat_free(sm);
   sm=THD_rsa_condition_rdm_checked(3,2,p,SIM_EUCLID,1);
   if(!sm) fail=1;
   THD_simmat_free(sm);
   sm=THD_rsa_condition_rdm_checked(3,2,zero,SIM_COSINE,0);
   if(sm) fail=1;
   THD_simmat_free(sm);
   sm=THD_rsa_condition_rdm_checked(3,2,centered_bad,SIM_PEARSON,1);
   if(sm) fail=1;
   THD_simmat_free(sm);
   p[0]=INFINITY;
   sm=THD_rsa_condition_rdm_checked(3,2,p,SIM_EUCLID,0);
   if(sm) fail=1;
   THD_simmat_free(sm);
   if(fail) fprintf(stderr,"FAIL participant outcome geometry/validity\n");
   return fail;
}

/* Direct library contracts: folds exclude held data, resampling preserves
   multiplicity without artificial diagonals, and paired nulls stay centered. */
static int fitted_workflow_test(void)
{
   int fold[6]={0,0,0,1,1,1},comp=0,s,i,j,k,fail=0;
   float triangles[45],z[6],weights[1],base[6],r;
   unsigned char valid[6];
   THD_simmat *model=THD_simmat_new(6),*models[1]={model};
   THD_rsa_fitmodel fit={1,&comp,0.1f};
   THD_rsa_condfold folds={6,2,fold};
   THD_rsa_fitws *ws=THD_rsa_fitws_new(THD_RSA_CONDITIONS,3,6,1);
   if(!model || !ws) return 1;
   for(i=0,k=0;i<6;i++)for(j=i+1;j<6;j++,k++){
      float v=(float)(i*i+j+1);
      model->mat[i*6+j]=model->mat[j*6+i]=v;
      for(s=0;s<3;s++)triangles[s*15+k]=v*(s+1)+s;
   }
   r=THD_rsa_fit_cv(THD_RSA_CONDITIONS,3,6,triangles,NULL,&fit,models,NULL,&folds,ws,weights,z,valid);
   if(r<0.99f || !closef(weights[0],1)) fail=1;
   for(i=0;i<6;i++){ if(!valid[i]) fail=1; base[i]=z[i]; }
   /* Cross-boundary dyads must enter neither training nor scoring. */
   for(i=0,k=0;i<6;i++)for(j=i+1;j<6;j++,k++)if(fold[i]!=fold[j])
      for(s=0;s<3;s++)triangles[s*15+k]=10000*(k+1);
   THD_rsa_fit_cv(THD_RSA_CONDITIONS,3,6,triangles,NULL,&fit,models,NULL,&folds,ws,weights,z,valid);
   for(i=0;i<6;i++)if(!valid[i] || z[i]!=base[i])fail=1;
   for(i=0;i<45;i++)triangles[i]=1;
   THD_rsa_fit_cv(THD_RSA_CONDITIONS,3,6,triangles,NULL,&fit,models,NULL,&folds,ws,weights,z,valid);
   for(i=0;i<6;i++)if(valid[i])fail=1;
   THD_rsa_fitws_free(ws);THD_simmat_free(model);
   if(THD_rsa_fitws_new(99,3,6,1)!=NULL)fail=1;
   if(THD_rsa_fitws_new(THD_RSA_CONDITIONS,3,6,0)!=NULL)fail=1;
   if(THD_rsa_fitws_new(THD_RSA_CONDITIONS,INT_MAX,INT_MAX,1)!=NULL)fail=1;
   if(fail)fprintf(stderr,"FAIL fitted workflow fold isolation/degeneracy\n");
   return fail;
}

static int resample_workflow_test(void)
{
   int group[6]={0,0,1,1,1,2},b,i,j,fail=0;char err[256];
   THD_rsa_cond_resample *a=THD_rsa_cond_resample_build(6,3,group,101,19,err,sizeof(err));
   THD_rsa_cond_resample *bset=THD_rsa_cond_resample_build(6,3,group,101,19,err,sizeof(err));
   if(!a || !bset){fprintf(stderr,"FAIL condition resampling: %s\n",err);return 1;}
   if(a->offset[101]!=bset->offset[101] || memcmp(a->index,bset->index,a->offset[101]*sizeof(int)))fail=1;
   for(b=0;b<101;b++){
      int count[6]={0},unique=0;
      for(i=a->offset[b];i<a->offset[b+1];i++)count[a->index[i]]++;
      if(count[0]!=count[1] || count[2]!=count[3] || count[3]!=count[4])fail=1;
      for(i=0;i<6;i++)unique+=count[i]>0;
      if(a->valid[b]!=(unique>=3))fail=1;
   }
   THD_rsa_cond_resample_free(a);THD_rsa_cond_resample_free(bset);
   group[0]=-1;
   a=THD_rsa_cond_resample_build(6,3,group,101,19,err,sizeof(err));
   if(a){fail=1;THD_rsa_cond_resample_free(a);}
   /* Explicit duplicate draw [0,0,1,2]: retain repeated real dyads. */
   {
      int ix[4]={0,0,1,2},off[2]={0,4},ni=4;
      float tri[3]={2,5,9},y[6],xv[6],*x[]={xv},want[5]={2,5,2,5,9};
      THD_simmat *m=triangle_matrix(tri,0),*models[]={m};
      THD_rsa_cond_resample draw={0};draw.ncond=3;draw.index=ix;draw.offset=off;draw.nitem=&ni;
      if(THD_rsa_cond_boot_tri(tri,1,models,&draw,0,y,x)!=5)fail=1;
      for(j=0;j<5;j++)if(y[j]!=want[j] || xv[j]!=want[j])fail=1;
      THD_simmat_free(m);
   }
   if(fail)fprintf(stderr,"FAIL grouped resampling/missing diagonals\n");
   return fail;
}

static int bootstrap_workflow_test(void)
{
   int ix[9]={0,1,2, 0,0,0, 2,2,2},fail=0;
   THD_resample_set rs={0};
   float za[3]={1,2,3},zb[3]={0,0,0},draw[3],nullabs[3],lo,hi;
   unsigned char valid[3]={1,1,1};THD_permstat ps;
   rs.nobs=3;rs.nresample=3;rs.index=ix;
   THD_rsa_boot_subject_mean(3,za,&rs,0,0.5f,draw,&lo,&hi);
   if(lo!=1.5f || hi!=2.5f)fail=1;
   ps=THD_rsa_fit_superiority_test(3,1,za,valid,zb,valid,&rs,draw,nullabs);
   if(ps.stat!=2 || ps.pval!=0.25f || nullabs[0]!=0 || nullabs[1]!=1 || nullabs[2]!=1)fail=1;
   valid[0]=valid[1]=valid[2]=0;
   ps=THD_rsa_fit_superiority_test(3,1,za,valid,zb,valid,&rs,draw,nullabs);
   if(ps.pval!=-1 || ps.stat!=0)fail=1;
   if(fail)fprintf(stderr,"FAIL bootstrap interval/paired centered null\n");
   return fail;
}

/* Opposite run effects must cancel before absolute null statistics are formed.
   A run-varying model overrides the fixed fallback; no-permutation calls retain
   effects but mark all p-values unavailable. */
static int runresolved_test(void)
{
   int perm[12]={0,1,2,3, 1,0,2,3, 3,2,1,0},i,fail=0,nge[2],cnge[1];
   signed char signs[12]={1,1,1,1,1,1,1,1,1,1,1,1};
   PERM_set ps={3,4,0,perm,signs};
   float tri[6]={1,2,4,8,16,32},neg[6],nt[12],weight[2]={1,-1};
   float r[2],p[2],z[2],mean,mp,mz,c,cp,cz,rn[6],mn[3],cn[3]; double csum;
   float pr[2],mpr,cpr;
   THD_simmat *a=THD_simmat_new(4),*b=THD_simmat_new(4),*neural[2],*vary[2];
   THD_rdm_ws *ws=THD_rdm_ws_new(4,1);
   THD_rsa_run_model model;
   if(!a || !b || !ws){fail=1;goto done;}
   for(i=0;i<6;i++)neg[i]=-tri[i];
   THD_tri_to_simmat(4,tri,a);THD_tri_to_simmat(4,neg,b);
   neural[0]=a;neural[1]=b;vary[0]=a;vary[1]=b;
   THD_rsa_runresolved_mantel(neural,2,a,NULL,CMP_PEARSON,&ps,ws,nt,
      r,p,z,&mean,&mp,&mz,rn,mn,nge,1,weight,&c,&cp,&cz,cn,cnge,&csum);
   if(!closef(r[0],1) || !closef(r[1],-1) || !closef(mean,0) || mp!=1 || !closef(c,2))fail=1;
   for(i=0;i<3;i++)if(!closef(mn[i],0) || !closef(cn[i],2*rn[i]))fail=1;
   THD_rsa_runresolved_mantel(neural,2,a,vary,CMP_PEARSON,NULL,ws,nt,
      r,p,z,&mean,&mp,&mz,NULL,NULL,NULL,1,weight,&c,&cp,&cz,NULL,NULL,NULL);
   if(!closef(mean,1) || !closef(c,0) || p[0]!=-1 || p[1]!=-1 || mp!=-1 || cp!=-1)fail=1;

   model.mat=a;model.run_mat=NULL;
   if(THD_rsa_runresolved_regress(neural,2,&model,1,CMP_PEARSON,&ps,ws,
      1,weight,r,pr,p,z,&mean,&mpr,&mp,&mz,&c,&cpr,&cp,&cz,rn,mn,cn))fail=1;
   if(!closef(r[0],1) || !closef(r[1],-1) || !closef(mean,0) || mp!=1 || !closef(c,2))fail=1;
   for(i=0;i<3;i++)if(!closef(mn[i],0) || !closef(cn[i],2*rn[i]))fail=1;
   model.run_mat=vary;
   if(THD_rsa_runresolved_regress(neural,2,&model,1,CMP_PEARSON,NULL,ws,
      1,weight,r,pr,p,z,&mean,&mpr,&mp,&mz,&c,&cpr,&cp,&cz,NULL,NULL,NULL))fail=1;
   if(!closef(mean,1) || !closef(c,0) || p[0]!=-1 || p[1]!=-1 || mp!=-1 || cp!=-1)fail=1;
   if(THD_rsa_runresolved_regress(neural,2,&model,1,CMP_PEARSON,&ps,ws,
      0,NULL,r,pr,p,z,&mean,&mpr,&mp,&mz,NULL,NULL,NULL,NULL,NULL,mn,NULL))fail=1;
   if(!closef(mean,1))fail=1;
done:
   THD_simmat_free(a);THD_simmat_free(b);THD_rdm_ws_free(ws);
   if(fail)fprintf(stderr,"FAIL run-resolved signed aggregation/model views\n");
   return fail;
}

/* Independent O(T^2) DFT checks odd/even phase-surrogate power, DC/Nyquist,
   identity reconstruction, deterministic draws, and immutable cached spectra. */
static int phase_surrogate_test(void)
{
   int nt,s,t,k,fail=0; const double pi=acos(-1.0);
   for(nt=7;nt<=8;nt++){
      float input[32],out[32],again[32],sc1[8],sc2[8];
      THD_rsa_complex spec[32],saved[32],work[8];
      THD_phase_set *ps=THD_phase_set_build(4,nt,5,73);
      THD_simmat *sm=THD_simmat_new(4);
      if(!ps || !sm)return 1;
      for(s=0;s<4;s++)for(t=0;t<nt;t++)
         input[s*nt+t]=(float)(s+2+sin(2*pi*t/nt+s)+0.3*cos(4*pi*t/nt)+0.2*(t%2?1:-1));
      if(THD_rsa_phase_prepare(4,nt,input,spec))fail=1;
      memcpy(saved,spec,4*nt*sizeof(*spec));
      if(THD_rsa_phase_draw(ps,0,spec,work,out,sm,SIM_PEARSON,sc1,sc2))fail=1;
      for(t=0;t<4*nt;t++)if(fabsf(input[t]-out[t])>2e-5f)fail=1;
      if(THD_rsa_phase_draw(ps,1,spec,work,out,sm,SIM_PEARSON,sc1,sc2))fail=1;
      if(THD_rsa_phase_draw(ps,1,spec,work,again,sm,SIM_PEARSON,sc1,sc2))fail=1;
      if(memcmp(out,again,4*nt*sizeof(float)) || memcmp(saved,spec,4*nt*sizeof(*spec)))fail=1;
      for(s=0;s<4;s++)for(k=0;k<nt;k++){
         double ar=0,ai=0,br=0,bi=0;
         for(t=0;t<nt;t++){
            double co=cos(2*pi*k*t/nt),si=sin(2*pi*k*t/nt);
            ar+=input[s*nt+t]*co;ai+=input[s*nt+t]*si;
            br+=out[s*nt+t]*co;bi+=out[s*nt+t]*si;
         }
         if(fabs(hypot(ar,ai)-hypot(br,bi))>1e-4)fail=1;
         if(k==0 || (nt%2==0 && k==nt/2))
            if(fabs(ar-br)>1e-4 || fabs(ai-bi)>1e-4)fail=1;
      }
      THD_phase_set_free(ps);THD_simmat_free(sm);
   }
   if(fail)fprintf(stderr,"FAIL phase surrogate identity/power/DC/Nyquist\n");
   return fail;
}

/* Direct shifted-series oracle for synchronized primary and paired nulls. */
static int temporal_inference_test(void)
{
   int s,t,d,m,fail=0,ge[2]={0},cge=0;
   float input[32],shifted[32],tri[6]={1,2,3,5,4,6},neg[6];
   float sc1[8],sc2[8],y[6],a[6],b[6],r[2],effect[2],p[2],z[2],nulls[10];
   float contrast,cp,cz,cn[5],lag[48],prep[32],norm[4];
   THD_simmat *neural=THD_simmat_new(4),*scratch=THD_simmat_new(4);
   THD_simmat *models[2]={THD_simmat_new(4),THD_simmat_new(4)};
   THD_timeshift_set *ts=THD_timeshift_set_build(4,8,5,1,61);
   THD_rdm_ws *ws=THD_rdm_ws_new(4,2);
   THD_rsa_contrast pair={0,1};
   THD_rsa_temporal_workspace tw={0};
   if(!neural || !scratch || !models[0] || !models[1] || !ts || !ws)return 1;
   for(s=0;s<4;s++)for(t=0;t<8;t++)input[s*8+t]=(float)(sin(t*(s+1)*0.71)+cos(t*0.42+s));
   for(t=0;t<6;t++)neg[t]=-tri[t];
   THD_tri_to_simmat(4,tri,models[0]);THD_tri_to_simmat(4,neg,models[1]);
   THD_simmat_fill_from_features(neural,8,input,SIM_PEARSON,sc1,sc2);
   tw.lagtab=lag;tw.prep=prep;tw.norm=norm;tw.nullmat=scratch;
   THD_rsa_temporal_infer(neural,2,models,0,NULL,0,1,&pair,input,SIM_PEARSON,
      CMP_PEARSON,ts,NULL,ws,&tw,r,effect,p,z,nulls,&contrast,&cp,&cz,cn);
   for(d=0;d<5;d++){
      float corr[2];
      for(s=0;s<4;s++)for(t=0;t<8;t++)shifted[s*8+t]=input[s*8+(t+ts->offset[d*4+s])%8];
      THD_simmat_fill_from_features(scratch,8,shifted,SIM_PEARSON,sc1,sc2);
      THD_simmat_to_tri(scratch,y);
      for(m=0;m<2;m++){
         corr[m]=THD_tri_corr(6,y,m?neg:tri,CMP_PEARSON,a,b);
         if(fabsf(nulls[m*5+d]-fabsf(corr[m]))>1e-5f)fail=1;
         if(d==0 && (fabsf(r[m]-corr[m])>1e-5f || r[m]!=effect[m]))fail=1;
         if(fabsf(corr[m])>=fabsf(r[m])-1e-6f)ge[m]++;
      }
      if(fabsf(cn[d]-fabsf(corr[0]-corr[1]))>1e-5f)fail=1;
      if(fabsf(corr[0]-corr[1])>=fabsf(contrast)-1e-6f)cge++;
   }
   for(m=0;m<2;m++)if(!closef(p[m],ge[m]/5.0f))fail=1;
   if(!closef(cp,cge/5.0f) || !closef(contrast,r[0]-r[1]))fail=1;
   /* Failed designs and overflowed phase surrogates clear all partial nulls. */
   if(!THD_rsa_temporal_infer(neural,2,models,0,NULL,1,1,&pair,input,SIM_PEARSON,
      CMP_PEARSON,ts,NULL,ws,&tw,r,effect,p,z,nulls,&contrast,&cp,&cz,cn))fail=1;
   {
     THD_phase_set *ph=THD_phase_set_build(4,8,5,61);
     THD_rsa_complex spec[32],work[8];float series[32],p1[8],p2[8];
     tw.phspec=spec;tw.phwork=work;tw.phseries=series;tw.phsc1=p1;tw.phsc2=p2;
     for(t=0;t<32;t++)input[t]=FLT_MAX;
     if(!THD_rsa_temporal_infer(neural,2,models,0,NULL,0,1,&pair,input,SIM_PEARSON,
        CMP_PEARSON,NULL,ph,ws,&tw,r,effect,p,z,nulls,&contrast,&cp,&cz,cn))fail=1;
     for(m=0;m<2;m++)if(!isnan(r[m]) || p[m]!=1 || z[m]!=0)fail=1;
     for(t=0;t<10;t++)if(nulls[t]!=0)fail=1;
     for(t=0;t<5;t++)if(cn[t]!=0)fail=1;
     THD_phase_set_free(ph);
   }
   THD_simmat_free(neural);THD_simmat_free(scratch);
   THD_simmat_free(models[0]);THD_simmat_free(models[1]);
   THD_timeshift_set_free(ts);THD_rdm_ws_free(ws);
   if(fail)fprintf(stderr,"FAIL temporal inference shifted-series oracle\n");
   return fail;
}

/* Two observations per rank give exact centered midranks. Compare selected
   rotations at story length, including zero lag and a wrapped endpoint. */
static int spearman_lag_precision_test(void)
{
   enum { NT=1310 };
   float x[2*NT],prep[2*NT],norm[2],tab[NT];
   unsigned char need[NT]={0};
   int i,lag,fail=0;
   THD_simmat *sm;
   for(i=0;i<NT;i++){
     x[i]=(float)(i/2);
     x[NT+i]=(float)(((i+37)%NT)/2);
   }
   need[0]=need[1]=need[NT-1]=1;
   sm=THD_simmat_from_features(2,NT,x,SIM_SPEARMAN);
   if(!sm || THD_simmat_lag_table(2,NT,x,SIM_SPEARMAN,need,tab,prep,norm))
     fail=1;
   else for(lag=0;lag<NT;lag++)if(need[lag]){
     double xy=0,xx=0;
     for(i=0;i<NT;i++){
       double a=x[i]-(NT/2-1)*0.5,b=x[NT+(i+lag)%NT]-(NT/2-1)*0.5;
       xy+=a*b;xx+=a*a;
     }
     if(tab[lag]!=(float)(xy/xx) || (lag==0 && tab[lag]!=sm->mat[1]))fail=1;
   }
   THD_simmat_free(sm);
   if(fail)fprintf(stderr,"FAIL Spearman lag precision with tied ranks\n");
   return fail;
}

/* Compare ordinary and every circular-lag entry to a double reference using
   the actual float inputs. Scales span float underflow/overflow in products;
   offset series exercise loss of precision before final float storage. */
static int feature_precision_test( void )
{
   const float scales[]={1.0e-38f,1.0e-20f,1.0f,1.0e10f,1.0e19f,1.0e30f} ;
   enum { NT=257, NS=3 } ;
   float input[NS*NT],prep[NS*NT],norm[NS],table[3*NT] ;
   unsigned char need[3*NT] ;
   THD_simmat *sm=THD_simmat_new(NS) ;
   int trial,metric,i,j,k,lag,pair,fail=0 ;
   if( sm==NULL ) return 1 ;
   for( trial=0 ; trial<8 ; trial++ ){
     for( i=0 ; i<NS ; i++ ) for( k=0 ; k<NT ; k++ ){
       double v=sin((i+1)*(k+1)*0.17)+0.25*cos(k*0.31+i) ;
       input[i*NT+k]=(trial<6) ? (float)(scales[trial]*v)
                              : (float)((trial==6?20.0:1000.0)+v) ;
     }
     for( metric=SIM_COSINE ; metric<=SIM_EUCLID ; metric++ ){
       if( THD_simmat_fill_from_features(sm,NT,input,metric,NULL,NULL) ||
           THD_simmat_lag_table(NS,NT,input,metric,NULL,table,prep,norm) ){
         fprintf(stderr,"FAIL feature construction: trial=%d metric=%d\n",trial,metric) ;
         fail=1 ; continue ;
       }
       for( i=0,pair=0 ; i<NS ; i++ ) for( j=i+1 ; j<NS ; j++,pair++ ){
         for( lag=0 ; lag<NT ; lag++ ){
           double want,ab=0.0,aa=0.0,bb=0.0,ss=0.0,tol ;
           for( k=0 ; k<NT ; k++ ){
             double x=input[i*NT+k],y=input[j*NT+(k+lag)%NT] ;
             ab+=x*y ; aa+=x*x ; bb+=y*y ; ss+=(x-y)*(x-y) ;
           }
           want=(metric==SIM_COSINE) ? ab/(sqrt(aa)*sqrt(bb)) : sqrt(ss) ;
           /* A few float ulps, including subnormal output rounding. */
           tol=2.0*FLT_EPSILON*fabs(want)+2.0e-45 ;
           if( fabs((double)table[pair*NT+lag]-want)>tol ||
               (lag==0 && fabs((double)sm->mat[i*NS+j]-want)>tol) ){
             fprintf(stderr,"FAIL feature precision: trial=%d metric=%d lag=%d\n",trial,metric,lag) ;
             fail=1 ; break ;
           }
         }
       }
       for( k=0 ; k<3*NT ; k++ ){ need[k]=(k%3==0) ; table[k]=-99.0f ; }
       if( THD_simmat_lag_table(NS,NT,input,metric,need,table,prep,norm) ) fail=1 ;
       for( k=0 ; k<3*NT ; k++ ) if( !need[k] && table[k]!=-99.0f ) fail=1 ;
     }
   }
   memset(input,0,sizeof(input)) ;
   if( THD_simmat_fill_from_features(sm,NT,input,SIM_COSINE,NULL,NULL) ||
       sm->mat[1]!=0.0f ||
       THD_simmat_lag_table(NS,NT,input,SIM_COSINE,NULL,table,prep,norm) ) fail=1 ;
   for( k=0 ; k<3*NT ; k++ ) if( table[k]!=0.0f ) fail=1 ;
   input[0]=NAN ;
   if( !THD_simmat_fill_from_features(sm,NT,input,SIM_COSINE,NULL,NULL) ||
       !THD_simmat_lag_table(NS,NT,input,SIM_COSINE,NULL,table,prep,norm) ) fail=1 ;
   THD_simmat_free(sm) ; return fail ;
}

/* Rescaling either the target or components must preserve fitted CV. Check
   both held-subject and held-subject/condition folds and true constants. */
static int fit_scale_test( void )
{
   const float scales[]={1.0f,1.0e-13f,1.0e-30f,1.0e20f} ;
   int c=0,fold[6]={0,0,0,1,1,1},axis,which,t,i,j,k,ss,fail=0 ;
   float tri[45],z[6],weight[1],reference[2]={0},r ; unsigned char valid[6] ;
   THD_simmat *model=THD_simmat_new(6),*mv[]={model} ;
   THD_rsa_fitmodel fm={1,&c,0.1f} ; THD_rsa_condfold cf={6,2,fold} ;
   THD_rsa_fitws *ws=THD_rsa_fitws_new(THD_RSA_CONDITIONS,3,6,1) ;
   if( !model || !ws ) return 1 ;
   for( axis=0 ; axis<2 ; axis++ ) for( which=0 ; which<2 ; which++ )
     for( t=0 ; t<4 ; t++ ){
       for( i=0,k=0 ; i<6 ; i++ ) for( j=i+1 ; j<6 ; j++,k++ ){
         float v=(float)(i*i+j+1) ;
         model->mat[i*6+j]=model->mat[j*6+i]=v*(which?scales[t]:1.0f) ;
         for( ss=0 ; ss<3 ; ss++ )
           tri[ss*15+k]=(v*(ss+1)+ss+0.3f*((k+ss)%3))*(which?1.0f:scales[t]) ;
       }
       r=THD_rsa_fit_cv(THD_RSA_CONDITIONS,3,6,tri,NULL,&fm,mv,NULL,
                        axis?&cf:NULL,ws,weight,z,valid) ;
       if( t==0 && which==0 ) reference[axis]=r ;
       if( fabsf(r-reference[axis])>2e-6f || !closef(weight[0],1.0f) ) fail=1 ;
       for( i=0 ; i<(axis?6:3) ; i++ ) if( !valid[i] ) fail=1 ;
     }
   for( i=0 ; i<45 ; i++ ) tri[i]=1.0e-20f ;
   r=THD_rsa_fit_cv(THD_RSA_CONDITIONS,3,6,tri,NULL,&fm,mv,NULL,NULL,ws,weight,z,valid) ;
   if( r!=0.0f || weight[0]!=0.0f ) fail=1 ;
   for( i=0 ; i<3 ; i++ ) if( valid[i] ) fail=1 ;
   THD_simmat_free(model) ; THD_rsa_fitws_free(ws) ;
   if( fail ) fprintf(stderr,"FAIL fitted CV scale invariance/constant folds\n") ;
   return fail ;
}

/* Decimal parsing must be exact even when strtod/float would erase a grid
   violation, a large-offset spacing, or the signed 64-bit boundary. */
static int measurement_grid_test( void )
{
   const char *scores[]={"5.8","5.30","15e-1","+1.000"} ;
   const char *offset[]={"1000000000000000.0","1000000000000000.1","1000000000000000.3"} ;
   const char *bounds[]={"-9223372036854775808","9223372036854775807","0"} ;
   const char *longdec[]={"0",".100000000000000000000000000000000000001",
                              ".300000000000000000000000000000000000003"} ;
   const char *offgrid[]={"0","0.100000000000000000000000000000000000001"} ;
   const char *too_big[]={"0","9223372036854775808"} ;
   const char *too_small[]={"0","-9223372036854775809"} ;
   const char *tiny[]={"0","1e-300","3e-300"} ;
   const char *bad[]={"nan","inf","0x1p0","1e","1.2.3","1e2147483648"} ;
   const char *badstep[]={"0","-0","-.1","nan","inf","0x1p0","1e-999","1e999"} ;
   const char *pair[]={"0","1"} ;
   THD_simmat *sm ; int ii,fail=0 ; char err[256] ;
   sm=THD_simmat_from_grid_column(4,scores,"0.1",RUL_ABSDIFF,err,sizeof(err)) ;
   if( !sm || sm->mat[1]!=0.5f || sm->mat[11]!=0.5f || !sm->is_dist ) fail=1 ;
   THD_simmat_free(sm) ;
   sm=THD_simmat_from_grid_column(3,offset,".1",RUL_ABSDIFF,err,sizeof(err)) ;
   if( !sm || sm->mat[1]!=0.1f || sm->mat[2]!=0.3f || sm->mat[5]!=0.2f ) fail=1 ;
   THD_simmat_free(sm) ;
   sm=THD_simmat_from_grid_column(3,bounds,"1",RUL_ABSDIFF,err,sizeof(err)) ;
   if( !sm || sm->mat[1]!=(float)18446744073709551615.0 ||
       sm->mat[2]!=(float)9223372036854775808.0 ) fail=1 ;
   THD_simmat_free(sm) ;
   sm=THD_simmat_from_grid_column(3,longdec,longdec[1],RUL_EUCLID,err,sizeof(err)) ;
   if( !sm || !closef(sm->mat[1],2.0f/3.0f) || sm->mat[2]!=0.0f ) fail=1 ;
   THD_simmat_free(sm) ;
   sm=THD_simmat_from_grid_column(2,offgrid,".1",RUL_ABSDIFF,err,sizeof(err)) ;
   if( sm || !strstr(err,"off-grid") ) fail=1 ; THD_simmat_free(sm) ;
   sm=THD_simmat_from_grid_column(2,too_big,"1",RUL_ABSDIFF,err,sizeof(err)) ;
   if( sm || !strstr(err,"overflow") ) fail=1 ; THD_simmat_free(sm) ;
   sm=THD_simmat_from_grid_column(2,too_small,"1",RUL_ABSDIFF,err,sizeof(err)) ;
   if( sm || !strstr(err,"overflow") ) fail=1 ; THD_simmat_free(sm) ;
   sm=THD_simmat_from_grid_column(3,tiny,"1e-300",RUL_EUCLID,err,sizeof(err)) ;
   if( !sm || !closef(sm->mat[1],2.0f/3.0f) ) fail=1 ; THD_simmat_free(sm) ;
   sm=THD_simmat_from_grid_column(3,tiny,"1e-300",RUL_ABSDIFF,err,sizeof(err)) ;
   if( sm || !strstr(err,"float range") ) fail=1 ; THD_simmat_free(sm) ;
   for( ii=0 ; ii<(int)(sizeof(bad)/sizeof(bad[0])) ; ii++ ){
     pair[1]=bad[ii] ;
     sm=THD_simmat_from_grid_column(2,pair,".1",RUL_ABSDIFF,err,sizeof(err)) ;
     if( sm || err[0]=='\0' ) fail=1 ; THD_simmat_free(sm) ;
   }
   pair[1]="1" ;
   for( ii=0 ; ii<(int)(sizeof(badstep)/sizeof(badstep[0])) ; ii++ ){
     sm=THD_simmat_from_grid_column(2,pair,badstep[ii],RUL_ABSDIFF,err,sizeof(err)) ;
     if( sm || err[0]=='\0' ) fail=1 ; THD_simmat_free(sm) ;
   }
   /* Exercise long division for non-power-of-ten steps and exponent shifts. */
   for( ii=-50 ; ii<=50 ; ii++ ){
     char token[32] ; const char *values[]={"0",token} ;
     snprintf(token,sizeof(token),"%de-4",125*ii) ;
     sm=THD_simmat_from_grid_column(2,values,".0125",RUL_ABSDIFF,err,sizeof(err)) ;
     if( !sm || sm->mat[1]!=(float)(fabs((double)ii)*.0125) ) fail=1 ;
     THD_simmat_free(sm) ;
   }
   if( fail ) fprintf(stderr,"FAIL exact decimal measurement grid\n") ;
   return fail ;
}

/* 2026.12.8: regression cases for units, exact constants and float text ties. */
static int numerical_edges_test(void)
{
   float tiny[5],huge[5],constant[190],v[12],before,after;
   float tri[3]={0.123456791f,0.123456880f,0.7f},readback[9];
   THD_simmat *sm=THD_simmat_new(3); THD_rdm_ws *ws=THD_rdm_ws_new(20,1);
   THD_tri_design *design; float *x[1]={constant};
   char name[128],header[128]; FILE *fp; int i,k,fail=0;
   for(i=0;i<5;i++){tiny[i]=(i+1)*1e-23f;huge[i]=(i+1)*1e19f;}
   if(THD_tri_corr(5,tiny,tiny,CMP_KTAUA,NULL,NULL)!=1.0f ||
      THD_tri_corr(5,tiny,tiny,CMP_PEARSON,NULL,NULL)!=1.0f ||
      THD_tri_corr(5,huge,huge,CMP_PEARSON,NULL,NULL)!=1.0f)fail=1;
   for(i=0;i<190;i++)constant[i]=0.3f;
   design=THD_tri_design_new(190,1,x,CMP_PEARSON,ws);
   if(design)fail=1; THD_tri_design_free(design);
   for(i=0;i<12;i++)v[i]=0.3f;
   if(THD_onesamp_t(12,v)<1e29f)fail=1;
   before=THD_p_to_z(1e-30f,1);after=THD_p_to_z(0,1);
   if(!(after>=before) || after!=13 || THD_p_to_z(0,-1)!=-13)fail=1;
   {
     float f[12]={0,0,0,0,1,2,3,4,4,3,2,1};THD_simmat *checked;
     for(k=SIM_PEARSON;k<=SIM_COSINE;k++){
       checked=THD_rsa_condition_rdm_checked(3,4,f,k,0);
       if(checked)fail=1;THD_simmat_free(checked);
     }
     checked=THD_rsa_condition_rdm_checked(3,4,f,SIM_EUCLID,0);
     if(!checked)fail=1;THD_simmat_free(checked);
   }
   THD_tri_to_simmat(3,tri,sm);
   for(k=0;k<2;k++){
     snprintf(name,sizeof(name),"/tmp/afni_rsa_roundtrip_%ld.%s",(long)getpid(),k?"tsv":"1D");
     unlink(name);
     if(!THD_simmat_write_1D(name,sm)){fail=1;continue;}
     fp=fopen(name,"r");if(!fp){fail=1;continue;}
     if(k && (!fgets(header,sizeof(header),fp) || strcmp(header,"Col#0\tCol#1\tCol#2\n")))fail=1;
     for(i=0;i<9;i++)if(fscanf(fp,"%f",readback+i)!=1 || readback[i]!=sm->mat[i])fail=1;
     fclose(fp);unlink(name);
   }
   THD_simmat_free(sm);THD_rdm_ws_free(ws);
   if(fail)fprintf(stderr,"FAIL numerical scales/constants/tails/roundtrip\n");
   return fail;
}

/* Float affine duplicates (also nuisance columns) must not get unique betas;
   a well-conditioned neighboring design must still fit. */
static int design_identifiability_test(void)
{
   int i,fail=0; float a[190],b[190],y[190],beta[2],partial[2],p[2];
   THD_simmat *models[2]={THD_simmat_new(20),THD_simmat_new(20)},*neural=THD_simmat_new(20);
   THD_rdm_ws *ws=THD_rdm_ws_new(20,2);
   for(i=0;i<190;i++){a[i]=(float)(sin(i*.73)+2);b[i]=1-a[i]/4;y[i]=(float)cos(i*.31);}
   THD_tri_to_simmat(20,a,models[0]);THD_tri_to_simmat(20,b,models[1]);THD_tri_to_simmat(20,y,neural);
   if(!THD_rdm_regress(neural,2,models,0,NULL,CMP_PEARSON,NULL,ws,beta,partial,p,NULL) ||
      !isnan(beta[0]) || p[0]!=1)fail=1;
   if(!THD_rdm_regress(neural,1,models,1,models+1,CMP_PEARSON,NULL,ws,beta,partial,p,NULL))fail=1;
   /* A degenerate response must not bypass the rank check, including when
      a nuisance column duplicates a predictor or the signed null is used. */
   {
     int metric,identity[20];
     signed char signs[20];
     float zero[190]={0},nulls[2];
     PERM_set ps={0};
     for(i=0;i<20;i++){identity[i]=i;signs[i]=1;}
     ps.nperm=1;ps.nobs=20;ps.perm=identity;ps.sign=signs;
     THD_tri_to_simmat(20,zero,neural);
     for(metric=CMP_SPEARMAN;metric<=CMP_PEARSON;metric++){
       nulls[0]=nulls[1]=9;
       if(!THD_rdm_regress(neural,2,models,0,NULL,metric,&ps,ws,beta,partial,p,nulls) ||
          !isnan(beta[0]) || !isnan(partial[1]) || p[0]!=1 || p[1]!=1 ||
          nulls[0]!=0 || nulls[1]!=0)fail=1;
       if(!THD_rdm_regress_signed(neural,1,models,1,models,metric,NULL,ws,beta,partial,p,NULL))fail=1;
       if(THD_rdm_regress(neural,1,models,0,NULL,metric,NULL,ws,beta,partial,p,NULL) ||
          beta[0]!=0 || partial[0]!=0 || p[0]!=1)fail=1;
     }
     THD_tri_to_simmat(20,y,neural);
   }
   {
     int index[20],seen[20]; float by[190],bx[2][190],*cols[2]={bx[0],bx[1]};
     float coef[2],bounds[4],*lo[2]={bounds,bounds+1},*hi[2]={bounds+2,bounds+3};
     THD_resample_set rs;
     memset(&rs,0,sizeof(rs));rs.nobs=20;rs.nresample=1;rs.index=index;
     for(i=0;i<20;i++)index[i]=i;
     if(THD_rsa_boot_isrsa_regress(neural,2,models,0,NULL,CMP_PEARSON,1,
        &rs,ws,.05f,by,cols,coef,beta,seen,lo,hi,0)!=-1)fail=1;
     for(i=0;i<4;i++)if(!isnan(bounds[i]))fail=1;
   }
   for(i=0;i<190;i++)b[i]+=(float)(.05*cos(i*.43));
   THD_tri_to_simmat(20,b,models[1]);
   if(THD_rdm_regress(neural,2,models,0,NULL,CMP_PEARSON,NULL,ws,beta,partial,p,NULL) ||
      !isfinite(beta[0]) || !isfinite(beta[1]))fail=1;
   THD_simmat_free(models[0]);THD_simmat_free(models[1]);THD_simmat_free(neural);THD_rdm_ws_free(ws);
   if(fail)fprintf(stderr,"FAIL complete-design identifiability\n");return fail;
}

/* A, B and C are orthogonal, centered dyad vectors of equal length.
   For y=A+.002 B, swapping 0/1 negates the B residual (a genuine tie).
   Swapping 2/4 moves it off all three predictors, giving zero unique B.
   Test both local counts and the magnitudes passed on to spatial FWE. */
static int weak_commonality_test(void)
{
   enum { N=5, M=10, NP=3 };
   float a[M]={1,0,0,0,0,0,0,0,0,-1},b[M]={0,1,0,0,-1},c[M]={0,0,1,0,0,-1};
   float y[2*M],out[THD_NCOMMON3],p[THD_NCOMMON3],nulls[NP*THD_NCOMMON3];
   int perm[NP*N]={0,1,2,3,4, 1,0,2,3,4, 0,1,4,3,2};
   signed char signs[NP*N];
   int i,mode,rc,fail=0;
   PERM_set ps={0};
   THD_simmat *A=THD_simmat_new(N),*B=THD_simmat_new(N),*C=THD_simmat_new(N),*Y=THD_simmat_new(N);
   THD_rdm_ws *ws=THD_rdm_ws_new(N,3);
   memset(signs,1,sizeof(signs));
   ps.nobs=N;ps.nperm=NP;ps.perm=perm;ps.sign=signs;
   for(i=0;i<M;i++)y[M+i]=y[i]=a[i]+.002f*b[i];
   THD_tri_to_simmat(N,a,A);THD_tri_to_simmat(N,b,B);
   THD_tri_to_simmat(N,c,C);THD_tri_to_simmat(N,y,Y);
   for(mode=0;mode<3;mode++){
     if(mode==0)rc=THD_commonality3(Y,A,B,C,CMP_PEARSON,&ps,ws,out,p,NULL,nulls);
     else if(mode==1)rc=THD_classic_commonality3(2,N,y,A,B,C,CMP_PEARSON,&ps,ws,out,p,NULL,nulls,NULL);
     else rc=THD_classic_commonality(2,N,y,A,B,CMP_PEARSON,&ps,ws,out,p,NULL,nulls,NULL);
     if(rc || fabs(out[1]-4.e-6/(1+4.e-6))>1.e-11 || p[1]!=2.0f/3 ||
        nulls[NP]!=out[1] || nulls[NP+1]!=out[1] || nulls[NP+2]>1.e-12){
       fprintf(stderr,"FAIL weak commonality mode %d, p=%g\n",mode,p[1]);fail=1;
     }
   }
   /* The same symmetry for a small regression coefficient. Run two
      has no B component, so both the mean and difference keep the tie. */
   {
     THD_simmat *runs[2]={Y,A};
     THD_rsa_run_model models[2]={{A,NULL},{B,NULL}};
     float w[2]={1,-1},r[4],pr[4],rp[4],rz[4],rn[4*NP];
     float mb[2],mp[2],mr[2],mz[2],mn[2*NP],cb[2],cp[2],cr[2],cz[2],cn[2*NP];
     for(i=0;i<M;i++)y[i]=a[i]+2.e-6f*b[i];
     THD_tri_to_simmat(N,y,Y);
     rc=THD_rsa_runresolved_regress(runs,2,models,2,CMP_PEARSON,&ps,ws,
          1,w,r,pr,rp,rz,mb,mr,mp,mz,cb,cr,cp,cz,rn,mn,cn);
     if(rc || fabs(r[2]-2.e-6)>1.e-11 || rp[2]!=2.0f/3 || mp[1]!=2.0f/3 ||
        cp[1]!=2.0f/3 || rn[2*NP+2]>1.e-12 || mn[NP+2]>1.e-12 || cn[NP+2]>1.e-12){
       fprintf(stderr,"FAIL weak joint regression permutation counts\n");fail=1;
     }
   }
   THD_simmat_free(A);THD_simmat_free(B);THD_simmat_free(C);THD_simmat_free(Y);
   THD_rdm_ws_free(ws);
   return fail;
}

/* Identity-only sets must give p=1 and store the observed statistic in every
   null family, even when rank preparation or residual reconstruction differs. */
static int identity_roundoff_test(void)
{
   int n=100,m=THD_NTRI(100),t,i,c,fail=0;
   THD_simmat *a=THD_simmat_new(n),*b=THD_simmat_new(n),*y=THD_simmat_new(n);
   THD_rdm_ws *ws=THD_rdm_ws_new(n,2); PERM_scheme *sc=THD_perm_scheme_new(n); PERM_set *ps;
   float *at=malloc(sizeof(float)*m),*bt=malloc(sizeof(float)*m),*yt=malloc(sizeof(float)*m);
   float out[THD_NCOMMON],p[THD_NCOMMON],z[THD_NCOMMON],pn[THD_NCOMMON];
   sc->exact=0;sc->nperm=1;ps=THD_perm_set_build(sc);srand48(111);
   for(t=0;t<60;t++){
     THD_permstat r;
     for(i=0;i<m;i++){at[i]=(float)(drand48()*2-1);bt[i]=(float)(drand48()*2-1);yt[i]=at[i]+.1f*bt[i]+.03f*(float)drand48();}
     THD_tri_to_simmat(n,at,a);THD_tri_to_simmat(n,bt,b);THD_tri_to_simmat(n,yt,y);
     r=THD_mantel_corr(y,a,CMP_SPEARMAN,ps,ws,pn);
     if(r.pval!=1 || pn[0]!=fabsf(r.stat))fail=1;
     r=THD_mantel_contrast(y,a,b,CMP_SPEARMAN,ps,ws,pn);
     if(r.pval!=1 || pn[0]!=fabsf(r.stat))fail=1;
     THD_commonality(y,a,b,CMP_PEARSON,ps,ws,out,p,z,pn);
     for(c=0;c<THD_NCOMMON;c++)if(p[c]!=1 || pn[c]!=fabsf(out[c]))fail=1;
   }
   free(at);free(bt);free(yt);THD_simmat_free(a);THD_simmat_free(b);THD_simmat_free(y);
   THD_rdm_ws_free(ws);THD_perm_set_free(ps);THD_perm_scheme_free(sc);
   if(fail)fprintf(stderr,"FAIL identity counts/null storage\n");return fail;
}

/* Independent two-variable normal-equation solution on identical training
   subjects checks fitted weights, not just their much less sensitive cvR. */
static int fit_collinear_weights_test(void)
{
   enum {N=20,M=190}; int i,s,fail=0,comp[2]={0,1};
   float a[M],b[M],y[M],all[3*M],weights[2],fold[3];unsigned char valid[3];
   double ma=0,mb=0,my=0,aa=0,ab=0,bb=0,ay=0,by=0,wa,wb;
   THD_simmat *mv[2]={THD_simmat_new(N),THD_simmat_new(N)};
   THD_rsa_fitmodel fm={2,comp,0};THD_rsa_fitws *fw=THD_rsa_fitws_new(THD_RSA_CONDITIONS,3,N,2);
   for(i=0;i<M;i++){
     a[i]=(float)sin(i*.41);b[i]=.9999f*a[i]+(float)(sqrt(1-.9999*.9999)*cos(i*.37));
     y[i]=.7f*a[i]+.3f*b[i];ma+=a[i];mb+=b[i];my+=y[i];
   }
   ma/=M;mb/=M;my/=M;
   for(i=0;i<M;i++){
     double u=a[i]-ma,v=b[i]-mb,w=y[i]-my;
     aa+=u*u;ab+=u*v;bb+=v*v;ay+=u*w;by+=v*w;
   }
   wa=(bb*ay-ab*by)/(aa*bb-ab*ab)*sqrt(aa/M);
   wb=(aa*by-ab*ay)/(aa*bb-ab*ab)*sqrt(bb/M);
   THD_tri_to_simmat(N,a,mv[0]);THD_tri_to_simmat(N,b,mv[1]);
   for(s=0;s<3;s++)memcpy(all+s*M,y,sizeof(y));
   THD_rsa_fit_cv(THD_RSA_CONDITIONS,3,N,all,NULL,&fm,mv,NULL,NULL,fw,weights,fold,valid);
   if(THD_rsa_fitws_nonconverged(fw) || fabs(weights[0]-wa/(wa+wb))>2e-5)fail=1;
   for(s=0;s<3;s++)if(!valid[s])fail=1;
   /* A much worse conditioned unpenalized fit must report the sweep cap. */
   for(i=0;i<M;i++){
     b[i]=a[i]+(float)(1e-4*cos(i*.37));y[i]=.7f*a[i]+.3f*b[i];
   }
   THD_tri_to_simmat(N,b,mv[1]);
   for(s=0;s<3;s++)memcpy(all+s*M,y,sizeof(y));
   THD_rsa_fit_cv(THD_RSA_CONDITIONS,3,N,all,NULL,&fm,mv,NULL,NULL,fw,NULL,fold,valid);
   if(THD_rsa_fitws_nonconverged(fw)!=3)fail=1;
   for(s=0;s<3;s++)if(valid[s])fail=1;
   THD_rsa_fitws_free(fw);THD_simmat_free(mv[0]);THD_simmat_free(mv[1]);
   if(fail)fprintf(stderr,"FAIL collinear fitted weights: got %.9g expected %.9g\n",weights[0],wa/(wa+wb));
   return fail;
}

/* Fractional five-run contrasts reproduce float accumulation order loss. */
static float frand(void){ return (float)(drand48()*2-1); }
static int runcontrast_precision_test(void){
  int n=8, nrun=5, m=n*(n-1)/2, trial, nfail=0, ntrial=100, ru,i,j;
  float w[5]={1.0f/3,1.0f/3,1.0f/3,-0.5f,-0.5f};
  PERM_scheme *sc=THD_perm_scheme_new(n); sc->exact=0; sc->nperm=1;
  PERM_set *ps=THD_perm_set_build(sc);
  THD_rdm_ws *ws=THD_rdm_ws_new(n,1);
  THD_simmat *neu[5], *mod=THD_simmat_new(n);
  for(ru=0;ru<nrun;ru++) neu[ru]=THD_simmat_new(n);
  float *ntri=malloc(sizeof(float)*m*nrun), rstat[5],rp[5],rz[5],ms,mp,mz,cs,cp,cz; double csum; int nge[5],cnge;
  srand48(7);
  for(trial=0;trial<ntrial;trial++){
    for(i=0;i<n;i++)for(j=i+1;j<n;j++){
      float v=frand(); mod->mat[i*n+j]=mod->mat[j*n+i]=v;
      for(ru=0;ru<nrun;ru++){ float u=0.3f*v+frand(); neu[ru]->mat[i*n+j]=neu[ru]->mat[j*n+i]=u; }
    }
    THD_rsa_runresolved_mantel(neu,nrun,mod,NULL,CMP_PEARSON,ps,ws,ntri,rstat,rp,rz,&ms,&mp,&mz,
       NULL,NULL,nge,1,w,&cs,&cp,&cz,NULL,&cnge,&csum);
    if(cnge==0){ if(nfail<3) printf("trial %d: cstat=%.9g identity-null=%.9g  p=%g z=%g\n",trial,cs,csum,cp,cz); nfail++; }
  }
  if(nfail)fprintf(stderr,"FAIL run contrast identity: %d/%d\n",nfail,ntrial);
  free(ntri);for(ru=0;ru<nrun;ru++)THD_simmat_free(neu[ru]);
  THD_simmat_free(mod);THD_rdm_ws_free(ws);THD_perm_set_free(ps);THD_perm_scheme_free(sc);
  return nfail!=0;
}

/* 2026.12.8: every commonality entry point must reject dependent transformed
   models, including a three-way dependence with independent model pairs. */
static int commonality_rank_test(void)
{
   enum {N=6,M=15,K=THD_NCOMMON3};
   float a[M],b[M],c[M],y[M],out[K],p[K],z[K],sub[K];
   THD_simmat *A=THD_simmat_new(N),*B=THD_simmat_new(N);
   THD_simmat *C=THD_simmat_new(N),*Y=THD_simmat_new(N);
   THD_rdm_ws *ws=THD_rdm_ws_new(N,3);
   int metric,kind,i,fail=0,bad2,bad3;
   if(!A||!B||!C||!Y||!ws)return 1;
   for(metric=CMP_SPEARMAN;metric<=CMP_PEARSON;metric++)for(kind=0;kind<8;kind++){
     if(kind==5 && metric==CMP_SPEARMAN)continue;
     for(i=0;i<M;i++){
       a[i]=(float)(i-7);b[i]=(float)((i*7)%17-8);c[i]=(float)((i*11)%19-9);
       y[i]=(float)(sin(i*.73)+.2*a[i]);
       if(kind==1)b[i]=a[i];
       if(kind==2)b[i]=-a[i];
       if(kind==3)b[i]=a[i]+1e-6f*b[i];
       if(kind==4)c[i]=a[i];
       if(kind==5)c[i]=a[i]+b[i];
       if(kind==6)b[i]=0.3f;
       if(kind==7 && i==0)b[i]=NAN;
     }
     THD_tri_to_simmat(N,a,A);THD_tri_to_simmat(N,b,B);
     THD_tri_to_simmat(N,c,C);THD_tri_to_simmat(N,y,Y);
     bad2=((kind>=1&&kind<=3)||kind>=6);bad3=(kind!=0);
     if(!!THD_tri_commonality(M,y,a,b,metric,ws,out)!=bad2)fail=1;
     if(!!THD_commonality(Y,A,B,metric,NULL,ws,out,p,z,NULL)!=bad2)fail=1;
     if(bad2 && (!isnan(out[0])||p[0]!=1||z[0]!=0))fail=1;
     if(!!THD_classic_commonality(1,N,y,A,B,metric,NULL,ws,out,p,z,NULL,sub)!=bad2)fail=1;
     if(!!THD_tri_commonality3(M,y,a,b,c,metric,ws,out)!=bad3)fail=1;
     if(!!THD_commonality3(Y,A,B,C,metric,NULL,ws,out,p,z,NULL)!=bad3)fail=1;
     if(bad3 && (!isnan(out[0])||p[0]!=1||z[0]!=0))fail=1;
     if(!!THD_classic_commonality3(1,N,y,A,B,C,metric,NULL,ws,out,p,z,NULL,sub)!=bad3)fail=1;
   }
   {
     THD_resample_set *rs=THD_resample_set_build(N,20,31);
     float yy[M],aa[M],bb[M],cc[M],draw[K*20],lo[K],hi[K],*lp[K],*hp[K];int seen[N];
     for(i=0;i<K;i++){lp[i]=lo+i;hp[i]=hi+i;}
     if(!rs)fail=1;
     else{
       if(THD_rsa_boot_isrsa_commonality(Y,A,A,CMP_PEARSON,rs,ws,.05f,
          yy,aa,bb,draw,seen,lp,hp,0,0)!=-1 || !isnan(lo[0]) || !isnan(hi[0]))fail=1;
       if(THD_rsa_boot_isrsa_commonality3(Y,A,B,A,CMP_PEARSON,rs,ws,.05f,
          yy,aa,bb,cc,draw,seen,lp,hp,0,0)!=-1 || !isnan(lo[0]) || !isnan(hi[0]))fail=1;
       THD_resample_set_free(rs);
     }
   }
   THD_simmat_free(A);THD_simmat_free(B);THD_simmat_free(C);THD_simmat_free(Y);
   THD_rdm_ws_free(ws);
   if(fail)fprintf(stderr,"FAIL commonality rank validation and bootstrap failures\n");
   return fail;
}

int main( void )
{
   int fail=condition_rdm_test()+second_order_test()+masked_rdm_test()+noise_failure_test()
           +pearson_tie_precision_test()+pearson_lag_precision_test()+spearman_lag_precision_test()
           +participant_outcome_test()+fitted_workflow_test()
           +resample_workflow_test()+bootstrap_workflow_test()+runresolved_test()
           +phase_surrogate_test()+temporal_inference_test()
           +feature_precision_test()+fit_scale_test()+measurement_grid_test()+commonality_rank_test()
           +numerical_edges_test()+design_identifiability_test()+weak_commonality_test()
           +identity_roundoff_test()+fit_collinear_weights_test()+runcontrast_precision_test() ;
   if( fail ) return 1 ;
   puts("PASS thd_rsa geometry, fitted CV, grouped resampling, bootstrap, run-resolved and temporal inference") ;
   return 0 ;
}

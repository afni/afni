/* 
   REHO/Kendall W code, written by PA Taylor (July, 2012).

   ReHo (regional homogeneity) is just a renaming of the Kendall's W
	(or Kendall's coefficient of concordance, KCC, (Kendall & Babington
	Smith, 1939)) for a time series.  Application to fMRI data was
	described in paper: <<Regional homogeneity approach to fMRI data
	analysis>> by Zang, Jiang, Lu, He, and Tiana (2004, NeuroImage).

	+ updated, Sept. 2012: just memory freeing stuff.
	+ updated, Dec. 2012: just to include mask, if wanted.
	+ updated, Jan. 2013: *lot* of methodology changes, in order to
                         allow mask of ROIs to be input, calc. ReHo
                         per ROI and output column of values
   + updated, Feb. 2013: for large ROIs, no longer *int* issue
                         more mask use
                         EPS_v thing sorted
   + updated, Aug. 2016: wasn't allowing for subbrik selection on input
                         -> now it does
   + updated, May, 2017: added boxes as a shape for ReHoing
   + updated, May, 2017: bug fix in checksum to find null time series
   + updated, Mar, 2020: change format of output *.vals and *.chi files,
                         if the user has input "-in_rois ...".  Will now
                         be 2 cols instead of 1:
                            ROI_label ReHo_val
   + updated, Dec, 2026: autocompress potentially censored inputs, to remove
                         all-zero volumes
*/


#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include <unistd.h>
#include <debugtrace.h>
#include "mrilib.h"    
#include "rsfc.h"    
#include "3ddata.h"    
#include <gsl/gsl_rng.h>
#include "DoTrackit.h"

void usage_ReHo(int detail) 
{
  printf(
"\n"
"  REHO/Kendall W code, written by PA Taylor (July, 2012), part of FATCAT\n"
"  (Taylor & Saad, 2013) in AFNI.\n"
"\n"
"  ReHo (regional homogeneity) is just a renaming of the Kendall's W\n"
"  (or Kendall's coefficient of concordance, KCC, (Kendall & Babington\n"
"  Smith, 1939)) for set of time series.  Application to fMRI data was\n"
"  described in paper: <<Regional homogeneity approach to fMRI data\n"
"  analysis>> by Zang, Jiang, Lu, He, and Tiana (2004, NeuroImage),\n"
"  where it was applied to the study of both task and resting state\n"
"  functional connectivity (RSFC).\n"
"  \n"
"* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *\n"
"  \n"
"  + USAGE: This program is made to read in data from 4D time series data set\n"
"         and to calculate Kendall's W per voxel using neighborhood voxels. \n"
"         Instead of the time series values themselves, Kendall's W uses the\n"
"         relative rank ordering of a 'hood over all time points to evaluate\n"
"         a parameter W in range 0-1, with 0 reflecting no trend of agreement\n"
"         between time series and 1 reflecting perfect agreement. From W, one\n"
"         can simply get Friedman's chi-square value (with degrees of freedom\n"
"         equal to `the length of the time series minus one'), so this can\n"
"         also be calculated here and returned in the second sub-brick:\n"
"         chi-sq = (N_n)*(N_t - 1)*W,   with N_dof = N_t - 1,\n"
"         where N_n is the size of neighborhood; N_t is the number of \n"
"         time points; W is the ReHo or concordance value; and N_dof is the\n"
"         number of degrees of freedom. A switch is included to have the \n"
"         chi-sq value output as a subbrick of the ReHo/W. (In estimating W,\n"
"         tied values are taken into account by averaging appropriate \n"
"         rankings and adjusting other factors in W appropriately, which \n"
"         only makes a small difference in value, but the computational time\n"
"         still isn't that bad).\n"
"\n"
"   + UPDATE, 2026-12-03: Automatic censoring of insets added.\n"
"         This program previously assumed that the inset data were either \n"
"         uncensored or previously compressed to remove all-zero volumes.\n"
"         To simplify using this program, it will now remove any all-zero\n"
"         volumes automatically before processing. For small censoring\n"
"         fractions, this likely does not matter much, but for larger\n"
"         fractions this could make a more notable difference.\n"
"\n"
"* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *\n"
"\n"
"  + COMMAND:  3dReHo -prefix PREFIX -inset FILE {-nneigh 7|19|27}    \\\n"
"                 {-chi_sq}  {-mask MASK}  {-in_rois INROIS}          \\\n"
"                 {-do_write_censor_file} \n"
"\n"
"* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *\n"
"\n"
"  + RUNNING, need to provide:\n"
"    -prefix PREFIX  :output file name part.\n"
"    -inset  FILE    :time series file. \n\n"
"    -chi_sq         :switch to output Friedman chi-sq value per voxel\n"
"                     as a subbrick.\n"
"    -do_write_censor_file :write a record of the censoring/compression\n"
"                     used into a single column 1D file, PREFIX_censor.1D.\n"
"                     There is one row per volume in the inset data:\n"
"                     1 = retained, 0 = all-zero volume removed.\n"
"    -mask   MASK    :can include a whole brain mask within which to\n"
"                     calculate ReHo. Otherwise, data should be masked\n"
"                     already.\n"
"\n"
"    -nneigh NUMBER  :number of voxels in neighborhood, inclusive; can be: \n"
"                     7   (for facewise neighbors, only),\n"
"                     19  (for face- and edge-wise neighbors),\n"
"                     27  (for face-, edge-, and node-wise neighbors).\n"
"                     The default is: 27.\n"
"    -neigh_RAD   R  :for additional voxelwise neighborhood control, the \n"
"                     radius R of a desired neighborhood can be put in; R is\n"
"                     a floating point number, and must be >1. Examples of\n"
"                     the numbers of voxels in a given radius are as follows\n"
"                     (you can roughly approximate with the ol' 4*PI*(R^3)/3\n"
"                     thing): \n"
"                             R=2.0 -> V=33,\n"
"                             R=2.3 -> V=57, \n"
"                             R=2.9 -> V=93, \n"
"                             R=3.1 -> V=123, \n"
"                             R=3.9 -> V=251, \n"
"                             R=4.5 -> V=389, \n"
"                             R=6.1 -> V=949,\n"
"                     but you can choose most any value.\n"
"    -neigh_X   A    \n"
"    -neigh_Y   B    :as if *that* weren't enough freedom, you can even have\n"
"    -neigh_Z   C     ellipsoidal volumes of voxelwise neighbors.  This is\n"
"                     done by inputing the set of semi-radius lengths you\n"
"                     want, again as floats/decimals. The 'hood is then made\n"
"                     according to the following relation:\n"
"                         (i/A)^2 + (j/B)^2 + (k/C)^2 <=1.\n"
"                     which will have approx. V=4*PI*A*B*C/3. The impetus for\n"
"                     this freedom was for use with data having anisotropic \n" 
"                     voxel edge lengths.\n"
"    -box_RAD   BR   :for additional voxelwise neighborhood control, the\n"
"                     one can make a cubic box centered on a given voxel;\n"
"                     BR specifies the number of voxels outward in a given\n"
"                     cardinal direction, so the number of voxels in the\n"
"                     volume would be as follows:\n"
"                             BR=1 -> V=27,\n"
"                             BR=2 -> V=125, \n"
"                             BR=3 -> V=343, \n"
"                     etc. In this case, BR should only be integer valued.\n"
"    -box_X   BA    \n"
"    -box_Y   BB    :as if that *still* weren't enough freedom, you can have\n"
"    -box_Z   BC     box volume neighborhoods of arbitrary dimension; these\n"
"                    values put in get added in the +/- directions of each\n"
"                    axis, so the volume in terms of number of voxels would\n"
"                    be calculated:\n"
"                          if BA = 1, BB = 2 and BC = 4, \n"
"                          then V = (1+2*1)*(1+2*2)*(1+2*4) = 135.\n"
"         --> NB: you can't mix-n-match '-box_*' and '-neigh_*' settings.\n"
"                 Mi dispiace (ma sol'un po).\n"
"\n"
"    -in_rois INROIS :can input a set of ROIs, each labelled with distinct\n"
"                     integers. ReHo will be calculated per ROI. The output\n"
"                     for this info is in a file called PREFIX_ROI_reho.vals\n"
"                     (or PREFIX_ROI_reho_000.vals, PREFIX_ROI_reho_001.vals,\n"
"                     etc. if the INROIS has >1 subbrick); if `-chi_sq'\n"
"                     values are being output, then those values for the\n"
"                     ROIs will be output in an analogously formatted\n"
"                     file called PREFIX_ROI_reho.chi (with similar\n"
"                     zeropadded numbering for multibrick input).\n"
"                     As of March, text format in the *.vals and *.chi files\n"
"                     has changed: it will be 2 columns of numbers per file,\n"
"                     with the first column being the ROI (integer) value\n"
"                     and the second column being the ReHo or Chi-sq value.\n"
"                     Voxelwise ReHo will still be calculated and output.\n"
"\n"
"  + OUTPUT: \n"
"         [A] single file with name, e.g., PREFIX+orig.BRIK, which may have\n"
"              two subbricks (2nd subbrick if `-chi_sq' switch is used):\n"
"              [0] contains the ReHo (Kendall W) value per voxel;\n"
"              [1] contains Friedman chi-square of ReHo per voxel (optional);\n"
"                  note that the number of degrees of freedom of this value\n"
"                  is the length of time series minus 1.\n"
"         [B] can get list of ROI ReHo values, as well (optional).\n"
"\n"
"* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *\n"
"\n"
"  + EXAMPLE:\n"
"       3dReHo                         \\\n"
"         -mask MASK+orig.             \\\n"
"              -inset REST+orig        \\\n"
"              -prefix REST_REHO       \\\n"
"              -neigh_RAD 2.9          \\\n"
"              -chi_sq\n"
"\n"
"* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *\n"
"\n"
"  If you use this program, please reference the introductory/description\n"
"  paper for the FATCAT toolbox:\n"
"        Taylor PA, Saad ZS (2013).  FATCAT: (An Efficient) Functional\n"
"        And Tractographic Connectivity Analysis Toolbox. Brain \n"
"        Connectivity 3(5):523-535.\n"
"____________________________________________________________________________\n"
);
	return;
}

int main(int argc, char *argv[]) {
  int i,j,k,m,n,mm;
  int iarg;
  THD_3dim_dataset *insetTIME = NULL;
  THD_3dim_dataset *outsetREHO=NULL;
  THD_3dim_dataset *MASK=NULL;
  THD_3dim_dataset *ROIS=NULL;
  char *prefix=NULL;
  char in_name[THD_MAX_NAME];
  char out_pref[THD_MAX_NAME];
  char in_mask[THD_MAX_NAME];
  char in_rois[THD_MAX_NAME];
  char out_rois[THD_MAX_NAME];
  char pref_censor[THD_MAX_NAME];

  /* navigate censoring */
  THD_3dim_dataset *insetTIME_CEN=NULL;
  int *cen_arr=NULL;
  int ncen=0;
  int tmp=0;
  int DO_WRITE_CENSOR_FILE=0;

  FILE *fout0;
  float **INDEX; // hold ranks
  int ***mskd; // define mask of where time series are nonzero
  float *KW,*chisq; // value of Kendall's W and Friedman's chi-sq of it
  double *Nties; /* record number of ties per voxel time course (as t^3-t);
                    using doubles in case there are a very large number */
  int CHI_ON = 0; // default to not output chi-sq
  int HAVE_MASK=0;
  int HAVE_ROIS=0;
  float **ROI_KW=NULL,**ROI_chisq=NULL; // if mask of ROIs is input
  int *NROI_REF=NULL,*INVROI_REF=NULL;
  int **ROI_LABELS_REF=NULL, **INV_LABELS_REF=NULL,**ROI_COUNT=NULL;
  int *LIST_OF_NEIGHS=NULL; // hold list of neighbors for indiv vox.
  int ***ROI_LISTS=NULL;

  int Nvox=-1;   // tot number vox
  int *Dim=NULL;
  int *here=NULL;
  int *ndof=NULL;
  int DUM=0;

  float NEIGH_R[3]={1.9,1.9,1.9}; //neighborhood radii
  int Rdim[3] = {0,0,0};
  int Vneigh=0;
  int **HOOD_SHAPE=NULL;
  
  int idx;
  FILE *fout1;

  int DO_SPHERE = 1;
  double checksum = 0.;

  mainENTRY("3dReHo"); machdep(); 
  
  // ****************************************************************
  // ****************************************************************
  //                    load AFNI stuff
  // ****************************************************************
  // ****************************************************************

  // INFO_message("version: NU");
	
  /** scan args **/
  if (argc == 1) { usage_ReHo(1); exit(0); }
  iarg = 1; 
  while( iarg < argc && argv[iarg][0] == '-' ){
    if( strcmp(argv[iarg],"-help") == 0 || 
        strcmp(argv[iarg],"-h") == 0 ) {
      usage_ReHo(strlen(argv[iarg])>3 ? 2:1);
      exit(0);
    }
		
    if( strcmp(argv[iarg],"-chi_sq") == 0) {
      CHI_ON=1;
      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-do_write_censor_file") == 0 ) {
      DO_WRITE_CENSOR_FILE=1;
      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-prefix") == 0 ) {
       iarg++; if( iarg >= argc )
                  ERROR_exit("Need argument after '-prefix'");

       free(prefix);  /* also handles repeated -prefix options */
       prefix = strdup(argv[iarg]);
       if( prefix == NULL )
          ERROR_exit("Could not allocate prefix.");

       if( !THD_filename_ok(prefix) )
          ERROR_exit("Illegal name after '-prefix'");

       iarg++;
       continue;
    }

    if( strcmp(argv[iarg],"-inset") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-input'");

      sprintf(in_name,"%s", argv[iarg]); 
      insetTIME = THD_open_dataset(in_name) ;
      if( insetTIME == NULL )
         ERROR_exit("Can't open time series dataset '%s'.",in_name);
      /* ... and information now extracted, below */

      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-mask") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-mask'");
      HAVE_MASK=1;

      sprintf(in_mask,"%s", argv[iarg]); 
      MASK = THD_open_dataset(in_mask) ;
      if( MASK == NULL )
        ERROR_exit("Can't open time series dataset '%s'.",in_mask);

      DSET_load(MASK); CHECK_LOAD_ERROR(MASK);
			
      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-in_rois") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-in_rois'");
			

      sprintf(in_rois,"%s", argv[iarg]); 
      ROIS = THD_open_dataset(in_rois) ;
      if( ROIS == NULL )
        ERROR_exit("Can't open time series dataset '%s'.",in_rois);

      DSET_load(ROIS); CHECK_LOAD_ERROR(ROIS);
      HAVE_ROIS=DSET_NVALS(ROIS); //number of subbricks
			
      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-nneigh") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-nneigh'");
			
      if( 27 == atoi(argv[iarg]) )
        NEIGH_R[0] = 1.9;
      else if( 19 == atoi(argv[iarg]) )
        NEIGH_R[0] = 1.7;
      else if( 7 == atoi(argv[iarg]) )
        NEIGH_R[0] = 1.1;
      else 
        ERROR_exit("Illegal after '-nneigh': need '27', '19' or '7'");

      NEIGH_R[2] = NEIGH_R[1] = NEIGH_R[0]; // sphere

      iarg++ ; continue ;
    }
		
    if( strcmp(argv[iarg],"-neigh_RAD") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-nneigh'");
      
      //INFO_message("Size of neighborhood is: %s",argv[iarg]);
      NEIGH_R[0] = atof(argv[iarg]);
      NEIGH_R[2] = NEIGH_R[1] = NEIGH_R[0]; // sphere

      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-neigh_X") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-nneigh'");
      
      //INFO_message("Size of neighborhood is: %s",argv[iarg]);
      NEIGH_R[0] = atof(argv[iarg]);

      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-neigh_Y") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-nneigh'");
      
      //INFO_message("Size of neighborhood is: %s",argv[iarg]);
      NEIGH_R[1] = atof(argv[iarg]);

      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-neigh_Z") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-nneigh'");
      
      //INFO_message("Size of neighborhood is: %s",argv[iarg]);
      NEIGH_R[2] = atof(argv[iarg]);

      iarg++ ; continue ;
    }

    // [PT: May, 2017]
    if( strcmp(argv[iarg],"-box_RAD") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-nneigh'");
      
      //INFO_message("Size of neighborhood is: %s",argv[iarg]);
      NEIGH_R[0] = (float) atoi(argv[iarg]);
      NEIGH_R[2] = NEIGH_R[1] = NEIGH_R[0]; // box
      DO_SPHERE = 0;

      iarg++ ; continue ;
    }
    if( strcmp(argv[iarg],"-box_X") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-nneigh'");
      
      //INFO_message("Size of neighborhood is: %s",argv[iarg]);
      NEIGH_R[0] = (float) atoi(argv[iarg]);
      DO_SPHERE = 0;

      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-box_Y") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-nneigh'");
      
      //INFO_message("Size of neighborhood is: %s",argv[iarg]);
      NEIGH_R[1] = (float) atoi(argv[iarg]);
      DO_SPHERE = 0;

      iarg++ ; continue ;
    }

    if( strcmp(argv[iarg],"-box_Z") == 0 ){
      iarg++ ; if( iarg >= argc ) 
                 ERROR_exit("Need argument after '-nneigh'");
      
      //INFO_message("Size of neighborhood is: %s",argv[iarg]);
      NEIGH_R[2] = (float) atoi(argv[iarg]);
      DO_SPHERE = 0;

      iarg++ ; continue ;
    }

    ERROR_message("Bad option '%s'\n",argv[iarg]) ;
    suggest_best_prog_option(argv[0], argv[iarg]);
    exit(1);
  }
	
  if (iarg < 3) {
    ERROR_message("Too few options. Try -help for details.\n");
    exit(1);
  }
	
  Dim = (int *)calloc(4,sizeof(int));

  // in case no prefix was input
  if( prefix == NULL ) {
     prefix = strdup("REHO");
     if( prefix == NULL )
        ERROR_exit("Could not allocate default prefix.");
  }

  if( DO_WRITE_CENSOR_FILE ) {
     tmp = snprintf(pref_censor,sizeof(pref_censor),"%s_censor.1D",prefix);
     if( (tmp < 0) || ((size_t)tmp >= sizeof(pref_censor)) )
        ERROR_exit("Censor output filename is too long.");
     if( !THD_ok_overwrite() && THD_is_ondisk(pref_censor) )
        ERROR_exit("Can't overwrite existing censor file '%s'",pref_censor);
  }

  /* read in and check the inset; then compress it, in case censoring was
     applied and not already filtered/compressed */
  if (insetTIME ) {     
     DSET_load(insetTIME); CHECK_LOAD_ERROR(insetTIME);
     if( !ISVALID_DSET(insetTIME) )
        ERROR_exit("Invalid inset.");

     // we will record any censoring found in cen_arr (1=uncen, 0=cen)
     ncen    = DSET_NVALS(insetTIME);
     cen_arr = (int *)calloc((size_t) ncen, sizeof(int));
     if( cen_arr == NULL )
        ERROR_exit("Could not allocate cen_arr.");

     // do the compression, after which we just use insetTIME_CEN
     tmp = THD_copy_nonzero_volumes(insetTIME, &insetTIME_CEN,
                                    cen_arr, ncen);
     if( tmp ) {
        free(cen_arr);
        ERROR_exit("Could not copy nonzero volumes from insetTIME.");
     }

     Nvox = DSET_NVOX(insetTIME_CEN) ;
     Dim[0] = DSET_NX(insetTIME_CEN); Dim[1] = DSET_NY(insetTIME_CEN);
     Dim[2] = DSET_NZ(insetTIME_CEN); Dim[3] = DSET_NVALS(insetTIME_CEN);

     if( Dim[3] < 2 )
        ERROR_exit("Need at least two nonzero volumes for ReHo.");

     INFO_message("Censor check retained %d of %d volumes.", Dim[3], ncen);

     // free original inset, and just use insetTIME_CEN
     if( insetTIME != NULL ) {
        DSET_delete(insetTIME);  /* release dataset contents */
        free(insetTIME);         /* release dataset structure */
        insetTIME = NULL;
     }
  } else{
     ERROR_message("No input dataset provided with '-inset ..'");
    exit(1);
  }


  if( (HAVE_ROIS>0) && (Nvox != DSET_NVOX(ROIS)) ) {
    ERROR_message("Data sets of `-inset' and `in_rois' have different numbers of voxels per brik!\n");
    exit(1);
  }
	
  if( (HAVE_MASK>0) && (Nvox != DSET_NVOX(MASK)) ) {
    ERROR_message("Data sets of `-inset' and `mask' have different numbers of voxels per brik!\n");
    exit(1);
  }

  if( (NEIGH_R[0]<=1) ) {
    ERROR_message("Something bad with neighbor setting: trying to set radii \n"
                  "to (%f,%f,%f) voxels won't work; can't have any radius<1. \n"
                  "Please read `-help' if necessary \n",
                  NEIGH_R[0],NEIGH_R[1],NEIGH_R[2]);
    exit(1);
  }
  else if( (NEIGH_R[2]<=1) || (NEIGH_R[1]<=1) ) {
    INFO_message("Something odd with neighborhood size; trying to set radii to:\n"
                 "(%f,%f,%f), can't have any <=1. They will be isotropically: %f",
                 NEIGH_R[0],NEIGH_R[1],NEIGH_R[2],NEIGH_R[0]);
    NEIGH_R[1]=NEIGH_R[2]=NEIGH_R[0];
  }

	
  // ****************************************************************
  // ****************************************************************
  //                    make storage
  // ****************************************************************
  // ****************************************************************

  // getting radius    
  if( DO_SPHERE ) {
     Vneigh = IntSpherVol(Rdim, NEIGH_R);
     INFO_message("Final vox neighborhood: ellipsoid with Nneigh=%d "
                  "and radii (%.3f,%.3f,%.3f).",
                  Vneigh,NEIGH_R[0],NEIGH_R[1],NEIGH_R[2]);
  }
  else {
     Vneigh = IntBoxVol(Rdim, NEIGH_R);
     INFO_message("Final vox neighborhood: box with Nneigh=%d "
                  "and radii (%.3f,%.3f,%.3f).",
                  Vneigh, NEIGH_R[0], NEIGH_R[1], NEIGH_R[2]);
  }

  // indices of sphere/ellipsoid
  HOOD_SHAPE = calloc( Vneigh,sizeof(HOOD_SHAPE));  
  for(i=0 ; i<Vneigh ; i++) 
    HOOD_SHAPE[i] = calloc(3,sizeof(int)); 

  LIST_OF_NEIGHS = (int *)calloc(Vneigh,sizeof(int)); // max of per vox

  KW = (float *)calloc(Nvox,sizeof(float)); 
  chisq = (float *)calloc(Nvox,sizeof(float)); 
  here = (int *)calloc(3,sizeof(int)); 
  ndof = (int *)calloc(1,sizeof(int)); 

  mskd = (int ***) calloc( Dim[0], sizeof(int **) );
  for ( i = 0 ; i < Dim[0] ; i++ ) 
    mskd[i] = (int **) calloc( Dim[1], sizeof(int *) );
  for ( i = 0 ; i < Dim[0] ; i++ ) 
    for ( j = 0 ; j < Dim[1] ; j++ ) 
      mskd[i][j] = (int *) calloc( Dim[2], sizeof(int) );

  Nties = (double *)calloc(Nvox, sizeof(double)); 

  // this statement will never be executed if allocation fails above
  if( (HOOD_SHAPE == NULL) || (mskd == NULL) || (KW == NULL) 
      || (here == NULL) || (Nties == NULL) || (ndof == NULL)
      || (LIST_OF_NEIGHS == NULL) ) { 
    fprintf(stderr, "\n\n MemAlloc failure.\n\n");
    exit(122);
  }
	
  // *************************************************************
  // *************************************************************
  //                    Beginning of main loops
  // *************************************************************
  // *************************************************************
	
  // make list of indices in spher shape
  if( DO_SPHERE ) 
     i = IntSpherSha(HOOD_SHAPE, Rdim, NEIGH_R);
  else
     i = IntBoxSha(HOOD_SHAPE, Rdim, NEIGH_R);

  // go through once: define data vox
  idx = 0;
  for( k=0 ; k<Dim[2] ; k++ ) 
    for( j=0 ; j<Dim[1] ; j++ ) 
      for( i=0 ; i<Dim[0] ; i++ ) {
        if( HAVE_MASK ) {
          if( THD_get_voxel(MASK,idx,0)>0 )
            mskd[i][j][k] = 1;
        }
        else {
           checksum = 0.;
           for( m=0 ; m<Dim[3] ; m++ ) 
              // [PT: May 27, 2017] fixed index 0 -> m
              checksum+= fabs(THD_get_voxel(insetTIME_CEN, idx, m));
           if( checksum > EPS_V ) 
              mskd[i][j][k] = 1;
        }
        idx+= 1; // skip, and mskd and KW are both still 0 from calloc
      }

  // save space by having ragged index only for mask
  // INDEX holds ranks
  idx = 0;
  INDEX = calloc( Nvox,sizeof(INDEX));
  for( k=0 ; k<Dim[2] ; k++ ) 
    for( j=0 ; j<Dim[1] ; j++ ) 
      for( i=0 ; i<Dim[0] ; i++ ) {
        if(mskd[i][j][k])
          INDEX[idx] = calloc(Dim[3],sizeof(float));
        else
          INDEX[idx] = calloc(1,sizeof(float));
        idx+= 1;
      }

  if( INDEX == NULL ) { 
    fprintf(stderr, "\n\n MemAlloc failure.\n\n");
    exit(122);
  }


  if(HAVE_ROIS>0) {
     
    NROI_REF = (int *)calloc(HAVE_ROIS, sizeof(int)); 
    INVROI_REF = (int *)calloc(HAVE_ROIS, sizeof(int)); 
    if( (NROI_REF == NULL) || (INVROI_REF == NULL) ) {
      fprintf(stderr, "\n\n MemAlloc failure.\n\n");
      exit(122);
    }
     
    for( i=0 ; i<HAVE_ROIS ; i++) 
      INVROI_REF[i] = (int) THD_subbrick_max(ROIS, i, 1);
     
    ROI_LABELS_REF = calloc( HAVE_ROIS,sizeof(ROI_LABELS_REF));  
    for(i=0 ; i<HAVE_ROIS ; i++) 
      ROI_LABELS_REF[i] = calloc(INVROI_REF[i]+1,sizeof(int)); 
    INV_LABELS_REF = calloc( HAVE_ROIS,sizeof(INV_LABELS_REF));  
    for(i=0 ; i<HAVE_ROIS ; i++) 
      INV_LABELS_REF[i] = calloc(INVROI_REF[i]+1,sizeof(int)); 
     
    if( (ROI_LABELS_REF == NULL) || (ROI_LABELS_REF == NULL) 
        ) {
      fprintf(stderr, "\n\n MemAlloc failure.\n\n");
      exit(123);
    }
     
    // Step 3A-2: find out the labels in the ref, organize them
    //            both backwards and forwards.
    i = ViveLeRoi(ROIS, 
                  ROI_LABELS_REF, // ordered list of ROILABEL ints, [1..M]; 
                  //    maxval is N.
                  INV_LABELS_REF, // ith values at the actual input locs;
                  //    maxval is M.
                  NROI_REF,       // M: # of ROIs per brik
                  INVROI_REF);    // N: max ROI label per brik
    if( i != 1)
      ERROR_exit("Problem loading/assigning ROI labels");
     
    ROI_KW = calloc(HAVE_ROIS,sizeof(ROI_KW)); 
    for(i=0 ; i<HAVE_ROIS ; i++) 
      ROI_KW[i] = calloc(NROI_REF[i],sizeof(float)); 
    ROI_chisq = calloc(HAVE_ROIS,sizeof(ROI_chisq)); 
    for(i=0 ; i<HAVE_ROIS ; i++) 
      ROI_chisq[i] = calloc(NROI_REF[i],sizeof(float)); 
    ROI_COUNT = calloc( HAVE_ROIS,sizeof(ROI_COUNT));  
    for(i=0 ; i<HAVE_ROIS ; i++) 
      ROI_COUNT[i] = calloc(NROI_REF[i],sizeof(int)); 

    if( (ROI_KW == NULL) || (ROI_COUNT == NULL) || (ROI_chisq == NULL)) {
      fprintf(stderr, "\n\n MemAlloc failure.\n\n");
      exit(123);
    }
	
    // find num of vox per ROI
    for( m=0 ; m<HAVE_ROIS ; m++ ) {
      idx=0;
      for( k=0 ; k<Dim[2] ; k++ ) 
        for( j=0 ; j<Dim[1] ; j++ ) 
          for( i=0 ; i<Dim[0] ; i++ ) {
            if( (THD_get_voxel(ROIS,idx,m) > 0 ) && mskd[i][j][k] ) {
              ROI_COUNT[m][INV_LABELS_REF[m][(int) THD_get_voxel(ROIS,idx,m)]-1]++;
            }
            idx++;
          }
    }
		
    // make list of vox per ROI
    ROI_LISTS = (int ***) calloc( HAVE_ROIS, sizeof(int **) );
    for ( i=0 ; i<HAVE_ROIS ; i++ ) 
      ROI_LISTS[i] = (int **) calloc( NROI_REF[i], sizeof(int *) );
    for ( i=0 ; i <HAVE_ROIS ; i++ ) 
      for ( j=0 ; j<NROI_REF[i] ; j++ ) 
        ROI_LISTS[i][j] = (int *) calloc( ROI_COUNT[i][j], sizeof(int) );
    if( ROI_LISTS == NULL ) {
      fprintf(stderr, "\n\n MemAlloc failure.\n\n");
      exit(123);
    }
	  
    // reuse this to help place list indices
    for( i=0 ; i<HAVE_ROIS ; i++ ) 
      for( j=0 ; j<NROI_REF[i] ; j++ )
        ROI_COUNT[i][j] = 0;

    for( m=0 ; m<HAVE_ROIS ; m++ ) {
      idx=0;
      for( k=0 ; k<Dim[2] ; k++ ) 
        for( j=0 ; j<Dim[1] ; j++ ) 
          for( i=0 ; i<Dim[0] ; i++ ) {
            if( (THD_get_voxel(ROIS,idx,m) > 0) && mskd[i][j][k] ) {
              mm = INV_LABELS_REF[m][(int) THD_get_voxel(ROIS,idx,m)]-1;
              ROI_LISTS[m][mm][ROI_COUNT[m][mm]] = idx;
              ROI_COUNT[m][mm]++;
            }
            idx++;
          }
    }
  }	

  // calculate ranks
  idx=0;
  for( k=0 ; k<Dim[2] ; k++ ) 
    for( j=0 ; j<Dim[1] ; j++ ) 
      for( i=0 ; i<Dim[0] ; i++ ) {
        if( mskd[i][j][k] ) {
          DUM = CalcRanksForReHo(INDEX[idx],idx,insetTIME_CEN,Nties,Dim[3]);
        }
        idx++;
      }
  
  
  idx = 0;
  // calculate KendallW for each voxel
  for( k=0 ; k<Dim[2] ; k++ ) 
    for( j=0 ; j<Dim[1] ; j++ ) 
      for( i=0 ; i<Dim[0] ; i++ ) {
        if(mskd[i][j][k]) {
          here[0] = i; here[1] = j; here[2] = k; 
          m = FindVoxHood(LIST_OF_NEIGHS,HOOD_SHAPE,here,Dim,mskd,Vneigh,ndof);
          KW[idx] = ReHoIt(LIST_OF_NEIGHS,INDEX,Nties,Dim,
                           ndof);
          chisq[idx] = ndof[0]*(Dim[3]-1.0)* KW[idx];
        }
        idx+=1;
      }

  // ROI values
  if(HAVE_ROIS>0) {
		
    for(i=0 ; i<HAVE_ROIS ; i++) 
      for( j=0 ; j<NROI_REF[i] ; j++ ) {
        ndof[0]=ROI_COUNT[i][j];
        //printf("ROILABEL [ndof]: %d   %d\n", 
        //ROI_LABELS_REF[i][j+1], ndof[0]);
        ROI_KW[i][j] = ReHoIt(ROI_LISTS[i][j],INDEX,Nties,Dim,
                              ndof);
        ROI_chisq[i][j] = ndof[0]*(Dim[3]-1.0)* ROI_KW[i][j];
      }
  }
  
  // **************************************************************
  // **************************************************************
  //                 Store and output
  // **************************************************************
  // **************************************************************
	
  outsetREHO = EDIT_empty_copy( insetTIME_CEN ) ; 

  EDIT_dset_items( outsetREHO,
                   ADN_datum_all , MRI_float , 
                   ADN_ntt       , 1+CHI_ON, 
                   ADN_nvals     , 1+CHI_ON,
                   ADN_prefix    , prefix ,
                   ADN_none ) ;

  if( !THD_ok_overwrite() && THD_is_ondisk(DSET_HEADNAME(outsetREHO)) )
    ERROR_exit("Can't overwrite existing dataset '%s'",
               DSET_HEADNAME(outsetREHO));
  EDIT_substitute_brick(outsetREHO, 0, MRI_float, KW); 
  KW=NULL;
  if(CHI_ON){
    EDIT_substitute_brick(outsetREHO, 1, MRI_float, chisq); 
    chisq=NULL;
  }
  EDIT_BRICK_LABEL(outsetREHO,0,"ReHo");      
  if(CHI_ON) 
    EDIT_BRICK_LABEL(outsetREHO,1,"frchisq");      
  THD_load_statistics(outsetREHO);
  tross_Make_History("3dReHo", argc, argv, outsetREHO);

  if( DO_WRITE_CENSOR_FILE ) {
     fout1 = fopen_maybe(pref_censor);
     if( fout1 == NULL )
        ERROR_exit("Could not open censor file '%s'",pref_censor);

     for( n=0 ; n<ncen ; n++ )
        fprintf(fout1,"%d\n",cen_arr[n]);

     if( (fflush(fout1) != 0) || ferror(fout1) ) {
        fclose_maybe(fout1);
        ERROR_exit("Could not write censor file '%s'",pref_censor);
     }
     fclose_maybe(fout1);
     fout1=NULL;
     INFO_message("Wrote censor file: %s",pref_censor);
  }

  THD_write_3dim_dataset(NULL, NULL, outsetREHO, True);

  if(HAVE_ROIS>0) {
     for(i=0 ; i<HAVE_ROIS ; i++) {
        if ( HAVE_ROIS == 1 ) 
           sprintf(out_rois,"%s_ROI_reho.vals", prefix); 
        else
           sprintf(out_rois,"%s_ROI_reho_%03d.vals", prefix, i); 
        if( (fout1 = fopen(out_rois, "w")) == NULL) {
           fprintf(stderr, "Error opening file %s.",out_rois);
           exit(19);
        }
        fprintf(fout1,"%10s     %10s\n", "# ROI", "ReHo_val");

        for( j=0 ; j<NROI_REF[i] ; j++ ) 
           fprintf(fout1,"%10d     %10.4f\n", 
                   ROI_LABELS_REF[i][j+1], 
                   ROI_KW[i][j]);
        fclose(fout1);    
     }

     if(CHI_ON){
        for(i=0 ; i<HAVE_ROIS ; i++) {
           if ( HAVE_ROIS == 1 ) 
              sprintf(out_rois,"%s_ROI_reho.chi", prefix); 
           else
              sprintf(out_rois,"%s_ROI_reho_%03d.chi", prefix, i); 
           if( (fout1 = fopen(out_rois, "w")) == NULL) {
              fprintf(stderr, "Error opening file %s.",out_rois);
              exit(19);
           }
           fprintf(fout1,"%10s     %10s\n", "# ROI", "ReHo_chi");
           
           for( j=0 ; j<NROI_REF[i] ; j++ ) 
              fprintf(fout1,"%10d     %10.4f\n", 
                      ROI_LABELS_REF[i][j+1], 
                      ROI_chisq[i][j]);
           fclose(fout1);    
        }
     }
  }
  
  INFO_message("ReHo (Kendall's W) calculated.");
  if(CHI_ON)
    INFO_message("Friedman chi-sq of W calculated (%d deg of freedom per vox)",
                 Dim[3]-1);

  // ************************************************************
  // ************************************************************
  //                    Freeing
  // ************************************************************
  // ************************************************************

  if( insetTIME_CEN != NULL ) {
     DSET_delete(insetTIME_CEN);  /* release dataset contents */
     free(insetTIME_CEN);         /* release dataset structure */
     insetTIME_CEN = NULL;
  }

  if( cen_arr ) {
     free(cen_arr);
     cen_arr = NULL;
  }

  DSET_delete(outsetREHO);
  DSET_delete(MASK);
  DSET_delete(ROIS);
  free(KW); 
  free(chisq);
  free(here);
  free(MASK);
  free(ROIS);
	
  for(i=0 ; i<Vneigh ; i++) 
    free(HOOD_SHAPE[i]);
  free(HOOD_SHAPE);


  for( i=0 ; i<Dim[0] ; i++) 
    for( j=0 ; j<Dim[1] ; j++) {
      free(mskd[i][j]);
    }
  for( i=0 ; i<Dim[0] ; i++) {
    free(mskd[i]);
  }
  for( i=0 ; i<Nvox ; i++) 
    free(INDEX[i]);
	
  free(INDEX);
  free(mskd);
  free(Nties);
  free(ndof);

  free(Dim); // need to free last because it's used for other arrays...
  free(outsetREHO);
  free(prefix);
  free(LIST_OF_NEIGHS);

  if(HAVE_ROIS >0) {
		
    for( i=0 ; i<HAVE_ROIS ; i++) {
      for( j=0 ; j<NROI_REF[i] ; j++) 
        free(ROI_LISTS[i][j]);
      free(ROI_LISTS[i]);
      free(ROI_KW[i]);
      free(ROI_chisq[i]);
      free(ROI_LABELS_REF[i]);
      free(INV_LABELS_REF[i]);
      free(ROI_COUNT[i]);
    }
    free(ROI_LISTS);
    free(ROI_KW);
    free(ROI_chisq);
    free(ROI_LABELS_REF);
    free(INV_LABELS_REF);
    free(ROI_COUNT);
    free(NROI_REF);
    free(INVROI_REF);
  }
	
  return 0;
}

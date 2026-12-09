
/** cf. afni_history.h **/

#include "afni_history.h"

/*  (for starting a new file, search for CHANGE)

    basic format: 3-field date, user, program_name, impact_level,
                  short description without newline
                  (optional) long description with intermediate newlines

    copy entire section: { ... } ,

    Notes: - months are JAN ... DEC (see afni_history.h)

           - levels are :
                    MICRO           - users don't see
                    MINOR           - small effect on users
                    MAJOR           - larger effect on users
                    SUPER           - important changes, like new programs
                    SUPERDUPER      - we expect users to know

           - types are:
                    TYPE_GENERAL    - unspecified update type
                    TYPE_NEW_PROG   - new program
                    TYPE_NEW_OPT    - new program option
                    TYPE_NEW_ENV    - new environment variable or change
                    TYPE_BUG_FIX    - bug fix
                    TYPE_MODIFY     - a change (not new, not a fix)
                    TYPE_ENHANCE    - general improvement
                    TYPE_REMOVE     - deleted
                    TYPE_REINSTATE  - un-deleted

           - PLEASE, stick to what fits on an 80 column terminal
           - it may be nice to put the newest entries at the top
           - leave the last "99, NULL" entry as it is

 -- examples (newest at top) --

 { 30 , FEB , 2008 , GC , "3dLME.R" , SUPERDUPER , TYPE_NEW_OPT ,
   "added the ability for it to write the paper, too" ,
   NULL
 } ,

 { 19 , FEB , 2008 , GC , "my_program" , SUPER , TYPE_NEW_PROG ,
   "short description of change" ,
   "(optional) description of where to get more information\n"
   "   - with newlines, if you babble for multiple lines\n"
   "   (but none at the end)"
 } ,

 { 99,99,99, NULL,NULL, 99,99, NULL,NULL}

*/

afni_history_struct others_history[] = {

 { 3, NOV , 2026 , OC , "afni-general" , MAJOR , TYPE_BUG_FIX,
   "Fix NIfTI time-axis consistency and failed-write status reporting.",
   "Keep time axis consistent with sub-bricks; 3dvolreg fails on write\n"
   "errors.\n"
   "Contributed by cindykrafft.\n"
},

{ 3, NOV , 2026 , OC , "3dTstat" , MAJOR , TYPE_BUG_FIX,
   "Fix several statistical calculations.",
   "Correct DW denominator, tdiff detrending conventions and nzmean NaNs.\n"
   "Contributed by cindykrafft.\n"
},

{ 26, OCT , 2026 , OC , "afni-general" , MAJOR , TYPE_BUG_FIX,
   "Fix statistical edge cases in 3dttest++ and 3dGroupInCorr.",
   "Paired zskip zeroing, BminusA negation slots and t-to-z saturation.\n"
   "Contributed by cindykrafft.\n"
},

{ 26, OCT , 2026 , OC , "3dBrickStat" , MAJOR , TYPE_BUG_FIX,
   "Fix automask scan truncation and absolute-value integer truncation.",
   "Correct the voxel scan and absolute-value handling.\n"
   "Contributed by cindykrafft.\n"
},

{ 26, OCT , 2026 , OC , "3dmaskave" , MINOR , TYPE_BUG_FIX,
   "Fix one-past-end reads at extreme percentiles.",
   "Also affects the underlying mri_percents routines.\n"
   "Contributed by cindykrafft.\n"
},

{ 26, OCT , 2026 , OC , "afni-general" , MINOR , TYPE_BUG_FIX,
   "Fix assorted numerical and indexing errors.",
   "Affects armacor, 3dXClustSim, edt_coerce, 3dpc and 3dDWItoDT.\n"
   "Contributed by cindykrafft.\n"
},

{ 1, OCT , 2026 , OC , "afni-general" , MINOR , TYPE_ENHANCE,
   "Allow building ptaylor programs without SUMA and X.",
   "Contributed by octomike.\n"
},

{ 5, SEP , 2026 , OC , "afni-general" , MINOR , TYPE_BUG_FIX,
   "Fix an incompatible-pointer-types build error.",
   "Contributed by ghisvail.\n"
},

{ 28, AUG , 2026 , OC , "3dReHo" , MAJOR , TYPE_BUG_FIX,
   "Fix rank tie handling in CalcRanksForReHo.",
   "Correct rank tie handling in the affected cases.\n"
   "Contributed by cindykrafft.\n"
},

{ 27, AUG , 2026 , OC , "3dReHo" , MAJOR , TYPE_BUG_FIX,
   "Correct ties at the end of the ranked values.",
   "Contributed by kevindtran1.\n"
},

{ 27, OCT , 2023 , OC , "@chauffeur_afni" , MINOR , TYPE_BUG_FIX,
   "Fix func_resample flag logic.",
   "Correct resampling-option handling.\n"
   "Contributed by kmorwood.\n"
},

{ 21, JUN , 2022 , OC , "open_apqc.py" , MAJOR , TYPE_NEW_PROG,
   "Add a program for opening and serving APQC HTML pages.",
   "Also update APQC HTML JavaScript; developed with T Hanayik.\n"
   "Contributed by hanayik.\n"
},

{ 5, APR , 2022 , OC , "afni-general" , MINOR , TYPE_ENHANCE,
   "Add support for reading out an atlas label table.",
   "Contributed by schoffelen.\n"
},

{ 11, JAN , 2022 , OC , "3dDiff" , MAJOR , TYPE_NEW_PROG,
   "Add 3dDiff.",
   "Contributed by jbteves.\n"
},

{ 21, JUN , 2021 , OC , "SurfLayers" , MAJOR , TYPE_NEW_PROG,
   "Add SurfLayers and quickspecSL.",
   "Contributed by samtorrisi.\n"
},

{ 18, JUN , 2021 , OC , "@Install_SURFLAYERS_DEMO1" , MINOR , TYPE_GENERAL,
   "Add an installer for the SurfLayers demonstration.",
   "Help and temporary placeholder data are in place; full demo data to\n"
   "follow.\n"
   "Contributed by samtorrisi.\n"
},

{ 26, FEB , 2021 , OC , "3dMEPFM" , MINOR , TYPE_MODIFY,
   "Load genlasso only when rho differs from zero.",
   "Contributed by eurunuela.\n"
},

{ 20, FEB , 2021 , OC , "3dMEPFM" , MINOR , TYPE_ENHANCE,
   "Add an integration operator.",
   "Contributed by eurunuela.\n"
},

{ 21, FEB , 2019 , OC , "3dMEPFM" , MAJOR , TYPE_NEW_PROG,
   "Add multiecho sparse paradigm-free mapping/deconvolution.",
   "R program for multiecho FMRI data.\n"
   "Contributed by C Caballero Gaudes.\n"
},

 { 99,99,99, NULL,NULL, 99,99, NULL,NULL}  /** the end (do not delete) **/

} ;

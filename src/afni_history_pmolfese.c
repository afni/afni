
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

afni_history_struct pmolfese_history[] = {

 { 20, NOV , 2026 , PJM , "3dInSync" , MINOR , TYPE_NEW_OPT,
   "Add '-window_taper' for boxcar or Hann temporal weights.",
   "Apply tapering to windowed Pearson correlations, including resampling.\n"
},

{ 19, NOV , 2026 , PJM , "3dInSync" , MAJOR , TYPE_ENHANCE,
   "Expand missing-data handling for ISC estimation and inference.",
   "Add pairwise overlap, bounded interpolation, coverage counts and\n"
   "descriptive cross-group summaries.\n"
},

{ 19, NOV , 2026 , PJM , "3dMVPA" , MINOR , TYPE_ENHANCE,
   "Check class coverage across subjects, runs and validation folds.",
   "Report missing training classes before fitting; do not silently drop\n"
   "folds.\n"
},

{ 19, NOV , 2026 , PJM , "1dXmatTool" , MINOR , TYPE_NEW_OPT,
   "Add '-drop_censored_trials' for zero-support IM trials.",
   "Keep original trial identities in manifests; report exclusions and\n"
   "support.\n"
},

{ 10, NOV , 2026 , PJM , "3dSRM" , MAJOR , TYPE_BUG_FIX,
   "Use independent cold starts for leave-one-subject-out validation.",
   "Avoid influence from a full-model warm start; add '-loso_start'\n"
   "control.\n"
},

{ 5, NOV , 2026 , PJM , "3dInSync" , MAJOR , TYPE_NEW_OPT,
   "Add sliding-window, run and block-based ISC workflows.",
   "Include Xmat-based selection, block summaries, temporal nulls and 3dISC\n"
   "model/export scripts.\n"
},

{ 5, NOV , 2026 , PJM , "3dMVPA" , MAJOR , TYPE_NEW_OPT,
   "Add time-resolved classification of trial datasets.",
   "Use '-time_resolved', with optional explicit or regularly spaced\n"
   "latencies.\n"
},

{ 5, NOV , 2026 , PJM , "3dMVPA" , MAJOR , TYPE_ENHANCE,
   "Train, save and apply fitted ridge or logistic models.",
   "Add '-train_only' and dataset application for saved model pipelines.\n"
},

{ 5, NOV , 2026 , PJM , "1dXmatTool" , MINOR , TYPE_NEW_OPT,
   "Report TRs selected from a design matrix with '-show_trs'.",
   "Support run/column selection, thresholding and time-window\n"
   "restrictions.\n"
},

{ 5, NOV , 2026 , PJM , "afni-general" , MICRO , TYPE_GENERAL,
   "Add shared guidance for AI coding agents.",
   "Repository development guidance, in AGENTS.md.\n"
},

{ 2, NOV , 2026 , PJM , "3dRSA" , MAJOR , TYPE_BUG_FIX,
   "Correct metric-specific noise-ceiling estimation and aggregation.",
   "Normalize/rank pooled RDMs appropriately and use Fisher-z aggregation.\n"
},

{ 29, OCT , 2026 , PJM , "3dMVPA" , MAJOR , TYPE_ENHANCE,
   "Expand continuous prediction and classification methods.",
   "Add elastic net, PLS, SVR, banded ridge and logistic classification.\n"
},

{ 29, OCT , 2026 , PJM , "3dMVPA" , MAJOR , TYPE_ENHANCE,
   "Add nested tuning, PCA and cross-domain transfer workflows.",
   "Keep feature selection, nuisance adjustment and tuning within training\n"
   "data.\n"
},

{ 28, OCT , 2026 , PJM , "1dXmatTool" , SUPER , TYPE_NEW_PROG,
   "Add a tool to inspect, validate and split AFNI design matrices.",
   "Select columns/runs, compare matrices and export trial/beta manifests.\n"
},

{ 28, OCT , 2026 , PJM , "3dInSync" , MINOR , TYPE_BUG_FIX,
   "Preserve input view and template-space information in output.",
   "Use the mask view/space when it overrides the input view.\n"
},

{ 28, OCT , 2026 , PJM , "1dplot.py" , MINOR , TYPE_ENHANCE,
   "Add RSA-specific plots.",
   "Add histogram, scatter and heatmap modes, with reference lines and\n"
   "labeled/colored vertical markers.\n"
},

{ 23, OCT , 2026 , PJM , "3dRSA" , MAJOR , TYPE_ENHANCE,
   "Add design-matrix-driven, runwise RSA and grouped model RDMs.",
   "Support Xmat inputs, compact pattern storage and partial/model\n"
   "contrasts.\n"
},

{ 22, OCT , 2026 , PJM , "3dMVPA" , MINOR , TYPE_ENHANCE,
   "Read 3dLSS trial estimates through design-matrix metadata.",
   "Improve the link between LSS trial ordering and MVPA sample tables.\n"
},

{ 15, OCT , 2026 , PJM , "3dMVPA" , MAJOR , TYPE_ENHANCE,
   "Expand classification with ridge, SVM and LDA methods.",
   "Include grouped nested validation, tuning and coefficient output.\n"
},

{ 13, OCT , 2026 , PJM , "afni-general" , MINOR , TYPE_BUG_FIX,
   "Make 3dRSA and 3dInSync OpenMP code build with older compilers.",
   "Adjust loop structure and compiler pragmas for the AFNI Linux builders.\n"
},

{ 12, OCT , 2026 , PJM , "3dMVPA" , SUPER , TYPE_NEW_PROG,
   "Add table-driven multivariate pattern analysis.",
   "Start classification/validation for ROI, searchlight and surface data.\n"
},

{ 11, OCT , 2026 , PJM , "3dSRM" , MAJOR , TYPE_ENHANCE,
   "Reduce memory use with exact per-subject data compression.",
   "Enable '-compress' by default for tall inputs; keep '-no_compress'\n"
   "control.\n"
},

{ 10, OCT , 2026 , PJM , "3dSRM" , SUPER , TYPE_NEW_PROG,
   "Add Shared Response Model fitting and model-application workflows.",
   "Support time/item data, censoring, saved models and held-out scoring.\n"
},

{ 8, OCT , 2026 , PJM , "3dInSync" , MAJOR , TYPE_ENHANCE,
   "Reduce memory use and expand ROI/edge output controls.",
   "Use in-mask storage; add '-roi_only' and '-float16' processing choices.\n"
},

{ 2, OCT , 2026 , PJM , "MapIcosahedron" , MINOR , TYPE_ENHANCE,
   "Improve closest-node searches and output-path handling.",
   "Speed up lookup, guard cell-boundary cases and add '-classic'; fix\n"
   "absolute prefixes, spec references and MI.1D header comments.\n"
},

{ 26, SEP , 2026 , PJM , "3dInSync" , MINOR , TYPE_NEW_OPT,
   "Add zero-volume censoring and missing-data controls.",
   "Combine '-zcensor' with explicit censor vectors and missingness checks.\n"
},

{ 21, SEP , 2026 , PJM , "3dInSync" , SUPER , TYPE_NEW_PROG,
   "Add intersubject correlation estimation and resampling workflows.",
   "Include pairwise/leave-one-out ISC, group/condition tests and ROI\n"
   "outputs.\n"
},

{ 17, SEP , 2026 , PJM , "3dRSA" , MINOR , TYPE_NEW_OPT,
   "Add '-zcensor' for continuous intersubject RSA correlations.",
   "Omit all-zero frames locally for each subject pair; check option\n"
   "limits.\n"
},

{ 8, SEP , 2026 , PJM , "1dTrdm" , MINOR , TYPE_ENHANCE,
   "Expand temporal RDM output for multimodal analyses.",
   "Write model-series output and support subject-specific temporal\n"
   "matrices.\n"
},

{ 8, SEP , 2026 , PJM , "3dRSA" , MINOR , TYPE_NEW_OPT,
   "Accept subject-specific temporal models and model datasets.",
   "Extend comparisons between imaging data and other temporal modalities.\n"
},

{ 1, SEP , 2026 , PJM , "SurfClustSim" , SUPER , TYPE_NEW_PROG,
   "new SurfClustSim program, a faster replacement for "
   "slow_surf_clustsim.py",
   "C-based surface cluster simulations with ACF/mask controls and\n"
   "compatibility choices for earlier slow_surf_clustsim.py workflows.\n"
},

{ 31, AUG , 2026 , PJM , "3dRSA" , SUPER , TYPE_NEW_PROG,
   "Add Representational Similarity Analysis for AFNI datasets.",
   "Include condition/intersubject models, ROI/searchlight/surface analyses\n"
   "and model/inference output.\n"
},

{ 31, AUG , 2026 , PJM , "1dTrdm" , SUPER , TYPE_NEW_PROG,
   "Add temporal representational dissimilarity matrix analysis.",
   "Build and compare temporal RDMs, including windowed and cross-time\n"
   "modes.\n"
},

{ 20, AUG , 2026 , PJM , "SurfFWHM" , MAJOR , TYPE_NEW_OPT,
   "Add '-acf' to estimate surface spatial autocorrelation.",
   "Fit the mixed Gaussian/exponential model using geodesic distances.\n"
},

{ 20, AUG , 2026 , PJM , "afni-general" , MINOR , TYPE_BUG_FIX,
   "Fix CMake linking and source packaging for Gaussian/Remez libraries.",
   "Include zgaussian sources and remez.c in builds and packaged source\n"
   "trees.\n"
},

{ 20, AUG , 2026 , PJM , "3dShuffle" , MAJOR , TYPE_BUG_FIX,
   "Correct signed p-to-z conversion and zero-variance statistics.",
   "Avoid exaggerated one-tailed z values and false nulls for constant\n"
   "effects; correct tail-specific comparisons.\n"
},

{ 20, AUG , 2026 , PJM , "3dShuffle" , MINOR , TYPE_NEW_OPT,
   "Add bisided testing with separate tail-specific null distributions.",
   "Correct each tail separately and put p values on the bisided test\n"
   "scale.\n"
},

{ 27, JUL , 2026 , PJM , "3dShuffle" , MINOR , TYPE_NEW_OPT,
   "Add '-brickwise' input for combined multi-volume datasets.",
   "Treat selected sub-bricks as the input observations for permutation\n"
   "tests.\n"
},

{ 25, JUL , 2026 , PJM , "3dShuffle" , MAJOR , TYPE_ENHANCE,
   "Expand one- and two-sample permutation tests.",
   "Support sign flipping/relabeling, exact/random modes and variance\n"
   "choices.\n"
},

{ 24, JUL , 2026 , PJM , "3dShuffle" , SUPER , TYPE_NEW_PROG,
   "Add voxelwise permutation testing with max-statistic correction.",
   "Write effect/statistic maps with uncorrected and familywise p/z\n"
   "outputs.\n"
},

{ 19, MAY , 2026 , PJM , "afni-general" , MINOR , TYPE_ENHANCE,
   "Improve CMake setup for Apple Silicon and Homebrew toolchains.",
   "Detect Homebrew paths, allow separate GLU settings and accept newer\n"
   "GCC.\n"
},

{ 11, MAY , 2026 , PJM , "suma" , MINOR , TYPE_BUG_FIX,
   "Initialize GLUT for right-click context-menu text on ARM macOS.",
   "Restore the initialization needed by XQuartz GLUT bitmap-width calls.\n"
},

{ 16, NOV , 2022 , PJM , "afni-general" , MINOR , TYPE_BUG_FIX,
   "Update the OmicCircos package installer for R 4.",
   "Revise package-installation handling for the newer R version.\n"
},

{ 8, NOV , 2022 , PJM , "afni-general" , MINOR , TYPE_ENHANCE,
   "Add a macOS 13 Ventura ARM/clang Makefile.",
   "Provide the platform build configuration.\n"
},

 { 99,99,99, NULL,NULL, 99,99, NULL,NULL}  /** the end (do not delete) **/

} ;

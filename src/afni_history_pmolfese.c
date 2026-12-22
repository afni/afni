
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

/* PR #1077 */
{ 21, DEC , 2026 , PJM , "thd_niftiwrite.c" , MINOR , TYPE_BUG_FIX,
   "Fix NIfTI qform offsets when cardinal and real origins differ.",
   "Copy qform offsets from the real affine when writing NIfTI-1/2.\n"
   "This fixes an origin mismatch with the sform after operations such\n"
   "as 3drefit -oblique_recenter_raw followed by NIfTI export.\n"
   "Voxel values, the sform, and native AFNI HEAD/BRIK are unchanged."
} ,

{ 19, DEC , 2026 , PJM , "3dCIFTI" , SUPER , TYPE_NEW_PROG,
   "Inspect, split and create two-axis CIFTI-2 files for AFNI and SUMA.",
   "Query timing, map names and coverage without reading the data matrix.\n"
   "Write surface data to GIFTI and voxel data to NIfTI without resampling.\n"
   "Coverage masks distinguish measured zeros from omitted locations.\n"
   "Keep a separate label table for each dense label map.\n"
   "Create dense files using a master or explicit surface and volume masks.\n"
   "Export parcel data and named signals to AFNI 1D or TSV files. Extract\n"
   "connectivity maps by parcel or by seed vertex, voxel or matrix index."
} ,

{ 10, DEC , 2026 , PJM , "3dMVPA" , MINOR , TYPE_ENHANCE,
   "Add feature centering and improve near-square SVM/SVR and ridge fits.",
   "Use -scale feature_center to subtract each predictor's training mean\n"
   "in every CV split while preserving units. Saved models retain the means.\n"
   "Use Newton-CG for SVM/SVR with up to two features per training row.\n"
   "Give slow wider fits a Newton fallback within the iteration limit.\n"
   "Reuse ridge SVD factors across tiny penalties on the same design.\n"
   "Cap elastic-net warm starts at 10% of the total sweep budget and report\n"
   "warm and final sweeps separately. For upper-tail permutation maps,\n"
   "p=1 gives Z=0 and p=0.05 gives Z=1.96 with absolute AFNI thresholding.\n"
   "Document NaN-preserving NIfTI imports."
} ,

{ 10, DEC , 2026 , PJM , "3dInSync" , MAJOR , TYPE_BUG_FIX,
   "Fix leave-one-out bootstrap intervals and pair counts for flat series.",
   "Resample observed subject scores for leave-one-out (LOO) intervals so\n"
   "duplicate draws cannot put a subject in its own reference. Exclude\n"
   "undefined correlations from pairwise ISC and its reported count. Write\n"
   "a mask for each whole-input 3dISC fit requiring all modeled pairs and\n"
   "report excluded voxels. Document nan for undefined matrix entries.\n"
   "Keep LOO references in double precision and clamp correlations to\n"
   "+/-0.999999 before the Fisher transform. Upper-tail Z maps now match\n"
   "3dMVPA: p=1 gives Z=0. For p=0.05 use 1.96 with absolute AFNI\n"
   "thresholding in place of the old positive-tail cutoff of 1.645.\n"
   "Empirical probabilities are unchanged. Record that LOO bootstrap\n"
   "intervals condition on the observed references. Clarify float16 rank\n"
   "ties, edge normalization and NaN-preserving NIfTI input."
} ,

{ 10, DEC , 2026 , PJM , "3dNIFTItoInfinityAndBeyond" , SUPER , TYPE_NEW_PROG,
   "Handle non-finite NIfTI values: validity masks and NaN preservation.",
   "Read scalar 3D or 4D float32/float64 .nii and .nii.gz images.\n"
   "Apply NIfTI scaling once and write float32 bricks so programs such as\n"
   "3dInSync can distinguish missing samples from genuine zeros.\n"
   "Use AFNI_FLOATSCAN=NO when reading the resulting HEAD/BRIK. Document\n"
   "the standard -overwrite option in the help. Write a 3D validity mask\n"
   "with -mask, or exclude voxels non-finite at any TR with -mask_all.\n"
   "Use 3dcopy for routine NIfTI-to-AFNI conversion."
} ,

/* PR #1067 */
{ 9, DEC , 2026 , PJM , "3dRSA" , MAJOR , TYPE_BUG_FIX,
   "Fix numerical instability, tied contrasts and permutation inference.",
   "Use double accumulation for affected similarities and model fits;\n"
   "check design rank and nonnegative ridge convergence. Preserve identity\n"
   "draws and tied rank contrasts in permutation counts. Diagnose undefined\n"
   "observed statistics and propagate failed fits and resampling draws.\n"
   "Correct p-to-z conversion and retain float precision in exported RDMs.\n"
   "Add -model_step for explicitly declared decimal measurement grids."
} ,

{ 9, DEC , 2026 , PJM , "3dMVPA" , MAJOR , TYPE_BUG_FIX,
   "Fix solver stability, permutation inference and undefined metric maps.",
   "Improve SVM/SVR, elastic-net, logistic and ill-conditioned ridge fits\n"
   "with scale-aware convergence checks and preprocessing. Use permutation\n"
   "slot zero for observed classification scores; keep null denominators\n"
   "fixed and exclude undefined inference from spatial correction families.\n"
   "Use synchronized min-p FWE for encoding MAE/RMSE across response units.\n"
   "Append per-metric and global validity maps for continuous outputs;\n"
   "use neutral probability backgrounds and AFNI-calibrated Z maps."
} ,

/* PR #1048 */
{ 20, NOV , 2026 , PJM , "3dInSync" , MINOR , TYPE_NEW_OPT,
   "Add '-window_taper' for boxcar or Hann temporal weights.",
   "Add -window_taper boxcar|hann, retaining boxcar as the default.\n"
   "Use weighted correlations with weights at original window positions\n"
   "after censoring; apply tapering to pairwise/LOO and resampling."
} ,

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

/* PR #1047 */
 { 19 , NOV , 2026 , PJM , "1dXmatTool" , MICRO , TYPE_GENERAL ,
   "expand help for run-wise 3dLSS workflows" ,
   "Add Bash and tcsh examples for validation, run splitting and 3dLSS;\n"
   "explain how IMVolume maps trials to run-local output beta volumes."
 } ,

/* PR #1044 */
 { 19 , NOV , 2026 , PJM , "thd_regression" , MICRO , TYPE_GENERAL ,
   "add shared regression routines for predictive modeling" ,
   "Add thd_regression.c/.h and thd_regression_internal.h, extracting\n"
   "reusable regression routines from thd_mvpa. Separate dataset-independent\n"
   "ridge, elastic-net, banded-ridge, PLS and SVR estimators from MVPA\n"
   "workflow code, with common fitting, prediction and coefficient APIs.\n"
   "MVPA uses these shared estimators, making the numerical routines\n"
   "available to other analysis programs without duplicating model code."
 } ,

/* PR #1039 */
{ 10, NOV , 2026 , PJM , "3dSRM" , MAJOR , TYPE_BUG_FIX,
   "Use independent cold starts for leave-one-subject-out validation.",
   "Correct leave-one-out evaluation that could inflate error, with\n"
   "leave-one-subject-out fixes, updated help examples and tests.\n"
   "Use independent cold starts for LOSO validation to avoid full-model\n"
   "warm-start influence; add -loso_start control."
} ,

/* PR #1035 */
 {  9 , NOV , 2026 , PJM , "1dXmatTool" , MINOR , TYPE_BUG_FIX ,
   "improve design diagnostics and preserve retained-row counts" ,
   "Clarify censoring, zero-support, cross-run and event-mismatch messages.\n"
   "Add support/peak ratios and per-run IM counts in text and JSON;\n"
   "preserve retained-row counts in reports and summarize failures."
 } ,

/* PR #1030 */
{ 5, NOV , 2026 , PJM , "3dInSync" , MAJOR , TYPE_NEW_OPT,
   "Add sliding-window, run and block-based ISC workflows.",
   "Add thd_insync_select.c/.h, thd_insync_model.c/.h, and\n"
   "thd_insync_infer.c/.h for selection, model fitting, and inference\n"
   "in windowed intersubject analyses. Build on the earlier separation of\n"
   "the command driver and numerical summaries, sharing temporal-selection\n"
   "rules across estimation and resampling. This provides the foundation\n"
   "for subsequent window tapering.\n"
   "Include Xmat selection, block summaries, temporal nulls and 3dISC\n"
   "model/export scripts."
} ,

/* PR #1030 */
{ 5, NOV , 2026 , PJM , "3dMVPA" , MAJOR , TYPE_NEW_OPT,
   "Add time-resolved classification of trial datasets.",
   "Add -time_resolved for independent classification at each latency\n"
   "in volume or surface epochs, reusing trial folds and neighborhoods.\n"
   "Refit learned transforms and tuning at each latency; support explicit\n"
   "time axes and write per-latency score buckets and temporal audit rows.\n"
   "Extend thd_sampleset to represent whole trial epochs while preserving\n"
   "trial identities, so existing spatial and classification machinery\n"
   "can be reused at each latency."
} ,

{ 5, NOV , 2026 , PJM , "3dMVPA" , MAJOR , TYPE_ENHANCE,
   "Train, save and apply fitted ridge or logistic models.",
   "Add '-train_only' and dataset application for saved model pipelines.\n"
},

{ 5, NOV , 2026 , PJM , "1dXmatTool" , MINOR , TYPE_NEW_OPT,
   "Report TRs selected from a design matrix with '-show_trs'.",
   "Support run/column selection, thresholding and time-window\n"
   "restrictions.\n"
},

/* PR #1031 */
{ 5, NOV , 2026 , PJM , "afni-general" , MICRO , TYPE_GENERAL,
   "Add shared guidance for AI coding agents.",
   "Document repository conventions, scientific correctness, build and\n"
   "validation requirements, and AI-assistance disclosure guidance."
} ,

/* PR #1023 */
{  3 , NOV , 2026 , PJM , "thd_progress" , MICRO , TYPE_GENERAL ,
   "add shared progress-reporting support" ,
   "Add thd_progress.c/.h for terminal and log progress displays,\n"
   "including batched updates and tasks with unknown totals.\n"
   "Program migration has yet to begin!"
 } ,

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

/* PR #1020 */
{ 28, OCT , 2026 , PJM , "1dXmatTool" , SUPER , TYPE_NEW_PROG,
   "Add a tool to inspect, validate and split AFNI design matrices.",
   "Describe and validate X matrices, select or compare regressors,\n"
   "extract run-local designs for 3dLSS, and export trial tables with\n"
   "explicit event mappings. Put design-matrix interpretation in shared\n"
   "thd_xmat.c/.h routines, connecting stimulus columns, run structure and\n"
   "trial identities to downstream pattern analyses. This supports\n"
   "consistent mapping between design matrices and beta datasets for\n"
   "RSA and subsequent MVPA workflows."
} ,

{ 28, OCT , 2026 , PJM , "3dInSync" , MINOR , TYPE_BUG_FIX,
   "Preserve input view and template-space information in output.",
   "Use the mask view/space when it overrides the input view.\n"
},

/* PR #919 */
{ 28, OCT , 2026 , PJM , "1dplot.py" , MINOR , TYPE_ENHANCE,
   "Add RSA-specific plots.",
   "Extend lib_plot_1D.py and lib_apqc_io.py with RSA-specific plots\n"
   "and support for colored, labeled vertical lines.\n"
   "Include histogram, scatter and heatmap modes with reference lines."
} ,

/* PR #1020 */
{ 28 , OCT , 2026 , PJM , "3dInSync" , MICRO , TYPE_MODIFY ,
   "separate the analysis driver and numerical summary routines" ,
   "Move dataset processing into INSYNC_run in thd_insync.c, leaving\n"
   "argument parsing and help in 3dInSync.c.  Add thd_insync_stats.c\n"
   "for numerical summaries. Separate command parsing, dataset processing\n"
   "and estimation so later analyses can reuse numerical routines with\n"
   "different temporal selections."
 } ,

/* PR #1020 */
{ 23, OCT , 2026 , PJM , "3dRSA" , MAJOR , TYPE_ENHANCE,
   "Add design-matrix-driven, runwise RSA and grouped model RDMs.",
   "Move RSA model construction and analysis into thd_rsa.c/.h, separating\n"
   "reusable analysis routines from the command driver. Extend the shared\n"
   "pattern machinery and add X-matrix input workflows.\n"
   "Add thd_sampleset for common dataset/brick and sample-role bookkeeping,\n"
   "and thd_crossval for estimator-independent training/test fold plans.\n"
   "Together with the initial thd_mvpa and thd_srm modules, these lay the\n"
   "foundation for the later MVPA and SRM command programs.\n"
   "Support runwise RSA, grouped model RDMs, compact pattern storage\n"
   "and partial/model contrasts."
} ,

{ 22, OCT , 2026 , PJM , "3dMVPA" , MINOR , TYPE_ENHANCE,
   "Read 3dLSS trial estimates through design-matrix metadata.",
   "Improve the link between LSS trial ordering and MVPA sample tables.\n"
},

{ 15, OCT , 2026 , PJM , "3dMVPA" , MAJOR , TYPE_ENHANCE,
   "Expand classification with ridge, SVM and LDA methods.",
   "Include grouped nested validation, tuning and coefficient output.\n"
},

/* PR #1000, PR #1002, PR #1004 */
{ 13, OCT , 2026 , PJM , "afni-general" , MINOR , TYPE_BUG_FIX,
   "Make 3dRSA and 3dInSync OpenMP code build with older compilers.",
   "Adjust loop structure and compiler pragmas for the AFNI Linux builders.\n"
   "Enable diagnostic suppression only for Clang or GCC 4.6+; fix OpenMP\n"
   "loop portability for 3dInSync on Rocky Linux 8 and 3dRSA on Linux."
},

/* PR #1003 */
 { 13 , OCT , 2026 , PJM , "3dInSync" , MICRO , TYPE_BUG_FIX ,
   "include 3dInSync in the CMake core binaries component" ,
   "Add 3dInSync to packaging/installation_components.txt."
 } ,

/* PR #1023 */
{ 12, OCT , 2026 , PJM , "3dMVPA" , SUPER , TYPE_NEW_PROG,
   "Add table-driven multivariate pattern analysis.",
   "Predict categorical or continuous responses in ROIs and volume or\n"
   "surface searchlights, with grouped cross-validation, training-only\n"
   "preprocessing and tuning, and permutation inference.\n"
   "Build on the thd_patterns, thd_datatable, thd_permute and thd_mapinfer\n"
   "infrastructure used by 3dRSA for spatial patterns, tables and inference.\n"
   "Combine it with thd_sampleset sample identities and thd_crossval fold\n"
   "plans, keeping predictive models and fitting in thd_mvpa. These newer\n"
   "modules first entered upstream on 28 Oct 2026, extending the shared\n"
   "foundation from representational comparisons to prediction."
} ,

{ 11, OCT , 2026 , PJM , "3dSRM" , MAJOR , TYPE_ENHANCE,
   "Reduce memory use with exact per-subject data compression.",
   "Enable '-compress' by default for tall inputs; keep '-no_compress'\n"
   "control.\n"
},

/* PR #1023 */
{ 10, OCT , 2026 , PJM , "3dSRM" , SUPER , TYPE_NEW_PROG,
   "Add Shared Response Model fitting and model-application workflows.",
   "Map subjects' time series or aligned trial/condition patterns into\n"
   "a common low-dimensional space, allowing different feature counts.\n"
   "Includes held-out evaluation, model saving, and mapping new data.\n"
   "Uses thd_srm.c/.h, first merged upstream on 28 Oct 2026.\n"
   "Support censoring for time/item data."
} ,

/* PR #998 */
{ 8, OCT , 2026 , PJM , "3dInSync" , MAJOR , TYPE_ENHANCE,
   "Reduce memory use and expand ROI/edge output controls.",
   "Store only in-mask data and add -roi_only and -float16 options\n"
   "to reduce memory requirements."
} ,

/* PR #992 */
{ 2, OCT , 2026 , PJM , "MapIcosahedron" , MINOR , TYPE_ENHANCE,
   "Improve closest-node searches and output-path handling.",
   "Use a uniform node grid to accelerate nearest-node searches.\n"
   "Correct node-spacing scaling to use the square root of area per node;\n"
   "allow for rounding at grid-cell borders and guard NaN/overflow.\n"
   "Initialize snote so user-center runs get a clean MI.1D header.\n"
   "Add -classic and fix absolute prefixes and spec references."
} ,

{ 26, SEP , 2026 , PJM , "3dInSync" , MINOR , TYPE_NEW_OPT,
   "Add zero-volume censoring and missing-data controls.",
   "Combine '-zcensor' with explicit censor vectors and missingness checks.\n"
},

/* PR #989 */
{ 21, SEP , 2026 , PJM , "3dInSync" , SUPER , TYPE_NEW_PROG,
   "Add intersubject correlation estimation and resampling workflows.",
   "Compute pairwise or leave-one-out ISC from aligned subject time\n"
   "series, with bootstrap intervals, temporal nulls, group/condition\n"
   "comparisons, and ROI/edge summaries.  Export pair maps and tables\n"
   "for mixed-effects analysis in 3dISC.\n"
   "Includes the supporting thd_insync.c/.h module."
} ,

{ 17, SEP , 2026 , PJM , "3dRSA" , MINOR , TYPE_NEW_OPT,
   "Add '-zcensor' for continuous intersubject RSA correlations.",
   "Omit all-zero frames locally for each subject pair; check option\n"
   "limits.\n"
},

/* PR #983 */
 { 17 , SEP , 2026 , PJM , "SurfClustSim" , MICRO , TYPE_GENERAL ,
   "add surface ACF examples to help" ,
   "Illustrate explicit -acf parameters and -acf_file input measured\n"
   "by SurfFWHM for surface-domain noise simulations."
 } ,

{ 8, SEP , 2026 , PJM , "1dTrdm" , MINOR , TYPE_ENHANCE,
   "Expand temporal RDM output for multimodal analyses.",
   "Write model-series output and support subject-specific temporal\n"
   "matrices.\n"
},

{ 8, SEP , 2026 , PJM , "3dRSA" , MINOR , TYPE_NEW_OPT,
   "Accept subject-specific temporal models and model datasets.",
   "Extend comparisons between imaging data and other temporal modalities.\n"
},

/* PR #931 */
{ 1, SEP , 2026 , PJM , "SurfClustSim" , SUPER , TYPE_NEW_PROG,
   "new SurfClustSim program, a faster replacement for "
   "slow_surf_clustsim.py",
   "Run surface cluster Monte Carlo simulations in a single C program,\n"
   "keeping the surface graph in memory and using OpenMP over simulations.\n"
   "Estimate cluster-area thresholds with compatibility, fixed-smoothing,\n"
   "or mixed-ACF noise modes, sidedness options, and joint calibration\n"
   "across multiple cluster-forming thresholds (-multithresh).\n"
   "Includes SUMA_SurfClustSim_core.c/.h and SUMA_SurfACF.h support.\n"
   "Accept SurfFWHM measurements via -acf_file and reuse the shared ACF\n"
   "estimation and fitting helpers to calibrate simulated noise, connecting\n"
   "surface smoothness characterization to cluster-threshold estimation."
} ,

/* PR #969 */
{ 31, AUG , 2026 , PJM , "3dRSA" , SUPER , TYPE_NEW_PROG,
   "Add Representational Similarity Analysis for AFNI datasets.",
   "Compare neural and model similarity structures using classic\n"
   "within-subject RSA or intersubject RSA, with permutation inference\n"
   "and support for volume and surface data.\n"
   "Establish reusable modules alongside the RSA command: thd_patterns\n"
   "extracts ROI/searchlight patterns independently of the analysis,\n"
   "thd_datatable handles long-format tables, and thd_permute/thd_mapinfer\n"
   "provide permutation and map-inference machinery later reused by MVPA.\n"
   "Add thd_simmatrix for similarity matrices and thd_phasefft for FFT\n"
   "support in phase-randomization nulls."
} ,

/* PR #969 */
{ 31, AUG , 2026 , PJM , "1dTrdm" , SUPER , TYPE_NEW_PROG,
   "Add temporal representational dissimilarity matrix analysis.",
   "Build labeled, time-resolved RDM sequences from timecourse data\n"
   "for use in 3dRSA, including MEG/EEG representational comparisons.\n"
   "Include windowed and cross-time modes."
} ,

/* PR #931 */
{ 20, AUG , 2026 , PJM , "SurfFWHM" , MAJOR , TYPE_NEW_OPT,
   "Add '-acf' to estimate surface spatial autocorrelation.",
   "Estimate autocorrelation versus geodesic distance and fit the\n"
   "mixed Gaussian/exponential model used by 3dFWHMx -acf.\n"
   "Write parameters and the measured/fitted curves for use with\n"
   "SurfClustSim -acf_file. Share geodesic ACF estimation and model-fitting\n"
   "helpers through SUMA_SurfACF.h with SurfClustSim, linking measured\n"
   "surface smoothness to noise calibration for cluster simulations."
} ,

/* PR #934 */
{ 20, AUG , 2026 , PJM , "afni-general" , MINOR , TYPE_BUG_FIX,
   "Fix CMake linking and source packaging for Gaussian/Remez libraries.",
   "Include zgaussian and remez-exchange in afni_src.tgz packaging.\n"
   "Also fix CMake linking for the Gaussian/Remez libraries."
} ,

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

/* PR #916 */
 { 29 , JUL , 2026 , PJM , "CircleCI" , MICRO , TYPE_BUG_FIX ,
   "refresh Homebrew before installing CI dependencies" ,
   "Run brew update-reset and brew update before installing XQuartz\n"
   "to avoid stale Homebrew cache errors."
 } ,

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

/* PR #915 */
{ 24, JUL , 2026 , PJM , "3dShuffle" , SUPER , TYPE_NEW_PROG,
   "Add voxelwise permutation testing with max-statistic correction.",
   "Run paired/repeated-measures and one-sample sign-flip tests or\n"
   "independent-group label-shuffle tests, with exact or random\n"
   "permutations, voxelwise empirical p-values, and max-statistic FWE\n"
   "correction.  Support single-brick and brickwise multi-brick inputs."
} ,

/* PR #901 */
{ 19, MAY , 2026 , PJM , "afni-general" , MINOR , TYPE_ENHANCE,
   "Improve CMake setup for Apple Silicon and Homebrew toolchains.",
   "Add Homebrew GCC and LLVM arm64 toolchains, dependency discovery\n"
   "and XQuartz/OpenGL configuration, with macOS compiler guidance.\n"
   "Allow separate GLU settings and newer GCC versions; update build\n"
   "targets and CI/container configuration."
} ,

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

#!/usr/bin/env python

import sys
import os
import json
import gzip
import copy
import numpy  as np

from   afnipy import  afni_base          as ab
from   afnipy import  lib_physio_defs    as DEF
from   afnipy import  lib_physio_funcs   as lpf
from   afnipy import  lib_physio_util    as lpu
from   afnipy import  lib_physio_filt    as lpfilt
from   afnipy import  lib_format_cmd_str as lfcs

# ==========================================================================

DEF_outlier_perc = [10, 90]

# list of labels for available methods for interpolating bad points
ALL_fix_method = [     
    'interp_linear',
]

# ==========================================================================

class ts_obj:
    """An object for holding physio time series (e.g., card and resp) and
derived data.

This object now includes some record of where TRs would have been before the
actual EPI dataset was acquired ("pre-scan" items). This is to help with 
estimation of regressors that use convolution in their estimation: having 
physio data before the EPI's t=0 is useful for not needing to interpolate 
data, which will have a strong effect on outcomes. Thus, having the "*_pre"
times can be useful in those calculations.

    """

    def __init__(self, ts_orig, samp_freq = 0.0, 
                 label=None, fname=None, ts_unfilt = None,
                 min_bps = 0.0, max_bps = sys.float_info.max, 
                 start_time = 0.0, img_dot_freq = DEF.DEF_img_dot_freq,
                 prefilt_init_freq = None, prefilt_mode = None, 
                 prefilt_win = None, do_interact = False, 
                 do_slibase_out=False,
                 duration_vol = None, vol_tr = None,
                 bp_sig_fac=1.0,
                 verb=0, hrcrf_mode="full", retro_sign_mode="extrema"):
        """Create object holding a physio time series data.
        
        """

        self.verb       = verb                # verbosity level
        self.label      = label               # str, e.g., 'card', 'resp', ...
        self.fname      = fname               # str, fname, just for info

        self.ts_orig    = np.array(ts_orig)   # arr, original time series
        self.ts_orig_ref = np.zeros(0, dtype=float) # pre-interpolation samples
        self.user_rect_intervals = []         # green time intervals for QC
        self.saved_user_rect_intervals = []   # successfully interpolated intervals
        self.samp_freq  = float(samp_freq)    # float, sampling freq (in Hz)
        self.start_time = start_time          # float, time offset (<=0, in s)
                                              # from start of MRI
        self.min_bps    = min_bps             # float, min beats/breaths per sec
        self.max_bps    = max_bps             # float, max beats/breaths per sec
        self.ts_unfilt  = np.array(ts_unfilt) # arr, store raw ts
        self.ts_orig_bp = np.zeros(0, dtype=float) # arr, orig ts post-bandpass
        self.bp_idx_freq_mode = 0.            # flt, peak freq idx in bandpass
        self.bp_sig_fac = bp_sig_fac          # float, scale sigma in bandpass

        self.duration_vol = duration_vol      # float, length of MRI in sec
        self.vol_tr       = vol_tr            # float, MRI TR in sec

        # plotting specific
        self.img_idx   = 0                    # int, for naming QC plots
        self.img_dot_freq = img_dot_freq      # flt, pt density in plts

        # array selectors, for slicewise regressors.  Basically, these 
        # contain a tuple for each slice:  label, list_of_ind
        # the list_of_ind refer to time point values within self.tvalues,
        # and can pick out values from any time series with len(self.ts_orig),
        # esp. self.phases and self.rvt_ts
        self.list_slice_sel_phys    = []        # list, lab+ind for ts_orig sel
        self.list_slice_sel_volbase = []        # list, lab+ind for ts_orig sel
        self.list_slice_sel_volbase_pre = []    # list, pre-scan TR indices

        # peak/trough stuff
        self.peaks     = []                      # list, for indices of peaks
        self.troughs   = []                      # list, for indices of troughs
        self.proc_count = 0                      # int, num of proc steps done

        # phase stuff (M is upper summation index in Glover et
        # al. 2000, Eq. 1)
        self.phases    = np.zeros(0, dtype=int)  # arr, for phase info
        self.M         = 2                       # int, later can vary
        self.retro_sign_mode = retro_sign_mode   # str, mode for resp phase dir

        # rvt stuff (for resp only)
        self.rvt_ts    = np.zeros(0, dtype=float) # arr, 'raw' rvt time series

        # hr stuff (for card only)
        self.hr_ts     = np.zeros(0, dtype=float) # arr, 'raw' HR time series
        self.hr_ts_pre = np.zeros(0, dtype=float) # arr, pre-scan HR time series
        self.hr_win    = 6.0             # flt, window with for HR est (in s)
        self.hrcrf_mode = hrcrf_mode      # str, HR boundary interval mode

        # regressor stuff: lists of labels and the actual values
        # NB: at present, rvt likely only for resp (but doesn't matter deeply)
        #     and hr only for card
        self.regress_dict_retro  = {}    # dict of list, (lab, value)
        self.regress_dict_rvt    = {}    # dict of list, (lab, value)
        self.regress_dict_rvtrrf = {}    # dict of list, (lab, value)
        self.regress_dict_hr     = {}    # dict of list, (lab, value)
        self.regress_dict_hrcrf  = {}    # dict of list, (lab, value)
        self.regress_shift = {}         # dict, scaling shift per regr type
        self.regress_scale = {}         # dict, scaling scale per regr type

        # prefiltering related: not used in proc, just to be able to report
        self.prefilt_init_freq = prefilt_init_freq # flt, freq (Hz) before filt
        self.prefilt_mode      = prefilt_mode   # str, method of prefilt
        self.prefilt_win       = prefilt_win    # flt, size (s) of prefilt win

        self.do_slibase_out    = do_slibase_out # bool, output old *.slibase.1D

        self.do_interact       = do_interact    # bool, turn on user-interact
        self.ndiff_inter_peaks = 0              # int, Npeak differing
        self.ndiff_inter_troughs = 0            # int, Ntrough differing

        # array of time values, has physical units
        self.tvalues = self.start_time + \
            np.arange(self.n_ts_orig)*self.samp_delt

        # list of 2 ints: indices in ts_orig that represent the first
        # and last indices where the MRI volume occurs: [A, B)
        self.indices_vol = self.get_indices_vol_duration() 


    # -----------------------------

    def get_indices_vol_duration(self):
        """Find A and B such that A is the smallest value where
        self.tvalues[A] >= 0, and B is the smallest value where
        self.tvalues[B] >= self.duration_vol.  That is, [A, B) is the
        half-open index range covered by the MRI volume."""

        indices_vol = [-1, -1]

        for A in range(self.n_ts_orig):
            if self.tvalues[A] >= 0 :
                indices_vol[0] = A
                break

        if self.duration_vol != None :
            for B in range(self.n_ts_orig-1, -1, -1):
                if self.tvalues[B] < self.duration_vol :
                    indices_vol[1] = B+1
                    break

        if indices_vol[0] < 0 :
            indices_vol[0] = 0
            ab.WP("no time value >=0?")
        if indices_vol[1] < 0 :
            indices_vol[1] = self.n_ts_orig  # bc half-open interval
            ab.WP("MRI end time later than physio duration?")

        return indices_vol
        
    def stats_ival_percentiles(self, kind=None, all_perc=(25, 50, 75),
                               min_idx=None, max_idx=None):
        """Percentile-based stats for some kind (= 'peaks', 'troughs') of
        intervals, which are scaled to units of time.
        The default is to calculate quartile (25, 50, 75) stats, but any 
        set can be provided as a list/tuple all_perc.  Another useful set
        could be: (10, 25, 40, 50, 60, 75, 90).
        The min_idx and max_idx values can be provided as a range
        within which to calc the interval stats: [min_idx,
        max_idx). This is useful, for example, to get stats only
        within the duration of the MRI volume.
        Return the list of the desired stats values."""

        kind_list = self.adjunct_get_list(kind=kind, 
                                          min_idx=min_idx, 
                                          max_idx=max_idx)

        is_fail, all_stat = \
            lpu.calc_interval_stats_perc(kind_list, samp_delt=self.samp_delt,
                                         all_perc=all_perc)
        if is_fail :
            sys.exit(-3)
        return all_stat

    def stats_ival_mmms(self, kind=None,
                        min_idx=None, max_idx=None):
        """Min/max/mean/std stats for some kind (= 'peaks', 'troughs') of
        intervals, which are scaled to units of time.
        The min_idx and max_idx values can be provided as a range
        within which to calc the interval stats: [min_idx,
        max_idx). This is useful, for example, to get stats only
        within the duration of the MRI volume.
        Return the list of the desired stats values."""

        kind_list = self.adjunct_get_list(kind=kind, 
                                          min_idx=min_idx, 
                                          max_idx=max_idx)

        is_fail, all_stat = \
            lpu.calc_interval_stats_mmms(kind_list, samp_delt=self.samp_delt)
        if is_fail :
            sys.exit(-1)
        return all_stat

    def stats_count_pt(self, kind=None,
                       min_idx=None, max_idx=None):
        """Count extrema for some kind (= 'peaks', 'troughs') of
        list.
        The min_idx and max_idx values can be provided as a range
        within which to calc the interval stats: [min_idx,
        max_idx). This is useful, for example, to get stats only
        within the duration of the MRI volume.
        Return the list of the desired stats values."""

        kind_list = self.adjunct_get_list(kind=kind, 
                                          min_idx=min_idx, 
                                          max_idx=max_idx)

        return len(kind_list)

    def adjunct_get_list(self, kind=None,
                         min_idx=None, max_idx=None):
        """Get some kind (= 'peaks', 'troughs'), of extrema list.
        The min_idx and max_idx values can be provided as a range
        within which to calc the interval stats: [min_idx,
        max_idx). This is useful, for example, to get stats only
        within the duration of the MRI volume.
        Return the list of indices."""

        if kind == 'troughs' :     kind_list = self.troughs
        elif kind == 'peaks' :     kind_list = self.peaks
        else:
            ab.EP("must provide 'kind' (peaks, troughs, etc.)")
  
        if min_idx != None :
            tmp = np.array(kind_list)
            kind_list = list( tmp[tmp>=min_idx] )
        if max_idx != None :
            tmp = np.array(kind_list)
            kind_list = list( tmp[tmp<max_idx] )

        return kind_list

    # ---------

    @property
    def n_ts_orig(self):
        """The number of time points in original time series."""
        return len(self.ts_orig)

    @property
    def samp_delt(self):
        """The physical sampling interval, delta t (in sec)."""
        try:
            delt = 1.0/self.samp_freq
        except:
            ab.WP("undefined sampling interval")
            delt = np.nan
        return delt

    @property
    def duration_ts_orig(self):
        """Physio duration (s): number of samples times sampling interval."""
        return self.n_ts_orig * self.samp_delt

    @property
    def end_time(self):
        """Physio recording end time (s): start_time plus duration_ts_orig."""
        return self.start_time + self.duration_ts_orig

    @property
    def last_sample_time(self):
        """Time of last physio sample (s), relative to EPI start."""
        if self.n_ts_orig == 0:
            raise ValueError("An empty time series has no last sample")
        return self.start_time + (self.n_ts_orig - 1) * self.samp_delt

    @property
    def start_phys_idx(self):
        """The integer index for selecting the window of physio data due to
        having a nonzero start_time.  Note: we think of this as:
           start_time / samp_delt
        but mechanically accomplish this by multiplication with samp_freq.
        """
        if self.start_time < 0 :
            return round(- self.start_time * self.samp_freq)
        else:
            return 0

    @property
    def stats_med_ts_orig(self):
        """Median value for ts_orig."""

        return np.median(self.ts_orig)

    @property
    def n_peaks(self):
        """The number of peaks in the peaks collection."""
        return len(self.peaks)

    @property
    def n_troughs(self):
        """The number of troughs in the troughs collection."""
        return len(self.troughs)

    @property
    def n_slice_sel_phys(self):
        """The number of elements in list_slice_sel_phys, which (when
        populated) represents the number of slices for which there is
        slice timing."""
        return len(self.list_slice_sel_phys)

    @property
    def n_regress_retro(self):
        """The number of plain ol' retroicor regressors (probably 4)."""
        return len(self.regress_dict_retro)

    @property
    def n_regress_rvt(self):
        """The number of fancy RVT regressors (probably 5 or 0, but user can
        choose)."""
        return len(self.regress_dict_rvt)

    @property
    def n_regress_rvtrrf(self):
        """The number of RVTRRF regressors."""
        return len(self.regress_dict_rvtrrf)

    @property
    def n_regress_hr(self):
        """The number of fancy HR regressors."""
        return len(self.regress_dict_hr)

    @property
    def n_regress_hrcrf(self):
        """The number of HRCRF regressors."""
        return len(self.regress_dict_hrcrf)

    @property
    def regress_retro_keys(self):
        """The keys of the retroicor regressors (like c1, s1, c2, s2, ...)."""
        return list(self.regress_dict_retro.keys())

    @property
    def regress_rvt_keys(self):
        """The keys of the RVT regressors."""
        return list(self.regress_dict_rvt.keys())

    @property
    def regress_rvtrrf_keys(self):
        """The keys of the RVTRRF regressors."""
        return list(self.regress_dict_rvtrrf.keys())

    @property
    def regress_hr_keys(self):
        """The keys of the HR regressors."""
        return list(self.regress_dict_hr.keys())

    @property
    def regress_hrcrf_keys(self):
        """The keys of the HRCRF regressors."""
        return list(self.regress_dict_hrcrf.keys())

    @property
    def img_arr_step(self):
        """When plotting lines in QC figs, don't need to plot each one---save
        time and space by reducing that number.  The step is the ratio
        of samp_freq to img_dot_freq."""
        if self.img_dot_freq :
            return max(int(self.samp_freq // self.img_dot_freq),1)
        else:
            return 1

    @property
    def ft_delta_f(self):
        """The delta_f value of ts_orig in the Fourier domain; that is, the
        step size along x-axis for frequency spectrum."""
        return self.samp_freq / self.n_ts_orig

    @property
    def ft_nyquist_idx(self):
        """The index of the Nyquist frequency of ts_orig in the Fourier
        domain; that is, the index of the max indep freq in the FT
        decomp."""
        return (self.n_ts_orig // 2) + (self.n_ts_orig % 2)

    @property
    def ft_nyquist_freq(self):
        """The physical values of the Nyquist frequency (in Hz) of ts_orig in
        the Fourier domain; that is, the max indep freq in the FT
        decomp."""
        return self.samp_freq / 2.0

    @property
    def ft_freq_mode_phys(self):
        """The physical value of the peak frequency (in Hz) of ts_orig in the
        Fourier domain; that is, the mode of the freq spectrum in the
        FT decomp."""
        return self.bp_idx_freq_mode * self.ft_delta_f

# -------------------------------------------------------------------------

class pcalc_obj:
    """An object for starting the physio_calc.py processing for making
physio regressors for MRI data (RETROICOR, RVT, RV, HR*, etc.).

Each ts_obj is now held as a value to the data[LABEL] dictionary here

    """

    def __init__(self, args_dict=None, args_orig=[], verb=0):
        """Create object holding all retro info

        """
        
        # save copy of input args_dict, for reference, as well as
        # args_orig list (to record in a text file), if input
        self.args_dict = copy.deepcopy(args_dict)
        self.args_orig = copy.deepcopy(args_orig)

        # physio data: refer to each as value of data dictionary.
        # NB: RVT is contained within each card/resp/etc. data obj here
        self.data = {
            'card' : None,             # obj for card data
            'resp' : None,             # obj for resp data
        }

        # maybe not keep these in this obj?
        self.phys_jdict      = None    # dict from JSON file, maybe col labels
        self.phys_file       = None    # phys file, might contain cardio/resp

        self.do_slibase_out  = False   # only modern slice/vol regressor *.1D
        self.do_interact     = False   # only automatic peak/trough est
        self.do_pad_phys2epi = False   # allow padding to the EPI duration
        self.exit_on_rag     = True    # exit if raggedness in data files?
        self.exit_on_nan     = True    # exit if NaN values in data files?
        self.exit_on_null    = True    # exit if null values in data files?
        self.do_fix_outliers = False   # exit if outlier values in data files?
        self.extra_fix_list  = []      # list of to-be-bad values (-> interp)
        self.remove_val_list = []      # list of values to be purged
        self.rvt_shift_list  = []      # list of RVT shift values
        self.rvtrrf_shift_list = []    # list of RVTRRF shift values
        self.hrcrf_mode = DEF.DEF_hrcrf_mode # str, HR boundary interval mode
        self.retro_sign_mode = DEF.DEF_retro_sign_mode  # str, RETROICOR param
        self.do_scale_regress = True   # bool, center and MAD-scale output
        self.do_scale_regress = True   # bool, center and MAD-scale output

        # physio info (-> some now in data['resp'] and data['card'] objs)
        self.start_time   = None       # float, time offset (<=0, in s) from 
                                       # start of MRI

        # physio: init proc opts
        self.init_samp_freq    = 0      # float, init samp_freq of phys ts
        self.prefilt_max_freq  = -1     # float, init downsample if >0
        self.prefilt_mode      = 'none' # str, keyword for downsamp method
        self.prefilt_win = {
            'card' : 0.,               # float, size (s) of window if downsamp
            'resp' : 0.,               # float, size (s) of window if downsamp
        }

        # bandpassing opt
        self.bp_sig_fac = {            # float, scale sigma during bandpass
            'card' : 1.0,
            'resp' : 2.0,
            }

        # MRI EPI volumetric info
        self.vol_slice_times = []      # list of floats for slice timing
        self.vol_slice_pat   = None    # str, name of slice pat (for ref)
        self.vol_tr          = 0.0     # float, TR of MRI EPI
        self.vol_nv          = 0       # int, Nvol (dset_nt) FMRI EPI 

        # I/O info
        self.verb         = verb       # int, verbosity level
        self.out_dir      = None       # str, name of output dir
        self.prefix       = None       # str, prefix of output filenames
        self.extras_dir   = None       # str, dir for extra/intermed text items
        self.images_dir   = None       # str, dir for QC/final images items

        self.do_calc_rvt    = True     # bool, flag
        self.do_calc_rvtrrf = False    # bool, flag
        self.do_out_rvt     = True     # bool, flag (might calc but not write)
        self.do_out_rvtrrf  = False    # bool, flag (might calc but not write)
        self.do_calc_hr     = False    # bool, flag
        self.do_calc_hrcrf  = False    # bool, flag
        self.do_out_hr      = False    # bool, flag (might calc but not write)
        self.do_out_hrcrf   = False    # bool, flag (might calc but not write)
        self.do_calc_phys   = {
            'card' : True,             # bool, flag to proc card-phys
            'resp' : True,             # bool, flag to proc resp-phys
        }
        self.do_out_phys  = {
            'card' : True,             # bool, flag to output card-phys
            'resp' : True,             # bool, flag to output resp-phys
        }
        self.save_proc_peaks = False   # bool, flag to write proc peaks to file
        self.save_proc_troughs = False # bool, flag to write proc trou to file
        self.load_proc = {
            'card' : [],               # list of files (will be 1 for card)
            'resp' : [],               # list of files (will be 2 for resp)
        }

        # counts for final output log
        self.bad_nrem = {              # num bad pts: remove/purge
            'card' : 0,
            'resp' : 0,
        }
        self.bad_nfix = {              # num bad pts: fix
            'card' : 0,
            'resp' : 0,
        }

        # QC image opts
        self.img_verb      = 1          # int, amount of graphs to save
        self.img_fontsize  = DEF.DEF_img_fontsize  # flt, FS for output images
        self.img_figsize   = DEF.DEF_img_figsize   # 2-ple, img height/wid
        self.img_line_time = DEF.DEF_img_line_time # flt, time per line in plt
        self.img_fig_line  = DEF.DEF_img_fig_line  # int, lines per fig in plt
        self.img_dot_freq  = DEF.DEF_img_dot_freq  # flt, pts per sec
        self.img_bp_max_f  = DEF.DEF_img_bp_max_f  # flt, Hz for bp plot

        # -----------------------------------------------------------------

        # Main actions!
        if args_dict != None :
            # get and store opts
            self.apply_cmd_line_args()
            # read in physio data
            data_dict = self.read_in_physio_data()
            # see if we are ignoring any physio data
            data_dict = self.possibly_remove_physio_data(data_dict)
            # check and store physio data
            self.check_and_store_physio_data(data_dict)

        # check physio+MRI info: based on final slice of final vol
        IS_BAD = 0
        for label in lpf.PO_all_label:
            if self.data[label] :
                check = self.check_end_time_phys_ge_final_slice(label)
                if not(check) :
                    msg = "{} physio data too short for MRI data".format(label)
                    ab.EP1(msg)
                    IS_BAD+=1 
        if IS_BAD :
            sys.exit(3)

        # the peaks/troughs of previous runs can be input: read+check them
        IS_BAD = 0
        for label in lpf.PO_all_label:
            if self.data[label] :
                tmp = self.load_proc_peaks(label)

                
    # ----------------------------------------------------------------------

    def possibly_remove_physio_data(self, data_dict):
        """The users might turn off some specific physio data, to take a
        subset of the input data types that are stored in the
        data_dict. This function will act on that by removing the
        key+value pair storing that data. Each key in data_dict is one
        of the possible physio labels, like 'card', 'resp', etc. 

        If the user has specified a label that does not exist in the
        data_dict, that is not a problem.

        Returns the filtered dictionary, which might just be a copy of
        the original.
        """

        # copy input dict
        D = copy.deepcopy(data_dict)

        # keys in the data dictionary
        all_data_keys = list(D.keys())
        # keys in the on/off dictionary (should be superset of labels)
        all_phys_keys = list(self.do_out_phys.keys())

        for key in all_data_keys :
            # make sure key is valid
            if key not in all_phys_keys :
                msg = "key {} not in list of physio keys?".format(key)
                ab.EP(msg)

            # see if we have to remove an item; 
            # [PT: Jun 11, 2025] nowadays, if calc_phys is off for a
            # type of data, then that means we remove it from further
            # consideration.
            if not(self.do_calc_phys[key]) :
                ab.IP("Removing {} data before processing".format(key))
                tmp = D.pop(key, None)

        return D

    def load_proc_peaks(self, label):
        """See if we have any load_proc_* data to read in, and if so, do it.
        The load_proc_* file inputs are just single columns of
        ints. So, use existing functionality to read them in, just
        being careful about data type.

        """

        if not(self.count_load_proc(label)) :
            # simple, nothing to be loaded in
            if self.verb > 1 :
                ab.IP("No load_proc_* files for label: {}".format(label))
            return 0

        # [0] item: peaks
        fname = self.load_proc[label][0]
        check0, flt_int0 = self.read_data_from_solo_file(fname, dtype=int)
        self.data[label].peaks = sorted(set(flt_int0))

        # [1] item troughs
        if self.count_load_proc(label) > 1 :
            fname = self.load_proc[label][1]
            check1, flt_int1 = self.read_data_from_solo_file(fname, dtype=int)
            self.data[label].troughs = sorted(set(flt_int1))

        return 0

    def read_in_physio_data(self):
        """Read in any physio (card, resp, etc.) data, from whatever sources
        might have some: a single 1D file, a pair of 1D files, a file+json
        combo, etc.

        Make a dictionary whose keys are physio labels, and whose
        values are a [fname, time_series] list. Return this fun
        dictionary.

        """

        # convenient abbrev; not changing args_dict here
        AD = self.args_dict

        is_bad_tot = 0

        # initialize something to hold any physio data
        data_dict = {}

        # ------------------------ read -------------------------------

        # first, read in all data to a simple, temporary dict,
        # whose keys are physio labels and values are time series
        # for each label

        # first, loop over possible individual, input 1D files
        for label in lpf.PO_all_label:
            fname = AD[label + '_file']
            if fname :
                is_bad, ts = self.read_data_from_solo_file(fname)
                data_dict[label] = [fname, copy.deepcopy(ts)]
                is_bad_tot+= is_bad

        if AD['phys_file'] and AD['phys_json_dict'] :
            is_bad, dd = self.read_data_from_phys_file_and_json()
            for key in dd.keys():
                data_dict[key] = [ AD['phys_file'], copy.deepcopy(dd[key])]
            is_bad_tot+= is_bad

        if is_bad_tot :
            ab.EP("fatal problem reading in data.")

        if len(data_dict) == 0 :
            ab.EP("read in no data.")
        
        return data_dict

    def check_and_store_physio_data(self, data_dict):
        """Go through data dict, which contains label+time_series key+value
        pairs, and check each time series, as well as store it."""

        # convenient abbrev in this func; don't change args_dict here
        AD = self.args_dict

        # label is 'card', 'resp', etc.
        for label in data_dict.keys():

            # this is the raw/original time series for that label
            fname = data_dict[label][0]
            arr   = data_dict[label][1]

            # run checks (and fixes)
            arr_fixed, ts_unfilt = self.run_all_checks_and_fix(arr, label)

            samp_freq = AD['freq']

            # downsample and/or filter, if desired; updates samp_freq
            if self.prefilt_max_freq > 0 or self.prefilt_mode != 'none' :
                arr_fixed, samp_freq \
                    = self.run_prefilter_physio(arr_fixed, label)
                if self.verb :
                    print("++ Prefilter {} physio:".format(label))
                    print("   orig samp freq  = {} Hz".format(AD['freq']))
                    print("   final samp freq = {} Hz".format(samp_freq))

            # create physio object
            if label == 'resp' :
                self.data['resp'] = ts_obj(arr_fixed,
                                     samp_freq = samp_freq,
                                     label=label, fname=fname, 
                                     ts_unfilt = ts_unfilt,
                                     min_bps = AD['min_bpm_resp']/60.,
                                     max_bps = AD['max_bpm_resp']/60.,
                                     start_time = AD['start_time'],
                                     img_dot_freq = AD['img_dot_freq'],
                                     prefilt_mode = self.prefilt_mode,
                                     prefilt_win = self.prefilt_win[label],
                                     prefilt_init_freq = AD['freq'],
                                     do_interact = AD['do_interact'],
                                     duration_vol = self.duration_vol,
                                     vol_tr = self.vol_tr,
                                     bp_sig_fac = self.bp_sig_fac['resp'],
                                     retro_sign_mode = self.retro_sign_mode,
                                     verb=self.verb)
            elif label == 'card' :
                self.data['card'] = ts_obj(arr_fixed,
                                     samp_freq = samp_freq,
                                     label=label, fname=fname, 
                                     ts_unfilt = ts_unfilt,
                                     min_bps = AD['min_bpm_card']/60.,
                                     max_bps = AD['max_bpm_card']/60.,
                                     start_time = AD['start_time'],
                                     img_dot_freq = AD['img_dot_freq'],
                                     prefilt_mode = self.prefilt_mode,
                                     prefilt_win = self.prefilt_win[label],
                                     prefilt_init_freq = AD['freq'],
                                     do_interact = AD['do_interact'],
                                     duration_vol = self.duration_vol,
                                     vol_tr = self.vol_tr,
                                     bp_sig_fac = self.bp_sig_fac['card'],
                                     hrcrf_mode = self.hrcrf_mode,
                                     verb=self.verb)
        return 0

    def apply_cmd_line_args(self):
        """The main way to populate object fields at present.  The main thing
        utilized is the object's args_dict, which should be a
        dictionary from lib_physio_opts of checked+verified items input
        from the command line."""

        # just give shorter label! don't use this to change args_dict
        AD = self.args_dict

        self.verb             = AD['verb']

        # EPI dset processing opts ('-dset_* ..' opts, labeled 'vol_*')
        self.vol_slice_times  = copy.deepcopy(AD['dset_slice_times'])
        self.vol_slice_pat    = AD['dset_slice_pattern']
        self.vol_tr           = AD['dset_tr']
        self.vol_nv           = AD['dset_nt']

        # physio: descriptive features
        self.start_time       = AD['start_time']

        # for optional pre-processing
        self.init_samp_freq    = AD['freq']
        self.prefilt_max_freq  = AD['prefilt_max_freq']
        self.prefilt_mode      = AD['prefilt_mode']
        self.prefilt_win['card'] = AD['prefilt_win_card'] 
        self.prefilt_win['resp'] = AD['prefilt_win_resp'] 

        self.out_dir             = AD['out_dir']
        self.prefix              = AD['prefix']
        self.extras_dir          = self.set_extras_dir()
        self.images_dir          = self.set_images_dir()

        # turn on and off lots of calcs and outputs
        self.do_calc_rvt         = AD['do_calc_rvt']
        self.do_calc_rvtrrf      = AD['do_calc_rvtrrf']
        self.do_out_rvt          = AD['do_out_rvt']
        self.do_out_rvtrrf       = AD['do_out_rvtrrf']
        self.do_calc_hr          = AD['do_calc_hr']
        self.hrcrf_mode          = AD['hrcrf_mode']
        self.retro_sign_mode     = AD['retro_sign_mode']
        self.do_scale_regress    = AD['do_scale_regress']
        self.do_calc_hrcrf       = AD['do_calc_hrcrf']
        self.do_out_hr           = AD['do_out_hr']
        self.do_out_hrcrf        = AD['do_out_hrcrf']
        self.do_calc_phys['card'] = AD['do_calc_retro-card']
        self.do_calc_phys['resp'] = AD['do_calc_retro-resp']
        self.do_out_phys['card'] = AD['do_out_retro-card']
        self.do_out_phys['resp'] = AD['do_out_retro-resp']
        self.save_proc_peaks     = AD['save_proc_peaks']
        self.save_proc_troughs   = AD['save_proc_troughs']
        
        # read in earlier processed peak indices
        if AD['load_proc_peaks_card'] :
            self.load_proc['card'].append( AD['load_proc_peaks_card'] )
        if AD['load_proc_peaks_resp'] :
            self.load_proc['resp'].append( AD['load_proc_peaks_resp'] )
        if AD['load_proc_troughs_resp'] :
            self.load_proc['resp'].append( AD['load_proc_troughs_resp'] )

        self.img_verb         = AD['img_verb']
        self.img_figsize      = copy.deepcopy(AD['img_figsize'])
        self.img_fontsize     = AD['img_fontsize']
        self.img_line_time    = AD['img_line_time']
        self.img_fig_line     = AD['img_fig_line']
        self.img_dot_freq     = AD['img_dot_freq']
        self.img_bp_max_f     = AD['img_bp_max_f']

        #self.exit_on_rag -> NB: prob never try to fix
        self.exit_on_nan      = not(AD['do_fix_nan'])
        self.exit_on_null     = not(AD['do_fix_null'])
        self.do_fix_outliers  = AD['do_fix_outliers']
        self.extra_fix_list   = copy.deepcopy(AD['extra_fix_list'])
        self.remove_val_list  = copy.deepcopy(AD['remove_val_list'])
        self.rvt_shift_list   = copy.deepcopy(AD['rvt_shift_list'])
        self.rvtrrf_shift_list = copy.deepcopy(AD['rvtrrf_shift_list'])
        self.do_interact      = AD['do_interact']
        self.do_pad_phys2epi  = AD['do_pad_phys2epi']
        self.do_slibase_out   = AD['do_slibase_out']
    # -----------------------

    def set_extras_dir(self):
        """Make name for extras dir, based on out_dir and prefix."""
        if not(self.out_dir):
            ab.EP("Cannot set extras dir, no out_dir defined")
        if not(self.prefix):
            ab.EP("Cannot set extras dir, no prefix defined")

        oname = (self.out_dir).rstrip('/') + '/' + self.prefix
        oname+= '_physio_extras'
        return oname

    def set_images_dir(self):
        """Make name for images dir, based on out_dir and prefix."""
        if not(self.out_dir):
            ab.EP("Cannot set images dir, no out_dir defined")
        if not(self.prefix):
            ab.EP("Cannot set images dir, no prefix defined")

        oname = (self.out_dir).rstrip('/') + '/' + self.prefix
        oname+= '_physio_images'
        return oname

    def run_prefilter_physio(self, x, label):
        """Downsample and/or filter the time series. The modes for 
        prefiltering might grow over time"""

        if self.prefilt_mode == 'none' :
            # then we only downsample
            y, new_samp_freq = self.downsamp_only(x)
            return y, new_samp_freq
        elif self.prefilt_mode == 'median' :
            # median filter, with possible downsampling
            winwid = self.prefilt_winwid(label)  # filt size, num time pts
            step   = self.step_downsamp          # possible downsamp rate

            y = lpfilt.med_filt_and_downsamp(x, winwid=winwid, step=step,
                                             verb=self.verb)
            return y, self.freq_downsamp

    def downsamp_only(self, x):
        """Only downsample the time series x; also return new samp freq."""

        step = self.step_downsamp
        if step <= 1 :    return x, self.init_samp_freq
        else:             return x[::step], self.freq_downsamp

    def run_all_checks_and_fix(self, arr, label):
        """Run one or more badness checks on the input 1D time series (which
        could be any physio data: card, resp, etc.).  Run the fixes,
        too, if askd to do so.

        Returns the fixed array, and another object which is either
        the original, unfilt time series (if there *was* badness
        found), or None (means nothing needed fixing).

        """

        arr2, nrem = \
            check_and_remove_arr_values(arr, 
                                        bad_vals=self.remove_val_list,
                                        verb=self.verb)
        self.bad_nrem[label] = nrem

        arr_fixed, nfix = \
            check_and_fix_arr_badness(arr2, 
                                      bad_nums=self.extra_fix_list,
                                      outliers_bad=self.do_fix_outliers,
                                      verb=self.verb)
        self.bad_nfix[label] = nfix

        # if fixing is needed, put copy of orig as ts_unfilt
        if nfix :    ts_unfilt = copy.deepcopy(arr)
        else:        ts_unfilt = None

        return arr_fixed, ts_unfilt


    # -----------------------

    def read_data_from_solo_file(self, fname, dtype=float):
        """Using information stored in args_dict, try opening and reading
        either the resp_file or card_file.  
        
        Returns two objects: an int (0 if all went well, else
        nonzero), and the 1D time series array that is dtype=float by 
        default.

        """

        # read in data
        all_col = self.read_and_check_data_file(fname)
        arr     = self.extract_list_col(all_col, 0, dtype=dtype) 

        return 0, arr

    def read_data_from_phys_file_and_json(self):
        """Read physio file and json combo, and try to extract any physio
        columns of data there.  Fill in a data_dict, whose keys are
        the labels of the physio data, and whose values are the 1D
        arrays of each time series. 

        Returns 2 objects: an int (0 is success, nonzero is fail) and
        the data_dict.

        """

        fname      = self.args_dict['phys_file']
        D          = self.args_dict['phys_json_dict']
        samp_freq  = self.args_dict['freq']
        all_col    = self.read_and_check_data_file(fname)

        # our object to populate, with key=label and value=time_series info
        data_dict = {}

        # for resp check, added second keyword bc it appeared in an
        # openneuro collection
        if 'respiratory' in D['Columns'] :
            if self.verb:
                ab.IP("Reading resp data from:\n{}".format(fname))

            # read in data
            idx = D["Columns"].index('respiratory')
            data_dict['resp'] = self.extract_list_col(all_col, idx)
        elif 'respiration' in D['Columns'] :
            if self.verb:
                ab.IP("Reading resp data from:\n{}".format(fname))

            # read in data
            idx = D["Columns"].index('respiration')
            data_dict['resp'] = self.extract_list_col(all_col, idx)

        if 'cardiac' in D['Columns'] :
            if self.verb:
                ab.IP("Reading card data from:\n{}".format(fname))

            # read in data
            idx = D["Columns"].index('cardiac')
            data_dict['card'] = self.extract_list_col(all_col, idx)

        if not(len(data_dict)) :
            print("** ERROR: could not find any columns in {} that were "
                  "labelled like data".format(fname))
            return 1, {}

        return 0, data_dict

    def extract_list_col(self, all_col, idx, dtype=float):
        """For data that has been read in as a list of lists, extract the
        [idx] column.

        If a '' (or bad "null") value is hit for floating point data,
        it is replaced by a np.nan, so that it will be interpolated
        later.

        Return that column as an array of floats, by default.

        """

        ncol = len(all_col[0])
        if idx >= ncol :
            msg = "index {} cannot be used, ".format(idx)
            msg+= "since ncol = {}".format(ncol)
            ab.EP(msg)

        N   = len(all_col)
        arr = np.zeros(N, dtype=dtype)
        for ii in range(N):
            val = all_col[ii][idx]
            if val == '' :
                if np.issubdtype(np.dtype(dtype), np.floating) :
                    arr[ii] = np.nan
                else:
                    ab.EP("cannot replace null value with NaN "
                          "for non-floating data")
            else:
                arr[ii] = val

        return arr

    def read_and_check_data_file(self, fname):
        """Try to read in datafile fname (which has 1 or more columns of
        numbers), and put it through The Gauntlet of basic checks for
        badness.  Fail (or not) according to the user's whims.

        Return a list of the data, one list per row.
        """

        HAVE_BADNESS = 0
        all_col, bad_nanlist, bad_nulllist, dict_of_len = \
            read_column_text_to_float_list(fname, verb=self.verb)

        if self.exit_on_null and len(bad_nulllist) :
            ab.EP1("exit due to null values present in {}".format(fname))
            HAVE_BADNESS+= 1
        if self.exit_on_nan and len(bad_nanlist) :
            ab.EP1("exit due to nan values present in {}".format(fname))
            HAVE_BADNESS+= 1
        if self.exit_on_rag and len(dict_of_len)>1 :
            ab.EP1("exit due to raggedness present in {}".format(fname))
            HAVE_BADNESS+= 1
        if HAVE_BADNESS :
            sys.exit(3)

        return all_col
            
    def check_end_time_phys_ge_vol(self, label):
        """Check if the 'label' physio time series's end time (which is offset
        by the start_time parameter) is greater than or equal to that
        of the volumetric data (= MRI).  This kinda determines if it
        makes sense to continue with the calculation---see 
        check_end_time_phys_ge_final_slice(...) for a more official one.
        """

        if not(self.have_label(label)) :
            return False

        phys_end_time = self.data[label].end_time

        if phys_end_time < self.duration_vol :
            return False
        else:
            return True

    def check_end_time_phys_ge_final_slice(self, label):
        """Check if the final EPI slice is covered by the label's physio
        time series, using last_sample_time and the endpoint tolerance from
        lpf.find_vol_slice_times(...). If physio coverage is short of the EPI
        duration by one slice or less, it will be extrapolated automatically.
        Padded is done by repeating the final physio value. More non-covered
        slices require '-do_pad_phys2epi Yes', which extends the recording 
        end_time to duration_vol on the physio sampling grid. Only short
        extensions are intended; each padding operation produces a warning.
        """

        if not(self.have_label(label)) :
            return False
        
        # just shorter names
        start_time    = self.start_time
        phys_end_time = self.data[label].end_time
        mri_end_time  = self.vol_final_slice_time
        phys_last_sample_time = self.data[label].last_sample_time
        is_fail, EPS = lpu.calc_sample_series_eps( self.data[label].samp_delt )
        if is_fail :
            return False

        print("++ ({}) Start time physio : {:0.6f}".format(label, start_time))
        print("++ ({}) End times of physio and MRI:".format(label))
        print("   physio last sample   : {:0.6f}".format(phys_last_sample_time))
        print("   final MRI slice time : {:0.6f}".format(mri_end_time))

        # check about how many EPI slices are missing from physio coverage
        slice_times = np.unique(self.vol_slice_times)
        epi_times = np.arange(self.vol_nv)[:, None]*self.vol_tr + slice_times
        n_missing = np.count_nonzero(epi_times - phys_last_sample_time > EPS)
        if n_missing > 1 and not(self.do_pad_phys2epi) :
            ab.EP1(" -- Final duration problem ({}) -- ".format(label))
            ab.EP1("{} distinct slice acquisition times lack {} physio; "
                   "use '-do_pad_phys2epi Yes' to pad to EPI duration"
                   "".format(n_missing, label))
            return False

        tsobj = self.data[label]
        if self.do_pad_phys2epi :
            # end_time is the recording boundary, not the last sample time.
            n_intervals = (self.duration_vol-tsobj.start_time)/tsobj.samp_delt
            nt = int(np.ceil(np.nextafter(n_intervals, -np.inf)))
        elif n_missing == 1 :
            n_intervals = (mri_end_time-tsobj.start_time)/tsobj.samp_delt
            nt = int(np.ceil(np.nextafter(n_intervals, -np.inf))) + 1
        else:
            return True

        if self.pad_phys_time_series(label, nt) :
            return False
        if mri_end_time - tsobj.last_sample_time > EPS :
            ab.EP1("{} physio grid at the EPI end cannot match the final slice "
                   "within the sampling tolerance".format(label))
            return False
        return True

    def pad_phys_time_series(self, label, nt):
        """Extend a physio recording by repeating its final sample value.

        Parameters
        ----------
        label : str
            Physio input to extend: 'card' or 'resp'.
        nt : int
            Required total number of samples on the existing physio grid.
            Recordings that are already this long are left unchanged.

        Returns
        -------
        is_fail : int
            0 for success or no extension, nonzero for an empty recording
            that has no final sample value to repeat.

        Notes
        -----
        Intended only for short tail extensions. Existing samples and the
        sampling interval are preserved. Update ts_orig, tvalues and
        indices_vol, and warn with the added duration and sample count.
        No peaks or troughs are estimated or changed. Their normal processing
        remains later in the pipeline. start_time is unchanged; end_time,
        last_sample_time and duration_ts_orig reflect the added samples.
        """

        tsobj = self.data[label]
        n_orig = tsobj.n_ts_orig
        if nt <= n_orig :
            return 0
        if n_orig == 0 :
            ab.EP1("cannot pad empty {} physio data".format(label))
            return 1

        tsobj.ts_orig = np.pad(tsobj.ts_orig, (0, nt-n_orig), mode='edge')
        tsobj.tvalues = tsobj.start_time + np.arange(nt)*tsobj.samp_delt
        tsobj.indices_vol = tsobj.get_indices_vol_duration()
        ab.WP("({}) Padded physio by {:.6f} s ({} samples), repeating the final value"
              "".format(label, (nt-n_orig)*tsobj.samp_delt, nt-n_orig))
        return 0

    def have_label(self, label):
        """Do we appear to have a 'label' data obj?"""

        if label not in list(self.data.keys()):
            ab.WP("label '{}' does not appear in data dict".format(label))
            return False
        else: 
            return self.data[label] != None

    def count_load_proc(self, label):
        """Get number of proc files loaded in for given label."""
        return len(self.load_proc[label])

    def prefilt_winwid(self, label):
        """If prefiltering the card/resp (=label) time series (e.g. with a
        median filter), convert the specified window size (units of
        sec) to n time points; at this point, the time series should
        be at its original time sampling resolution still.  Return
        integer, min=1."""

        winwid = int(np.ceil(self.init_samp_freq * self.prefilt_win[label]))
        winwid = max(winwid, 1)

        wtxt = ''
        if   winwid < 5 :                      wtxt = 'small'
        elif winwid >= self.init_samp_freq :   wtxt = 'big'

        if wtxt :
            print("+* NB: {} data prefilter window size is {} "
                  "({} time points), because\n"
                  "       data samp freq = {} Hz\n"
                  "       prefilt window = {} s\n"
                  "   Are you sure that's what you want?"
                  "".format(label, wtxt, winwid, 
                            self.init_samp_freq, self.prefilt_win[label]))
        return winwid

    # ----------
    
    @property
    def step_downsamp(self):
        """Downsampling factor from original sampling freq to what user has
        set as limit; return 1 means no downsampling most consistently, via
        different mechanisms."""
        if self.prefilt_max_freq <= 0 :
            # nothing to do (and factor of 1 is used to denote no change)
            return 1
        elif self.init_samp_freq < self.prefilt_max_freq :
            # nothing to do, and let user know
            print("++ No downsampling needed: "
                  "data sampling ({} Hz) < limit sampling freq ({} Hz)"
                  "".format(self.init_samp_freq, self.prefilt_max_freq))
            return 1
        else:
            # take every step-th value (min step=1)
            step = int(np.ceil(self.init_samp_freq / self.prefilt_max_freq))
            return max(step, 1)

    @property
    def freq_downsamp(self):
        """Calc frequency after physio sampling frequency after prefilter
        downsampling."""
        
        step = self.step_downsamp
        return self.init_samp_freq / step

    @property
    def n_slice_times(self):
        """Length of volumetric slice times list."""
        return len(self.vol_slice_times)

    @property
    def duration_vol(self):
        """The total amount of time (in sec) of the volumetric (= MRI)
        data, defined as the TR times the number of volumes."""
        return self.vol_tr * self.vol_nv

    @property
    def vol_final_slice_time(self): 
        """The actual maximum duration of data in the MRI, taking into account
        slice timing. This is the acquisition *time* of the last
        volumetric slice.
        """
        return self.duration_vol - self.vol_tr + max(self.vol_slice_times)

def find_bad_vals(x, bad_nums=None, verb=0):
    """For a 1D array x of length N, check for NaNs as well as any list of
possibly bad (finite) values to report, such as 0s.  Output a
True/False array of length N, where True highlights a bad value.

Parameters
----------
x : np.ndarray (1D)
    input array
bad_nums : list
    list of integer or float values that will be considered bad
verb : int
    verbosity level

Returns
-------
arr_bad : np.ndarray (1D)
    array of dtype=bool and len(x), with True values pointing out bad
    values in x.    

    """
    N = len(x)

    # 1) find nans

    arr_bad = np.logical_not(np.isfinite(x))

    if verb:
        nbadnan = np.sum(arr_bad)
        ab.IP("Number of bad 'nan' values found: {}".format(nbadnan))

    # 2) check for additional bad values, if listed

    if verb and len(bad_nums) :
        ttt = ', '.join([str(x) for x in bad_nums])
        ab.IP("List of bad 'extra fix' numbers: [{}]".format(ttt))

    nbadnum = 0
    if not(bad_nums is None) :
        for ii in range(N):
            if x[ii] in bad_nums :
                arr_bad[ii] = True
                nbadnum+= 1

    if verb:
        ab.IP("Number of bad 'extra fix' values found: {}".format(nbadnum))

    return arr_bad

def find_out_vals(x, arr_bad=None, out_perc=DEF_outlier_perc, verb=0):
    """For a 1D array x of length N, check for outliers to report.  Output
a True/False array of length N, where True highlights an outlier
value.

Parameters
----------
x : np.ndarray (1D)
    input array 
bad_arr : array
    boolean array of len(x), where True values are bad values to be
    avoided in the outlier estimation; if not provided, all values are used
out_perc : list
    a list of 2 numbers, for calculating an interquartile range (or
    analogue, when the values are changed). Outliers are defined to be
    + when > (value at upper perc ran) + 1.5 * (perc ran interval)
    + when < (value at lower perc ran) - 1.5 * (perc ran interval)
verb : int
    verbosity level

Returns
-------
arr_out : np.ndarray (1D)
    array of dtype=bool and len(x), with True values pointing out outlier
    values in x.

    """

    if len(out_perc) != 2:
        sys.exit("** ERROR: out_perc must have 2 values, not {}"
                 "".format(len(out_perc)))
    if out_perc[1] <= out_perc[0]:
        sys.exit("** ERROR: must have out_perc[1] > out_perc[0]")

    N = len(x)

    # make array of good values; kind of waste in some cases, but
    # simplifies later lines
    if not(arr_bad is None) :
        if len(arr_bad) != N:
            sys.exit("** ERROR: mismatched length arrays: {} and {}"
                     "".format(N, len(arr_bad)))
        arr_good = np.invert(arr_bad)
    else:
        arr_good = np.ones(N, dtype=bool)

    # If there are no good values, there is no population from which
    # to estimate outliers.  Return no additional outliers; the caller
    # can separately handle the fact that all values are already bad.
    if not(np.any(arr_good)) :
        return np.zeros(N, dtype=bool)

    median      = np.percentile(x[arr_good], 50)
    ran_bot, ran_top = np.percentile(x[arr_good], out_perc)
    ran_magn    = ran_top - ran_bot
    out_bnd_top = ran_top + 1.5*ran_magn
    out_bnd_bot = ran_bot - 1.5*ran_magn

    # make outlier array of len=N, where True points to outlier
    arr_out = x > out_bnd_top
    arr_out+= x < out_bnd_bot

    if verb:
        nout = np.sum(arr_out)
        print("++ Outlier check info:")
        print("   median        = {:.3f}".format(median))
        print("   [{:5.2f} %ile]  = {:.3f}".format(out_perc[0], ran_bot))
        print("   [{:5.2f} %ile]  = {:.3f}".format(out_perc[1], ran_top))
        print("   inlier range  = [{:.3f}, {:.3f}]"
              "".format(out_bnd_bot, out_bnd_top))
        print("++ Number of outliers found  : {}".format(nout))

    return arr_out

def calc_max_streak_true(B, verb=0):
    """For a 1D array of bools B, calculate the max streak of True values.
That is, what is the maximum number of times True occurs in a row.
Also output the array index at which the first max-length streak occurred.

If there are no True (= bad) values, then return: 0, -1.

Parameters
----------
B : np.ndarray
    1D array of boolean values
verb : int
    verbosity level

Returns
-------
max_len : int
    integer value of the length of the max streak
true_ind_strk_max : int
    index in array where (first) max-length streak started

    """

    N = len(B)

    if not(N) :    return 0, -1

    all_ind  = np.arange(N)        # all indices
    true_ind = all_ind[B]          # indices where True appears
    Ntrue    = len(true_ind)

    if verb :
        ab.IP("Total num of 'bad' values : {}".format(Ntrue))

    # special cases: Ntrue <=1
    if not(Ntrue) :    
        return 0, -1
    elif Ntrue == 1 :  
        if verb :
            print("++ Max streak of 'bad' values : {}".format(1))
            print("   First occurred at index    : {}".format(true_ind[0]))
        return 1, true_ind[0]
    
    # general cases: Ntrue >1
    all_strk, all_slen = make_list_of_streaks(B, verb=verb)
    
    # get max and loc of max, to report
    max_len = -1
    max_ind = -1
    for ii in range(len(all_slen)) :
        if all_slen[ii] > max_len :
            max_len = all_slen[ii]
            max_ind = ii
    true_ind_strk_max = all_strk[max_ind][0]

    if verb :
        print("++ Max streak of 'bad' values : {}".format(max_len))
        print("   First occurred at index    : {}".format(true_ind_strk_max))

    return max_len, true_ind_strk_max

def make_list_of_streaks(B, verb=0):
    """For a 1D array of bools B, calculate where streaks of consecutive
True values occur (creating a list of streak lists).  Also output a
list of the lengths of each streak.

Parameters
----------
B : np.ndarray
    1D array of boolean values
verb : int
    verbosity level

Returns
-------
all_strk : list
    list of all streaks, where each streak is a list of consecutive
    indices (so, a list of lists of ints)
all_slen: list
    list of the lengths of each streak (so, a list of ints of same len
    as all_strk)

    """

    N        = len(B)

    if not(N) :    return [], []

    all_ind  = np.arange(N)        # all indices
    true_ind = all_ind[B]          # indices where True appears
    Ntrue    = len(true_ind)

    # simple cases: Ntrue <=1
    if not(Ntrue) :    
        return [], []
    elif Ntrue == 1 :  
        return [[true_ind[0]]], [1]

    # general cases: Ntrue >1
    all_strk = []                  # hold each streak list
    all_slen = []                  # len of each streak list
    strk = [true_ind[0]]
    diff_ind = np.diff(true_ind)   # diffs of consec true_ind elements
    for ii in range(Ntrue-1):
        if diff_ind[ii] == 1:
            strk.append(true_ind[ii+1])
        else:
            # end streak...
            all_slen.append(len(strk))
            all_strk.append(copy.deepcopy(strk))
            # ... and start a new one
            strk = [true_ind[ii+1]]
    if strk:
        all_slen.append(len(strk))
        all_strk.append(copy.deepcopy(strk))

    if verb:
        nstrk = len(all_strk)
        maxlen = max(all_slen)
        ab.IP("Found {} streaks, with max length : {}".format(nstrk, maxlen))

    return all_strk, all_slen

def check_and_remove_arr_values(x, bad_vals=[], verb=0):
    """Check 1D array x for values that will be removed/purged.  If any of
the int or float values in the bad_vals list appear in x, then the
output array will be shorter than the input.

Parameters
----------
x : np.ndarray (1D)
    input array
bad_vals : list
    list of integer or float values that will be removed
verb : int
    verbosity level

Returns
-------
x_fixed : np.ndarray
    the input array x with any bad values removed
nrem : int
    number of points removed

"""

    # simple case, nothing really to do
    if not(len(bad_vals)) :    return copy.deepcopy(x), 0

    N = len(x)

    y = list(x)
    nrem = 0            # count number of points removed
    if verb :
        list_idx = []   # for verb, make list of points removed

    for ii in range(N-1, -1, -1):
        if y[ii] in bad_vals :
            tmp = y.pop(ii)
            nrem+= 1
            if verb :
                list_idx.append(ii)

    x_fixed = np.array(y)

    if verb :
        msg = "Removed this many bad values from the time series: "
        msg+= "{}".format(nrem)
        ab.IP(msg)
        if nrem :
            list_idx.reverse()
            str_idx = ', '.join([str(idx) for idx in list_idx])
            print("   These occurred at these indices:\n"
                  "   {}".format(str_idx))

    return x_fixed, nrem

# ---------------------------------------------------------------------

def check_and_fix_arr_badness(x, thr_nbad=None, thr_bad_strk=None,
                              fix_method='interp_linear',
                              bad_nums=[], outliers_bad=False,
                              out_perc=DEF_outlier_perc, verb=0):
    """Check 1D array x for badness (with some options/flexibility about
what 'badness' can mean), and either fix it or exit.  'Fixing' means
applying the fix method, such as linear interpolation.  The user can
set thr_nbad to be a threshold number of bad elements that x can have
before just exiting; thr_bad_strk can be set as a max number of
consecutive bad elements to allow before just exiting.  

If all values are bad, exit regardless of anything else.

By default, only NaN (and now actually +inf or -inf) values are
bad. The user can supply a list of elements that will be flagged as
bad (e.g., 0), or can turn on the ability to flag outliers as bad
(based on percentiles, which can also be controlled).

Parameters
----------
x : np.ndarray (1D)
    input array
thr_nbad : int
    threshold value for proceeding/fixing: if there are thr_nbad or
    more bad elements in x, then exit
thr_bad_strk : int
    threshold value for proceeding/fixing: if there is a streak of
    thr_bad_strk or more *consecutive* bad elements in x, then exit
fix_method : str
    the fix method to apply, from a list of: 'interp_linear'.
bad_nums : list
    list of integer or float values that will be considered bad
outliers_bad : bool
    control whether outlier values will be added to the output list
    of bad indices
out_perc : list
    a list of 2 numbers, for calculating an interquartile range (or
    analogue, when the values are changed). Outliers are defined to be
    + when > (value at upper perc ran) + 1.5 * (perc ran interval)
    + when < (value at lower perc ran) - 1.5 * (perc ran interval)
verb : int
    verbosity level

Returns
-------
x_fixed : np.ndarray
    the input array x with any bad values 'fixed' or replaced by the
    applied fix method.
nfix : int
    number of points fixed

    """

    if not(fix_method in ALL_fix_method) :
        msg = "{} is not in allowed list of fix_methods:\n".format(fix_method)
        msg+= "{}".format(','.join(ALL_fix_method))
        ab.EP(msg)

    # get the information on where badness occurs
    arr_bad, len_strk_bad, idx_strk_bad = \
        find_arr_bad_and_out( x, bad_nums=bad_nums, 
                              outliers_bad=outliers_bad,
                              out_perc=out_perc, verb=verb )
    tot_nbad = np.sum(arr_bad)

    # automatic check: tooo much badness
    if tot_nbad >= len(x) :
        ab.EP("all time points appeared to be bad :(")

    # apply any thresholds, if doing so
    if thr_nbad != None :
        print("++ Check for total num of bad points (threshold = {})"
              "".format(thr_nbad))
        if tot_nbad >= thr_nbad :
            print("** ERROR: exiting, too many bad points found : {}"
                  "".format(tot_nbad))
            sys.exit(9)
        else:
            print("++ OK, continuing since fewer bad points found : {}"
                  "".format(tot_nbad))
    if thr_bad_strk != None :
        print("++ Check for streak length of bad points (threshold = {})"
              "".format(thr_bad_strk))
        if len_strk_bad >= thr_bad_strk :
            print("** ERROR: exiting, bad point streak too long : {}"
                  "".format(len_strk_bad))
            sys.exit(9)
        else:
            print("++ OK, continuing since bad point streak is shorter : {}"
                  "".format(len_strk_bad))

    # simple case of fixing: no bad points!
    if not(tot_nbad) :
        x_fixed = copy.deepcopy(x)
        return x_fixed, 0

    # if this point is reached, there are fixes to be made
    if fix_method == 'interp_linear' :
        x_fixed = calc_linear_interp(x, arr_bad, verb=verb)

    return x_fixed, tot_nbad


def calc_linear_interp(x, arr_bad, verb=0):
    """Perform linear interpolation over streaks of bad points in a 1D
array x.  The 'bad points' are highlighted by the True values in the
1D array of bools arr_bad (which has same len as x).  Streaks of
badness that hit either endpoint are replaced with the closest,
non-bad value.

Parameters
----------
x : np.ndarray (1D)
    input array
arr_bad : np.ndarray (1D)
    array with dtype=bool, where True marks bad points to be
    interpolated
verb : int
    verbosity level

Returns
-------
x_fixed : np.ndarray
    the input array x with any bad values 'fixed' or replaced by the
    applied fix method.

    """

    N = len(x)
    if N != len(arr_bad) :
        msg = "inconsistent array lengths: "
        msg+= "{} and {}".format(N, len(arr_bad))
        ab.EP(msg)
    
    nbad    = np.sum(arr_bad)
    x_fixed = copy.deepcopy(x)

    # simple case
    if nbad == 0 :    return x_fixed

    # general case: nbad > 0

    # get list of streaks of indices where interp will happen (and
    # don't use second output from here, because we might alter
    # all_strk)
    all_strk, tmp_ignore = make_list_of_streaks(arr_bad, verb=verb)

    # deal with possible streaks at either end of time series, special
    # case: just replace with closest non-bad element, and remove
    # streak from list
    if len(all_strk) > 0 and all_strk[0][0] == 0 :            # first streak, starting index
        if verb :
            nnn = len(all_strk[0])
            msg = "replace badness at start with simple fill, N : "
            msg+= "{}".format(nnn)
            ab.WP(msg)
        good_ind = all_strk[0][-1]+1    # first index value after streak
        if good_ind > N-1 :
            ab.EP("can't interpolate if whole time series is bad (upper)")
        val = x_fixed[good_ind]
        for ii in range(good_ind):
            x_fixed[ii] = val
        tmp = all_strk.pop(0)
    if len(all_strk) > 0 and all_strk[-1][-1] == N-1 :         # last streak, ending index
        if verb :
            nnn = len(all_strk[-1])
            msg = "replace badness at end with simple fill, N : "
            msg+= "{}".format(nnn)
            ab.WP(msg)
        good_ind = all_strk[-1][0]-1    # first index value after streak
        if good_ind < 0 :
            ab.EP("can't interpolate if whole time series is bad (lower)")
        val = x_fixed[good_ind]
        for ii in range(good_ind, N):
            x_fixed[ii] = val
        tmp = all_strk.pop(-1)

    # ... and interp the rest/remainder of streaks now
    nstrk = len(all_strk)
    for ii in range(nstrk):
        strk = all_strk[ii]   # don't need to copy
        A = strk[0] - 1
        B = strk[-1] + 1
        delta_x = (x_fixed[B] - x_fixed[A])/(B-A)
        for nn in range(len(strk)):
            idx = strk[nn]
            x_fixed[idx] = x_fixed[A] + (1+nn)*delta_x

    return x_fixed



def find_arr_bad_and_out(x, bad_nums=[], outliers_bad=False,
                         out_perc=DEF_outlier_perc, verb=0):
    """Provide information (not decision making) about badness in a 1D
array x. Check for NaNs (including +inf and -inf) as well as any list
of possibly bad (finite) values to report, such as 0s.  The output
list of bad indices will point to values that might be replaced later
with interpolation or some other procedure.

Also check for outliers (estimated from arr elements that are not NaNs
or bad_nums).

Parameters
----------
x : np.ndarray (1D)
    input array
bad_nums : list
    list of integer or float values that will be considered bad
outliers_bad : bool
    control whether outlier values will be added to the output list
    of bad indices
out_perc : list
    a list of 2 numbers, for calculating an interquartile range (or
    analogue, when the values are changed). Outliers are defined to be
    + when > (value at upper perc ran) + 1.5 * (perc ran interval)
    + when < (value at lower perc ran) - 1.5 * (perc ran interval)
verb : int
    verbosity level

Returns
-------
arr_bad : np.ndarray
    1D array of bools: True marks bad elements, and False are OK ones;
    np.sum(arr_bad) gives the total number of bad elements
len_strk_bad: int
    count of longest streak of consecutive bad values
idx_strk_bad: int
    index in the array that starts the (first) longest streak of 
    consecutive bad values

    """

    if type(x) != np.ndarray :
        sys.exit("** ERROR: input must be numpy array")
    if len(np.shape(x)) != 1 :
        sys.exit("** ERROR: input must be 1D array")

    N = len(x)

    # point out bad values
    arr_bad = find_bad_vals(x, bad_nums=bad_nums, verb=verb)

    # find outliers: makes output to terminal, and the array can be
    # combined with arr_bad, below
    arr_out = find_out_vals(x, arr_bad=arr_bad,
                            out_perc=out_perc, verb=verb)

    # outliers can become part of the bad list
    if outliers_bad : 
        nout = np.sum(arr_out)
        ab.IP("Add any outliers to the bad list, N = {}".format(nout))
        arr_bad += arr_out

    # find bad streaks: calc max number of consecutive bad (= True
    # here) elements 
    len_strk_bad, idx_strk_bad = calc_max_streak_true(arr_bad, verb=verb)

    return arr_bad, len_strk_bad, idx_strk_bad

# ==========================================================================

def float_or_nan(x):
    """Take a number x and return float(x) if possible, or a numpy.nan if
it ain't.  Leading and trailing whitespace within the string should
not have any effect.

Parameters
----------
x : str
    possibly floatable str

Returns
-------
xfl : float
    a floatized version of x, either float(x) or NAN

    """

    try:
        return float(x)
    except:
        return np.nan

def float_or_nan_or_whitespace(x):
    """Take a number x and return '' if it is empty or only whitespace,
then float(x) if possible, or a numpy.nan if it ain't either.  Leading and
trailing whitespace within the string should not have any effect.


Parameters
----------
x : str
    possibly floatable str

Returns
-------
xfl : float or null str ('')
    a floatized version of x, either float(x) or NAN, or ''

    """

    y = x.strip()

    if not(y) :
        return ''

    try:
        return float(y)
    except:
        return np.nan

def check_raggedness_of_lines(L, verb=0):
    """For a given list of line lengths L (= simple list of integers),
determine and report on the raggedness of the lines it summarizes.

Parameters
----------
L : list 
    list of integer values, here corresponding to the line lengths of
    an input array
verb : int
    verbosity level whilst processing

Returns
-------
dict_of_len : dict
    dictionary of the list of lengths

    """

    # flag any raggedness, ignoring bad_nullist items
    maxlen = max(L)
    dict_of_len = {}
    for ii in range(1, maxlen+1):
        # keep track of how many row length varieties exist
        nnn = L.count(ii)
        if nnn :
            dict_of_len[ii] = nnn
    ndlen = len(dict_of_len)

    if verb and ndlen==1 :
        ab.IP("No apparent raggedness in the data columns")

    if ndlen > 1 :
        ab.WP("apparent raggedness in the file")

        # make parallel arrays of keys (each line length) and values
        # (number of lines for a given length), sorted in descending
        # order of values
        akeys = np.zeros(ndlen, dtype=int)
        avals = np.zeros(ndlen, dtype=int)
        idx   = 0 
        for k, v in dict_of_len.items():
            akeys[idx] = k
            avals[idx] = v
            idx+=1
        sortmap = np.argsort(avals) # map of how to sort akeys and avals

        # printout in reversed order
        for nn in range(ndlen):
            ii = sortmap[ndlen-1-nn]
            k = akeys[ii]
            v = avals[ii]

            if not(nn):
                ext = " (the majority)"
            else:
                all_ind = list(np.where(L == k)[0] + 1)
                ind_str = ", ".join([str(ind) for ind in all_ind])
                ext     = ", in lines: {}".format(ind_str)
            print("   {:6d} rows have {} items{}".format(v, k, ext))

    return dict_of_len

def sep_for_file(fname):
    """Rules to decide what char/str to use as a within-line separator for
a particular data file (mainly from its extension), such as CSV,
*.csv.gz, TSV, etc.

Parameters
----------
fname : str
    full name of file (path not needed, but OK); file need not exist

Returns
-------
sep : str
    string that will be used to separate items within each row.

    """

    # decide what to use as a within-line separator
    fname_low = fname.lower()
    if fname_low.endswith('.tsv') or fname_low.endswith('.tsv.gz') :
        sep = '\t'
    elif fname_low.endswith('.csv') or fname_low.endswith('.csv.gz') :
        sep = ','
    else:
        sep = None    # whitespace

    return sep


def read_column_text_to_float_list(fname, verb=1):
    """Read in a text file fname that is supposed to be one or more
columns of numbers.  The file fname will often be TSV or CSV (and can
be zipped), and split appropriately; other extensions will be split at
whitespace.

Identifying and dealing the potential NaN values, such as lines with
alphabetic text or which are empty, are the greatest challenge here.

If a row is empty or space-only, or if an element within a row is
empty or space-only (e.g., if a CSV has only whitespace between two
commas),
-> put a null str '' there, and add to bad_nulllist

If an element within a row cannot be converted with float(x),
-> put a np.nan there, and add to bad_nanlist

Additionally, raggedness is checked for in the file
-> recorded in dict_of_len

** NB: if any of the following is true for the outputs:
     len(bad_nulllist) > 0
     len(bad_nanlist)  > 0
     len(dict_of_len)  > 1
   ... then there is some kind of badness in the input file

If empty and/or whitespace-only rows occur at the end of fname, that
is not considered a warning/error.

Parameters
----------
fname : str
    text file, assumed to be columnar
verb : int
    verbosity level whilst processing

Returns
-------
tlist : list
    list form of text file, all numbers converted to floats (including
    NaNs) or empty strings (''s).  Each element in tlist is a list of
    floats and ''s.  The idea is ''s will be flagged to be dealt with
    later, not just left as they are!
bad_nanlist : list (of lists)
    list of NaNs occurring; each element of nanlist is a sublist, with
    elements:
      [0] zerobase index of row with the NaN
      [1] the full string of the NaN-causing row
bad_nulllist : list (of lists)
    list of ''s occurring; each element of nulllist is a sublist, with
    elements:
      [0] zerobase index of row which led to ''
      [1] the full string of the ''-causing row
dict_of_len : dict
    a dictionary summarizing the lengths of each line in fname.  Each
    key is a length of line occurring in the file, and each value is
    how many times that line length occurred.

    """

    BAD_RETURN = {}

    if verb:
        ab.IP("Start reporting this file:\n{}".format(fname))

    if not(os.path.isfile(fname)) :
        ab.EP1("cannot read file:\n{}".format(fname))
        return BAD_RETURN

    # fname can be either zipped or unzipped
    if fname.endswith('.gz'):    opener = gzip.open 
    else:                        opener = open

    # decide what to use as a within-line separator
    sep = sep_for_file(fname)

    last_nonempty_row = -1          # used to trim empty rows at end
    idx   = 0
    tlist = []                      # total list, of lists or ''
    bad_nanlist  = []               # bad list: record nans
    bad_nulllist = []               # bad list: null/empty/missing items
    all_lenlist  = []               # count items per row
    with opener(fname, 'rt') as fff:
        for row in fff:
            # split row based on type of file
            rowsp     = row.split(sep)
            len_rowsp = len(rowsp)

            if len_rowsp == 0 :  
                # when sep=None and a row is empty/whitespace
                bad_nulllist.append([idx, row])
                all_lenlist.append( 0 )
                tlist.append('')
            elif len_rowsp == 1 :
                # single item per line
                xfl = float_or_nan_or_whitespace(rowsp[0])
                if '' == xfl :
                    bad_nulllist.append([idx, row])
                    all_lenlist.append( 0 )
                elif np.logical_not(np.isfinite(xfl)) :
                    bad_nanlist.append([idx, row])
                    all_lenlist.append( 1 )
                    last_nonempty_row = idx
                else:
                    all_lenlist.append( 1 )
                    last_nonempty_row = idx 
                tlist.append([xfl])
            else:
                # multicolumn
                xfllist = [float_or_nan_or_whitespace(x) for x in rowsp]
                # one row can be in multiple bad lists
                if '' in xfllist :
                    bad_nulllist.append([idx, row])
                if np.sum([np.logical_not(np.isfinite(x)) for x in xfllist \
                           if isinstance(x, float)]) :
                    bad_nanlist.append([idx, row])
                all_lenlist.append( len_rowsp )
                tlist.append(xfllist)
                last_nonempty_row = idx
            idx+=1 

    # clean up stuff

    # count number of empty/whitespace-only rows at end
    Nempty_end = idx - last_nonempty_row - 1
    if verb and Nempty_end:
        print("+* NB: there were {} empty/whitespace-only rows at the "
              "end of the file".format(Nempty_end))

    # if empty rows are simply at end of file, don't treat as bad and
    # remove from list (doing so from back of list)
    Nnull = len(bad_nulllist)
    for ii in range(Nnull-1, -1, -1):
        if bad_nulllist[ii][0] > last_nonempty_row :
            tmp = bad_nulllist.pop(ii)
    Nnull = len(bad_nulllist)

    # remove empty end rows from these lists, too
    tlist       = copy.deepcopy(tlist[:last_nonempty_row+1])
    all_lenlist = copy.deepcopy(all_lenlist[:last_nonempty_row+1])

    # guard against empty list
    if not(all_lenlist) :
        msg = "no nonempty data rows found in file:\n"
        msg+= "{}".format(fname)
        ab.EP(msg)

    # flag any raggedness, ignoring bad_nullist items
    dict_of_len = check_raggedness_of_lines(all_lenlist, verb=verb)

    # COMMENT:
    # at this point there are 2 kinds of badness marked in the tlist: 
    #   ''     : where a row or element value was '' or whitespace
    #            (and see bad_nulllist)
    #   np.nan : otherwise, where float(x) would cause an error
    #            (and see bad_nanlist)
    # additionally, if len(dict_of_len)>1, then there is badness in
    # the form of raggedness in the input file.

    tmp = report_on_bad_list(bad_nanlist, label='nan', verb=verb)
    tmp = report_on_bad_list(bad_nulllist, label='null', verb=verb)

    if verb:    ab.IP("End reporting.")

    return tlist, bad_nanlist, bad_nulllist, dict_of_len

def report_on_bad_list(L, label='', verb=0):
    """Print information to terminal about a bad list.  Recall that it is
the zero-based array index stored, and we generally want to report the
one-based line number."""

    N = len(L)
    if label[-1] != ' ':
        label = label + ' '

    # nothing to do
    if not(N): 
        ab.IP("Good: No items found in bad {}list".format(label))
        return 0

    ab.WP("Found items in bad {}list, N = {}".format(label, N))
    if verb:
        for x in L:
            idx = x[0] + 1
            txt = repr(x[1]) # raw/canonical string 
            print("   [line: {:5d}] {}".format(idx, txt))
        
    return 0

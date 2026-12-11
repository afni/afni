#!/usr/bin/env python

import sys, os
import copy
import numpy  as np
from   scipy  import signal              as sps

from   afnipy import afni_base           as ab
from   afnipy import lib_physio_peaks    as lpp
from   afnipy import lib_physio_phases   as lpph
from   afnipy import lib_physio_rvt      as lprvt
from   afnipy import lib_physio_convolve as lpcon
from   afnipy import lib_physio_plot     as lpplt
from   afnipy import lib_physio_util     as lpu
from   afnipy import lib_physio_outliers as lpo


# ===========================================================================

# set of allowed time series labels for calculation at present
PO_all_label = ['card', 'resp']
PO_rvt_label = ['resp']
PO_hr_label  = ['card']

# ===========================================================================

def check_label_all(label):
    """Simple check for most main funcs, that label is both present and
valid."""

    if not(label) :
        msg = "must provide label kwarg from allowed list:\n"
        msg+= "{}".format(', '.join(PO_all_label))
        ab.EP(msg)
    elif not(label in PO_all_label) :
        msg = "label '{}' is not in allowed list:\n".format(label)
        msg+= "{}".format(', '.join(PO_all_label))
        ab.EP(msg)

def check_label_rvt(label):
    """Simple check for some main funcs, that label is both present and
valid for RVT calcs (e.g., might only apply to 'resp' label)."""

    if not(label) :
        msg = "must provide label kwarg from allowed RVT list:\n"
        msg+= "{}".format(', '.join(PO_rvt_label))
        ab.EP(msg)
    elif not(label in PO_rvt_label) :
        msg = "label '{}' is not in allowed RVT list:\n".format(label)
        msg+= "{}".format(', '.join(PO_rvt_label))
        ab.EP(msg)

def check_label_hr(label):
    """Simple check for some main funcs, that label is both present and
valid for HR calcs (e.g., might only apply to 'card' label)."""

    if not(label) :
        msg = "must provide label kwarg from allowed HR list:\n"
        msg+= "{}".format(', '.join(PO_hr_label))
        ab.EP(msg)
    elif not(label in PO_hr_label) :
        msg = "label '{}' is not in allowed HR list:\n".format(label)
        msg+= "{}".format(', '.join(PO_hr_label))
        ab.EP(msg)

def check_empty_list(x, count, lab_title, label):
    """Simple check whether a peak, trough or phase list x is empty or
not.  Whine if it is, and return nonzero.  If things are cool, just
return 0.

    """

    if len(x) == 0 :
        msg = "Step [{}] '{}' creates empty list ".format(count, lab_title)
        msg+= "for {} data".format(label)
        ab.EP1(msg)
        return 1
    return 0


# ---------------------------------------------------------------------------

def calc_timing_selection_phys(pcobj, label=None, verb=0):
    """Calculate the 'timing selection array' for the ts_obj
(=pcobj.data[label]) time series tvalues, for each MRI slice based on
the slice timing information.  That is, for any of the
card/resp/etc. time series, we will likely output slicewise
regressors, and we need to know where to sample the physio time series
to match with each MRI slice.  The 'timing array' records this
information, for each type of data.  We basically step through the
finely-sampled physio data 'x-axis', and figure out which values
correspond to a given coarse-sampled MRI slice.

Parameters
----------
pcobj : pcalc_obj class
    object with all necessary input time series info; will also store
    outputs from here; contains dictionary of ts_objs
label : str
    (non-optional kwarg) label to determine which time series is
    processed, and in which sub-object information is stored.  Allowed
    labels are stored in the PO_all_label list.

Returns
-------
is_ok : int
    was processing OK (= 0) or not (= nonzero)

    """

    if verb : ab.IP("Start phys arr timing calc for {} data".format(label))

    check_label_all(label)

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix

    slice_times = pcobj.vol_slice_times            # coarse, MRI timing
    nslice      = len(slice_times)                  # num of MRI slices
    vol_nv      = pcobj.vol_nv                     # num of MRI vols
    vol_tr      = pcobj.vol_tr                     # coarse, MRI sampling (s)
    tvals       = pcobj.data[label].tvalues        # fine, physio ts timing
    ntval       = len(tvals)                        # num of physio timepts
    samp_delt   = pcobj.data[label].samp_delt      # fine, physio sampling (s)
    
    # init output list of lists, holds: label, [timing indices]
    list_slice_sel_phys = []

    # go through, and find close time point in physio array to match MRI one
    for ii in range(nslice):
        lab = 's{:03d}.{}'.format(ii, label)
        # calc list of time-array indices for all MRI volumes for this slice
        all_ind = find_vol_slice_times(tvals, samp_delt, slice_times[ii], ii,
                                       vol_nv, vol_tr, verb=verb)
        list_slice_sel_phys.append([lab, copy.deepcopy(all_ind)])

    # done, store
    tsobj.list_slice_sel_phys = list_slice_sel_phys

    return 0

def calc_timing_selection_volbase(pcobj, label=None, verb=0):
    """Calculate the 'timing selection array' for the ts_obj
(=pcobj.data[label]) time series tvalues, **just starting at time 0,
for any volume-based regressor**, based on the slice timing
information.  That is, we need to know where to sample the physio time
series to match with the MRI volume (just initial slice, which we
assume is at t=0.0).  The 'timing array' records this information.  We
basically step through the finely-sampled physio data 'x-axis', and
figure out which values correspond to a given coarse-sampled MRI
slice.

NB: we *could* have just gotten this info as a special case of the
full physio slicewise regressors calculation, but decided to keep this
separate, to be more general.

Used for RVT, HR, etc.

Also store available pre-scan information (negative-time TR-grid indices)
separately, for response-function convolution before cropping to the EPI
time range in the final outputs.

Parameters
----------
pcobj : pcalc_obj class
    object with all necessary input time series info; will also store
    outputs from here; contains dictionary of ts_objs
label : str
    (non-optional kwarg) label to determine which time series is
    processed, and in which sub-object information is stored.  Allowed
    labels are stored in the PO_all_label list.

Returns
-------
is_ok : int
    was processing OK (= 0) or not (= nonzero)

    """

    if verb : ab.IP("Start volbase arr timing calc for {}".format(label))

    # this is for either card or resp data
    check_label_all(label)

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix

    slice_times = pcobj.vol_slice_times            # coarse, MRI timing
    nslice      = len(slice_times)                  # num of MRI slices
    vol_nv      = pcobj.vol_nv                     # num of MRI vols
    vol_tr      = pcobj.vol_tr                     # coarse, MRI sampling (s)
    tvals       = pcobj.data[label].tvalues        # fine, physio ts timing
    ntval       = len(tvals)                        # num of physio timepts
    samp_delt   = pcobj.data[label].samp_delt      # fine, physio sampling (s)
    
    # calc list of time-array indices for all MRI volumes for this slice
    all_ind = find_vol_slice_times(tvals, samp_delt, 0.0, 0,
                                   vol_nv, vol_tr, verb=verb)

    # keep pre-scan samples on the same TR grid, separately
    npre = max(0, int(np.floor(-tvals[0] / vol_tr)))
    pre_ind = []
    if npre :
        pre_ind = find_vol_slice_times(tvals, samp_delt, -npre*vol_tr, 0,
                                       npre, vol_tr, verb=verb)

    # done, store both EPI-time and pre-scan time indices
    tsobj.list_slice_sel_volbase = all_ind
    tsobj.list_slice_sel_volbase_pre = pre_ind

    return 0

def find_vol_slice_times(tvals, samp_delt, slice_time0, slice_idx,
                         vol_nv, vol_tr, verb=0):
    """Take in a list of finely sampled physio data, whose 'x-axis' of
time values is tvals at sampling interval samp_delt.  Start at time
slice_time0, and find the list of indices corresponding to MRI slices
acquired every TR=vol_tr; there are vol_nv of them.

Parameters
----------
tvals : np.ndarray 
    1D array of physical time values (units = sec)
samp_delt : float
    sampling interval of the physio time series (basically, delta_t in tvals)
slice_time0 : float
    the value of the slice time to start from
slice_idx : int
    the index corresponding to which element in the slice timing list
    we are processing, for reporting purposes
vol_nv : int
    number of MRI volumes to get times for
vol_tr : float
    the MRI volume's TR (= sampling interval), in units of sec

Returns
-------
all_ind : list
    list of integers, representing where each MRI volume was acquired for
    this particular slice; later, these indices are used to select out values
    from other data times series that have the same length as tvals

    """

    ntval = len(tvals)              # len of tvalue array

    # slightly generous epsilon
    is_fail, EPS = lpu.calc_sample_series_eps( samp_delt )
    if is_fail :
        return False

    all_ind  = []                   # init: empty list of indices
    start    = 0                    # init: first index in tvals
    jj       = 0                    # init: first volume in MRI
    while jj < vol_nv :
        sli_time = slice_time0 + jj*vol_tr
        FOUND = False  # use to avoid potential for infinite loop in jj
        for kk in range(start, ntval):
            if sli_time < tvals[kk] or abs(sli_time - tvals[kk])<=EPS:
                # decision making about closest kk value
                idx_store = kk
                if kk > 0 :
                    # the idx before we stopped *could* be closer
                    if abs(sli_time-tvals[kk]) > abs(sli_time-tvals[kk-1]):
                        idx_store = kk-1
                all_ind.append(idx_store)
                start = idx_store+1
                jj+= 1
                FOUND = True
                break
        if not(FOUND) :
            break

    if len(all_ind) != vol_nv:
        print("** ERROR in slice {}'s timing:\n"
              "   found {} times (not nv={} of them) in the interval\n"
              "   {}..{} s, samp_delt = {}s"
              "".format(slice_idx,
                        len(all_ind), vol_nv, 
                        tvals[0], tvals[-1], samp_delt))
        sys.exit(5)

    return all_ind


# --------------------------------------------------------------------------

def make_str_ts_peak_trough(label, idx, lab_title, lab_short,
                            prefix='', odir='', ext='svg', 
                            all_subscript=True):
    """Construct an output filename for time series peak/trough plot, as
well as a title for the plot.

Parameters
----------
label : str
    label for type of time series: 'card', 'resp', etc.
idx : int
    this is for the idx-th step in processing, typically; gets 
    zeropadded to 2 numbers (00, 01, etc.)
lab_title : str
    longer descriptor of the idx-th step, for the title
lab_short : str
    short descriptor of the idx-th step, for the filename
prefix : str
    optional basename for full output
odir : str
    optional path for output directory
ext : str
    file extension type (prob stick with vector graphics)
all_subscript : bool
    bc one title has a subscript, make sure *all* do, so vertical
    space taken by title is constant (and figs don't jump); this adds
    a whitespace subscript at the end of the title, if no '$' is 
    already present in the title.

Returns
-------
fname : str
    name of file to be written
title : str
    string for the title at the top of the figure

    """

    # make the filename
    fname = '{}_{:02d}_{}.{}'.format(label, idx, lab_short, ext)
    if prefix :  fname = prefix + '_' + fname
    if odir :    fname = odir + '/' + fname

    # make the title string
    title = 'Process {} data: {}'.format(label, lab_title)

    # ensure subscript across all
    if all_subscript and not('$' in title) :
        title+= '$_{\\rm ~}$'

    return fname, title
    
# --------------------------------------------------------------------------

def calc_time_series_peaks(pcobj, label=None, verb=0):

    """Calculate the peaks for one of the ts_obj time series.  The time
series and processing is determined by the label given.  There is both
overlap and differentiation in the processing of various time series.

Parameters
----------
pcobj : pcalc_obj class
    object with all necessary input time series info; will also store
    outputs from here; contains dictionary of ts_objs
label : str
    (non-optional kwarg) label to determine which time series is
    processed, and in which sub-object information is stored.  Allowed
    labels are stored in the PO_all_label list.

Returns
-------
is_ok : int
    was processing OK (= 0) or not (= nonzero)

    """

    BAD_RETURN = 1    # in case things go awry

    if verb : 
        ab.IP("Start peak/trough calc for {} data".format(label))

    check_label_all(label)

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix

    if verb > 1 :
        msg = "In plots, step interval for lines: "
        msg+= "{}".format(tsobj.img_arr_step)
        ab.IP(msg)

    # -------- start of peak+trough estimation and refinement steps --------

    peaks   = []                                # null
    troughs = []                                # null; might not be calc'ed

    # each block of peak/trough detection works in about the same way,
    # and we comment on the pieces just in the first part

    # --------------
    count    = 0                                     # proc/filter steps
    lab_title = 'Bandpass and SciPy peak-finding'    # used in fig img
    lab_short = 'bp_scipy_peaks'                     # used in fig filename
    if verb :   ab.IP('({}) {}'.format(label, lab_title))

    # calculate peak and/or trough list (here, plus some extra info)
    peaks, idx_freq_mode, xfilt = \
        lpp.get_peaks_from_bandpass(tsobj.ts_orig,
                                    tsobj.samp_freq,
                                    tsobj.min_bps,
                                    max_bps=tsobj.max_bps,
                                    label=label,
                                    pcobj=pcobj,
                                    bp_sig_fac=tsobj.bp_sig_fac,
                                    verb=verb)
    tsobj.ts_orig_bp = copy.deepcopy(xfilt)          # save BPed ver of ts
    tsobj.bp_idx_freq_mode = idx_freq_mode           # save peak freq's idx
    if check_empty_list(peaks, count, lab_title, label) :  return BAD_RETURN

    # save output figure, if desired
    if pcobj.img_verb > 1 :
        # make image title and filename
        fname, title = make_str_ts_peak_trough(label, count, 
                                               lab_title, lab_short,
                                               prefix=prefix, odir=imdir)
        # make the image
        lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                          title=title, fname=fname,
                                          pcobj=pcobj,
                                          verb=verb)

        # bonus here: plot peaks on BP'ed time series
        lab_title = 'Bandpassed time series, with peaks'
        lab_short = 'bandpass_ts_peaks'
        fname, title = lpu.make_str_bandpass(label,
                                             lab_title, lab_short, 
                                             prefix=prefix, odir=imdir)
        lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                          title=title, fname=fname,
                                          pcobj=pcobj,
                                          use_bp_ts=True,
                                          verb=verb)

    # --------------
    count+= 1
    lab_title = 'Local peak refinement'
    lab_short = 'local_refine_peaks'
    if verb :   ab.IP('({}) {}'.format(label, lab_title))
    peaks = lpp.refinePeakLocations(peaks, 
                                    tsobj.ts_orig,
                                    is_troughs = False,
                                    verb=verb)
    if check_empty_list(peaks, count, lab_title, label) :  return BAD_RETURN

    if pcobj.img_verb > 1 :
        fname, title = make_str_ts_peak_trough(label, count, 
                                               lab_title, lab_short,
                                               prefix=prefix, odir=imdir)
        lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                          title=title, fname=fname,
                                          pcobj=pcobj,
                                          verb=verb)

    # --------------
    count+= 1
    if label == 'card' :
        lab_title = 'Local peak percentile filter'
        lab_short = 'perc_local_peaks'
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        peaks = lpp.percentileFilter_local(peaks, 
                                           tsobj.ts_orig,
                                           is_troughs = False,
                                           verb=verb)
    elif label == 'resp' :
        lab_title = 'Global peak percentile filter'
        lab_short = 'perc_global_peaks'
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        peaks = lpp.percentileFilter_global(peaks, 
                                            tsobj.ts_orig,
                                            is_troughs = False,
                                            verb=verb)
    if check_empty_list(peaks, count, lab_title, label) :  return BAD_RETURN

    if pcobj.img_verb > 1 :
        fname, title = make_str_ts_peak_trough(label, count, 
                                               lab_title, lab_short,
                                               prefix=prefix, odir=imdir)
        lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                          title=title, fname=fname,
                                          pcobj=pcobj,
                                          verb=verb)

    # --------------
    count+= 1
    lab_title = 'Peak proximity filter'
    lab_short = 'proxim_filter_peaks'
    if verb :   ab.IP('({}) {}'.format(label, lab_title))
    # NB: Originally used
    # lpp.getTimeSeriesPeriod_as_indices(tsobj.ts_orig) to get the
    # period_idx kwarg for this func; then seemed to make sense to use
    # the previously calc'ed idx_freq_mod instead, which should avoid
    # baseline drift.  *Then*, with some time series that have
    # multiple main freqs, came to view it best to put in *no*
    # period_idx par, but instead use med(interpeak interval) in the
    # code.
    peaks = lpp.removeClosePeaks(peaks, 
                                 tsobj.ts_orig,
                                 is_troughs = False,
                                 verb=verb)
    if check_empty_list(peaks, count, lab_title, label) :  return BAD_RETURN

    if pcobj.img_verb > 1 :
        fname, title = make_str_ts_peak_trough(label, count, 
                                               lab_title, lab_short,
                                               prefix=prefix, odir=imdir)
        lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                          title=title, fname=fname,
                                          pcobj=pcobj,
                                          verb=verb)

###### [PT: Nov 22, 2023] Disable this for now.  Too many datasets
###### have too many gaps and instances of large variability for doing
###### this *without* also checking for a local bump on which a peak
###### should be placed.  This can be revisited.
#    # --------------
#    count+= 1
#    lab_title = 'Add any missing peaks'
#    lab_short = 'add_missing_peaks'
#    if verb :   print('++ ({}) {}'.format(label, lab_title))
#    peaks = lpp.addMissingPeaks(peaks, 
#                                tsobj.ts_orig,
#                                is_troughs = False,
#                                verb=verb)
#    if check_empty_list(peaks, count, lab_title, label) :  return BAD_RETURN
#
#    if pcobj.img_verb > 1 :
#        fname, title = make_str_ts_peak_trough(label, count, 
#                                               lab_title, lab_short,
#                                               prefix=prefix, odir=imdir)
#        lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
#                                          title=title, fname=fname,
#                                          pcobj=pcobj,
#                                          verb=verb)


    # -------- trough considerations: resp only
    if label == 'resp' :
        # at present, ONLY troughs change in this IF condition branch

        # --------------
        count+= 1
        lab_title = 'Bandpass and SciPy trough-finding'    # used in fig img
        lab_short = 'bp_scipy_troughs'                          
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        troughs, _ = sps.find_peaks(-xfilt,
                                    width=int(tsobj.samp_freq/8))
        if check_empty_list(troughs, count, lab_title, label) :  
            return BAD_RETURN

        if pcobj.img_verb > 1 :
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short,
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                              troughs=troughs,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)

            # bonus here: plot peaks on BP'ed time series
            lab_title = 'Bandpassed time series, with troughs'
            lab_short = 'bandpass_ts_troughs'
            fname, title = lpu.make_str_bandpass(label,
                                                 lab_title, lab_short, 
                                                 prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, 
                                              troughs=troughs,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              use_bp_ts=True,
                                              verb=verb)

        # --------------
        count+= 1
        lab_title = 'Local trough refinement'
        lab_short = 'local_refine_troughs'
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        troughs = lpp.refinePeakLocations(troughs, 
                                          tsobj.ts_orig,
                                          is_troughs = True,
                                          verb=verb)
        if check_empty_list(troughs, count, lab_title, label) :
            return BAD_RETURN

        if pcobj.img_verb > 1 :
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short,
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                              troughs=troughs,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)

        # --------------
        count+= 1
        lab_title = 'Global trough percentile filter'
        lab_short = 'perc_global_troughs'
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        troughs = lpp.percentileFilter_global(troughs, 
                                              tsobj.ts_orig,
                                              perc_filt = 90.0,
                                              is_troughs = True, 
                                              verb=verb)
        if check_empty_list(troughs, count, lab_title, label) :
            return BAD_RETURN

        if pcobj.img_verb > 1 :
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short,
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks, 
                                              troughs=troughs,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)

        # note: leaving out separate left/right merger checks, because
        # those are examined in global check

        # --------------
        count+= 1
        lab_title = 'Trough proximity filter'
        lab_short = 'proxim_filt_troughs'
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        # NB: for period_idx arg here, could use
        # lpp.getTimeSeriesPeriod_as_indices(tsobj.ts_orig), but
        # instead use previously calc'ed idx_freq_mod, which should
        # avoid baseline drift.
        troughs = lpp.removeClosePeaks(troughs, 
                                       tsobj.ts_orig,
                                       is_troughs = True,
                                       verb=verb)
        if check_empty_list(troughs, count, lab_title, label) :
            return BAD_RETURN

        if pcobj.img_verb > 1 :
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short,
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                              troughs=troughs,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)


    if label == 'resp' :
        # this branch checks for features involving both peaks+troughs,
        # e.g., non-alternating vertex types

        # --------------
        count+= 1
        lab_title = 'Non-alternating vertex filter, 1'
        lab_short = 'nonalt_filt_vertices'
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        is_fail, peaks, troughs = lpp.filterNonaltVertices(peaks,
                                                          troughs,
                                                          tsobj.ts_orig,
                                                          verb=verb)
        if is_fail :  return BAD_RETURN
        if check_empty_list(peaks, count, lab_title, label) :
            return BAD_RETURN
        if check_empty_list(troughs, count, lab_title, label) :
            return BAD_RETURN

        if pcobj.img_verb > 1 :
            fname, title = make_str_ts_peak_trough(label, count,
                                                   lab_title, lab_short,
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                              troughs=troughs,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)

        # --------------
        count+= 1
        lab_title = 'Non-alternating vertex filter, 2'
        lab_short = 'nonalt_filt_vertices2'
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        is_fail, peaks, troughs = lpp.filterNonaltVertices2(peaks,
                                                           troughs,
                                                           tsobj.ts_orig,
                                                           verb=verb)
        if is_fail :  return BAD_RETURN
        if check_empty_list(peaks, count, lab_title, label) :
            return BAD_RETURN
        if check_empty_list(troughs, count, lab_title, label) :
            return BAD_RETURN

        if pcobj.img_verb > 1 :
            fname, title = make_str_ts_peak_trough(label, count,
                                                   lab_title, lab_short,
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                              troughs=troughs,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)

###### [PT: Nov 22, 2023] Disable this for now.  Too many datasets
###### have too many gaps and instances of large variability for doing
###### this *without* also checking for a local bump on which a trough
###### should be placed.  This can be revisited.
#        # --------------
#        count+= 1
#        lab_title = 'Add any missing troughs'
#        lab_short = 'add_missing_troughs'
#        if verb :   print('++ ({}) {}'.format(label, lab_title))
#        troughs = lpp.addMissingPeaks(troughs, 
#                                      tsobj.ts_orig,
#                                      is_troughs = True,
#                                      verb=verb)
#        if check_empty_list(troughs, count, lab_title, label) :
#            return BAD_RETURN
#
#        if pcobj.img_verb > 1 :
#            fname, title = make_str_ts_peak_trough(label, count, 
#                                                   lab_title, lab_short,
#                                                   prefix=prefix, odir=imdir)
#            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
#                                              troughs=troughs,
#                                              title=title, fname=fname,
#                                              pcobj=pcobj,
#                                              verb=verb)


    # ----- DONE with peak+trough estimation+refinement

    # add calculated results to obj 
    tsobj.peaks = peaks
    if len(troughs) :
        tsobj.troughs = troughs
    tsobj.proc_count+= count

    return 0

def run_interactive_peaks(pcobj, label=None, verb=0):
    """Do the interactive peak/trough selection for the 'label' data in
the pcobj. This updates the peaks within pcobj itself.

Parameters
----------
pcobj : pcalc_obj class
    object with all necessary input time series info; will also store
    outputs from here; contains dictionary of ts_objs
label : str
    (non-optional kwarg) label to determine which time series is
    processed, and in which sub-object information is stored.  Allowed
    labels are stored in the PO_all_label list.

Returns
-------
is_ok : int
    was processing OK (= 0) or not (= nonzero)

    """

    BAD_RETURN = 1    # in case things go awry

    if verb : 
        ab.IP("Start interactive plot for {} data".format(label))

    check_label_all(label)

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix

    # set up local quantities
    count = tsobj.proc_count   # NB: initialized to existing count
    peaks = tsobj.peaks
    troughs = tsobj.troughs    # might be empty list, which is fine
    is_fail, med_ival, mad_ival = lpu.calc_interval_stats_medmad(
        peaks, samp_delt=tsobj.samp_delt)
    if is_fail:
        return BAD_RETURN
    # **** decide if we still need local peaks and troughs arrays in
    # **** this func

    if verb > 1 :
        msg = "In plots, step interval for lines: "
        msg+= "{}".format(tsobj.img_arr_step)
        ab.IP(msg)

    # ----- run INTERACTIVE plot
    count+=1
    lab_title = 'Interactive peaks (ival$_{\\rm med}$ = '
    lab_title+= '{:0.3f} $\\pm$ {:0.3f} s)'.format(med_ival, mad_ival)
    lab_short = 'interact_peaks'
    if len(troughs) :
        lab_title+= ' and troughs'
        lab_short+= '_troughs'
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        if pcobj.img_verb > 0 or tsobj.do_interact :
            # [PT] *** should we output to imdir here?
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short,
                                                   prefix=prefix, 
                                                   odir=odir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                              troughs=troughs,
                                              add_ibandT=True,
                                              add_ibandB=True,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              do_show=True,
                                              do_interact=True,
                                              do_save=False,
                                              verb=verb)
            # ... and update local ones
            peaks   = copy.deepcopy(tsobj.peaks)
            troughs = copy.deepcopy(tsobj.troughs)
    else:
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        if pcobj.img_verb > 0 or tsobj.do_interact :
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short, 
                                                   prefix=prefix, 
                                                   odir=odir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                              add_ibandT=True,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              do_show=True,
                                              do_interact=True,
                                              do_save=False,
                                              verb=verb)
            # ... and update local ones
            peaks = copy.deepcopy(tsobj.peaks)

    # add calculated results to obj:
    # NB: the peaks/troughts get updated in tsobj when the interactive
    # mode is on in pplt.makefig_tsobj_peaks_troughs(), which it is by
    # definition here
    # NB2: we do not have "+= count" here, bc count was initialized as
    # the existing tsobj.proc_count; therefore here we _update_ fully, 
    # not increment; in other functions here, count was initialized 
    # differently
    tsobj.proc_count = count

    return 0

def make_final_image_peaks(pcobj, label=None, verb=0):
    """Make the final plot of peak/trough values for the 'label' data in
the pcobj.

Parameters
----------
pcobj : pcalc_obj class
    object with all necessary input time series info; will also store
    outputs from here; contains dictionary of ts_objs
label : str
    (non-optional kwarg) label to determine which time series is
    processed, and in which sub-object information is stored.  Allowed
    labels are stored in the PO_all_label list.

Returns
-------
is_ok : int
    was processing OK (= 0) or not (= nonzero)

    """

    BAD_RETURN = 1    # in case things go awry

    if verb : 
        ab.IP("({}) Make final peaks/troughs plot".format(label))

    check_label_all(label)

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix

    # set up local quantities
    count = tsobj.proc_count
    peaks = tsobj.peaks
    troughs = tsobj.troughs    # might be empty list, which is fine
    is_fail, med_ival, mad_ival = lpu.calc_interval_stats_medmad(
        peaks, samp_delt=tsobj.samp_delt)
    if is_fail :
        return BAD_RETURN

    # -------------- FINAL plot
    if count >= 10 :
        count+=1
    else:
        count = 10
    lab_title = 'Final peaks (ival$_{\\rm med}$ = '
    lab_title+= '{:0.3f} $\\pm$ {:0.3f} s)'.format(med_ival, mad_ival)
    lab_short = 'final_peaks'
    if len(troughs) :
        lab_title+= ' and troughs'
        lab_short+= '_troughs'
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        if pcobj.img_verb > 0 :
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short,
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                              troughs=troughs,
                                              add_ibandT=True,
                                              add_ibandB=True,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)
    else:
        if verb :   ab.IP('({}) {}'.format(label, lab_title))
        if pcobj.img_verb > 0 :
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short, 
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=peaks,
                                              add_ibandT=True,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)

    return 0

# ===========================================================================
# ===========================================================================

def calc_time_series_phases(pcobj, label=None, verb=0):
    """Calculate the phases of the peaks (possibly also using troughs) for
one of the ts_obj time series.  The time series and processing is
determined by the label given. 

Parameters
----------
pcobj : pcalc_obj class
    object with all necessary input time series info; will also store
    outputs from here; contains dictionary of ts_objs
label : str
    (non-optional kwarg) label to determine which time series is
    processed, and in which sub-object information is stored.  Allowed
    labels are stored in the PO_all_label list.

Returns
-------
is_ok : int
    was processing OK (= 0) or not (= nonzero)

    """

    if verb : ab.IP("Start phase calc for {} data".format(label))

    check_label_all(label)

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix

    # ----- preliminary check

    # Validate the final extrema collections here.  At this point they
    # might have come from automatic estimation, loaded files, or
    # interactive editing.
    if check_extrema(tsobj.peaks, tsobj.n_ts_orig, name='peaks') :
        return 1

    if label == 'resp' :
        if check_extrema(tsobj.troughs, tsobj.n_ts_orig, name='troughs') :
            return 1

    count     = 20                          # start with num >> peak/trough est
    lab_title = 'Estimating phase'
    lab_short = 'est_phase'
    if verb :   ab.IP('({}) {}'.format(label, lab_title))

    # ------- card phase estimation
    if label == 'card' :
        # card case is simple method
        phases = lpph.calc_phases_M1(tsobj, verb=verb)
        if check_empty_list(phases, count, lab_title, label) :  return 1

        if pcobj.img_verb > 1 :
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short, 
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=tsobj.peaks,
                                              phases=phases,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)

    elif label == 'resp' :
        #phases = lpph.calc_phases_M2(tsobj, verb=verb)  # older method
        phases = lpph.calc_phases_M3(tsobj, verb=verb,
                                     sign_mode=tsobj.retro_sign_mode)
        if check_empty_list(phases, count, lab_title, label) :  return 1

        if pcobj.img_verb > 1 :
            fname, title = make_str_ts_peak_trough(label, count, 
                                                   lab_title, lab_short, 
                                                   prefix=prefix, odir=imdir)
            lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=tsobj.peaks,
                                              troughs=tsobj.troughs,
                                              phases=phases,
                                              title=title, fname=fname,
                                              pcobj=pcobj,
                                              verb=verb)


    # ----- DONE with phase estimation: add to obj -----
    tsobj.phases = phases

    return 0

# --------

def check_extrema(extrema, nts, name='peaks'):
    """A helper function.

Check a list of extrema indices before further calculation
(esp. phase).  The extrema should contain at least two values, all
indices should fall within the time series, and the values should be
strictly increasing and unique.

This check is useful after all peak/trough processing has finished,
because the extrema might have come from automatic estimation,
previously saved files, or interactive editing.

Parameters
----------
extrema : list
    1D list of integer indices representing extrema locations,
    such as peaks or troughs
nts : int
    number of time points in the associated time series; valid
    extrema indices must be in the half-open interval [0, nts)
name : str
    optional label describing the extrema collection, such as
    'peaks' or 'troughs'; this is used in error messages

Returns
-------
is_fail : int
    0 if the extrema collection passes all checks, nonzero otherwise

    """

    N = len(extrema)

    if N < 2 :
        ab.EP1("too few {} for phase calculation: {}".format(name, N))
        return 1

    arr = np.array(extrema, dtype=int)

    if np.any(arr < 0) or np.any(arr >= nts) :
        msg = "{} indices must be in [0, {}), but found:\n".format(
            name, nts)
        msg+= "{}".format(list(arr))
        ab.EP1(msg)
        return 1

    if np.any(np.diff(arr) <= 0) :
        msg = "{} indices must be strictly increasing and unique:\n".format(
            name)
        msg+= "{}".format(list(arr))
        ab.EP1(msg)
        return 1

    return 0

# ===========================================================================

def calc_time_series_rvt(pcobj, label=None, verb=0):
    """Calculate regression volume per time (RVT), as described in:

    ``Separating respiratory-variation-related fluctuations from
    neuronal-activity-related fluctuations in fMRI'' by Rasmus
    M. Birn, Jason B.  Diamond, Monica A. Smith, and Peter
    A. Bandettini (2006).

This just uses the time series and respiration peak/trough info to
calculate an envelope for the time series, and the inter-peak
intervals to estimate 'instantaneous period'.

    """

    if verb : ab.IP("Start RVT calc for {} data".format(label))

    check_label_all(label)
    check_label_rvt(label)      # a practical RVT reality, at present

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix

    # ------ time series envelope
    count     = 21 
    lab_title = 'RVT envelope estimation'
    lab_short = 'rvt_env'
    if verb :   ab.IP('({}) {}'.format(label, lab_title))

    # calculate the upper and lower envelope
    upper_env = lprvt.interp_extrema_LIN(tsobj, tsobj.peaks, verb=verb)
    lower_env = lprvt.interp_extrema_LIN(tsobj, tsobj.troughs, verb=verb)    

    if pcobj.img_verb > 1 :
        fname, title = make_str_ts_peak_trough(label, count, 
                                               lab_title, lab_short, 
                                               prefix=prefix, odir=imdir)
        lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=tsobj.peaks,
                                          troughs=tsobj.troughs,
                                          upper_env=upper_env,
                                          lower_env=lower_env,
                                          title=title, fname=fname,
                                          pcobj=pcobj,
                                          verb=verb)

    # actual RVT (only plotted as regressor, later)
    count    += 1
    lab_title = 'RVT measure'
    lab_short = 'rvt_measure'
    if verb :   ab.IP('({}) {}'.format(label, lab_title))
    insta_per = lprvt.interp_intervals_LIN(tsobj, tsobj.peaks, verb=verb)
    rvt_ts    = (upper_env - lower_env) / insta_per

    if pcobj.img_verb > 1 :
        fname, title = make_str_ts_peak_trough(label, count, 
                                               lab_title, lab_short, 
                                               prefix=prefix, odir=imdir)
        lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=tsobj.peaks,
                                          troughs=tsobj.troughs,
                                          rvt=rvt_ts, 
                                          title=title, fname=fname,
                                          pcobj=pcobj,
                                          verb=verb)

    tsobj.rvt_ts = rvt_ts

    return 0

def calc_time_series_hr(pcobj, label=None, win=6, verb=0, mode="full"):
    """Calculate average heart rate (HR), as described in:

    ``Influence of heart rate on the BOLD signal: The cardiac response
    function'' by Catie Chang a, John P. Cunningham a, Gary H. Glover
    (2009).

NB: Output here is on the FMRI/EPI grid. 

This is a fairly straightforward calc that doesn't require pre-calc on
the card time series level.  It just uses the time series and card
inter-peak intervals to estimate 'heart rate'.  We calculate the mean
interpeak interval in a win of time (units: s) around a given TR. The
peak count per time interval (in s) is multiplied by 60, to have result
of beats per minute.

mode='full' includes fractional intervals crossing the window boundaries
(what seems to be most reasonable, and hence default behavior). 
mode='no_frac' uses only intervals with both peaks inside the window, 
returning failure if fewer than two peaks are present.

Pre-scan HR is stored separately for convolution. Pre-scan windows that
cannot be estimated use the MRI-range mean HR; MRI-range checks are 
unchanged.

    """

    if verb : ab.IP("Start HR regressor calc for {} data".format(label))

    check_label_all(label)
    check_label_hr(label)       # a practical HR reality, at present

    if mode not in ['full', 'no_frac'] :
        ab.EP1("HR estimation mode must be 'full' or 'no_frac', not: {}"
               "".format(mode))
        return 1

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix

    # ------ time series average interpeak interval (**EPI time grid**)
    count     = 22
    lab_title = 'HR average rate estimation'
    lab_short = 'hr_ave'
    if verb :   ab.IP('({}) {}'.format(label, lab_title))

    # time-related values
    tr   = pcobj.vol_tr         # EPI data sampling interval (s)
    delt = tsobj.samp_delt       # phys data sampling interval (s) 
    win  = tsobj.hr_win          # window for average HR (s) 
    nperwin = int(win/delt)      # N phys samples per window

    # lists of ints on the physio grid
    peaks  = tsobj.peaks                   # indices of peaks
    npeaks = len(peaks)
    npre   = len(tsobj.list_slice_sel_volbase_pre)
    all_tr = tsobj.list_slice_sel_volbase_pre + tsobj.list_slice_sel_volbase
    ntr    = len(all_tr)

    if verb > 1 :
        print("   window size time, delt and nperwin:", win, delt, nperwin)

    ## *** Note *** 
    # Here we have 2 systems of indices we care about: 'time indices'
    # that maps directly onto physical time, if we multiplied it by
    # the physio sampling interval, delt; and 'peak indices' which are the
    # indices of the peaks list, which define where physio peaks
    # occurred. Below, bot and top define a time interval window in
    # terms of time indices; we search through to find peak indices
    # within that window, because we are interested in the average
    # interpeak interval within the time window.  Interpeak intervals
    # can/will generally fractionally extend beyond the time window,
    # and we try to account for those bits.  At the EPI TR boundaries,
    # we likely have to truncate the EPI windows in a one-sided manner.

    min_p = 0      # to be min index of peaks for per-TR window
    max_p = 0      # to be min index of peaks for per-TR window
    hr_ave = []    # store all average heart rate values

    for ii in range(ntr):
        # define current window around ii-th TR: the possible range of
        # time index indices within which to find peaks
        bot = all_tr[ii] - int(nperwin/2)
        top = all_tr[ii] + int(nperwin/2)

        # respect known boundaries of physio data index range
        if bot < 0 : 
            bot = 0
        if top >= tsobj.n_ts_orig : 
            top = tsobj.n_ts_orig

        # ----- find idx vals for min/max window range in peaks

        # find first peak in the [bot, top) window.
        while min_p < npeaks and peaks[min_p] < bot :
            min_p+= 1

        # ... and verify that at least one peak exists in the current window.
        if min_p >= npeaks or peaks[min_p] >= top :
            # the nan values are temporary markers (which are resolved later)
            if ii < npre :
                hr_ave.append(np.nan)
                continue
            print("** ERROR: could not find a peak in HR window")
            print("   (bot, top) = ({}, {})".format(bot, top))
            print("   npeaks: {}, [{}]th TR, all_tr[ii]: {}"
                  "".format(npeaks, ii-npre, all_tr[ii]))
            sys.exit(3)

        # Find last peak in the [bot, top) window.
        max_p = min_p
        while max_p < npeaks-1 and peaks[max_p + 1] < top :
            max_p+= 1

        if mode == 'no_frac' and max_p == min_p :
            # again, the nan values are markers only (resolved later)
            if ii < npre :
                hr_ave.append(np.nan)
                continue
            ab.EP1("HR mode 'no_frac' requires at least two peaks in "
                   "window at TR {} (indices {}..{})"
                   "".format(ii-npre, bot, top))
            return 1

        # Part 1 of average: count num of peaks in this interval, and
        # their first peak-to-last peak time duration; time_ival will
        # be scaled by delt below, when we are done
        peak_count = float(max_p - min_p)
        time_ival  = float(peaks[max_p] - peaks[min_p])

        # Part 2 of average: see if we can/should add fractional
        # interval on left side of window; this means stepping back
        # one index in peaks, and calculating relative fraction of
        # peak-to-peak interval within the current window
        if mode == 'full' and min_p > 0 and peaks[min_p] > bot :
            numer = float(peaks[min_p] - bot)
            denom = float(peaks[min_p] - peaks[min_p - 1])
            if denom <= 0 or numer <= 0:
                msg = " val in left peak (numer, denom): "
                msg+= "({}, {})".format(numer, denom)
                ab.EP(msg)
            frac = numer/denom
            if frac <= 0 :
                msg = "bad left peak frac=numer/denom: "
                msg+= "{}; ".format(frac)
                msg+= "(numer, denom): ({}, {})".format(numer, denom)
                ab.EP(msg)
            peak_count+= frac
            time_ival+= numer

        # Part 3 of average: see if we can/should add fractional
        # interval on right side of window; this means stepping
        # forward one index in peaks, and calculating relative
        # fraction of peak-to-peak interval within the current window
        if mode == 'full' and max_p < npeaks-1 and peaks[max_p] < top :
            numer = float(top - peaks[max_p])
            denom = float(peaks[max_p + 1] - peaks[max_p])
            if denom <= 0 or numer <= 0:
                print("** ERROR: neg val in right peak (numer, denom): ({}, {})"
                      "".format(numer, denom))
                sys.exit(3)
            frac = numer/denom
            if frac <= 0 :
                print("** ERROR: bad right peak frac=numer/denom: {}; "
                      "(numer, denom): ({}, {})".format(frac, numer, denom))
                sys.exit(3)
            peak_count+= frac
            time_ival+= numer

        # peak count should definitely be positive, and it seems
        # impossible for the value to be less than 1 for a reasonable
        # window, without some problem in the calc/data
        if peak_count < 1 :
            print("+* Warn: Peak count < 1 (which is quite small): {}"
                  "".format(peak_count))
            if verb > 7 :
                print("   [{}]th TR, win bot, top, time_ival are: {}, {}, {}"
                      "".format(ii-npre, bot, top, time_ival))

        # scale the time interval to have units of physical time
        time_ival*= delt

        # *finally* the average HR here (= num peaks per time interval)
        if time_ival :
            hr = peak_count / time_ival
        else:
            hr = 0.0

        if verb > 5 :
            if ii == 0 :
                ab.IP("(card) ave HR per TR")
            print("   [{:4d}] peak_count = {:0.3f}, time_ival = {:0.3f} "
                  "hr = {:0.3f}".format(ii-npre, peak_count, time_ival,
                                              hr))

        # append this average, and multiply by 60 to be beats per min
        hr_ave.append( hr*60. )

    # after going through EPI time series, convert to array
    hr_ave = np.array(hr_ave, dtype=float)

    # retain pre-scan HR separately; use mean HR for unavailable windows;
    # resolve any nans from above pre-scan considerations
    hr_pre = hr_ave[:npre].copy()
    hr_ave = hr_ave[npre:]
    valid_pre = np.isfinite(hr_pre)
    if np.any(valid_pre) :
        hr_pre[np.logical_not(valid_pre)] = np.mean(hr_ave)
    else:
        hr_pre = np.zeros(0, dtype=float)
    tsobj.hr_ts_pre = hr_pre

    # actual RVT (only plotted as regressor, later)
    count    += 1
    lab_title = 'HR average'
    lab_short = 'hr_ave'
    if verb :   ab.IP('({}) {}'.format(label, lab_title))

    if pcobj.img_verb > 1 :
        fname, title = make_str_ts_peak_trough(label, count, 
                                               lab_title, lab_short, 
                                               prefix=prefix, odir=imdir)
        lpplt.makefig_tsobj_peaks_troughs(tsobj, peaks=tsobj.peaks,
                                          troughs=tsobj.troughs,
                                          hr=hr_ave,
                                          title=title, fname=fname,
                                          pcobj=pcobj,
                                          verb=verb)

    tsobj.hr_ts = hr_ave
    
    return 0


# --------------------------------------------------------------------------


def calc_regress_retroicor(pcobj, label=None, verb=0):
    """Calculate physio regressors from the phase info, as described in
Eq. 1 of Glover et al., 2000.

**NB: right now, we just ignore calculating the A and B coeffs,
  because we just use these as regressors, and prefer to ignore
  non-unity scaling at the moment, anyways.


    """

    if verb : ab.IP("Start physio regressor calc for {} data".format(label))

    check_label_all(label)

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    prefix = pcobj.prefix

    regress_dict_retro = {}

    for mm in range(1, tsobj.M+1):
        # make cos() regressors, and initialize list of lists
        lab = 'c{}'.format(mm)
        regress_dict_retro[lab] = []
        for nn in range(tsobj.n_slice_sel_phys):
            reg = np.cos(mm*tsobj.phases[tsobj.list_slice_sel_phys[nn][1]])
            regress_dict_retro[lab].append([tsobj.list_slice_sel_phys[nn][0],
                                            copy.deepcopy(reg)])

        # make sin() regressors, and initialize list of lists
        lab = 's{}'.format(mm)
        regress_dict_retro[lab] = []
        for nn in range(tsobj.n_slice_sel_phys):
            reg = np.sin(mm*tsobj.phases[tsobj.list_slice_sel_phys[nn][1]])
            regress_dict_retro[lab].append([tsobj.list_slice_sel_phys[nn][0],
                                            copy.deepcopy(reg)])


    tsobj.regress_dict_retro = regress_dict_retro

    return 0


def scale_regressor(tsobj, x, regress_type, do_scale=True, ref=None):
    """Center and divide x by 2*MAD; original = shift + scaled*scale.

Optional ref supplies the samples used to estimate the factors. For RVT,
these are the unshifted EPI-time samples; x retains the full physio grid
so subsequent shifts can use the original timing and padding behavior.
    """

    shift = 0.0
    scale = 1.0
    if do_scale :
        if ref is None :
            ref = x
        shift = float(np.median(ref))
        is_fail, scale = lpo.calc_MAD(ref)
        if is_fail :
            ab.EP("Could not calculate MAD for {} regressor".format(regress_type))
        scale *= 2.0
        if scale == 0.0 :
            ab.WP("Zero MAD for {} regressor; using scale 1".format(regress_type))
            scale = 1.0
        y = (x - shift) / scale
    else:
        y = x

    tsobj.regress_shift[regress_type] = shift
    tsobj.regress_scale[regress_type] = scale

    return y


def calc_regress_rvt(pcobj, label=None, verb=0):
    """Calculate RVT regressors, as described in Birn et al.,
2006.  Apply shifts here.

    """

    if verb : ab.IP("Start RVT regressor calc for {} data".format(label))

    check_label_all(label)
    check_label_rvt(label)      # a practical RVT reality, at present

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    prefix = pcobj.prefix
    shift_list = pcobj.rvt_shift_list

    nshift = len(shift_list)
    regress_dict_rvt = {}

    if verb :
        ab.IP("The {} RVT shift values are: {}".format(nshift, shift_list))

    # shifts here are made by shifting a copy of the underlying
    # tvalues array, and then selecting the same MRI-snapshot points.

    # scale a copy before shifts, retaining raw RVT for RRF convolution
    rvt_sca = scale_regressor(tsobj, tsobj.rvt_ts, 'rvt',
                              do_scale=pcobj.do_scale_regress,
                              ref=tsobj.rvt_ts[tsobj.list_slice_sel_volbase])

    for ii in range(nshift):
        # make shifted regressors
        lab = 'rvt{:02d}'.format(ii)
        shift = shift_list[ii]
        regress_dict_rvt[lab] = get_shifted_rvt(rvt_sca,
                                                tsobj.samp_freq,
                                                tsobj.list_slice_sel_volbase,
                                                shift)

    tsobj.regress_dict_rvt = regress_dict_rvt

    # make lineplot image of the RVT regressors
    tmp = lpplt.plot_regressors_rvt(pcobj, label)

    return 0

# ----------

LIST_all_pad_mode = ['mean', 'median']
STR_all_pad_mode = ', '.join(LIST_all_pad_mode)

def get_shifted_rvt(x, samp_freq, all_ind, shift, pad_mode='mean'):
    """Take input time series x and shift it by delta_t=shift to the
left or right. 'Gaps' left by shifting are filled in by calculating a
(hopefully) reasonable intermediate value. That is controlled/selected
by the pad_mode kwarg, which specifies a function for padding the time
series. Allowed values are: mean (default), median.

Parameters
----------
x : np.ndarray
    1D array
all_ind : np.ndarray
    array of all original indices for selecting values out of x
samp_freq : float
    sampling frequency of x, in units of Hz
shift: float
    amount of time shift to shift the time series left ('earlier') or
    right ('later')
pad_mode : str
    method used to calculate the padding value; see allowed list above

Returns
-------
y : np.ndarray
    1D array, with shift applied

    """

    if pad_mode not in LIST_all_pad_mode :
        msg = "The pad_mode '{}' is not ".format(pad_mode)
        msg+= "in recognized list:\n{}".format(STR_all_pad_mode)
        ab.EP1(msg)
        return np.array([])

    Nx   = len(x)                      # len of RVT time series
    Nind = len(all_ind)                # num of sampling points

    # to be output: will hold sampled values
    y = np.zeros(Nind, dtype=x.dtype)

    # shift along RVT grid, in terms of indices
    delta_ind = int(round(shift * samp_freq))

    # collection of shifted indices
    new_ind = np.array(all_ind) - delta_ind

    # which indices are valid for selecting within x
    arr_use = (new_ind >= 0) & (new_ind < Nx)

    # Use valid shifted values to estimate padding.  If the shift moves
    # every sampled point outside x, use the full input time series.
    x_vals_to_use = x[new_ind[arr_use]]
    if not(len(x_vals_to_use)) :
        x_vals_to_use = x

    # calc the padding value (pad_val) of valid signal points (applied
    # below)
    if pad_mode == 'mean' :
        pad_val = np.mean(x_vals_to_use)
    elif pad_mode == 'median' :
        pad_val = np.median(x_vals_to_use)

    # get the shifted data, with selected padding
    for ii in range(Nind):
        if arr_use[ii] :    y[ii] = x[new_ind[ii]]
        else:               y[ii] = pad_val

    return y

# ==========================================================================

def calc_regress_rvtrrf(pcobj, label=None, verb=0):
    """Calculate regressor(s) that are the result of convolving the RVT
regressor with an empirical RRF function, as described in Birn et al.,
2008, and also of creating a set of shifted copies (see Fig 5 of that Birn
et al. paper).  This (perhaps obviously) depends on having RVT already
calculated...

Apply shifts on the original RVT grid before RRF convolution, retaining
the existing physiological sampling resolution and available pre/post-
scan data.  Use the unshifted EPI-time RVTRRF to center and scale every
copy consistently.  RVT must already have been calculated.

Parameters
----------
pcobj : pcalc_obj
    Processing object with RVT samples, volume sampling indices, TR,
    rvtrrf_shift_list in seconds and the regressor-scaling setting.
label : str
    Physiological data label; currently only 'resp' is supported.
verb : int
    Verbosity level.

Returns
-------
is_fail : int
    0 for success.  Store one EPI-length regressor per requested shift in
    tsobj.regress_dict_rvtrrf, with keys rvtrrf00, rvtrrf01, and so on.

    """

    if verb : ab.IP("Start RVTRRF regressor calc for {} data".format(label))

    check_label_all(label)
    check_label_rvt(label)      # a practical RVT reality, at present

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    prefix = pcobj.prefix

    regress_dict_rvtrrf = {}
    shift_list = pcobj.rvtrrf_shift_list
    nshift = len(shift_list)

    if verb :
        msg = 'The {} RVTRRF shift values are: '.format(nshift)
        msg+= '{}'.format(shift_list)
        ab.IP(msg)

    # include pre-scan RVT on the same TR grid
    npre = len(tsobj.list_slice_sel_volbase_pre)
    all_ind = (tsobj.list_slice_sel_volbase_pre +
               tsobj.list_slice_sel_volbase)
    rvt_regr = get_shifted_rvt(tsobj.rvt_ts,
                               tsobj.samp_freq,
                               all_ind,
                               0)

    # Estimate common factors from the unshifted EPI-time response.
    rvtrrf_reg = lpcon.convolve_with_kernel(rvt_regr, delt=pcobj.vol_tr,
                                            kernel='rrf_birn08')
    rvtrrf_sca = scale_regressor(tsobj, rvtrrf_reg, 'rvtrrf',
                                 do_scale=pcobj.do_scale_regress,
                                 ref=rvtrrf_reg[npre:])

    for ii in range(nshift):
        lab = 'rvtrrf{:02d}'.format(ii)
        shift = shift_list[ii]
        if shift == 0 :
            regress_dict_rvtrrf[lab] = rvtrrf_sca[npre:].copy()
        else:
            rvt_regr = get_shifted_rvt(tsobj.rvt_ts, tsobj.samp_freq,
                                       all_ind, shift)
            rvtrrf_reg = lpcon.convolve_with_kernel(rvt_regr,
                                                    delt=pcobj.vol_tr,
                                                    kernel='rrf_birn08')
            regress_dict_rvtrrf[lab] = \
                ((rvtrrf_reg[npre:]-tsobj.regress_shift['rvtrrf']) /
                 tsobj.regress_scale['rvtrrf'])

    tsobj.regress_dict_rvtrrf = regress_dict_rvtrrf

    # make lineplot image of the RVTRRF regressors
    tmp = lpplt.plot_regressors_rvtrrf(pcobj, label)

    return 0

# --------------------------------------------------------------------------

def calc_regress_hr(pcobj, label=None, win=6, verb=0):
    """Calculate average heart rate (HR), as described in:

    ``Influence of heart rate on the BOLD signal: The cardiac response
    function'' by Catie Chang a, John P. Cunningham a, Gary H. Glover
    (2009).

Output here is on the FMRI/EPI grid. 

This is a fairly straightforward calc that doesn't require pre-calc on
the card time series level.  It just uses the time series and card
inter-peak intervals to estimate 'heart rate'.  We calculate the mean
interpeak interval in a win of time (units: s) around a given TR. The
peak count per time interval (in s) is multiplied by 60, to have result
of beats per minute.

    """

    if verb : ab.IP("Start HR regressor calc for {} data".format(label))

    check_label_all(label)
    check_label_hr(label)       # a practical HR reality, at present

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    prefix = pcobj.prefix

    regress_dict_hrcrf = {}

    # include pre-scan HR on the same TR grid
    npre = len(tsobj.hr_ts_pre)
    hr_regr = np.concatenate((tsobj.hr_ts_pre, tsobj.hr_ts))

    # convolve RVT with RRF
    hrcrf_reg = lpcon.convolve_with_kernel(hr_regr, delt=pcobj.vol_tr,
                                           kernel='crf_chang09')
    # trim back pre-scan time points
    hrcrf_reg = hrcrf_reg[npre:]
    # center/scale regressor
    hrcrf_sca = scale_regressor(tsobj, hrcrf_reg, 'hrcrf',
                                do_scale=pcobj.do_scale_regress)
    
    # add to dict
    lab = 'hrcrf'
    regress_dict_hrcrf[lab]  = hrcrf_sca
    tsobj.regress_dict_hrcrf = regress_dict_hrcrf

    # make lineplot image of the HRCRF regressors
    tmp = lpplt.plot_regressors_hrcrf(pcobj, label)

    return 0

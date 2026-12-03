#!/usr/bin/env python

import sys, os
import copy
import json
from   afnipy  import lib_physio_defs    as DEF
from   afnipy  import lib_physio_util    as lpu
from   afnipy  import lib_physio_outliers as lpout
from   afnipy  import lib_physio_interp   as lpinterp
from   afnipy  import lib_format_cmd_str as lfcs
from   afnipy  import afni_base          as ab

# ===========================================================================

def make_pcobj_oname(suffix, pcobj, ext='txt', is_extra=False):
    """Construct an output filename for log/text info, from the pcobj
obj.  Output will be in the odir by default, or odir/*_extras if
is_extra=True.

Parameters
----------
suffix : str
    label for type of time series: 'card', 'resp', etc.
pcobj : pcalc_obj class
    object with all necessary input time series info; will also store
    outputs from here; contains dictionary of ts_objs
ext : str
    file extension name; if 'None', then no do not concatenate: 
    '.' + ext.
is_extra : bool
    if True, place in odir/*_extras/;  otherwise, place in odir/.

Returns
-------
oname : str
    name of file to be written

    """

    odir   = pcobj.out_dir
    edir   = pcobj.extras_dir
    prefix = pcobj.prefix
    oname  = suffix

    # add pieces
    if prefix :
        oname = prefix + '_' + oname
    if is_extra :
        oname = edir + '/' + oname
    elif odir :
        oname = odir.rstrip('/') + '/' + oname
    if ext :
        oname = oname + '.' + ext

    return oname

def get_physio_arg_str(argv, do_niceify=True):
    """Parse the command line call argv, which is a list of all the pieces
therein.  The pieces can just be joined together with whitespace, or
more nicely spaced out across multiple lines and vertically aligned
with do_niceify.

Parameters
----------
argv: list
    list of strings, being the pieces of the command line command
do_niceify: bool
    should we space things out nicely across multiple lines?
    (def: of course we should!)

Returns
-------
arg_str : str
    The single string that is the full command line command

    """

    arg_str = ' '.join(argv)

    if do_niceify :
        # might be simpler way to get from parser?
        all_opts = ["-" + key for key in DEF.DOPTS.keys()]

        # create str
        is_diff, arg_str = \
            lfcs.afni_niceify_cmd_str(arg_str, list_cmd_args = all_opts)

    return arg_str
        
def save_cmd_opts_parsed(pcobj):
    """Output a json log file of the parsed input dict.  This file is
written in the output dir, with the output prefix.

Parameters
----------
pcobj : pcalc_obj class
    object with all necessary input time series info; will also store
    outputs from here; contains dictionary of ts_objs (and, most
    relevant here, the args_dict dictionary)

Returns
-------
0 upon successful completion

    """

    # ----- log the parsed inputs

    # output a copy of parsed info: everything in dict *except* argv
    AD = copy.deepcopy(pcobj.args_dict)
    AD.pop('argv')

    # output filename
    oname_info = make_pcobj_oname('info', pcobj, ext='json', is_extra=True)

    # write out
    ojson = json.dumps( AD, indent=4 )
    fff = open( oname_info, "w" )
    fff.write( ojson )
    fff.close()

    return 0

def make_ts_obj_review_log(pcobj, label=None, ext='txt', 
                           mode='w', verb=0):
    """Write out (or append to) a file of review information for the given
pcobj's 'label' ts_obj (like, for label = 'card', 'resp' etc.).  The
extension ext can be changed.  

By default, this function will overwrite any existing file, but
setting mode to 'a' will have it append.

Parameters
----------
pcobj : pcalc_obj class
    object with all necessary input time series info; will also store
    outputs from here; contains dictionary of ts_objs
label : str
    (non-optional kwarg) label to determine which time series is
    processed, and in which sub-object information is stored.  Allowed
    labels are stored in the PO_all_label list.
ext : str
    file extension name; if 'None' or '', then no do not concatenate: 
    '.' + ext.
mode : str
    an allowed mode for open(), for writing the file; default 'w' is
    to overwrite, but changing this to 'a' will switch to appending.

Returns
-------
is_ok : int
    was processing OK (= 0) or not (= nonzero)

    """
    
    # get output fname
    tsobj  = pcobj.data[label]
    suffix = 'review'
    if label :
        suffix = label + '_' + suffix
    oname_rev = make_pcobj_oname(suffix, pcobj, ext='txt', is_extra=True)

    # get dict of items to write (now useful to have pcobj itself, too)
    dict_rev = get_ts_obj_review_info(tsobj, pcobj, label)
        
    # write out
    fff = open( oname_rev, mode )
    for key in dict_rev:
        fff.write("{:35s} : {:s}\n".format(key, dict_rev[key]))
    fff.close()

    return 0

def _review_ival_outliers(times):
    """Return the count and fraction of flagged successive intervals.

Parameters
----------
times : array-like
    Peak or trough times in the interval being reported.

Returns
-------
count, fraction : tuple of str
    Count of flagged intervals and its fraction of len(times) - 1,
    formatted to six decimals.  The fraction is 'NA' if there are no
    intervals; both values are 'NA' if outlier detection fails.

    """
    is_fail, intervals = lpout.find_outliers(times)
    if is_fail:
        return 'NA', 'NA'
    n_ivals = max(len(times) - 1, 0)
    if n_ivals:
        fraction = '{:.6f}'.format(len(intervals) / n_ivals)
    else:
        fraction = 'NA'
    return str(len(intervals)), fraction


def get_ts_obj_review_info(tsobj, pcobj, label):
    """What info do we want from the ts_obj class tsobj?  That is defined
here. Now include pcobj, because it is useful to have some runtime
opts and info stored there.

    """

    D = {}

    D['filename'] = tsobj.fname
    D['label']    = tsobj.label
    idxA, idxB    = tsobj.indices_vol # MRI dset interval ranges

    D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

    D['read_in sampling freq']  = str(tsobj.prefilt_init_freq)
    D['prefilt mode']           = str(tsobj.prefilt_mode)
    if tsobj.prefilt_mode != None and tsobj.prefilt_mode != 'none' :
        D['prefilt window, sec'] = str(tsobj.prefilt_win)
    else:
        D['prefilt window, sec'] = 'NA'
    D['is user interact on?'] = str(tsobj.do_interact)
    D['num peaks changed'] = str(tsobj.ndiff_inter_peaks)
    if tsobj.n_troughs :
        D['num troughs changed'] = str(tsobj.ndiff_inter_troughs)

    D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

    D['ts_orig sampling freq']  = str(tsobj.samp_freq)
    D['ts_orig sampling delt']  = str(tsobj.samp_delt)
    D['ts_orig num points']     = str(tsobj.n_ts_orig)
    D['ts_orig start time']     = str(tsobj.start_time)
    D['ts_orig end time']       = str(tsobj.end_time)
    D['ts_orig duration']       = str(tsobj.duration_ts_orig)

    D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

    D['dset tr']          = "{:.6f}".format(tsobj.vol_tr)
    D['dset start time']  = "{:.6f}".format(0.0)
    D['dset end time']    = "{:.6f}".format(tsobj.duration_vol)
    D['dset duration']    = "{:.6f}".format(tsobj.duration_vol)

    D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

    # useful quantities for this section
    nts = tsobj.n_ts_orig
    if len(pcobj.extra_fix_list) :
        efl = ' '.join([str(x) for x in pcobj.extra_fix_list])
    else:
        efl = 'NA'
    if len(pcobj.remove_val_list) :
        rvl = ' '.join([str(x) for x in pcobj.remove_val_list])
    else:
        rvl = 'NA'

    D['do fix nan']       = "{:d}".format(int(not(pcobj.exit_on_nan)))
    D['do fix null']      = "{:d}".format(int(not(pcobj.exit_on_null)))
    D['do fix outliers']  = "{:d}".format(int(pcobj.do_fix_outliers))
    D['extra fix list']   = "{:s}".format(efl)
    D['remove val list']  = "{:s}".format(rvl)
    D['bad remove num']   = "{:d}".format(pcobj.bad_nrem[label])
    D['bad remove frac']  = "{:.6f}".format(pcobj.bad_nrem[label]/nts)
    D['bad fix num']      = "{:d}".format(pcobj.bad_nfix[label])
    D['bad fix frac']     = "{:.6f}".format(pcobj.bad_nfix[label]/nts)

    D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

    # Count saved fits only; pending green boxes have not changed the data.
    intervals = getattr(tsobj, 'saved_user_rect_intervals', [])
    troughs = tsobj.troughs if label == 'resp' else []
    is_fail, region_num, region_time, peak_num, trough_num = \
        lpinterp.interp_review_stats(tsobj.tvalues, intervals, tsobj.peaks,
                                    troughs, tsobj.duration_vol)
    if is_fail:
        ab.WP('could not summarize saved interpolation regions')
    D['interp region num'] = 'NA' if is_fail else str(region_num)
    D['interp region time (dset span)'] = \
        'NA' if is_fail else '{:.6f}'.format(region_time)
    D['interp peak num'] = 'NA' if is_fail else str(peak_num)
    if label == 'resp':
        D['interp trough num'] = 'NA' if is_fail else str(trough_num)

    D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

    # Time shifts are distinct from the centering offsets reported below.
    if label == 'resp':
        for reg, do_out, shifts, nreg in [
                ('rvt', pcobj.do_out_rvt, pcobj.rvt_shift_list,
                 tsobj.n_regress_rvt),
                ('rvtrrf', pcobj.do_out_rvtrrf, pcobj.rvtrrf_shift_list,
                 tsobj.n_regress_rvtrrf)]:
            if do_out:
                D[reg + ' regress num'] = str(nreg)
                D[reg + ' shift list (s)'] = \
                    ' '.join('{:g}'.format(val) for val in shifts)
        if pcobj.do_out_rvt or pcobj.do_out_rvtrrf:
            D[list(D.keys())[-1]] += '\n'

    # info about scaling
    D['do scale regressors'] = "{:d}".format(int(pcobj.do_scale_regress))
    for reg, do_out in [('rvt', pcobj.do_out_rvt),
                        ('rvtrrf', pcobj.do_out_rvtrrf),
                        ('hrcrf', pcobj.do_out_hrcrf)]:
        if do_out and reg in tsobj.regress_shift :
            D[reg + ' shift'] = "{:.8g}".format(tsobj.regress_shift[reg])
            D[reg + ' scale'] = "{:.8g}".format(tsobj.regress_scale[reg])

    D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

    D['peak num'] = str(tsobj.n_peaks)
    minval, maxval, meanval, stdval = tsobj.stats_ival_mmms("peaks")
    q25, q50, q75 = tsobj.stats_ival_percentiles("peaks") # def: quartiles
    D['peak ival min max'] = str("{:8.6f} {:8.6f}".format(minval, 
                                                          maxval))
    D['peak ival mean std'] = str("{:8.6f} {:8.6f}".format(meanval,
                                                           stdval))
    D['peak ival q25 q50 q75'] = str("{:8.6f} {:8.6f} {:8.6f}".format(q25, 
                                                                      q50, 
                                                                      q75))

    peak_times = tsobj.tvalues[tsobj.peaks]
    num, frac = _review_ival_outliers(peak_times)
    D['peak ival outlier num'] = num
    D['peak ival outlier frac'] = frac
    if tsobj.n_troughs:
        trough_times = tsobj.tvalues[tsobj.troughs]
        is_fail, indices = lpout.find_nonalt_extrema(peak_times, trough_times)
        if not is_fail:
            D['peak nonalt num'] = str(len(indices))
        else:
            D['peak nonalt num'] = 'NA'
    else:
        # Without opposite extrema, alternation cannot be assessed.
        D['peak nonalt num'] = 'NA'

    D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

    # extra check: having <2 peaks is _very_ unexpected, but would cause 
    # inability to estimate stats (warning added, Nans output)
    npeak = tsobj.stats_count_pt("peaks", min_idx=idxA, max_idx=idxB)
    if npeak < 2 :
        ab.WP("Less than 2 peaks during EPI; no interval statistics.")

    # info over subset of MRI dset duration
    D['peak num (dset span)'] = str(tsobj.stats_count_pt("peaks", 
                                                         min_idx=idxA,
                                                         max_idx=idxB))
    if npeak >= 2 :
        minval, maxval, meanval, stdval = \
            tsobj.stats_ival_mmms("peaks", min_idx=idxA, max_idx=idxB)
        q25, q50, q75 = \
            tsobj.stats_ival_percentiles("peaks", min_idx=idxA, max_idx=idxB)
    else:
        minval = maxval = meanval = stdval = float('nan')
        q25 = q50 = q75 = float('nan')
    D['peak ival min max (dset span)'] = str("{:8.6f} {:8.6f}".format(minval, 
                                                                      maxval))
    D['peak ival mean std (dset span)'] = str("{:8.6f} {:8.6f}".format(meanval,
                                                                       stdval))
    D['peak ival q25 q50 q75 (dset span)'] = \
        str("{:8.6f} {:8.6f} {:8.6f}".format(q25, 
                                             q50, 
                                             q75))

    peak_dset_times = tsobj.tvalues[tsobj.adjunct_get_list(
        kind='peaks', min_idx=idxA, max_idx=idxB)]
    num, frac = _review_ival_outliers(peak_dset_times)
    D['peak ival outlier num (dset span)'] = num
    D['peak ival outlier frac (dset span)'] = frac
    if tsobj.n_troughs:
        trough_dset_times = tsobj.tvalues[tsobj.adjunct_get_list(
            kind='troughs', min_idx=idxA, max_idx=idxB)]
        is_fail, indices = lpout.find_nonalt_extrema(
            peak_dset_times, trough_dset_times)
        if not is_fail:
            D['peak nonalt num (dset span)'] = str(len(indices))
        else:
            D['peak nonalt num (dset span)'] = 'NA'
    else:
        D['peak nonalt num (dset span)'] = 'NA'


    if tsobj.n_troughs :
        D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

        D['trough num'] = str(tsobj.n_troughs)
        minval, maxval, meanval, stdval = tsobj.stats_ival_mmms("troughs")
        q25, q50, q75 = tsobj.stats_ival_percentiles("troughs")
        D['trough ival min max'] = str("{:8.6f} {:8.6f}".format(minval, 
                                                                maxval))
        D['trough ival mean std'] = str("{:8.6f} {:8.6f}".format(meanval, 
                                                                 stdval))
        D['trough ival q25 q50 q75'] = \
            str("{:8.6f} {:8.6f} {:8.6f}".format(q25, 
                                                 q50, 
                                                 q75))

        num, frac = _review_ival_outliers(trough_times)
        D['trough ival outlier num'] = num
        D['trough ival outlier frac'] = frac
        is_fail, indices = lpout.find_nonalt_extrema(trough_times, peak_times)
        if not is_fail :
            D['trough nonalt num'] = str(len(indices))
        else:
            D['trough nonalt num'] = 'NA'

        D[list(D.keys())[-1]] += '\n'  # insert space, attached to last value

        # extra check, as above for <2 peaks, here for <2 troughs
        ntroughs = tsobj.stats_count_pt("troughs", min_idx=idxA, max_idx=idxB)
        if ntroughs < 2 :
            ab.WP("Less than 2 troughs during EPI; no interval statistics.")


        # info over subset of MRI dset duration
        D['trough num (dset span)'] = str(tsobj.stats_count_pt("troughs", 
                                                               min_idx=idxA,
                                                               max_idx=idxB))
        if tsobj.n_troughs :
            if ntroughs >= 2 :
                minval, maxval, meanval, stdval = \
                    tsobj.stats_ival_mmms("troughs",
                                          min_idx=idxA, max_idx=idxB)
                q25, q50, q75 = \
                    tsobj.stats_ival_percentiles("troughs",
                                                 min_idx=idxA, max_idx=idxB)
            else:
                minval = maxval = meanval = stdval = float('nan')
                q25 = q50 = q75 = float('nan')
            D['trough ival min max (dset span)'] = \
                str("{:8.6f} {:8.6f}".format(minval, 
                                             maxval))
            D['trough ival mean std (dset span)'] = \
                str("{:8.6f} {:8.6f}".format(meanval, 
                                             stdval))
            D['trough ival q25 q50 q75 (dset span)'] = \
                str("{:8.6f} {:8.6f} {:8.6f}".format(q25, 
                                                     q50, 
                                                     q75))

            num, frac = _review_ival_outliers(trough_dset_times)
            D['trough ival outlier num (dset span)'] = num
            D['trough ival outlier frac (dset span)'] = frac
            is_fail, indices = lpout.find_nonalt_extrema(
                trough_dset_times, peak_dset_times)
            if not is_fail:
                D['trough nonalt num (dset span)'] = str(len(indices))
            else:
                D['trough nonalt num (dset span)'] = 'NA'

    return D

# ----------------------------------------------------------------------------
# save copy of physio_calc.py command that was used

def save_cmd_orig(pcobj, verb=1):
    """Write the physio_calc.py command that was used to the extras_dir."""

    if not(pcobj.args_orig) :
        print("+* WARN: no copy of input cmd to save to file")
        return -1

    # make the filename
    fname = 'pc_cmd.tcsh'
    if pcobj.prefix  :     fname = pcobj.prefix + '_' + fname
    if pcobj.extras_dir :  fname = pcobj.extras_dir + '/' + fname

    # --------------------- make strings of info -----------------------------
    
    sheb_str = '#!/usr/bin/env tcsh\n\n'

    comm_str = '# A backup of the physio_calc.py command use to create '
    comm_str+= 'this set of data\n\n'

    time_str = '# created  : {}\n'.format(DEF.now_str)

    # get afni ver, and split immediately at colon to put across 2 lines
    cmd    = '''afni -ver'''
    com    = ab.shell_com(cmd, capture=1)
    stat   = com.run()
    vlist  = com.so[0].split(':')

    aver_str = '# AFNI ver : '
    pad      = ' ' * (len(aver_str) - 2)
    aver_str+= vlist[0].strip() + '\n'
    aver_str+= '# {}{}\n\n'.format(pad, vlist[1].strip())

    # make the command str, in a niceified way
    cmd_orig = ' '.join(pcobj.args_orig)
    cmd_orig+= ' '
    all_opt  = ['-'+opt for opt in DEF.DOPTS.keys()]
    is_ok, cmd_str = \
        lfcs.afni_niceify_cmd_str(cmd_orig, list_cmd_args=all_opt)

    fff = open(fname, 'w')
    fff.write(sheb_str)
    fff.write(time_str)
    fff.write(aver_str)
    fff.write(comm_str)
    fff.write(cmd_str)
    fff.write('\n\n')
    fff.close()
    
    if verb :
        print("++ Saved copy of input cmd to file:\n   {}".format(fname))

    return 0


# -------------------------------------------------------------------------
# dump/save peaks and troughs, if (politely) asked

def save_peaks_troughs_file_1D( pcobj, label=None, verb=0 ):
    """Write out peak and/or trough indices to separate simple column
text files.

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
is_bad : int
    was processing OK (= 0) or not (= nonzero)

    """

    # if no data for this label, then we are done
    if not(pcobj.data[label]) :
        return 0

    # renamings for convenience: no changes expected
    tsobj  = pcobj.data[label]
    prefix = pcobj.prefix
    odir   = pcobj.out_dir
    edir   = pcobj.extras_dir

    # save peaks, if they exist
    if pcobj.save_proc_peaks and tsobj.n_peaks :

        # !!! later, check about overwriting!!!

        # make the filename
        fname = '{}_{}_{}.1D'.format(label, 'peaks', '00')
        if prefix :
            fname = prefix + '_' + fname
        if edir :
            fname = edir + '/' + fname
        elif odir :
            fname = odir + '/' + fname

        # make str: one column of all values
        ostr = '\n'.join([str(val) for val in tsobj.peaks])
        ostr+= '\n'

        # write the file
        fff = open(fname, 'w')
        fff.write(ostr)
        fff.close()
    
        if verb :
            print("++ Saved integer {} peak indices to file:\n   {}"
                  "".format(label, fname))

    # save troughs, if they exist
    if pcobj.save_proc_troughs and tsobj.n_troughs :

        # !!! later, check about overwriting!!!

        # make the filename
        fname = '{}_{}_{}.1D'.format(label, 'troughs', '00')
        if prefix :
            fname = prefix + '_' + fname
        if edir :
            fname = edir + '/' + fname
        elif odir :
            fname = odir + '/' + fname

        # make str: one column of all values
        ostr = '\n'.join([str(val) for val in tsobj.troughs])
        ostr+= '\n'

        # write the file
        fff = open(fname, 'w')
        fff.write(ostr)
        fff.close()
    
        if verb :
            print("++ Saved integer {} trough indices to file:\n   {}"
                  "".format(label, fname))

    return 0

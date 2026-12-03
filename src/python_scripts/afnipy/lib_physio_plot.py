#!/usr/bin/env python

import sys, copy
import numpy as np
import matplotlib             as     mpl
import matplotlib.pyplot      as     plt
from   matplotlib.collections import PatchCollection as MPC
import matplotlib.patches     as     mplp
import matplotlib.cm          as     mplcm
from   matplotlib.lines       import Line2D
from   matplotlib.path        import Path as MplPath

from   afnipy import lib_physio_defs     as DEF
from   afnipy import lib_physio_interact as lpi
from   afnipy import lib_physio_interp   as lpinterp
from   afnipy import lib_physio_outliers as lpout
from   afnipy import lib_physio_util     as lpu
from   afnipy import afni_base           as ab

# ---------------------------------------------------------------------------

# Filled backdrops follow the peak/trough caret anchors and extend beyond
# their tips, so the highlight remains visible around both small markers.
NONALT_MARKERS = {
    'p': MplPath([(0, -1/6), (-0.36, 0.5), (0.36, 0.5), (0, -1/6)],
                 closed=True),
    't': MplPath([(0, 1/6), (-0.36, -0.5), (0.36, -0.5), (0, 1/6)],
                 closed=True),
}

NONALT_MARKER_COLORS = {'p': 'magenta', 't': 'cyan'}
NONALT_MARKER_SCALE = 2.25  # 8 pt interactive -> 18 pt backdrop

# ---------------------------------------------------------------------------

def interval_band_specs(x):
    """Describe the colored intervals between consecutive peaks or troughs.

The input contains marker positions along the plot's x-axis, not
indices into the marker array.  For physio_calc plots, these are
peak or trough times in seconds.  Positions are sorted before
calculating each successive interval; peak and trough collections
are passed separately.

Colors indicate interval length relative to the median and scaled MAD
(median absolute deviation) of all intervals in x.  Shorter intervals
trend blue, longer intervals trend red, and intervals near the median
are white.  The colormap coordinate is 0.5 + (width-median)/MAD/16.0,
clipped to [0, 0.999].  If MAD is zero, all intervals are colored
white.

Parameters
----------
x : array-like
    1D collection of numeric peak or trough x-axis positions (time
    in seconds for physio_calc plots).  Positions need not be sorted.

Returns
-------
specs : list of tuples
    One (start, width, color) tuple per pair of consecutive marker
    positions.  start is the earlier x-axis position, width is the
    difference to the next position (both in the units of x), and
    color is an RGBA tuple from Matplotlib's 'bwr' colormap.  Returns
    an empty list if x contains fewer than two positions.

    """
    try:
        cmap = mplcm.get_cmap('bwr')
    except AttributeError:
        cmap = mpl.colormaps['bwr']
    x = np.sort(np.asarray(x))
    intervals = np.diff(x)
    if not len(intervals):
        return []
    ### [pt: 2026-10-07 this was original scaling, but bc std was
    ### involved it was not very robust to point editing; hence we
    ### have replaced with MAD-based one, for more sanity
    #med, std = np.median(intervals), np.std(intervals)
    #ratios = (0.5 + 0.1*(intervals-med)/std if std else
    #          np.full(len(intervals), 0.5))
    med = np.median(intervals)
    is_fail, MAD = lpout.calc_MAD(intervals)
    if MAD :
        # scale interval colors in a way that seems reasonable, visually
        ratios = 0.5 + (intervals-med)/MAD/4.0/2.0/2.0
    else :
        ratios = np.full(len(intervals), 0.5)
    return [(start, width, cmap(max(0, min(0.999, ratio))))
            for start, width, ratio in zip(x[:-1], intervals, ratios)]


def add_outlier_patches(ax, intervals, xlim, y, height, animated=False):
    """Draw clipped, translucent yellow rectangles for flagged intervals."""
    patches = []
    for start, stop in intervals:
        if stop <= xlim[0] or start >= xlim[1]:
            continue
        left, right = max(start, xlim[0]), min(stop, xlim[1])
        rect = mplp.Rectangle((left, y), right-left, height,
                              facecolor = DEF.DEF_img_col_out, 
                              edgecolor = 'none',
                              alpha     = 0.5, 
                              zorder    = 0.5, 
                              animated  = animated)
        ax.add_patch(rect)
        patches.append(rect)
    return patches

PY_VER    = sys.version_info.major   # Python major version
MAT_VER   = mpl.__version_info__     # have some mpl ver dependence---sigh

# =========================================================================

class PcalcPlobj:
    """An object for holding one time series or set of points for
plotting.

    """

    def __init__(self, x, y,
                 ls      = '-',
                 lw      = None,     # if None -> calc automatically
                 color   = None,     # if None -> calc automatically
                 marker  = None,     # could change to 'o'
                 ms      = None,     # if None -> calc automatically
                 mec     = None,     # if None -> calc automatically
                 mew     = None,     #
                 alpha   = 1,        # alpha transparency
                 label   = None,     # legend label
                 add_ibandT = False, # make top colorband about (p/t) intervals?
                 add_ibandB = False, # make bot colorband about (p/t) intervals?
                 img_axhline = None, # horizontal line, like 0 or ts median
                 verb=0):
        """Create object holding data to plot.

        """

        self.verb         = verb               # int, verbosity level

        self.x            = copy.deepcopy(x)   # list/arr, x-axis values
        self.y            = copy.deepcopy(y)   # list/arr, y-axis values

        self.color        = color              # str/float, color value
        self.ls           = ls                 # str, linestyle
        self.lw           = lw                 # str, linewidth
        self.marker       = marker             # str, marker type
        self.ms           = ms                 # str, markersize
        self.mec          = mec                # str, markeredgecolor
        self.mew          = mew                # int/fl, markeredgewidth
        self.alpha        = alpha              # int/fl, alpha value
        self.label        = label              # str, label for legend

        self.add_ibandT   = add_ibandT         # bool, top colorband on/off
        self.xw_ibandT    = []                 # list, iband: (xcoord, width)
        self.col_ibandT   = []                 # list, str of float 0-1
        self.outliersT    = np.empty((0, 2), dtype=float)
        self.add_ibandB   = add_ibandB         # bool, bot colorband on/off
        self.xw_ibandB    = []                 # list, iband: (xcoord, width)
        self.col_ibandB   = []                 # list, str of float 0-1
        self.outliersB    = np.empty((0, 2), dtype=float)

        self.img_axhline  = img_axhline        # flt/str, value or keyword
        # ----------------------------

        check = self.check_inputs()

        # this will make xcoord and width information for the
        # iband; the ycoord and height info comes from the actual
        # figure, bc there may be many plots
        if self.add_ibandT :
            ok_ibandT = self.make_iband('top')
        if self.add_ibandB :
            ok_ibandB = self.make_iband('bot')

    def check_inputs(self):
        """check various features of inputs for consistency"""
        NBAD = 0

        if self.n_pts != len(self.y) :
            msg = "different number of points:\n"
            msg+= "len(x) = {}, len(y) = {}".format(self.n_pts, len(self.y))
            ab.EP1(msg)
            NBAD+= 1

        return NBAD

    def make_iband(self, loc='top'):
        """Make list of (xcoord, width) tuples for iband, using x; ycoord and
        height are const and come in other obj, when plotting.

        Also make color values, which are scaled to be between 0 and
        1, and further (arbitrarily) scaled to make a nice color
        representation with the 'bwr' cmap.

        Return 0 on good exit, 1 on bad exit.

        """

        specs = interval_band_specs(self.x)
        all_col = [color for _, _, color in specs]
        all_xw  = [(start, width) for start, width, _ in specs]
        is_fail, outliers = lpout.find_outliers(self.x)
        if is_fail:
            return 1

        if loc == 'top' :
            self.col_ibandT = copy.deepcopy(all_col)
            self.xw_ibandT  = copy.deepcopy(all_xw)
            self.outliersT  = outliers
        elif loc == 'bot' :
            self.col_ibandB = copy.deepcopy(all_col)
            self.xw_ibandB  = copy.deepcopy(all_xw)
            self.outliersB  = outliers
        else :
            return 1

        return 0
        

    @property
    def n_pts(self):
        """The number of time points in the time series."""
        return len(self.x)

    @property
    def max_xval(self):
        """The maximum value in the x array."""
        return np.max(self.x)

    @property
    def min_xval(self):
        """The minimum value in the x array."""
        return np.min(self.x)

    @property
    def max_yval(self):
        """The maximum value in the y array."""
        return np.max(self.y)

    @property
    def min_yval(self):
        """The minimum value in the y array."""
        return np.min(self.y)

    @property
    def n_ibandT(self):
        """The len of the 'top interval band' list."""
        return len(self.xw_ibandT)

    @property
    def n_ibandB(self):
        """The len of the 'bot interval band' list."""
        return len(self.xw_ibandB)

class PcalcFig:
    """An object for holding 1 or more fig objects, and then for plotting
them.

    """

    def __init__(self, 
                 figname = 'retro_fig.pdf',
                 title   = 'the plot',
                 xlabel  = 'time (s)',
                 ylabel  = '',
                 ylim_user = [],
                 figsize = [],
                 dpi     = 300,
                 fontsize= 10,
                 max_n_per_line = DEF.DEF_img_max_n_per_line,
                 max_t_per_line = 30,
                 max_l_per_fig  = 6,
                 verb=0,
                 mark_nonalt_pts=False):
        """Create object holding data to plot.

        """

        self.verb          = verb               # int, verbosity level
        self.mark_nonalt_pts = mark_nonalt_pts  # show extrema order
        self.figname       = figname            # str, name of output fig
        self.title         = title              # str, title of plot
        self.xlabel        = xlabel             # str, label along x-axis
        self.ylabel        = ylabel             # str, data label
        self.ylim_user     = ylim_user          # list, min/max of y-axis

        self.figsize       = figsize            # 2-tuple, fig dims
        self.figsize_use   = []                 # 2-tuple, fig dims
        self.figsize_rem   = []                 # 2-tuple, fig dims for remndr
        self.dpi           = dpi                # int, res for vector img
        self.fontsize      = fontsize           # int/fl, size of most text
        self.list_plobj    = []                 # list, of plot objects
        self.max_n_per_line = max_n_per_line    # n, used to split old subplots
        self.max_t_per_line = max_t_per_line    # int/fl, used to split subpl
        self.max_l_per_fig = max_l_per_fig      # int/fl, used to split figs
        self.list_fig_props = []                # list, start, end and figsize

        self.list_graypatch = []                # list, graypatch start/stops
        self.interp_tvalues = np.zeros(0)       # full-resolution sample times
        self.orig_ts = np.zeros(0)              # immutable interpolation source
        self.interp_ts = np.zeros(0)            # current full-resolution signal
        self.interp_label = None                # card or resp
        self.user_rect_intervals = np.empty((0, 2))
        self.saved_user_rect_intervals = np.empty((0, 2))

        self.ypad          = 0.3                # used to space ylims in plot
        # ------------------
        self.told_figsize  = False


    # --------------------------------------------------------------------
    # Comment: 
    # 
    # A) The OLD condition for calculating whether we need to use
    # multiplots comes from the following logic. Consider saying we want to
    # limit each subplot to at most max_n_per_line=1000 points across
    # one full subplot range.  That establishes a linear density
    # criterion: the max linear density is rho_max = max_n_per_line/xwidth,
    # where xwidth is our full subplot window width (initially unknown),
    # in units of the x array elements.  We need to solve for xwidth.
    # 
    # But we can calculate the average linear density for each plobj,
    # which is just rho_i = n_i/x0_i, where n_i is the plobj's number
    # of points and x0_i is the plobj's extent along the x-axis (so
    # rho is known).  We want to make sure that no plot is too dense
    # on average, so the condition we want is: max(rho_i) <= rho_max.
    # We can find max(rho_i) easily, and this leads to a constraint on
    # amount of x-axis that can be stored in one subplot: xwidth <=
    # max_n_per_line/max(rho_i).
    # 
    # Note that 1/rho_i could be viewed as the average x0_i spacing,
    # dx_i, so the condition is also: xwidth <= max_n_per_line*min(dx_i).
    # This is what we use below.
    # + Find the total X range: (minmax_x[1] - minmax_x[0])
    # + Find the subplot window criterion value, 
    #     max_xwidth = max_n_per_line*min(dx_i)
    # + Let: m = int(ceil((minmax_x[1] - minmax_x[0]) / max_xwidth))
    # + The number of subplots be:  nsub = max(1, m).
    # 
    # B) The NEW logic is to used a fixed amount of time per line,
    # such as 30s, which the user can control.  This is done via
    # max_xwidth_TIME.

    @property
    def n_plobj(self):
        """The number of plot objects (lines, dots, etc.) in the data."""
        return len(self.list_plobj)
        
    @property
    def all_n_pts(self):
        """List of all n_pts across plobjs."""
        return [self.list_plobj[ii].n_pts for ii in range(self.n_plobj)]

    @property
    def max_n_pts(self):
        """maximum number of points."""
        return max(self.all_n_pts)

    @property
    def all_ave_dx(self):
        """List of all densities of points (average delta-x values)."""
        lll_npts  = self.all_n_pts

        lll_xmin  = [self.list_plobj[ii].min_xval \
                     for ii in range(self.n_plobj)]
        lll_xmax  = [self.list_plobj[ii].max_xval \
                     for ii in range(self.n_plobj)]
        lll_avedx = [(lll_xmax[ii] - lll_xmin[ii])/(lll_npts[ii]-1) \
                     for ii in range(self.n_plobj)]
        return lll_avedx

    @property
    def min_ave_dx(self):
        """Min of average delta-x values (max point density)."""
        return min(self.all_ave_dx)

    @property
    def max_xwidth(self):
        """Calculate the max allowed x-axis interval of a subplot, taking into
        account the min_ave_dx and (chosen) n_pts per subplot.
        Returned value is in units of the x-axis array (probably 's').
        **Not currently used**; see max_xwidth_TIME.
        """
        return self.max_n_per_line * self.min_ave_dx

    @property
    def max_xwidth_TIME(self):
        """Calculate the max allowed x-axis interval of a subplot in the 'new'
        manner: based on chosen time per line. If the total duration
        of time points is *less* than the chosen time, use the total
        duration.  Returned value is in units of the x-axis array
        (probably 's')."""

        # total duration of x-axis
        xrange_full = self.minmax_x[1] - self.minmax_x[0]

        return min(xrange_full, self.max_t_per_line)

    @property
    def n_subplots(self):
        """The number of subplots in the data, based on the maximum average
        density of points in an included plobj, the full x-range
        across all plobj, and the desired max number of points per
        subplot."""

        xrange_full = self.minmax_x[1] - self.minmax_x[0]
        m = int(np.ceil(xrange_full/self.max_xwidth_TIME))
        return max([1, m])

    @property
    def is_multiplot(self):
        """Simply an abbreviation (of sorts) for whether we are in a multiplot
        (= multiple subplot) situation, mainly for simpler code
        reading."""
        return (self.n_subplots > 1)
    
    @property
    def n_figs(self):
        """The number of figs to make for the data, based on the amount of
        time per line and the max number of lines per plot."""

        rat = self.n_subplots / self.max_l_per_fig
        return int(np.ceil(rat))

    @property
    def is_multifig(self):
        """Simply an abbreviation (of sorts) for whether we are in a multifig
        (= multiple figures) situation, mainly for simpler code
        reading."""
        return (self.n_figs > 1)

    @property
    def n_subplots_per_fig(self):
        """Return the number of subplots per figure (i.e., per image)."""
        if not(self.is_multifig) :
            return self.n_subplots
        else:
            return self.max_l_per_fig 

    @property
    def n_subplots_per_fig_rem(self):
        """Return the *remainder* of the number of subplots per figure (i.e.,
        per image)."""
        if not(self.is_multiplot) :
            return 0
        else:
            return self.n_subplots % self.n_subplots_per_fig

    @property
    def all_sub_xwin(self):
        """Make the subplot windows along the x-axis."""
        
        list_win = []
        wmin, max_final = self.minmax_x
        for ii in range(self.n_subplots):
            subwin = [wmin, wmin + self.max_xwidth_TIME]
            list_win.append(subwin)
            wmin = subwin[1]          # set for next iteration
        return list_win

    @property
    def all_range_xlim(self):
        """Return a list of ranges based on min/max x-values for each subplot
        (basically, expand min/max by 1%)."""

        list_win = []
        for ii in range(self.n_subplots):
            minval, maxval = self.all_sub_xwin[ii]
            delta = 0.01*(maxval - minval)
            list_win.append([minval-delta, maxval+delta])
        return list_win

    @property
    def all_sub_slice(self):
        """Make the pairs of indices for slicing within the plobj x and y
        arrays for each subplot.
        
        Return a list (n_subplots elements) of lists (each of n_plobj
        elements."""
        
        list_subplot = []

        for ii in range(self.n_subplots):
            list_sli = []
            xwin = self.all_sub_xwin[ii]
            for jj in range(self.n_plobj):
                # get range of [ii]th xwin in terms of indices
                a1 = xwin[0] <= self.list_plobj[jj].x 
                a2 = self.list_plobj[jj].x < xwin[1]
                a3 = a1 * a2
                if np.sum(a3) :
                    # if any elements were found, append as half-open
                    # interval pair: [idx_min, idx_max+1)
                    arr_idx = np.arange(len(a3))[a3]
                    bounds  = [min(arr_idx), max(arr_idx)+1]
                else:
                    # this array has no values here---OK!
                    bounds = [0, 0]
                list_sli.append(bounds)
            list_subplot.append(list_sli)

        return list_subplot

    @property
    def all_color(self):
        """List of all colors across plobjs."""
        return [self.list_plobj[ii].color for ii in range(self.n_plobj)]

    @property
    def minmax_y(self):
        """Tuple of min-minimum and max-maximum across y-values, so all
        subplots have same vertical ranges."""
        minima = [obj.min_yval for obj in self.list_plobj if obj.n_pts]
        maxima = [obj.max_yval for obj in self.list_plobj if obj.n_pts]
        if len(self.orig_ts):
            finite = self.orig_ts[np.isfinite(self.orig_ts)]
            if len(finite):
                minima.append(np.min(finite))
                maxima.append(np.max(finite))
        minval, maxval = np.min(minima), np.max(maxima)
        return np.array([minval, maxval])

    @property
    def range_ylim(self):
        """Range based on min/max y-values (basically, expand min/max by
        10%)."""
        minval, maxval = self.minmax_y
        delta = self.ypad*(maxval - minval)
        return np.array([minval-delta, maxval+delta])

    @property
    def plot_midline(self):
        """Fallback highlight boundary when no axhline is displayed."""
        return np.mean(self.ylim_user if len(self.ylim_user)
                       else self.range_ylim)

    @property
    def yh_ibandT(self):
        """Get the ycoord and height for the top iband (interval band), if
        being used."""

        bot, top = self.range_ylim
        delta    = self.ypad * (top - bot) / (1 + 2*self.ypad)
        height   = 0.5 * delta
        return (top - height, height)

    @property
    def yh_ibandB(self):
        """Get the ycoord and height for the bot iband (interval band), if
        being used."""

        bot, top = self.range_ylim
        delta    = self.ypad * (top - bot) / (1 + 2*self.ypad)
        height   = 0.5 * delta
        return (bot, height)

    @property
    def minmax_x(self):
        """Tuple of min-minimum and max-maximum across x-values."""
        minval = np.min([obj.min_xval for obj in self.list_plobj if obj.n_pts])
        maxval = np.max([obj.max_xval for obj in self.list_plobj if obj.n_pts])
        return np.array([minval, maxval])

    @property
    def all_lw(self):
        """List of all lw (linewidths) across plobjs."""
        return [self.list_plobj[ii].lw for ii in range(self.n_plobj)]

    @property
    def all_ms(self):
        """List of all ms (markerwidths) across plobjs."""
        return [self.list_plobj[ii].ms for ii in range(self.n_plobj)]

    @property
    def n_graypatch(self):
        """The len of the graypatch list."""
        return len(self.list_graypatch)

   # --------------------------------------------------------------------

    def add_plobj(self, plobj):
        """Add the specified plobj object to the retrofig object."""

        self.list_plobj.append(plobj)

    def add_graypatch(self, endpts):
        """Add a list of two items: start and stop ranges (along x-coords) for
        a gray patch.  The height will be filled in by ylim values.
        If endpts[0] == None, then xlim[0] will be used as lower
        bound; and if endpts[1] == None, then xlim[1] will be used as
        upper bound."""

        if len(endpts) != 2 :
            msg = "endpts arg must be a collection of exactly 2 "
            msg+= "items, namely 2 numbers (or each item could be None)"
            ab.EP(msg)
        elif endpts[0] == None and endpts[1] == None :
            msg = "cannot have both values of the endpts 2-list "
            msg+= "be None.  Only one (or neither) of them can be so."
            ab.EP(msg)

        self.list_graypatch.append(endpts)


    def prep_plotvals(self):
        """Go through plobj list and fill in any unspecified values for
        plotting (basically, plobj kwargs that are None by def)"""

        for ii in range(self.n_plobj):
            self.list_plobj[ii]
            if self.list_plobj[ii].ms == None :
                self.list_plobj[ii].ms = DEF.DEF_img_ms 
            if self.list_plobj[ii].lw == None :
                self.list_plobj[ii].lw = DEF.DEF_img_lw 
            if self.list_plobj[ii].color == None :
                for jj in range(self.n_plobj):
                    color = 'C{}'.format(jj) 
                    if not(color in self.all_color) :
                        self.list_plobj[ii].color = color
                        break
                if self.list_plobj[ii].color == None :
                    self.list_plobj[ii].color = 'black'
            if self.list_plobj[ii].mec == None : 
                # just mirror main color
                self.list_plobj[ii].mec = self.list_plobj[ii].color

        if len(self.figsize) == 0 :
            self.figsize_use = (14, 1.0+self.n_subplots_per_fig*1.0)
            # for plot of 'remainder' lines, if applicable
            self.figsize_rem = (14, 0.5+self.n_subplots_per_fig_rem*1.0)
        else:
            self.figsize_use = copy.deepcopy(self.figsize)
            # for plot of 'remainder' lines, if applicable
            tmp = (self.figsize_use[1]-1)
            tmp*= self.n_subplots_per_fig_rem / self.n_subplots_per_fig
            tmp+= 1
            self.figsize_rem = (self.figsize_use[0], tmp)

            # require 'final' in figname, otherwise the reporting of
            # fig dimensions is too verbose
            if self.verb > 2 and self.told_figsize == False and \
               'final' in self.figname :
                print("   figsize_use:", self.figsize_use)
                print("   figsize_rem:", self.figsize_rem)
                self.told_figsize = True
      
        if self.is_multifig :
            # make props for *full* figures
            nfull = int(self.n_subplots // self.n_subplots_per_fig )
            for ii in range(nfull):
                self.list_fig_props.append([ii*self.n_subplots_per_fig, 
                                            (ii+1) * self.n_subplots_per_fig,
                                            self.figsize_use])
            # ... and possibly any remainder plot
            nrem = self.n_subplots % self.n_subplots_per_fig
            if nrem :
                self.list_fig_props.append([nfull*self.n_subplots_per_fig,
                                            nfull*self.n_subplots_per_fig+nrem,
                                            self.figsize_rem])
        else:
            self.list_fig_props.append([0, 
                                        self.n_subplots, 
                                        self.figsize_use])

        if len(self.list_fig_props) != self.n_figs :
            msg = "mismatch, n_figs ({}) != ".format(self.n_figs)
            msg+= "len(list_fig_props ({})".format(len(self.list_fig_props))
            ab.WP(msg)

    def collect_inter_xy(self, all_inter, lab, index):
        """Collect edited extrema and untouched markers outside visited panels.

        Parameters
        ----------
        all_inter : list
            Editors from all figures already opened in this plot session.
        lab : str
            'p' for peaks or 't' for troughs.
        index : int
            Corresponding entry in list_plobj, if present.

        Returns
        -------
        is_fail : int
            0 for success, nonzero for an invalid label.
        coords : np.ndarray
            Sorted, unique sample-time/value rows with shape (N, 2).

        """
        empty = np.empty((0, 2))
        if lab not in ('p', 't'):
            return 1, empty
        if index < self.n_plobj:
            plobj = self.list_plobj[index]
            original = np.column_stack((plobj.x, plobj.y))
        else:
            original = empty
        outside = np.ones(len(original), dtype=bool)
        for inter in all_inter:
            lo, hi = inter.edit_xlim
            outside &= ((original[:, 0] < lo) | (original[:, 0] >= hi))
        edited = [inter.poly[lab].get_xy()[1:-1, :]
                  for inter in all_inter if inter.poly[lab] is not None]
        coords = np.concatenate([original[outside]] + edited)
        _, order = np.unique(coords[:, 0], return_index=True)
        return 0, coords[order]

    def set_inter_user_rects(self, all_inter):
        """Refresh panel rectangles while preserving successfully fitted coverage.

        Parameters
        ----------
        all_inter : list
            Editors whose green bounds should reflect this figure object's
            user_rect_intervals and saved_user_rect_intervals.

        Returns
        -------
        is_fail : int
            0 for success, nonzero if a panel cannot restore its selections.

        """
        for inter in all_inter:
            lo, hi = inter.band_xlim
            clipped = [(max(left, lo), min(right, hi))
                       for left, right in self.user_rect_intervals
                       if right > lo and left < hi]
            saved = [(max(left, lo), min(right, hi))
                     for left, right in self.saved_user_rect_intervals
                     if right > lo and left < hi]
            is_fail = inter.set_user_rect_list(clipped, saved_intervals=saved)
            if is_fail:
                return 1
        return 0

    def interpolate_user_rects(self, all_inter):
        """Merge green rectangles, bridge clean peaks and update plotted extrema.

        Parameters
        ----------
        all_inter : list
            Editors for all panels already opened.  Fitting uses the full
            input recording, including context beyond panel boundaries.

        Returns
        -------
        is_fail : int
            0 for success or no selections, nonzero for a failed fit.
            Failed fits leave samples and extrema unchanged.  Merged green
            bounds are retained for the interactive and final QC figures.
            Successful bounds are saved and cannot be removed by Ctrl+z.
            Saved samples and vertices are never fitted or replaced again.

        """
        intervals = [rect.get_xy()[[0, 2], 0]
                     for inter in all_inter for rect in inter.user_rect_list]
        intervals.extend(self.saved_user_rect_intervals)
        is_fail, intervals = lpinterp.merge_intervals(intervals)
        if is_fail:
            ab.WP('invalid green rectangle bounds')
            return 1
        self.user_rect_intervals = intervals
        # Merge first, including any overlap across neighboring panels.
        is_fail = self.set_inter_user_rects(all_inter)
        if is_fail:
            return 1
        is_fail, intervals = lpinterp.subtract_intervals(
            intervals, self.saved_user_rect_intervals)
        if is_fail:
            return 1
        if not len(intervals):
            return 0
        core_intervals = intervals.copy()
        is_fail, peaks_xy = self.collect_inter_xy(all_inter, 'p', 1)
        if is_fail:
            return 1
        is_fail, troughs_xy = self.collect_inter_xy(all_inter, 't', 2)
        if is_fail:
            return 1
        vertices = peaks_xy[:, 0]
        if self.interp_label == 'resp':
            vertices = np.concatenate((vertices, troughs_xy[:, 0]))
        # Keep the neighboring vertices themselves outside the fitted region.
        is_fail, intervals = lpinterp.extend_intervals_to_vertices(
            self.interp_tvalues, intervals, vertices,
            saved_intervals=self.saved_user_rect_intervals)
        if is_fail:
            ab.WP('cannot extend green regions to neighboring vertices')
            return 1
        is_fail, displayed = lpinterp.merge_intervals(
            list(intervals) + list(self.saved_user_rect_intervals))
        if is_fail:
            return 1
        # Keep pending boxes at their drawn bounds until the fit succeeds,
        # so retries retain the original gap and its trustworthy blend strips.
        stats_times = peaks_xy[:, 0]
        if self.interp_label == 'resp' and len(stats_times) < 2:
            stats_times = troughs_xy[:, 0]
        is_fail, med_ival, mad_ival = lpu.calc_interval_stats_medmad(stats_times)
        if is_fail:
            ab.WP('cannot interpolate without valid vertex interval statistics')
            return 1
        is_fail, updated, fits, message = lpinterp.interp_sinusoid(
            self.interp_tvalues, self.orig_ts, self.interp_ts,
            intervals, med_ival, mad_ival,
            exclude_intervals=self.saved_user_rect_intervals,
            core_intervals=core_intervals,
            smooth_flanks=True,
            vertex_times=vertices,
            peak_times=peaks_xy[:, 0],
            trough_times=troughs_xy[:, 0] if self.interp_label == 'resp' else ())
        if is_fail:
            ab.WP('green-region interpolation skipped: ' + message)
            return 1
        # Include extrema throughout the expanded green regions for both signals.
        vertex_intervals = intervals
        is_fail, peaks, troughs, message = lpinterp.sinusoid_extrema(
            self.interp_tvalues, fits, vertex_intervals,
            do_troughs=(self.interp_label == 'resp'),
            values=updated,
            core_intervals=core_intervals)
        if is_fail:
            ab.WP('could not compute analytic interpolated extrema: ' + message)
            return 1
        if self.interp_label == 'resp':
            is_fail, peaks, troughs, message = lpinterp.alternate_interp_extrema(
                self.interp_tvalues, updated, vertex_intervals, peaks, troughs,
                peaks_xy[:, 0], troughs_xy[:, 0])
            if is_fail:
                ab.WP('green-region interpolation skipped: ' + message)
                return 1
        updated_xy = {}
        for lab, index, extrema in (('p', 1, peaks), ('t', 2, troughs)):
            if lab == 't' and self.interp_label != 'resp':
                continue
            is_fail, coords = self.collect_inter_xy(all_inter, lab, index)
            if is_fail:
                return 1
            is_fail, inside = lpinterp.interval_mask(coords[:, 0], vertex_intervals)
            if is_fail:
                return 1
            new_xy = np.column_stack((self.interp_tvalues[extrema],
                                      updated[extrema]))
            coords = np.vstack((coords[~inside], new_xy))
            _, order = np.unique(coords[:, 0], return_index=True)
            updated_xy[lab] = coords[order]

        is_fail, saved = lpinterp.merge_intervals(
            list(intervals) + list(self.saved_user_rect_intervals))
        if is_fail:
            return 1
        # Commit only after all numerical work succeeds.
        self.interp_ts = updated
        plobj = self.list_plobj[0]
        plobj.y = np.interp(plobj.x, self.interp_tvalues, updated)
        for lab, index in (('p', 1), ('t', 2)):
            if lab not in updated_xy:
                continue
            coords = updated_xy[lab]
            if index < self.n_plobj:
                self.list_plobj[index].x = coords[:, 0].copy()
                self.list_plobj[index].y = coords[:, 1].copy()
            elif len(coords):
                self.add_plobj(PcalcPlobj(coords[:, 0], coords[:, 1],
                                          label='troughs', add_ibandB=True))
            if index < self.n_plobj:
                obj = self.list_plobj[index]
                # Later figures must start with the updated interval bands.
                if len(coords) >= 2:
                    if obj.add_ibandT:
                        is_fail = obj.make_iband('top')
                        if is_fail:
                            ab.WP('could not refresh stored peak bands')
                    if obj.add_ibandB:
                        is_fail = obj.make_iband('bot')
                        if is_fail:
                            ab.WP('could not refresh stored trough bands')
                else:
                    obj.xw_ibandT, obj.col_ibandT = [], []
                    obj.xw_ibandB, obj.col_ibandB = [], []
                    obj.outliersT = np.empty((0, 2))
                    obj.outliersB = np.empty((0, 2))
            for inter in all_inter:
                lo, hi = inter.edit_xlim
                selected = coords[(coords[:, 0] >= lo) & (coords[:, 0] < hi)]
                is_fail = inter.set_extrema_xy(lab, selected)
                if is_fail:
                    return 1
        for inter in all_inter:
            x, y = inter.refline.get_data()
            y = np.array(y, dtype=float, copy=True)
            # The first point is the off-panel polygon anchor.
            y[1:] = np.interp(x[1:], self.interp_tvalues, updated)
            inter.refline.set_ydata(y)
        self.saved_user_rect_intervals = saved
        self.user_rect_intervals = displayed
        return self.set_inter_user_rects(all_inter)

    def make_plot(self, do_show = False, do_interact = False, do_save = True):
        """Create the plot"""

        self.prep_plotvals()

        # Only respiratory plots currently request this check.  Keep the
        # calculation independent of signal type for future cardiac plots.
        have_opposites = (self.mark_nonalt_pts and self.n_plobj > 2
                          and self.list_plobj[1].label == 'peaks'
                          and self.list_plobj[2].label == 'troughs')
        nonalt_pts_xy = {}
        if have_opposites:
            peaks, troughs = self.list_plobj[1:3]
            for lab, current, opposite in (('p', peaks, troughs),
                                           ('t', troughs, peaks)):
                is_fail, indices = lpout.find_nonalt_extrema(
                    current.x, opposite.x)
                if not is_fail:
                    nonalt_pts_xy[lab] = np.column_stack(
                        (current.x[indices], current.y[indices]))

        # start empy list to gather all updated points, in case we
        # have interactive mode on
        all_inter   = [] 

        if do_interact : 
            print(lpi.TEXT_interact_term_desc)

        for hh in range(self.n_figs):
            # extract per-figure properties from the prep'ed list:
            # starting and ending subplot (AKA line) selectors, and
            # figsize
            iistart = self.list_fig_props[hh][0]
            iiend   = self.list_fig_props[hh][1]
            iinum   = iiend - iistart
            osize   = self.list_fig_props[hh][2]

            # set output filename, depending on multiplotting or not
            if self.is_multifig :
                obase = '.'.join(self.figname.split('.')[:-1])    # basename
                oext  = self.figname.split('.')[-1]               # ext
                oimg  = obase + '_{:03d}'.format(hh+1) + '.' + oext
            else:
                oimg  = self.figname

            # create figure and subplot array
            fff   = plt.figure( oimg, figsize=osize )
            subpl = fff.subplots( iinum, 1)

            list_labels = []

            for ii in range( iistart, iiend ):
                iicount = ii - iistart

                # make 'pp' the object for the subplot in question;
                # need to know if we have more than one subplot in the
                # fig/subfig
                if iinum>1 :  pp = subpl[iicount]
                else:         pp = subpl
                subplot_bands = {'p': [], 't': []}
                subplot_highlights = {'p': [], 't': []}
                subplot_nonalt_pts = {'p': None, 't': None}
                highlight_line = self.plot_midline
                have_hline = False

                # loop over all plobj and add them
                for jj in range( self.n_plobj ):
                    plobj = copy.deepcopy(self.list_plobj[jj])
                    if not(iicount) :
                        list_labels.append('test_' + str(jj))

                    # plot a horizontal guide line, e.g., median or 0 line
                    if plobj.img_axhline != None :
                        if plobj.img_axhline == 'MEDIAN' :
                            yval = plobj.med_ts_orig
                            ylab = 'ts med'
                        else:
                            yval = plobj.img_axhline
                            ylab = None
                        pp.axhline(y=yval, c='0.8', ls='-', lw=0.5, zorder=1,
                                   label=ylab)
                        if not have_hline:
                            highlight_line = yval
                            have_hline = True

                    if do_interact :
                        # treat all plots as slices
                        idx   = self.all_sub_slice[ii][jj]
                        xvals = copy.deepcopy(plobj.x[idx[0]:idx[1]])
                        yvals = copy.deepcopy(plobj.y[idx[0]:idx[1]])
                        
                        # NB: for polygon quirks, add in a far
                        # away+nonremovable point; must remove later.
                        # The new vert's xcoor is: x[0] - 3*(x[1]-x[0])
                        newx = 4*self.all_range_xlim[ii][0] 
                        newx-= 3*self.all_range_xlim[ii][1]
                        xvals = np.insert(xvals, 0, newx)
                        # sidenote: more stable to use this for the
                        # yvalue to insert here, bc it is possible
                        # that idx[0]==idx[1], meaning that the list
                        # of peaks or troughs is empty
                        yvals = np.insert(yvals, 0, self.range_ylim[0])

                        if jj :
                            # labels to ID peaks and troughs in Interactive
                            if jj == 1 :    label = 'p'
                            elif jj == 2 :  label = 't'
                            # peaks/troughs are polygons
                            stack = np.column_stack([xvals, yvals])
                            poly  = mplp.Polygon(stack, label=label, 
                                                 animated=True)
                            poly.set_color([0, 0, 0, 0])
                            pp.add_patch(poly)
                        else:
                            # labels to ID refline in Interactive
                            label = 'refline'
                            lll  = Line2D(xvals, yvals, label=label,
                                          color = plobj.color,
                                          ls    = plobj.ls,
                                          lw    = plobj.lw)
                            pp.add_line(lll)

                    else:
                        # treat all plots as slices
                        idx = self.all_sub_slice[ii][jj]

                        if jj == 0 and len(self.orig_ts):
                            orig_x = plobj.x[idx[0]:idx[1]]
                            pp.plot(orig_x, np.interp(orig_x, self.interp_tvalues,
                                                      self.orig_ts),
                                    color='0.8', ls=plobj.ls, lw=plobj.lw,
                                    zorder=1.8, label='_nolegend_')

                        sp = pp.plot( plobj.x[idx[0]:idx[1]], 
                                      plobj.y[idx[0]:idx[1]],
                                      color = plobj.color,
                                      ls    = plobj.ls,
                                      lw    = plobj.lw,
                                      marker= plobj.marker,
                                      ms    = plobj.ms,
                                      mec   = plobj.mec,
                                      mew   = plobj.mew,
                                      alpha = plobj.alpha,
                                      label = plobj.label,
                                      fillstyle='full')

                    # obj can have interval bands (ibands)
                    if plobj.add_ibandT :
                        y_iband, h_iband = self.yh_ibandT    # from
                        # main obj check for rectangles to add
                        #bxlim = copy.deepcopy(self.all_sub_xwin[ii]) # unpadded
                        bxlim = copy.deepcopy(self.all_range_xlim[ii])
                        for bb in range(plobj.n_ibandT):
                            bstart = plobj.xw_ibandT[bb][0]
                            bstop = bstart + plobj.xw_ibandT[bb][1]
                            # is rect within xlim of this subplot?
                            if bstop > bxlim[0] and bstart < bxlim[1] :
                                # trim any rect
                                if bstart < bxlim[0] : bstart = bxlim[0]
                                if bstop > bxlim[1] :  bstop  = bxlim[1]
                                bwidth = bstop - bstart
                                rect = mplp.Rectangle(
                                    (bstart, y_iband),
                                    bwidth,
                                    h_iband,
                                    color=plobj.col_ibandT[bb],
                                    animated=do_interact)
                                pp.add_patch(rect)
                                if do_interact: subplot_bands['p'].append(rect)
                        subplot_highlights['p'].extend(add_outlier_patches(
                            pp, plobj.outliersT, bxlim, highlight_line,
                            y_iband-highlight_line, animated=do_interact))

                    if plobj.add_ibandB :
                        y_iband, h_iband = self.yh_ibandB    # from main obj
                        # check for rectangles to add
                        bxlim = copy.deepcopy(self.all_range_xlim[ii])
                        for bb in range(plobj.n_ibandB):
                            bstart = plobj.xw_ibandB[bb][0]
                            bstop = bstart + plobj.xw_ibandB[bb][1]
                            # is rect within xlim of this subplot?
                            if bstop > bxlim[0] and bstart < bxlim[1] :
                                # trim any rect
                                if bstart < bxlim[0] : bstart = bxlim[0]
                                if bstop > bxlim[1] :  bstop  = bxlim[1]
                                bwidth = bstop - bstart
                                rect = mplp.Rectangle(
                                    (bstart, y_iband),
                                    bwidth,
                                    h_iband,
                                    color=plobj.col_ibandB[bb],
                                    animated=do_interact)
                                pp.add_patch(rect)
                                if do_interact: subplot_bands['t'].append(rect)
                        subplot_highlights['t'].extend(add_outlier_patches(
                            pp, plobj.outliersB, bxlim, y_iband+h_iband,
                            highlight_line-(y_iband+h_iband),
                            animated=do_interact))

                    if not(iicount) and not(jj) :
                        pp.set_title(self.title, fontsize=self.fontsize)

                if have_opposites:
                    lo, hi = self.all_sub_xwin[ii]
                    for lab in ('p', 't'):
                        coords = nonalt_pts_xy[lab]
                        coords = coords[(coords[:, 0] >= lo) &
                                        (coords[:, 0] < hi)]
                        if do_interact:
                            base_ms = (lpi.dict_plotP if lab == 'p'
                                       else lpi.dict_plotT)['ms']
                        else:
                            base_ms = self.list_plobj[1 if lab == 'p'
                                                      else 2].ms
                        subplot_nonalt_pts[lab], = pp.plot(
                            coords[:, 0], coords[:, 1], 
                            linestyle  = 'None',
                            marker     = NONALT_MARKERS[lab],
                            markersize = NONALT_MARKER_SCALE * base_ms,
                            mfc        = NONALT_MARKER_COLORS[lab],
                            mec        = NONALT_MARKER_COLORS[lab],
                            zorder     = 1.9,
                            animated   = do_interact, 
                            label      = '_nolegend_'
                        )

                # add in interactive subplot
                if do_interact :
                    inter = lpi.PolygonInteractor(pp)

                    if len(self.orig_ts):
                        x, y = inter.orig_line.get_data()
                        y = np.array(y, dtype=float, copy=True)
                        y[1:] = np.interp(x[1:], self.interp_tvalues, self.orig_ts)
                        inter.orig_line.set_ydata(y)

                    inter.bands      = subplot_bands
                    inter.highlights = subplot_highlights
                    inter.nonalt_pts = subplot_nonalt_pts
                    inter.edit_xlim  = self.all_sub_xwin[ii]
                    inter.band_xlim  = self.all_range_xlim[ii]
                    inter.band_geometry = {
                        'p': self.yh_ibandT if self.list_plobj[1].add_ibandT
                             else None,
                        't': self.yh_ibandB if self.n_plobj > 2 and
                             self.list_plobj[2].add_ibandB else None,
                    }
                    inter.highlight_geometry = {
                        'p': (highlight_line, self.yh_ibandT[0]-highlight_line)
                             if inter.band_geometry['p'] is not None else None,
                        't': (self.yh_ibandB[0]+self.yh_ibandB[1],
                              highlight_line-sum(self.yh_ibandB))
                             if inter.band_geometry['t'] is not None else None,
                    }
                    lo, hi = inter.band_xlim
                    intervals = [(max(left, lo), min(right, hi))
                                 for left, right in self.user_rect_intervals
                                 if right > lo and left < hi]
                    saved = [(max(left, lo), min(right, hi))
                             for left, right in self.saved_user_rect_intervals
                             if right > lo and left < hi]
                    is_fail = inter.set_user_rect_list(intervals, saved_intervals=saved)
                    if is_fail:
                        ab.WP('could not restore green selections')
                    all_inter.append(inter)

                # make xlabel at bottom of subfig
                if iicount == iinum - 1 :
                    xlbl = pp.set_xlabel(self.xlabel, 
                                         fontsize = self.fontsize,
                                         loc      = 'left', 
                                         labelpad = 4)

                # put a plot-wide ylabel at the top
                if PY_VER > 2 and self.ylabel and MAT_VER >= (3, 4) :
                    fff.supylabel(self.ylabel, y=0.9, va='top', 
                                  fontsize=self.fontsize)

                # set xlim and ylim bounds for this subplot
                pp.set_xlim(self.all_range_xlim[ii])
                if len(self.ylim_user) :
                    pp.set_ylim(self.ylim_user)
                else:
                    pp.set_ylim(self.range_ylim)

                if not do_interact and len(self.user_rect_intervals):
                    bottom, top = sorted(pp.get_ylim())
                    if self.n_plobj > 1 and self.list_plobj[1].add_ibandT:
                        top = np.clip(self.yh_ibandT[0], bottom, top)
                    if self.n_plobj > 2 and self.list_plobj[2].add_ibandB:
                        bottom = np.clip(sum(self.yh_ibandB), bottom, top)
                    lo, hi = pp.get_xlim()
                    for left, right in self.user_rect_intervals:
                        left, right = max(left, lo), min(right, hi)
                        if right > left:
                            pp.add_patch(mplp.Rectangle(
                                (left, bottom), right-left, top-bottom,
                                facecolor='lightgreen', edgecolor='none',
                                alpha=0.4, zorder=0.75))

                # keep y-axis tick label widths reasonably uniform
                all_ylim = pp.get_ylim()
                max_abs_ylim = max([abs(x) for x in all_ylim])
                if max_abs_ylim > 100 :
                    # this one still uses floats bc tick values are floats
                    pp.yaxis.set_major_formatter(
                        mpl.ticker.FormatStrFormatter('%6.0f')
                    )
                elif max_abs_ylim > 10 :
                    pp.yaxis.set_major_formatter(
                        mpl.ticker.FormatStrFormatter('%6.1f')
                    )
                elif max_abs_ylim < 0.01 :
                    pp.yaxis.set_major_formatter(
                        mpl.ticker.FormatStrFormatter('%7.4f')
                    )
                else :
                    pp.yaxis.set_major_formatter(
                        mpl.ticker.FormatStrFormatter('%6.2f')
                    )

                # now that we know xlim and ylim values, we can check
                # for graypatches to add (in the bkgd, using zorder)
                if self.n_graypatch > 0 :
                    for gg in range(self.n_graypatch):
                        # determine if patch falls within this subplot
                        PATCH_YES = False
                        gxlim = pp.get_xlim()
                        gstart, gstop = copy.deepcopy(self.list_graypatch[gg])

                        # decision tree (NB: only one endpt can be None)
                        if gstart == None and gstop == None :
                            msg = "should never have both gstart "
                            msg+= "and gstop be None!"
                            ab.WP(msg)
                        elif gstart == None :
                            if gstop > gxlim[0] :
                                PATCH_YES = True
                                gstart = gxlim[0]
                        elif gstop == None :
                            if gstart < gxlim[1] :
                                PATCH_YES = True
                                gstop = gxlim[1]
                        elif gstop > gstart :
                            if gstop > gxlim[0] and gstart < gxlim[1] :
                                PATCH_YES = True

                        if PATCH_YES :
                            # patch bounded by this subplot in xdir
                            if gstart < gxlim[0] : gstart = gxlim[0]
                            if gstop > gxlim[1] :  gstop  = gxlim[1]
                            # ... and in ydir
                            gylim = pp.get_ylim()
                            pp.add_patch(
                                mplp.Rectangle( 
                                    ( gstart, gylim[0] ),
                                    width     = gstop-gstart,
                                    height    = (gylim[1] - gylim[0]),
                                    facecolor = DEF.DEF_img_col_grayp,
                                    lw        = 0, 
                                    edgecolor = None, 
                                    alpha     = None,
                                    zorder    = -1
                                ) 
                            ) 


                # thick lines for start/end, to help visualization
                pp.spines['left'].set_linewidth(3)
                pp.spines['right'].set_linewidth(3)

            if do_interact:
                # Refresh interval bands and peak interval title on '5'.
                # Keep markers outside this figure (including edits from
                # earlier figures) for the original global color scale.
                fig_inter = all_inter[-iinum:]

                def refresh_bands(fig_inter=fig_inter):
                    """Interpolate green selections, then refresh figure annotations.

                    Parameters
                    ----------
                    fig_inter : list
                        Editors in the figure whose key-5 binding was used.

                    Returns
                    -------
                    is_fail : int
                        0 for success, nonzero if interpolation was skipped.
                        Existing marker annotations are refreshed in either case.

                    """
                    interp_failed = self.interpolate_user_rects(all_inter)
                    updated_xy = {}
                    for lab, index in (('p', 1), ('t', 2)):
                        if index >= self.n_plobj:
                            continue
                        is_fail, coords = self.collect_inter_xy(all_inter, lab, index)
                        if is_fail:
                            continue
                        updated_xy[lab] = coords
                        if not any(inter.band_geometry[lab]
                                   for inter in fig_inter):
                            continue
                        coords = updated_xy[lab][:, 0]
                        specs = interval_band_specs(coords)
                        is_fail, outliers = lpout.find_outliers(coords)
                        if is_fail:
                            continue
                        for inter in fig_inter:
                            if inter.band_geometry[lab] is None:
                                continue
                            lo, hi = inter.band_xlim
                            y, height = inter.band_geometry[lab]
                            new_bands = []
                            for start, width, color in specs:
                                stop = start + width
                                if stop > lo and start < hi:
                                    left, right = max(start, lo), min(stop, hi)
                                    rect = mplp.Rectangle((left, y), right-left,
                                                          height, color=color,
                                                          animated=True)
                                    inter.ax.add_patch(rect)
                                    new_bands.append(rect)
                            for rect in inter.bands[lab]:
                                rect.remove()
                            inter.bands[lab] = new_bands
                            y_high, h_high = inter.highlight_geometry[lab]
                            new_highlights = add_outlier_patches(
                                inter.ax, outliers, inter.band_xlim,
                                y_high, h_high, animated=True)
                            for rect in inter.highlights[lab]:
                                rect.remove()
                            inter.highlights[lab] = new_highlights
                    if have_opposites and all(lab in updated_xy
                                              for lab in ('p', 't')):
                        for lab, other in (('p', 't'), ('t', 'p')):
                            xy = updated_xy[lab]
                            is_fail, indices = lpout.find_nonalt_extrema(
                                xy[:, 0], updated_xy[other][:, 0])
                            if is_fail:
                                continue
                            selected = xy[indices]
                            for inter in fig_inter:
                                marker = inter.nonalt_pts[lab]
                                if marker is not None:
                                    lo, hi = inter.edit_xlim
                                    visible = selected[(selected[:, 0] >= lo) &
                                                       (selected[:, 0] < hi)]
                                    marker.set_data(visible[:, 0], visible[:, 1])
                    canvas = fig_inter[0].canvas
                    title_changed = False
                    if 'p' in updated_xy:
                        is_fail, med_ival, mad_ival = \
                            lpu.calc_interval_stats_medmad(updated_xy['p'][:, 0])
                        if is_fail:
                            summary = r'ival$_{\rm med}$ = n/a'
                        else:
                            summary = (r'ival$_{{\rm med}}$ = {:.3f} $\pm$ {:.3f} s'
                                       .format(med_ival, mad_ival))
                        prefix, sep, rest = self.title.partition(' (ival')
                        suffix = rest.partition(')')[2] if sep else ''
                        title = '{} ({}){}'.format(prefix, summary, suffix)
                        title_artist = fig_inter[0].ax.title
                        title_changed = title != title_artist.get_text()
                        title_artist.set_text(title)
                        self.title = title
                    if not canvas.supports_blit:
                        # The native macOS backend, for example, cannot blit.
                        # One deferred draw replaces the bands on that backend.
                        canvas.draw_idle()
                    else:
                        if (title_changed or
                                not hasattr(fig_inter[0], 'figure_background')):
                            canvas.draw()  # refresh the static title/background
                        canvas.restore_region(fig_inter[0].figure_background)
                        for inter in fig_inter:
                            inter.draw_animated()
                        # Present the completed figure in one update; separate
                        # subplot blits can leave strips of the previous bands.
                        canvas.blit(canvas.figure.bbox)
                    return interp_failed

                for inter in fig_inter:
                    inter.refresh_bands = refresh_bands

            if 1 :
                # first make layout tight, then place single-row
                # legend, that should now fit nicely
                plt.tight_layout()
                handles, labels = pp.get_legend_handles_labels()
                if do_interact:
                    for jj, label in enumerate(labels):
                        if label == 'refline':
                            labels[jj] = 'physio data'
                        elif label in ('p', 't'):
                            style = (lpi.dict_plotP if label == 'p'
                                     else lpi.dict_plotT)
                            handles[jj] = Line2D(
                                [], [], linestyle='None',
                                marker=style['marker'],
                                markersize=style['ms'],
                                markerfacecolor=style['mfc'],
                                markeredgecolor=style['mec'],
                                alpha=style['alpha'])

                # Show peak annotations whenever peaks are plotted, including
                # peak-only cardiac plots.  Trough annotations need troughs.
                for lab, index, name in (('p', 1, 'peaks'),
                                         ('t', 2, 'troughs')):
                    if (self.n_plobj > index and
                            self.list_plobj[index].label == name):
                        color = NONALT_MARKER_COLORS[lab]
                        handles.append(Line2D(
                            [], [], 
                            linestyle  = 'None',
                            marker     = NONALT_MARKERS[lab],
                            markersize = 8,
                            mfc        = mpl.colors.to_rgba(color, 0.5),
                            mec        = mpl.colors.to_rgba(color, 1),
                            markeredgewidth = 1.2))
                        labels.append('nonalt ' + lab)

                if any(plobj.add_ibandT or plobj.add_ibandB
                       for plobj in self.list_plobj):
                    handles.append(Line2D(
                        [], [], linestyle='None', marker='s',
                        markersize=8,
                        markerfacecolor=mpl.colors.to_rgba(
                            DEF.DEF_img_col_out, 0.3
                        ),
                        markeredgecolor=mpl.colors.to_rgba(
                            DEF.DEF_img_col_out, 1
                        ),
                        markeredgewidth=1.2))
                    labels.append('outlier ival')

                plt.legend(handles=handles, labels=labels,
                           ncol=len(handles),
                           fontsize=self.fontsize,
                           #loc='upper right', 
                           #bbox_to_anchor=(1.0, -0.5 - 0.2*(iinum/6.0)),
                           loc='lower right',
                           bbox_to_anchor=(0.98, 0.01),
                           bbox_transform=plt.gcf().transFigure,
                           shadow=True, borderpad=0.4, columnspacing=1.5,
                           borderaxespad=0.1, handletextpad=0.5,
                           handlelength=0.75)

            # because of interactive, do this later
            if do_save :
                plt.savefig(oimg, dpi=self.dpi)

            # This block seems to need to come after the save function
            # s.t. it does not cause the output PDFs to be blank
            if do_show :
                plt.ion()
                plt.show(block=True)
            else:
                plt.ioff()

            # without this, we accumulate a ton of image windows
            # hiding in the Python env:
            plt.close(oimg)

        # save updated peak/troughs xcoors
        if do_interact :
            intervals = [rect.get_xy()[[0, 2], 0]
                         for inter in all_inter for rect in inter.user_rect_list]
            intervals.extend(self.saved_user_rect_intervals)
            is_fail, intervals = lpinterp.merge_intervals(intervals)
            if not is_fail:
                self.user_rect_intervals = intervals
            all_peaks_xcoor = lpi.compile_inter_xcoor(all_inter, 'p')
            all_troughs_xcoor = lpi.compile_inter_xcoor(all_inter, 't')
            return all_peaks_xcoor, all_troughs_xcoor
        else:
            return [], []

def makefig_tsobj_peaks_troughs(tsobj, peaks=[], troughs=[],
                                phases = [],
                                upper_env=[], lower_env=[], rvt=[], hr=[],
                                title='', fname='', pcobj=None,
                                add_ibandT = False, add_ibandB = False,
                                do_graypatch_bnds = True,
                                img_axhline = 'MEDIAN',
                                use_bp_ts = False,
                                do_show = False,
                                do_interact = False,
                                do_save = True,
                                verb=0):
    """A script to plot time series, as well as peaks and/or troughs.  The
idea is to keep the plotting as uniform as possible.

If do_show and do_interact are True, the user can interactively update
peak/trough coord positions.  These changes will be put into the tsobj
directly here.

Parameters
----------
tsobj : ts_obj
    object with physio time series information
peaks : list
    (opt) 1D list of peak values to include in plot
troughs : list
    (opt) 1D list of trough values to include in plot
phases : np.ndarray
    (opt) 1D array of phase values to include in plot
upper_env : np.ndarray
    (opt) 1D array of upper envelope values to include in plot; has
    same number of time points as the tsobj.ts_orig
lower_env : np.ndarray
    (opt) 1D array of lower envelope values to include in plot; has
    same number of time points as the tsobj.ts_orig
rvt : np.ndarray
    (opt) 1D array of RVT values to include in plot; has
    same number of time points as the tsobj.ts_orig
hr : np.ndarray
    (opt) 1D array of HR values to include in plot; has
    same number of time points as the tsobj.list_slice_sel_volbase (EPI ts)
title : str
    string to include as title for the plot
fname : str
    output file name, which can include path
pcobj : pcalc_obj
    object that contains larger settings information, like fontsize
    and other fine-control things the user can pass along
add_ibandT : bool
    add band of rectangles at the top of plot, reflecting peak intervals
    relative to the median
add_ibandB : bool
    add band of rectangles at the bot of plot, reflecting trough intervals
    relative to the median
do_graypatch_bnds : bool
    add patches of light gray where the physio data would *not* overlap
    the FMRI data; all times before 0s should then be gray, for example
img_axhline : str or float
    plot a horizontal line in the plot; can be either a number, or a keyword
    like 'MEDIAN', which will get median of tsobj time series.
use_bp_ts : bool
    instead of using the ts_orig as the main curve on display, use the
    ts_orig_bp one, which has been bandpassed in one of the early
    processing steps (it has the same length as ts_orig)
do_show : bool
    show images as pop up viewer
do_interact : bool
    make pop up viewer interactive, to be able to move peaks and/or troughs

Returns
-------
(just creates plots)

    """

    if not(fname) : fname = 'physio_calc_plot.pdf'

    # functionality for one ylabel to rule them all
    if PY_VER > 2:  fig_ylabel = 'physio signal'
    else:           fig_ylabel = ''

    # start figure, either with pcobj options or more simply
    if pcobj :    
        fff = PcalcFig( figname        = fname,
                        max_n_per_line = 5000,
                        title          = title,
                        figsize        = pcobj.img_figsize,
                        fontsize       = pcobj.img_fontsize,
                        max_t_per_line = pcobj.img_line_time,
                        max_l_per_fig  = pcobj.img_fig_line,
                        ylabel         = fig_ylabel,
                        mark_nonalt_pts = (tsobj.label == 'resp'),
                        verb           = verb,
        )
    else: 
        # simple fig, all defaults
        fff = PcalcFig( figname        = fname,
                        max_n_per_line = 5000,
                        title          = title,
                        mark_nonalt_pts = (tsobj.label == 'resp'),
                        verb           = verb )

    # control alpha of ts and peaks/troughs like this
    if len(phases) :    ts_alpha = 0.5
    else:               ts_alpha = 1.0

    # can plot lower density of points in lines
    istep = tsobj.img_arr_step

    # put a horizontal line at the median of the plot
    if img_axhline == 'MEDIAN' :
        img_axhline = tsobj.stats_med_ts_orig

    # not copying time series, just making a convenient name whilst
    # plotting; using for switching between different options, too
    if use_bp_ts :
        ts = tsobj.ts_orig_bp
    else:
        ts = tsobj.ts_orig

    # Keep the numerical grid independent of display downsampling.
    if not use_bp_ts:
        fff.interp_tvalues = np.asarray(tsobj.tvalues).copy()
        fff.interp_ts = np.asarray(ts, dtype=float).copy()
        fff.interp_label = tsobj.label
        original = getattr(tsobj, 'ts_orig_ref', np.zeros(0))
        if do_interact or len(original):
            fff.orig_ts = np.array(original if len(original) else ts,
                                    dtype=float, copy=True)
        fff.user_rect_intervals = np.asarray(
            getattr(tsobj, 'user_rect_intervals', []),
            dtype=float).reshape(-1, 2)
        fff.saved_user_rect_intervals = np.asarray(
            getattr(tsobj, 'saved_user_rect_intervals', []),
            dtype=float).reshape(-1, 2)


    # maybe add graypatches, demarcating where the physio time series
    # overlaps the FMRI dset run (white) and where it doesn't (gray)
    if do_graypatch_bnds :
        A = tsobj.tvalues[tsobj.indices_vol[0]]
        # use '-1' here because indices_vol is half-open interval: [...)
        B = tsobj.tvalues[tsobj.indices_vol[1]-1] 
        fff.add_graypatch([None, A])
        fff.add_graypatch([B, None])

    ret_plobj1 = PcalcPlobj(tsobj.tvalues[::istep], ts[::istep], 
                            label=tsobj.label,
                            alpha=ts_alpha,
                            color='0.5',
                            img_axhline =img_axhline)
    fff.add_plobj(ret_plobj1)

    # a note about plot points: consider matplotlib.markers.TICKUP (2)
    # and matplotlib.markers.TICKDOWN (3) instead of 7 and 6; see
    # https://matplotlib.org/stable/api/markers_api.html
    # ... and this is useful:
    # https://matplotlib.org/stable/gallery/lines_bars_and_markers/marker_reference.html#sphx-glr-gallery-lines-bars-and-markers-marker-reference-py

    # add peaks (maybe)
    if len(peaks) :
        ret_plobj2 = PcalcPlobj(tsobj.tvalues[peaks],
                                ts[peaks],
                                label='peaks', 
                                ls='None', marker=7, 
                                ms=5, mec='white', mew=0.02, 
                                color='black',
                                alpha=ts_alpha,
                                add_ibandT=add_ibandT)
        fff.add_plobj(ret_plobj2)

    if len(troughs) :
        ret_plobj3 = PcalcPlobj(tsobj.tvalues[troughs],
                                ts[troughs], 
                                label='troughs',
                                ls='None', marker=6, 
                                ms=5, mec='white', mew=0.02,
                                alpha=ts_alpha,
                                color='black',
                                add_ibandB=add_ibandB)
        fff.add_plobj(ret_plobj3)

    # add phases (maybe)
    if len(phases) :
        # scale phase for plotting
        maxts = np.max(ts)
        mints = np.min(ts)
        diff  = maxts - mints
        scale_ph = (phases + np.pi)/(2.0*np.pi)*diff + mints
        ret_plobj4 = PcalcPlobj(tsobj.tvalues[::istep], scale_ph[::istep], 
                                label='phase (scaled)',
                                alpha=1.0,
                                lw=DEF.DEF_img_lw*1.5,
                                color='green')
        fff.add_plobj(ret_plobj4)

        if len(troughs): # proxy for 'resp'
            # Bonus for resp phases: vis guide line
            ret_plobj4a = PcalcPlobj(tsobj.tvalues[::istep], 
                                  np.ones(len(tsobj.tvalues[::istep]))*maxts,
                                  #label='$\pm\pi$',
                                  alpha=0.5,
                                  lw=DEF.DEF_img_lw*0.5,
                                  color='green')
            fff.add_plobj(ret_plobj4a)
            ret_plobj4b = PcalcPlobj(tsobj.tvalues[::istep], 
                                  np.ones(len(tsobj.tvalues[::istep]))*mints,
                                  alpha=0.5,
                                  lw=DEF.DEF_img_lw*0.5,
                                  color='green')
            fff.add_plobj(ret_plobj4b)

    if len(upper_env) :
        ret_plobj5 = PcalcPlobj(tsobj.tvalues[::istep], upper_env[::istep], 
                                label='upper env',
                                alpha=1.0,
                                lw=DEF.DEF_img_lw*2,
                                color='blue')
        fff.add_plobj(ret_plobj5)

    if len(lower_env) :
        ret_plobj5 = PcalcPlobj(tsobj.tvalues[::istep], lower_env[::istep], 
                                label='lower env',
                                alpha=1.0,
                                lw=DEF.DEF_img_lw*2,
                                color='red')
        fff.add_plobj(ret_plobj5)

    # add rvt (maybe)
    if len(rvt) :
        # scale rvt for plotting
        maxrvt     = np.max(rvt)
        minrvt     = np.min(rvt)
        diff_rvt   = maxrvt - minrvt
        mints      = np.min(ts)
        diff_ts    = np.max(ts) - mints
        if diff_rvt :
            scl    = diff_ts / diff_rvt
        else:
            # picking a scale to avoid div by 0
            scl    = diff_ts / 0.5
        scale_rvt  = (rvt - minrvt)*scl + mints
        ret_plobj6 = PcalcPlobj(tsobj.tvalues[::istep], scale_rvt[::istep], 
                                label='RVT (scaled: {:0.2e}; offset)'.format(scl),
                                alpha=1.0,
                                lw=DEF.DEF_img_lw*1.5,
                                color='green')
        fff.add_plobj(ret_plobj6)

    # add hr (maybe)
    if len(hr) :
        all_idx    = tsobj.list_slice_sel_volbase  # indices of EPI TR locs
        # scale hr for plotting
        maxhr      = np.max(hr)
        minhr      = np.min(hr)
        diff_hr    = maxhr - minhr
        mints      = np.min(ts)
        diff_ts    = np.max(ts) - mints
        if diff_hr :
            scl    = diff_ts / diff_hr
        else:
            # picking a scale to avoid div by 0
            scl    = diff_ts / 0.5
        scale_hr   = (hr - minhr)*scl + mints
        ret_plobj7 = PcalcPlobj(tsobj.tvalues[all_idx], scale_hr, 
                                label='ave HR (scaled: {:0.2e}; offset)'.format(scl),
                                alpha=1.0,
                                lw=DEF.DEF_img_lw*1.5,
                                color='lightcoral')
        fff.add_plobj(ret_plobj7)


    # run plot, possibly in interactive mode to get new peak/trough
    # xcoords (which would need to be translated to indices
    new_peaks_x, new_troughs_x = fff.make_plot(do_show=do_show, 
                                               do_interact=do_interact,
                                               do_save=do_save)

    # update tsobj peak/trough lists, if possible
    if do_interact :
        ab.IP("({}) Update from interactive mode".format(tsobj.label))
        tsobj.ts_orig_ref = fff.orig_ts.copy()
        tsobj.ts_orig = fff.interp_ts.copy()
        tsobj.user_rect_intervals = fff.user_rect_intervals.copy()
        tsobj.saved_user_rect_intervals = fff.saved_user_rect_intervals.copy()

        if len(new_peaks_x) or len(tsobj.peaks):
            # convert to indices; the initial ratios should essentially be int
            tmp1 = np.round( (np.array(new_peaks_x) - 
                              tsobj.start_time)/tsobj.samp_delt, 
                             decimals=0)
            # set conversion to remove any duplicates
            tmp2 = set(tmp1.astype(int))
            # ... and to count number of diffs from orig
            all_orig = set(tsobj.peaks)
            diffA = tmp2.difference(all_orig)
            diffB = all_orig.difference(tmp2)
            tsobj.ndiff_inter_peaks = len(diffA) + len(diffB)
            # listify and sort
            tmp3 = list(tmp2)
            tmp3.sort()
            tsobj.peaks = copy.deepcopy(tmp3)

        if len(new_troughs_x) or len(tsobj.troughs):
            # convert to indices; the initial ratios should essentially be int
            tmp1 = np.round( (np.array(new_troughs_x) - 
                              tsobj.start_time)/tsobj.samp_delt, 
                             decimals=0)
            # set conversion to remove any duplicates
            tmp2 = set(tmp1.astype(int))
            # ... and to count number of diffs from orig
            all_orig = set(tsobj.troughs)
            diffA = tmp2.difference(all_orig)
            diffB = all_orig.difference(tmp2)
            tsobj.ndiff_inter_troughs = len(diffA) + len(diffB)
            # listify and sort
            tmp3 = list(tmp2)
            tmp3.sort()
            tsobj.troughs = copy.deepcopy(tmp3)

# --------------------------------------------------------------------------

def makefig_ft_bandpass_magn(X, Xfilt,
                             delta_f, idx_ny,
                             idx_freq_peak=None,
                             title='TITLE', fname='FNAME',
                             label='', pcobj=None,
                             verb=0):
    """
Parameters
----------
X : np.ndarray
    1D array (probably complex) of unfiltered freq spectrum values;
    the abs value of this is plotted
X : np.ndarray
    1D array (probably complex) of the bandpassed freq spectrum values;
    the abs value of this is plotted
idx_ny : int
    the index value of the Nyquist frequency
delta_f : float
    value of the steps along the abscissa (freq axis); the original
    freq sampling freq divided by N time points of ts_orig.
idx_freq_peak : int
    the index of the location of the peak frequency (that occurs within
    the viewed/bandpassed dataset); if present, used to scale the
    height of the plot
title : str
    string to include as title for the plot
fname : str
    output file name, which can include path
label : str
    label for the time series, like 'card' or 'resp'
pcobj : pcalc_obj
    object that contains larger settings information, like fontsize
    and other fine-control things the user can pass along

Returns
-------
(just creates plots)

"""

    if not(pcobj) :
        ab.EP("need pcobj in this function (bandpass plot)")

    if not(fname) :
        fname = 'physio_calc_plot_FT.pdf'

    # functionality for one ylabel to rule them all
    if PY_VER > 2:  fig_ylabel = 'freq spectrum magn'
    else:           fig_ylabel = ''

    N = len(X)
    # make abscissa, up to either specified max freq or to Nyquist
    fvalues = np.arange(idx_ny) * delta_f
    max_f   = pcobj.img_bp_max_f
    max_idx = max(min(int(max_f / delta_f), idx_ny), 1)
    istep   = 1

    # make ylims, so high baseline doesn't affect plot
    if idx_freq_peak != None :
        ymode = np.abs(X[idx_freq_peak])
        ylim_user = [-0.2*ymode, 1.2*ymode]
    else:
        ylim_user = []
            

    # start figure 
    fff = PcalcFig( figname        = fname,
                    title          = title,
                    figsize        = pcobj.img_figsize,
                    fontsize       = pcobj.img_fontsize,
                    max_t_per_line = max_f,
                    xlabel         = 'freq (Hz)',
                    ylabel         = fig_ylabel,
                    ylim_user      = ylim_user,
                    verb           = verb,
    )

    # add unfiltered magnitude
    ret_plobj1 = PcalcPlobj(fvalues[:max_idx:istep], 
                            np.abs(X[:max_idx:istep]), 
                            label='unfilt',
                            alpha=1,
                            color='0.5')
    fff.add_plobj(ret_plobj1)

    # add bandpassed magnitude
    ret_plobj2 = PcalcPlobj(fvalues[:max_idx:istep], 
                            np.abs(Xfilt[:max_idx:istep]), 
                            label='bandpassed',
                            alpha=1,
                            lw=2,
                            color='black')
    fff.add_plobj(ret_plobj2)

    fff.make_plot()

# ---------------------------------------------------------------------------
# dump a temp text file and plot RVT regressors, if being used

def plot_regressors_rvt(pcobj, label, ext='svg'):
    """


"""


    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix
    nvol   = pcobj.vol_nv
    verb   = pcobj.verb
    nrvt   = tsobj.n_regress_rvt
    
    # make the filename (final image)
    infix = 'the_regressors_rvt'
    fname = '{}_{}.{}'.format(infix, label, ext)
    if prefix :  fname = prefix + '_' + fname
    if imdir :   fname = imdir + '/' + fname

    # make the data file (temporary file)
    ftmp = '__tmp_{}_{}.dat'.format(infix, label)
    if prefix :  ftmp = prefix + '_' + ftmp
    if imdir :   ftmp = imdir + '/' + ftmp

    title = 'Process {} data: RVT regressors'.format(label)

    # put data+labels into simple forms for writing; initialize objs
    data_shape = (nvol, nrvt)
    data_arr   = np.zeros(data_shape, dtype=float)
    data_lab   = ['LABEL'] * nrvt

    # process any/all RVT regressors
    for ii in range(nrvt):
        key  = tsobj.regress_rvt_keys[ii]
        ylab = key + '\\n' + '$\\Delta={}$'.format(pcobj.rvt_shift_list[ii])

        data_lab[ii] = ylab
        data_arr[:,ii] = tsobj.regress_dict_rvt[key]

    # --------------------- write tmp data file ---------------------

    # open the file and write the header/start
    fff = open(ftmp, 'w')
    # write data
    for ii in range(data_shape[0]):
        for jj in range(data_shape[1]):
            fff.write(" {:6.4f} ".format(data_arr[ii,jj]))
        fff.write('\n')
    # le fin: close and finish
    fff.close()

    # --------------------- make image of rvt data -----------------------

    par_dict = {
        'ftmp'    : ftmp,
        'fname'   : fname,
        'title'   : title,
        'all_lab' : ' '.join(['\''+lab+'\'' for lab in data_lab])
    }

    cmd = '''
    1dplot.py                                                            \
        -reverse_order                                                   \
        -infiles        {ftmp}                                           \
        -ylabels        {all_lab}                                        \
        -xlabel         "vol index"                                      \
        -title          "{title}"                                        \
        -prefix         "{fname}"
    '''.format(**par_dict)
    com    = ab.shell_com(cmd, capture=1)
    stat   = com.run()

    # --------------- clean up tmp file
    cmd    = '''\\rm {ftmp}'''.format(**par_dict)
    com    = ab.shell_com(cmd, capture=1)
    stat   = com.run()

    msg = "Made plot of {}-based RVT regressors:\n{}".format(label, fname)
    ab.IP(msg)

    return 0

# ---------------------------------------------------------------------------

def plot_regressors_rvtrrf(pcobj, label, ext='svg'):
    """


"""


    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix
    nvol   = pcobj.vol_nv
    verb   = pcobj.verb
    nnn    = tsobj.n_regress_rvtrrf
    
    # make the filename (final image)
    infix = 'the_regressors_rvtrrf'
    fname = '{}_{}.{}'.format(infix, label, ext)
    if prefix :  fname = prefix + '_' + fname
    if imdir :   fname = imdir + '/' + fname

    # make the data file (temporary file)
    ftmp = '__tmp_{}_{}.dat'.format(infix, label)
    if prefix :  ftmp = prefix + '_' + ftmp
    if imdir :   ftmp = imdir + '/' + ftmp

    title = 'Process {} data: RVTRRF regressors'.format(label)

    # put data+labels into simple forms for writing; initialize objs
    data_shape = (nvol, nnn)
    data_arr   = np.zeros(data_shape, dtype=float)
    data_lab   = ['LABEL'] * nnn

    # process any/all RVTRRF regressors
    for ii in range(nnn):
        key  = tsobj.regress_rvtrrf_keys[ii]
        ylab = key + '\\n'
        ylab+= '$\\Delta={}$'.format(pcobj.rvtrrf_shift_list[ii])

        data_lab[ii] = ylab
        data_arr[:,ii] = tsobj.regress_dict_rvtrrf[key]

    # --------------------- write tmp data file ---------------------

    # open the file and write the header/start
    fff = open(ftmp, 'w')
    # write data
    for ii in range(data_shape[0]):
        for jj in range(data_shape[1]):
            fff.write(" {:6.4f} ".format(data_arr[ii,jj]))
        fff.write('\n')
    # le fin: close and finish
    fff.close()

    # --------------------- make image of the data -----------------------

    par_dict = {
        'ftmp'    : ftmp,
        'fname'   : fname,
        'title'   : title,
        'all_lab' : ' '.join(['\''+lab+'\'' for lab in data_lab])
    }

    cmd = '''
    1dplot.py                                                            \
        -reverse_order                                                   \
        -infiles        {ftmp}                                           \
        -ylabels        {all_lab}                                        \
        -xlabel         "vol index"                                      \
        -title          "{title}"                                        \
        -prefix         "{fname}"
    '''.format(**par_dict)
    com    = ab.shell_com(cmd, capture=1)
    stat   = com.run()

    # --------------- clean up tmp file
    cmd    = '''\\rm {ftmp}'''.format(**par_dict)
    com    = ab.shell_com(cmd, capture=1)
    stat   = com.run()

    msg = "Made plot of {}-based RVTRRF regressors:\n{}".format(label, fname)
    ab.IP(msg)

    return 0



def plot_regressors_hrcrf(pcobj, label, ext='svg'):
    """


"""


    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    tsobj  = pcobj.data[label]
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix
    nvol   = pcobj.vol_nv
    verb   = pcobj.verb
    nnn    = tsobj.n_regress_hrcrf
    
    # make the filename (final image)
    infix = 'the_regressors_hrcrf'
    fname = '{}_{}.{}'.format(infix, label, ext)
    if prefix  :  fname = prefix + '_' + fname
    if imdir :    fname = imdir + '/' + fname

    # make the data file (temporary file)
    ftmp = '__tmp_{}_{}'.format(infix, label)
    if prefix  :  ftmp = prefix + '_' + ftmp
    if imdir :    ftmp = imdir + '/' + ftmp

    title = 'Process {} data: HRCRF regressors'.format(label)

    # put data+labels into simple forms for writing; initialize objs
    data_shape = (nvol, nnn)
    data_arr   = np.zeros(data_shape, dtype=float)
    data_lab   = ['LABEL'] * nnn

    # process any/all HRCRF regressors
    for ii in range(nnn):
        key  = tsobj.regress_hrcrf_keys[ii]
        ylab = key 

        data_lab[ii] = ylab
        data_arr[:,ii] = tsobj.regress_dict_hrcrf[key]

    # --------------------- write tmp data file ---------------------

    # open the file and write the header/start
    fff = open(ftmp, 'w')
    # write data
    for ii in range(data_shape[0]):
        for jj in range(data_shape[1]):
            fff.write(" {:6.4f} ".format(data_arr[ii,jj]))
        fff.write('\n')
    # le fin: close and finish
    fff.close()

    # --------------------- make image of the data -----------------------

    par_dict = {
        'ftmp'    : ftmp,
        'fname'   : fname,
        'title'   : title,
        'all_lab' : ' '.join(['\''+lab+'\'' for lab in data_lab])
    }

    cmd = '''
    1dplot.py                                                            \
        -reverse_order                                                   \
        -infiles        {ftmp}                                           \
        -ylabels        {all_lab}                                        \
        -xlabel         "vol index"                                      \
        -title          "{title}"                                        \
        -prefix         "{fname}"
    '''.format(**par_dict)
    com    = ab.shell_com(cmd, capture=1)
    stat   = com.run()

    # --------------- clean up tmp file
    cmd    = '''\\rm {ftmp}'''.format(**par_dict)
    com    = ab.shell_com(cmd, capture=1)
    stat   = com.run()

    msg = "Made plot of {}-based HRCRF regressors:\n{}".format(label, fname)
    ab.IP(msg)

    return 0



# ---------------------------------------------------------------------------
# dump a temp text file and plot phys regressors, if being used

def plot_regressors_retro(pcobj, ext='svg'):
    """


"""

    # the specific card/resp/etc. obj we use here (NB: not copying
    # obj, just dual-labelling for simplifying function calls while
    # still updating peaks info, at end)
    odir   = pcobj.out_dir
    imdir  = pcobj.images_dir
    prefix = pcobj.prefix
    nvol   = pcobj.vol_nv
    verb   = pcobj.verb
    
    # make the filename (final image)
    infix = 'the_regressors_retro'
    fname = '{}.{}'.format(infix, ext)
    if prefix :  
        fname = prefix + '_' + fname
    fname = imdir + '/' + fname

    # make the data file (temporary file)
    ftmp = '__tmp__{}.dat'.format(infix)
    if prefix :
        ftmp = prefix + '_' + ftmp
    ftmp = imdir + '/' + ftmp

    # make ylabels and title; NB: here and below, we focus on slice 0
    idx_sli   = 0  
    all_label = [lab for lab in list(pcobj.data.keys()) \
                 if pcobj.data[lab] != None ]
    nlabel = len(all_label)
    lll    = ', '.join(all_label)
    title  = 'Process ({}) data: '.format(lll)
    title += 'physio regressors, slice {}'.format(idx_sli)

    # build up count of number of regressors
    nreg   = 0
    for hh in range(nlabel):
        label = all_label[hh]
        tsobj = pcobj.data[label]        # simplify coding below
        nreg += tsobj.n_regress_rvt
        nreg += tsobj.n_regress_retro

    if nreg == 0 :
        if verb :
            ab.IP("No phys-based retro regressors to plot")
        return 0

    # put data+labels into simple forms for writing; initialize objs
    data_shape = (nvol, nreg)
    data_arr   = np.zeros(data_shape, dtype=float)
    data_lab   = ['LABEL'] * nreg

    # -------------------- get regressors for [0] slice -------------------

    idx_sli = 0  
    # count number of regressors per slice, as added
    cc = 0 
    for hh in range(nlabel):
        label = all_label[hh]
        tsobj = pcobj.data[label]        # simplify coding below
        # process any/all phys regressors
        for ii in range(tsobj.n_regress_retro):
            keyA = tsobj.regress_retro_keys[ii]
            keyB = tsobj.regress_dict_retro[keyA][idx_sli][0]
            data_lab[cc]   = keyB.split('.')[-1] + '\\n' + keyA
            data_arr[:,cc] = tsobj.regress_dict_retro[keyA][idx_sli][1]
            cc+= 1

    # --------------------- write tmp data file ---------------------

    # open the file and write the header/start
    fff = open(ftmp, 'w')

    # write data
    for ii in range(data_shape[0]):
        for jj in range(data_shape[1]):
            fff.write(" {:6.4f} ".format(data_arr[ii,jj]))
        fff.write('\n')

    # le fin: close and finish
    fff.close()

    # ------------------ make image of phys/retro data -------------------

    par_dict = {
        'ftmp'    : ftmp,
        'fname'   : fname,
        'title'   : title,
        'all_lab' : ' '.join(['\''+lab+'\'' for lab in data_lab])
    }

    cmd = '''
    1dplot.py                                                            \
        -reverse_order                                                   \
        -infiles        {ftmp}                                           \
        -ylabels        {all_lab}                                        \
        -xlabel         "vol index"                                      \
        -title          "{title}"                                        \
        -prefix         "{fname}"
    '''.format(**par_dict)
    com    = ab.shell_com(cmd, capture=1)
    stat   = com.run()

    # --------------- clean up tmp file
    cmd    = '''\\rm {ftmp}'''.format(**par_dict)
    com    = ab.shell_com(cmd, capture=1)
    stat   = com.run()

    msg = "Made plot of {}-based retro regressors:\n{}".format(label, fname)
    ab.IP(msg)

    return 0


# ==========================================================================

if __name__ == "__main__" :

    ab.IP("plot")

    b = np.random.random(2000)
    a = np.arange(len(b))

    d = np.random.random(2000)
    c = np.arange(len(d))/2.

    ret_plobj1 = PcalcPlobj(a,b, label='line1')
    ret_plobj2 = PcalcPlobj(c,d, ls='None', marker='o', label='dots2')

    fff = PcalcFig(max_n_per_line=1000)
    fff.add_plobj(ret_plobj1)
    fff.add_plobj(ret_plobj2)
    fff.make_plot()


    sys.exit(0)

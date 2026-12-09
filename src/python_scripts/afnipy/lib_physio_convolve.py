#!/usr/bin/env python

import copy, sys
import numpy             as np
import matplotlib.pyplot as plt

from afnipy import afni_base as ab
from afnipy import afni_util as au

# ==========================================================================

# time interval ranges for all kernels defined here
all_kernel_trange = {
    'rrf_birn08'  : [0.0, 50.0],
    'crf_chang09' : [0.0, 25.0],
    }
LIST_all_kernel_names = list(all_kernel_trange.keys())
STR_all_kernel_names  = ', '.join(LIST_all_kernel_names)

# ==========================================================================
# simple test time series for convolution and plotting

simple_x1 = np.zeros(200, dtype=float)
simple_x1[5]   = 1.
simple_x1[50]  = -2.
simple_x1[90]  = 1.
simple_x1[100] = 1.
simple_x1[150:160] = 1.
simple_x1[185] = 1.

simple_x2 = np.zeros(400, dtype=float)
simple_x2[10]  = 1.
simple_x2[100] = -2.
simple_x2[180] = 1.
simple_x2[200] = 1.
simple_x2[300:320] = 1.
simple_x2[370] = 1.

# ==========================================================================


def rrf_birn_etal(t):
    """The respiratory response function (RRF) from Birn et al. (2008).
This is an empirical fit found from deconvolving some measured data.
Check out the paper for details.  The input parameter is either a
single time point or an array of time values, and this function will
output the corresponding functional RRF value(s).  The approximate
time scale for this function is 40-50 s.

Parameters
----------
t : float or array of floats
    time value(s)

Returns
-------
y : float or array of floats
    value(s) of RRF, which Rasmus assures us are correct

    """

    # any negative t has a 0 value output
    if isinstance(t, (float, int)) :
        if t <= 0 :
            return 0.0
    elif isinstance(t, (np.ndarray, list)) :
        N = len(t)
        u = np.zeros(N, dtype=float)
        for i in range(N):
            if t[i]>0.0 :
                u[i] = t[i]
        t = copy.deepcopy(u)
    else:
        ab.WP("unexpected dtype for t: {}".format(au.simple_type(t)))
        return -1

    aa = 0.6 * (t**2.1) * np.exp(-t / 1.6)
    bb = 0.0023 * (t**3.54) * np.exp(-t/4.25)
    y  = aa - bb

    return y


def crf_chang_etal(t):
    """The cardiac response function (RRF) from Chang et al. (2009).
This is an empirical fit found from deconvolving some measured data.
Check out the paper for details.  The input parameter is either a
single time point or an array of time values, and this function will
output the corresponding functional CRF value(s).  The approximate
time scale for this function is 30 s (hence, the output trange interval).

NB: To better match with Fig. 6D of Chang et al. (2009), this function
is scaled vertically by a factor of 0.5.  Eq. 5 of Chang et al. (2009)
appears to need this to have a plus/minus range of 1, in line with
that figure (and with other similar response functions).

NB2: this functional form actually has a slightly nonzero value at
t=0, namely f(0) = -0.00035688. However, we enforce that f(0) = 0,
which seems to make more sense. In all likelihood, this is merely an
aesthetic change for consistency (no nonzero output at the instant of
onset), without any practical outcome.

Parameters
----------
t : float or array of floats
    time value(s)

Returns
-------
y : float or array of floats
    value(s) of CRF, which Rasmus assures us are correct

    """

    T_IS_ARR = False

    # any negative t has a 0 value output
    if isinstance(t, (float, int)) :
        if t <= 0 :
            return 0.0
    elif isinstance(t, (np.ndarray, list)) :
        T_IS_ARR = True

        # make sure t is an array of floats...
        t = np.array(t, dtype=float)
        # and replace neg times with zero before evaluating the function
        t[t<0] = 0.0
    else:
        ab.WP("unexpected dtype for t: {}".format(au.simple_type(t)))
        return -1

    # parameter
    sig = 3.0
   
    aa = 0.6 * (t**2.7) * np.exp(-t / 1.6)
    bb = (16.0 / np.sqrt(2*np.pi*sig**2)) * np.exp(-0.5*((t-12.0)/sig)**2)
    y  = aa - bb

    # this is not in the Chang et al. (2009) Eq. 5, but it appears
    # necessary for vertical scaling to be correct and match with
    # Fig. 6D there.
    y/= 2.0

    # ensure no nonzero output for t<=0
    if T_IS_ARR :
        y[t<=0] = 0.0

    return y

# ----------------------------------------------------------------------------

def simple_kernel_image(oimg, kernel='rrf_birn08'):
    """ Simple plotting of a response shape kernel, where fname is the
output file name.  The kernel is any of the following string
labels, corresponding to an available response function of interest (and
this list might grow over time), which can be seen with:
    all_kernel_trange.keys()
    
"""

    if kernel not in LIST_all_kernel_names :
        msg = "kernel '{}' not in list:\n".format(kernel)
        msg+= "{}".format(STR_all_kernel_names)
        ab.EP(msg)

    if kernel == 'rrf_birn08' :
        title = 'RRF (Birn et al., 2008)'
        trange = all_kernel_trange[kernel]
        N = int((trange[1] - trange[0]) * 5 + 1)
        t = np.linspace(trange[0], trange[1], N)
        y = rrf_birn_etal(t)
        ylab = "$\\Delta$ BOLD (%)"
    elif kernel == 'crf_chang09' :
        title = 'CRF (Chang et al., 2009)'
        trange = all_kernel_trange[kernel]
        N = int((trange[1] - trange[0]) * 5 + 1)
        t = np.linspace(trange[0], trange[1], N)
        y = crf_chang_etal(t)
        ylab = "amplitude (no units)" #"$\Delta$ BOLD (%)"

    osize = (5, 3)
    dpi   = 300

    fff = plt.figure( oimg, figsize=osize )

    plt.axhline(y=0, color='0.5')
    plt.plot(t, y, color='tab:red')
    plt.title(title)
    plt.xlabel("t (s)")
    plt.ylabel(ylab)

    plt.xlim([t[0], t[-1]])
    plt.ylim([-1.1, 1.1])

    plt.tight_layout()

    plt.savefig(oimg, dpi=300)

    return 0

def convolve_with_kernel(x, delt=None, kernel=None, pad_value=None,
                         pad_window=20.0):
    """Convolve the array x with the response specified by the kernel
label. See all_kernel_trange.keys() for the list of available kernels.
We also have to know delt, the time step in x.  

In Birn et al. (2008), the RRF was convolved with the RVT time series
that had already been downsampled to the FMRI TR, and we expect users
to follow suit here.

Keep any available pre-scan measurements in x.  During the calculation,
pad before the beginning of x with a constant over the kernel's time
range (about 50 s for the RRF).  By default, use the median of the first
pad_window seconds of x, or all of x if it is shorter.  pad_value can
override this estimate.  The estimation window is independent of the
padding duration.  The causal response requires no ending padding.

Parameters
----------
x : array (of floats)
    values to convolve with RRF
delt : float
    delta time, the sampling interval (in s), likely the TR of FMRI 
    data; this value must be >0
kernel : str
    label of potential response functions, which are listed in
    all_kernel_trange.keys()
pad_value : float or None
    Optional value for the initial padding.  None uses a local median.
pad_window : float
    Initial window duration in seconds for the default padding estimate.
    Samples at times less than pad_window from the beginning of x are 
    included.  Must be finite and >0; ignored when pad_value is provided.

Returns
-------
z : array (of floats)
    result of convolving x with RRF; has the same length as x

    """

    if delt is None :
        ab.EP("Need to provide a delt value")
    elif delt <= 0 :
        ab.EP("Need to provide a delt value >0, not:", delt)

    if kernel not in LIST_all_kernel_names :
        msg = "kernel '{}' not in list:\n".format(kernel)
        msg+= "{}".format(STR_all_kernel_names)
        ab.EP(msg)

    nx = len(x)

    if pad_value is None :
        # use a local window near the start of the data to extrapolate
        if not np.isfinite(pad_window) or pad_window <= 0 :
            ab.EP("Need a finite pad_window value >0, not:", pad_window)

        n_local = min(nx, max(1, int(np.ceil(pad_window / delt))))
        padval = np.median(x[:n_local])
    else:
        padval = float(pad_value)

    # num time points to pad input, based on RRF time scale (plus t=0)
    trange  = all_kernel_trange[kernel]
    tscale  = trange[1] - trange[0]
    n_extra = int(np.ceil( tscale / delt )) + 1

    # Prepend a constant only before x; retain all supplied measurements.
    # The kernel is causal, so ending padding is unnecessary.
    ny = nx + n_extra
    y  = np.ones(ny, dtype=float) * padval
    y[n_extra:] = x

    # make response vector h, for convolving with x
    t = np.arange(0.0, n_extra*delt, delt)
    if kernel == 'rrf_birn08' :
        h = rrf_birn_etal(t)
    elif kernel == 'crf_chang09' :
        h = crf_chang_etal(t)

    # do convolution (again, kernel is positive definite, hence kk range)
    z = np.zeros(ny, dtype=float)
    for nn in range(n_extra, ny):
        for kk in range(n_extra):
            z[nn]+= h[kk] * y[nn-kk]

    # return the part corresponding to original time series length
    return z[n_extra:]


def simple_convolve_with_kernel_image(oimg, x=simple_x1, 
                                      delt=1.0, kernel="crf_chang09"):
    """ Simple plotting of a convolved result, where fname is the
output file name.  The kernel is any of the following string
labels, corresponding to an available response function of interest (and
this list might grow over time), which can be seen with:
    all_kernel_trange.keys()

User can input any time series, or use the simple default one.

This function is useful for testing implemented convolution.
    
"""

    z = convolve_with_kernel(x, delt=delt, kernel=kernel)
    title = "test convolution with kernel: " + kernel

    N = len(x)
    t = np.arange(0, N)*delt

    osize = (10, 3)
    dpi   = 300

    fff = plt.figure( oimg, figsize=osize )

    plt.axhline(y=0, color='0.5')
    plt.stem(t, x, markerfmt='.', label="input")
    plt.plot(t, z, color='tab:red', label="convolved")
    plt.title(title)
    plt.xlabel("t (s)")
    #plt.ylabel(ylab)

    plt.xlim([t[0], t[-1]])
    #plt.ylim([-1.1, 1.1])

    plt.tight_layout()

    plt.savefig(oimg, dpi=300)
    plt.clf()

    return 0

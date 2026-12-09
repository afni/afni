#!/usr/bin/env python

import numpy as np

# ===========================================================================

def merge_intervals(intervals):
    """Sort intervals and merge overlapping, touching or float-adjacent 
bounds.

Parameters
----------
intervals : array-like
    Collection of finite (left, right) time bounds, with left < right.
    An empty collection is allowed.  The input is not modified.

Returns
-------
is_fail : int
    0 for success, nonzero for invalid bounds.
merged : np.ndarray
    Sorted, disjoint bounds with shape (N, 2), or an empty array on failure.

    """
    empty = np.empty((0, 2), dtype=float)
    try:
        bounds = np.asarray(intervals, dtype=float)
    except (TypeError, ValueError):
        return 1, empty
    if not bounds.size:
        return 0, empty
    if (bounds.ndim != 2 or bounds.shape[1] != 2 or
            not np.all(np.isfinite(bounds)) or
            np.any(bounds[:, 1] <= bounds[:, 0])):
        return 1, empty
    merged = []
    for left, right in bounds[np.argsort(bounds[:, 0])]:
        if merged and left <= np.nextafter(merged[-1][1], np.inf):
            merged[-1][1] = max(right, merged[-1][1])
        else:
            merged.append([left, right])
    return 0, np.asarray(merged)


def subtract_intervals(intervals, excluded):
    """Deselect saved intervals from being able to be re-interpolated.
Specifically, return the portions of 'intervals' that are not covered
by 'excluded'.

Parameters
----------
intervals : array-like
    Green (left, right) time bounds to consider for fitting.
excluded : array-like
    Saved bounds whose samples must never be changed or fitted again.

Returns
-------
is_fail : int
    0 for success, nonzero for invalid bounds.
remaining : np.ndarray
    Merged editable bounds, with excluded endpoints removed by one
    floating-point step.  A selection inside saved coverage returns an
    empty array; a selection crossing saved coverage is split around it.

    """
    empty = np.empty((0, 2), dtype=float)
    is_fail, bounds = merge_intervals(intervals)
    if is_fail:
        return 1, empty
    is_fail, saved = merge_intervals(excluded)
    if is_fail:
        return 1, empty
    remaining = []
    for left, right in bounds:
        start = left
        for lo, hi in saved:
            if hi < start:
                continue
            if lo > right:
                break
            if lo > start:
                stop = min(right, np.nextafter(lo, -np.inf))
                if stop > start:
                    remaining.append([start, stop])
            start = max(start, np.nextafter(hi, np.inf))
            if start >= right:
                break
        if start < right:
            remaining.append([start, right])
    return merge_intervals(remaining)


def interval_mask(tvalues, intervals):
    """Select samples within any closed time interval.

Parameters
----------
tvalues : array-like
    Finite 1D sample times, in the same units as intervals.
intervals : array-like
    Zero or more (left, right) bounds accepted by merge_intervals().

Returns
-------
is_fail : int
    0 for success, nonzero for invalid times or bounds.
mask : np.ndarray
    Boolean array matching tvalues; both interval endpoints are included.

    """
    try:
        times = np.asarray(tvalues, dtype=float)
    except (TypeError, ValueError):
        return 1, np.zeros(0, dtype=bool)
    mask = np.zeros(times.shape, dtype=bool)
    is_fail, bounds = merge_intervals(intervals)
    if is_fail or times.ndim != 1 or not np.all(np.isfinite(times)):
        return 1, mask
    for left, right in bounds:
        mask |= (times >= left) & (times <= right)
    return 0, mask


def extend_intervals_to_vertices(tvalues, intervals, vertices, 
                                 saved_intervals=()):
    """Extend each selection to just inside its nearest unmarked 
vertices.

Parameters
----------
tvalues : array-like
    Strictly increasing, finite sample times in seconds.
intervals : array-like
    Green time bounds; overlapping selections are merged first.
vertices : array-like
    Current peak times, and also trough times for respiratory data.
    Vertices inside any green selection cannot serve as anchors.
saved_intervals : array-like
    Immutable fitted coverage.  Extension stops at its boundary and
    cannot cross it or change any of its samples or vertices.

Returns
-------
is_fail : int
    0 for success, nonzero for invalid input arrays or bounds.
extended : np.ndarray
    Merged expanded bounds, clipped to the recording.  An outside vertex
    is excluded by moving its bound one floating-point step inward, so
    its sample and marker remain unchanged.  A missing anchor uses the
    corresponding recording edge instead.  Repeated extension is stable.

    """
    empty = np.empty((0, 2), dtype=float)
    try:
        times = np.asarray(tvalues, dtype=float)
        vertices = np.asarray(vertices, dtype=float)
    except (TypeError, ValueError):
        return 1, empty
    if (times.ndim != 1 or not len(times) or
            not np.all(np.isfinite(times)) or np.any(np.diff(times) <= 0) or
            vertices.ndim != 1 or not np.all(np.isfinite(vertices))):
        return 1, empty
    is_fail, bounds = merge_intervals(intervals)
    if is_fail or not len(bounds):
        return is_fail, bounds
    is_fail, saved = merge_intervals(saved_intervals)
    if is_fail:
        return 1, empty
    is_fail, bounds = subtract_intervals(bounds, saved)
    if is_fail or not len(bounds):
        return is_fail, bounds
    is_fail, marked = merge_intervals(np.vstack((bounds, saved)))
    if is_fail:
        return 1, empty
    is_fail, inside = interval_mask(vertices, marked)
    if is_fail:
        return 1, empty
    anchors = np.unique(vertices[~inside])
    expanded = []
    for left, right in bounds:
        if right < times[0] or left > times[-1]:
            return 1, empty
        before = anchors[anchors < left]
        after = anchors[anchors > right]
        lo = np.nextafter(before[-1], np.inf) if len(before) else times[0]
        hi = np.nextafter(after[0], -np.inf) if len(after) else times[-1]
        lo, hi = max(lo, times[0]), min(hi, times[-1])
        for saved_left, saved_right in saved:
            if saved_right < left:
                lo = max(lo, np.nextafter(saved_right, np.inf))
            elif saved_left > right:
                hi = min(hi, np.nextafter(saved_left, -np.inf))
        if hi <= lo:
            return 1, empty
        expanded.append([lo, hi])
    return subtract_intervals(expanded, saved)


def vertex_bridge_period(vertex_times, interval, excluded_intervals,
                         med_ival, mad_ival, samp_delt):
    """Choose a period fitting an integer number of cycles between like vertices.

Parameters
----------
vertex_times : array-like
    Current peak times, or trough times for a trough-to-trough bridge,
    on the original sampling grid in seconds.
interval : array-like
    New (left, right) interpolation bounds.
excluded_intervals : array-like
    All green bounds, including saved regions.  Neither a reference vertex
    nor any part of a reference interval may lie in them.
med_ival, mad_ival : float
    Global median and nonnegative scaled MAD of intervals between the
    supplied vertex type in seconds.
samp_delt : float
    Positive original sampling interval in seconds.

Returns
-------
is_fail : int
    0 for success, nonzero for invalid inputs or insufficient clean vertices.
bridge : dict
    Selected period and phase anchor, sorted background periods, integer
    cycle count int_rat and anchor separation ival_bridge.  The background
    contains each available side's mean of up to five nearest clean
    intervals, plus median-MAD, median and median+MAD.  Select the ratio
    closest to a positive integer, breaking ties in sorted order, and
    use ival_bridge/int_rat as the period.  With only one available
    side, use its nearest clean interval between two vertices as the
    bridge and anchor the phase at the nearest available vertex.
    left_intervals and right_intervals also supply the nearby reference
    cycles for baseline and amplitude.  left_anchor and right_anchor
    contain the nearest clean vertices, or None for a missing side.
    Empty on failure.
message : str
    Empty on success; description of missing reference data otherwise.

    """
    bad = (1, {}, 'invalid vertex-bridge inputs')
    try:
        vertices = np.asarray(vertex_times, dtype=float)
        left, right = np.asarray(interval, dtype=float)
        median, mad, delt = np.asarray([med_ival, mad_ival, samp_delt], dtype=float)
    except (TypeError, ValueError, OverflowError):
        return bad
    if (vertices.ndim != 1 or not np.all(np.isfinite(vertices)) or
            not np.all(np.isfinite([left, right, median, mad, delt])) or
            right <= left or median <= 0 or mad < 0 or delt <= 0):
        return bad
    vertices = np.unique(vertices)
    is_fail, blocked = merge_intervals(excluded_intervals)
    if is_fail:
        return bad
    is_fail, marked = interval_mask(vertices, blocked)
    if is_fail:
        return bad
    # A pair crossing a different green region is not a reference cycle.
    pairs = np.column_stack((vertices[:-1], vertices[1:]))
    clean = np.ones(len(pairs), dtype=bool)
    for lo, hi in blocked:
        clean &= (pairs[:, 1] < lo) | (pairs[:, 0] > hi)
    pairs = pairs[clean]
    before = pairs[pairs[:, 1] < left][-5:]
    after = pairs[pairs[:, 0] > right][:5]
    if not len(before) and not len(after):
        return 1, {}, 'no clean neighboring same-type vertex intervals'
    left_vertices = vertices[~marked & (vertices < left)]
    right_vertices = vertices[~marked & (vertices > right)]
    if len(left_vertices) and len(right_vertices):
        anchor = left_vertices[-1]
        ival_bridge = right_vertices[0]-anchor
    elif len(left_vertices) and len(before):
        anchor = left_vertices[-1]
        ival_bridge = before[-1, 1]-before[-1, 0]
    elif len(right_vertices) and len(after):
        anchor = right_vertices[0]
        ival_bridge = after[0, 1]-after[0, 0]
    else:
        return 1, {}, 'cannot anchor the interpolation to clean vertices'
    background = [median-mad, median, median+mad]
    for side in (before, after):
        if len(side):
            background.append(np.mean(side[:, 1]-side[:, 0]))
    background = np.sort(np.asarray(background))
    background = background[background > 2*delt]
    if not len(background):
        return 1, {}, 'no resolvable background periods'
    ratios = ival_bridge/background
    integers = np.maximum(1, np.rint(ratios))
    distance = np.abs(ratios-integers)
    distance[ival_bridge/integers <= 2*delt] = np.inf
    best = np.min(distance)
    if not np.isfinite(best):
        return 1, {}, 'vertex bridge is shorter than a resolvable cycle'
    index = np.flatnonzero(np.isclose(distance, best, rtol=0, atol=1.e-12))[0]
    int_rat = int(integers[index])
    return 0, {'period': ival_bridge/int_rat, 'anchor': anchor,
               'background': background, 'int_rat': int_rat,
               'ival_bridge': ival_bridge, 'left_intervals': before,
               'right_intervals': after,
               'left_anchor': left_vertices[-1] if len(left_vertices) else None,
               'right_anchor': right_vertices[0] if len(right_vertices) else None}, ''


def card_cycle_envelopes(tvalues, orig_ts, cycles, center, scale):
    """Fit cardiac upper and lower linear envelopes from clean reference cycles.

Parameters
----------
tvalues, orig_ts : array-like
    Original finite sample times and immutable signal values on that grid.
cycles : list
    Nonempty collection of sample-index arrays for complete clean
    peak-to-peak cycles on one side of a green region.  Cycle endpoints
    are existing peaks.  No samples from green regions may be included.
center, scale : float
    Finite time origin and positive scale for each envelope's linear term.

Returns
-------
is_fail : int
    0 for success, nonzero for unusable cycles or a failed envelope fit.
upper, lower : np.ndarray
    Two coefficients per envelope, evaluated as c0+c1*(t-center)/scale.
    The upper line fits the distinct endpoint peaks; the lower line fits
    each cycle's lowest interior sample at its actual time.  With only
    one lower point, retain the upper slope and pass through that point.
message : str
    Empty on success; description of unusable reference samples otherwise.

    """
    bad = (1, np.zeros(2), np.zeros(2), 'invalid cardiac envelope reference data')
    try:
        times = np.asarray(tvalues, dtype=float)
        original = np.asarray(orig_ts, dtype=float)
        cycles = [np.asarray(cycle, dtype=int) for cycle in cycles]
        center, scale = float(center), float(scale)
    except (TypeError, ValueError):
        return bad
    if (times.ndim != 1 or original.shape != times.shape or not cycles or
            not np.all(np.isfinite(times)) or np.any(np.diff(times) <= 0) or
            not np.all(np.isfinite([center, scale])) or scale <= 0):
        return bad
    peaks, lows = [], []
    for indices in cycles:
        if (indices.ndim != 1 or len(indices) < 3 or np.any(indices < 0) or
                np.any(indices >= len(times)) or np.any(np.diff(indices) <= 0) or
                not np.all(np.isfinite(original[indices]))):
            return bad
        peaks.extend(indices[[0, -1]])
        interior = indices[1:-1]
        lows.append(interior[np.argmin(original[interior])])
    peaks, lows = np.unique(peaks), np.asarray(lows)
    try:
        design = np.column_stack((np.ones(len(peaks)), (times[peaks]-center)/scale))
        upper, _, rank, _ = np.linalg.lstsq(design, original[peaks], rcond=None)
        if rank < 2:
            return bad
        if len(lows) > 1:
            design = np.column_stack((np.ones(len(lows)), (times[lows]-center)/scale))
            lower, _, rank, _ = np.linalg.lstsq(design, original[lows], rcond=None)
            if rank < 2:
                return bad
        else:
            lower = np.array([original[lows[0]]-upper[1]*(times[lows[0]]-center)/scale,
                              upper[1]])
    except np.linalg.LinAlgError:
        return bad
    if not np.all(np.isfinite(np.r_[upper, lower])):
        return bad
    return 0, upper, lower, ''


def interp_baseline_amplitude(tvalues, orig_ts, bridge, center, scale,
                               trough_times=()):
    """Estimate a linear baseline and changing amplitude from clean nearby cycles.

Parameters
----------
tvalues, orig_ts : array-like
    Original sample times and immutable signal values on a regular grid.
bridge : dict
    Same-type reference intervals returned by vertex_bridge_period().
    Use only the nearest two clean intervals on each side for baseline,
    trend and amplitude, or one interval when only one is available.
    For trough anchoring, pass the negated original signal so its troughs
    become reference maxima and pass the original peaks as trough_times.
center, scale : float
    Finite time origin and positive scale for the baseline's linear term.
trough_times : array-like
    Current respiratory trough times.  Each reference cycle uses these
    minima when available; otherwise it uses its lowest detrended sample,
    as for cardiac data.  An empty list selects cardiac envelope fitting.
    No interpolated samples are used.

Returns
-------
is_fail : int
    0 for success, nonzero for missing or unusable reference cycles.
baseline : np.ndarray
    Mean and scaled linear coefficients.  Fit each side's cycle means
    and center its line on the typical detrended peak/trough midlevel.
    A single cycle estimates its side slope from the endpoint peaks.
    Join the side midlevels at the phase anchors.  With only one usable
    side, infer the midlevels from fixed boundary vertices and that
    side's amplitude.  Join two such levels with a line, or keep the
    baseline constant when only one boundary vertex is available.
    Cardiac data use the midpoint of the upper/lower envelopes, with the
    upper envelope tied to the original fixed peak on each available side.
amplitude : np.ndarray
    Mean and scaled linear amplitude coefficients.  On each side, use
    the median detrended half peak-to-trough range.  Join the two side
    estimates with a line between the phase anchors.  With only one
    usable side, keep that amplitude constant.
    Cardiac side amplitudes use half the fitted envelope separation at
    the corresponding fixed peak, rather than a median cycle height.
message : str
    Empty on success; description of unusable reference samples otherwise.

    """
    bad = (1, np.zeros(2), np.zeros(2), 'invalid baseline/amplitude reference data')
    try:
        times = np.asarray(tvalues, dtype=float)
        original = np.asarray(orig_ts, dtype=float)
        troughs = np.asarray(trough_times, dtype=float)
        # Keep level estimates local when the surrounding baseline changes.
        before = bridge['left_intervals'][-2:]
        after = bridge['right_intervals'][:2]
        pairs = np.vstack((before, after))
        center, scale = float(center), float(scale)
    except (KeyError, TypeError, ValueError):
        return bad
    if (times.ndim != 1 or original.shape != times.shape or
            not np.all(np.isfinite(times)) or np.any(np.diff(times) <= 0) or
            troughs.ndim != 1 or not np.all(np.isfinite(troughs)) or
            not np.all(np.isfinite([center, scale])) or scale <= 0 or
            pairs.ndim != 2 or pairs.shape[1] != 2 or
            not np.all(np.isfinite(pairs)) or np.any(pairs[:, 1] <= pairs[:, 0])):
        return bad
    cycles, means, midpoints, sides = [], [], [], []
    for number, (left, right) in enumerate(pairs):
        indices = np.flatnonzero((times >= left) & (times <= right))
        if len(indices) < 3 or not np.all(np.isfinite(original[indices])):
            continue
        cycles.append(indices)
        sides.append(int(number >= len(before)))
        # Half-weight endpoints so a complete cycle does not count its peak twice.
        values = original[indices]
        means.append((np.sum(values)-0.5*(values[0]+values[-1]))/(len(values)-1))
        midpoints.append(0.5*(times[indices[0]]+times[indices[-1]]))
    if not cycles:
        return 1, np.zeros(2), np.zeros(2), 'no finite neighboring cycles for amplitude'
    lines, amplitudes = [None, None], [None, None]
    for side in (0, 1):
        group = np.flatnonzero(np.asarray(sides) == side)
        if not len(group):
            continue
        if not len(troughs):
            is_fail, upper, lower, message = card_cycle_envelopes(
                times, original, [cycles[number] for number in group], center, scale)
            if is_fail:
                return is_fail, np.zeros(2), np.zeros(2), message
            anchor = bridge.get('left_anchor' if side == 0 else 'right_anchor')
            if anchor is None:
                anchor = times[cycles[group[-1]][-1] if side == 0 else cycles[group[0]][0]]
            local = (anchor-center)/scale
            # Match the trustworthy outside peak, then infer the local midlevel.
            upper[0] += np.interp(anchor, times, original)-(upper[0]+upper[1]*local)
            height = 0.5*((upper[0]-lower[0])+(upper[1]-lower[1])*local)
            if height > 0:
                lines[side], amplitudes[side] = 0.5*(upper+lower), float(height)
            continue
        # Separate side fits prevent an amplitude change from imitating drift.
        try:
            if len(group) > 1:
                design = np.column_stack((np.ones(len(group)),
                    (np.asarray(midpoints)[group]-center)/scale))
                line, _, rank, _ = np.linalg.lstsq(design, np.asarray(means)[group], rcond=None)
                if rank < 2:
                    return bad
            else:
                number = group[0]
                first, last = cycles[number][[0, -1]]
                slope = (original[last]-original[first])/(times[last]-times[first])
                line = np.array([means[number]-slope*(midpoints[number]-center), slope*scale])
        except np.linalg.LinAlgError:
            return bad
        heights, offsets = [], []
        for number in group:
            indices = cycles[number]
            values = original[indices] - (line[0]+line[1]*(times[indices]-center)/scale)
            high = 0.5*(values[0]+values[-1])
            # Existing respiratory troughs avoid treating raw ripples as minima.
            lows = np.isin(times[indices], troughs)
            low = np.mean(values[lows]) if np.any(lows) else np.min(values)
            if high > low:
                heights.append(0.5*(high-low))
                offsets.append(0.5*(high+low))
        if heights and np.all(np.isfinite(line)):
            line[0] += np.median(offsets)
            lines[side], amplitudes[side] = line, float(np.median(heights))
    if all(line is None for line in lines):
        return 1, np.zeros(2), np.zeros(2), 'cannot estimate neighboring peak-to-trough height'
    if all(line is not None for line in lines):
        lo, hi = amplitudes
        distance = bridge['ival_bridge']
        fraction = (center-bridge['anchor'])/distance
        amplitude = np.array([lo+(hi-lo)*fraction, (hi-lo)*scale/distance])
        mid_lo = lines[0][0]+lines[0][1]*(bridge['anchor']-center)/scale
        mid_hi = lines[1][0]+lines[1][1]*(bridge['anchor']+distance-center)/scale
        baseline = np.array([mid_lo+(mid_hi-mid_lo)*fraction,
                             (mid_hi-mid_lo)*scale/distance])
    else:
        side = 0 if lines[0] is not None else 1
        amplitude = np.array([amplitudes[side], 0.0])
        # Avoid extrapolating a one-sided slope across an unsupported gap.
        anchors = [bridge[key] for key in ('left_anchor', 'right_anchor')
                   if bridge.get(key) is not None]
        if not anchors:
            return bad
        levels = np.interp(anchors, times, original)-amplitudes[side]
        if not np.all(np.isfinite(levels)):
            return bad
        if len(anchors) == 2 :
            slope = (levels[-1]-levels[0])/(anchors[-1]-anchors[0])
        else:
            slope = 0.0
        baseline = np.array([levels[0]+slope*(center-anchors[0]),
                             slope*scale])
    return 0, baseline, amplitude, ''


def sinusoid_values(tvalues, fit):
    """Evaluate one vertex-anchored sinusoid with a linear baseline and amplitude.

Parameters
----------
tvalues : array-like
    Finite 1D sample times in seconds.
fit : dict
    Model from interp_sinusoid(), with frequency, anchor, center and
    scale, plus two-element baseline and amplitude coefficient arrays.
    anchor_type is 1 for peak anchors (the default), or -1 for trough
    anchors.  Each line uses u = (t-center)/scale.  With s = anchor_type
    and phase w*(t-anchor), the model is baseline(u) + s*amplitude(u)*
    cos(phase) - C*sin(phase), where C = (baseline_slope+s*amplitude_slope)/w.
    This quadrature term keeps maxima or minima at their anchor phase
    despite baseline and amplitude drift.

Returns
-------
is_fail : int
    0 for success, nonzero for invalid inputs.
values : np.ndarray
    Model values at the requested original sample times, or empty on failure.

    """
    empty = np.zeros(0)
    try:
        times = np.asarray(tvalues, dtype=float)
        frequency, anchor, center, scale = (float(fit[key]) for key in
                                            ('frequency', 'anchor', 'center', 'scale'))
        baseline = np.asarray(fit['baseline'], dtype=float)
        amplitude = np.asarray(fit['amplitude'], dtype=float)
        anchor_type = float(fit.get('anchor_type', 1))
    except (KeyError, TypeError, ValueError):
        return 1, empty
    if (times.ndim != 1 or not np.all(np.isfinite(times)) or
            baseline.shape != (2,) or amplitude.shape != (2,) or
            not np.all(np.isfinite(baseline)) or not np.all(np.isfinite(amplitude)) or
            not np.all(np.isfinite([frequency, anchor, center, scale])) or
            frequency <= 0 or scale <= 0 or anchor_type not in (-1, 1)):
        return 1, empty
    local = (times-center)/scale
    omega = 2*np.pi*frequency
    phase = omega*(times-anchor)
    correction = (baseline[1]+anchor_type*amplitude[1])/(scale*omega)
    values = (baseline[0]+baseline[1]*local +
              anchor_type*(amplitude[0]+amplitude[1]*local)*np.cos(phase) -
              correction*np.sin(phase))
    return 0, values


def interp_sinusoid(tvalues, orig_ts, current_ts, intervals,
                     med_ival, mad_ival, exclude_intervals=(),
                     core_intervals=None, smooth_flanks=True, vertex_times=(),
                     peak_times=(), trough_times=()):
    """Fill each new region with a locally scaled, vertex-anchored sinusoid.

Use trough anchors when the nearest fixed vertices on both sides are
troughs; otherwise use peak anchors.  Choose an integer number of cycles
between those anchors with vertex_bridge_period(), using the selected
type's global median/MAD and up to five clean intervals on each side.
Use the nearest two clean intervals per side for baseline, trend and
amplitudes, or one interval when only one is available.
The original gap is never used for fitting, amplitude estimation or blending.

Parameters
----------
tvalues : array-like
    Strictly increasing, regularly spaced original sample times in seconds.
orig_ts, current_ts : array-like
    Immutable original fit data and the current signal on that grid.
intervals : array-like
    Expanded new fit bounds.  Overlaps are merged before fitting.
med_ival, mad_ival : float
    Global median and nonnegative scaled MAD of peak intervals in seconds.
    Trough-to-trough fills calculate the analogous global trough statistics,
    with the same 1.4826 MAD scale used by calc_interval_stats_medmad().
exclude_intervals : array-like
    Saved bounds excluded from fit data and replacement targets.
core_intervals : array-like or None
    Originally drawn regions.  If supplied, only the added border strips
    are blended with the existing curve; the cores retain the pure model.
smooth_flanks : bool
    Smooth noisy added border references before the weighted blend.
vertex_times : array-like
    Existing outside extrema used as fixed, zero-slope join anchors.
peak_times, trough_times : array-like
    Current peak times and respiratory trough times on the original grid.
    The nearest unmarked vertex on each side determines whether to use
    trough-to-trough anchoring.  Both types provide local amplitude
    references; cardiac data need only peaks.

Returns
-------
is_fail : int
    0 for success, nonzero if any region cannot be fitted.
updated_ts : np.ndarray
    Full proposed signal, unchanged outside new bounds and inside saved
    regions.  On failure, return an unchanged copy of current_ts.
fits : list
    One dictionary per fitted region, containing bounds, frequency,
    center, scale, baseline and amplitude, plus the period-selection
    information from vertex_bridge_period().  anchor_type is 1 for peak
    anchors or -1 for trough anchors.  Amplitude changes linearly between
    side estimates.  sinusoid_values() keeps the corresponding maxima
    or minima at their anchors despite baseline and amplitude drift.
message : str
    Empty on success; the failed fit check otherwise.

    """
    try:
        times = np.asarray(tvalues, dtype=float)
        original = np.asarray(orig_ts, dtype=float)
        current = np.asarray(current_ts, dtype=float)
    except (TypeError, ValueError):
        return 1, np.zeros(0), [], 'invalid signal arrays'
    bad = (1, current.copy(), [], 'invalid original sampling grid')
    if (times.ndim != 1 or len(times) < 3 or original.shape != times.shape or
            current.shape != times.shape or not np.all(np.isfinite(times))):
        return bad
    spacing = np.diff(times)
    delt = np.median(spacing)
    if delt <= 0 or not np.allclose(spacing, delt, rtol=1.e-5, atol=1.e-10):
        return bad
    is_fail, bounds = subtract_intervals(intervals, exclude_intervals)
    if is_fail:
        return 1, current.copy(), [], 'invalid new or saved region bounds'
    if not len(bounds):
        return 0, current.copy(), [], ''
    is_fail, blocked = merge_intervals(list(bounds)+list(exclude_intervals))
    if is_fail:
        return bad
    try:
        peaks = np.asarray(peak_times, dtype=float)
        troughs = np.asarray(trough_times, dtype=float)
    except (TypeError, ValueError):
        return 1, current.copy(), [], 'invalid vertex times'
    if any(arr.ndim != 1 or not np.all(np.isfinite(arr)) for arr in (peaks, troughs)):
        return 1, current.copy(), [], 'invalid vertex times'
    fixed = np.r_[peaks, troughs]
    kinds = np.r_[np.ones(len(peaks), dtype=int), -np.ones(len(troughs), dtype=int)]
    is_fail, marked = interval_mask(fixed, blocked)
    if is_fail:
        return bad
    order = np.argsort(fixed[~marked])
    fixed, kinds = fixed[~marked][order], kinds[~marked][order]
    updated, fits = current.copy(), []
    for left, right in bounds:
        target = (times >= left) & (times <= right)
        if not np.any(target):
            continue
        width, center = right-left, 0.5*(left+right)
        before, after = kinds[fixed < left], kinds[fixed > right]
        anchor_type = (-1 if len(before) and len(after) and
                       before[-1] == after[0] == -1 else 1)
        references, opposites = peaks, troughs
        median, mad = med_ival, mad_ival
        if anchor_type == -1:
            references, opposites = troughs, peaks
            intervals_trough = np.diff(np.sort(troughs))
            median = float(np.median(intervals_trough))
            mad = float(1.4826*np.median(np.abs(intervals_trough-median)))
        is_fail, bridge, message = vertex_bridge_period(
            references, [left, right], blocked, median, mad, delt)
        if is_fail:
            return 1, current.copy(), [], message
        is_fail, baseline, amplitude, message = interp_baseline_amplitude(
            times, original if anchor_type == 1 else -original,
            bridge, center, width, trough_times=opposites)
        if is_fail:
            return 1, current.copy(), [], message
        freq = 1.0/bridge['period']
        fit = dict(bridge, bounds=np.array([left, right]), frequency=freq,
                   center=center, scale=width, baseline=anchor_type*baseline,
                   amplitude=amplitude, anchor_type=anchor_type)
        is_fail, values = sinusoid_values(times[target], fit)
        if is_fail:
            return bad
        if not np.all(np.isfinite(values)):
            return 1, current.copy(), [], 'nonfinite sinusoid prediction'
        updated[target] = values
        fits.append(fit)
    if core_intervals is not None:
        is_fail, updated = blend_interp_flanks(
            times, current, updated, bounds, core_intervals,
            med_ival=med_ival if smooth_flanks else None, vertex_times=vertex_times)
        if is_fail:
            return 1, current.copy(), [], 'failed to blend border strips'
    return 0, updated, fits, ''


def sinusoid_extrema(tvalues, fits, intervals, do_troughs=True,
                     values=None, core_intervals=None):
    """Locate model extrema by phase and derivative within green regions.

Anchored vertices are exactly at anchor + k*period.  Multiply the curve
by anchor_type so these vertices are maxima.  Its derivative factors
as 2*sin(phase/2) * (B'*sin(phase/2) - w*A(t)*cos(phase/2)), where B'
is the oriented baseline slope.  Each cycle has one opposite vertex,
with phase 2*atan2(w*A, B') for constant amplitude; otherwise solve that
same analytic factor within the known cycle.  No sampled-waveform
extrema finder or spacing/amplitude rejection threshold is used.

Parameters
----------
tvalues : array-like
    Strictly increasing finite original sample times, in seconds.
fits : list
    Fit dictionaries returned by interp_sinusoid().
intervals : array-like
    Unsaved green bounds where vertices may be added, including the added
    blend strips so boundary cycles stay complete for both signal types.
do_troughs : bool
    Return minima as well for resp data; False returns peaks only for card.
values : array-like or None
    Interpolated/blended signal on the same grid.  When supplied with
    core_intervals, move each modeled extremum in an added strip to the
    corresponding extremum of the blended curve within a quarter period.
    There is still at most one candidate per modeled extremum.
core_intervals : array-like or None
    Originally drawn untrustworthy gaps.  Their extrema keep the analytic
    model locations.  Only candidates in the added strips are adjusted;
    None treats all intervals as pure model regions.

Returns
-------
is_fail : int
    0 for success, nonzero for invalid times, model parameters or core bounds.
peaks, troughs : np.ndarray
    Sorted original-grid sample indices.  Each model root is mapped to
    the better of its two neighboring samples for the corresponding
    maximum/minimum.  Added-strip candidates use the blended extremum
    only if it is a local turning point.  Vertices outside intervals
    are excluded, including the fixed neighboring boundary vertices.
    Maxima/minima that cannot be distinguished on the sample grid are omitted.
message : str
    Empty on success; description of invalid fit parameters otherwise.

    """
    empty = np.zeros(0, dtype=int)
    bad = (1, empty, empty, 'invalid analytic-extremum inputs')
    try:
        times = np.asarray(tvalues, dtype=float)
    except (TypeError, ValueError):
        return bad
    is_fail, regions = merge_intervals(intervals)
    if is_fail:
        return bad
    is_fail, allowed = interval_mask(times, regions)
    if is_fail or np.any(np.diff(times) <= 0) or not isinstance(fits, (list, tuple)):
        return bad
    is_fail, cores = merge_intervals(regions if core_intervals is None else core_intervals)
    if is_fail:
        return bad
    blended = None
    if values is not None:
        try:
            blended = np.asarray(values, dtype=float)
        except (TypeError, ValueError):
            return bad
        if blended.shape != times.shape or not np.all(np.isfinite(blended[allowed])):
            return bad
    if not len(times):
        return 0, empty, empty, ''
    peaks, troughs = [], []
    for fit in fits:
        try:
            left, right = np.asarray(fit['bounds'], dtype=float)
            freq, anchor, center, scale = (float(fit[key]) for key in
                                            ('frequency', 'anchor', 'center', 'scale'))
            baseline = np.asarray(fit['baseline'], dtype=float)
            amplitude = np.asarray(fit['amplitude'], dtype=float)
        except (KeyError, TypeError, ValueError):
            return bad
        is_fail, _ = sinusoid_values([], fit)
        if (is_fail or not np.all(np.isfinite([left, right])) or right <= left):
            return bad
        anchor_type = int(float(fit.get('anchor_type', 1)))
        omega = 2*np.pi*freq
        period, slope = 1.0/freq, anchor_type*baseline[1]/scale
        first = int(np.floor((left-anchor)/period))
        last = int(np.floor((right-anchor)/period))
        starts = anchor+np.arange(first, last+1)*period
        starts = starts[starts <= right]
        if np.any(amplitude[0]+amplitude[1]*(np.r_[starts, starts+period]-center)/scale <= 0):
            return 1, empty, empty, 'nonpositive amplitude in a modeled cycle'
        if do_troughs or anchor_type == -1:
            if amplitude[1] == 0 or slope == 0:
                opposite_roots = starts+2*np.arctan2(omega*amplitude[0], slope)/omega
            else:
                # Solve the opposite vertex's derivative, one root per cycle.
                lo, hi = np.zeros(len(starts)), np.full(len(starts), 2*np.pi)
                for iteration in range(40):
                    angle = 0.5*(lo+hi)
                    amp = amplitude[0]+amplitude[1]*(starts+angle/omega-center)/scale
                    factor = slope*np.sin(0.5*angle)-omega*amp*np.cos(0.5*angle)
                    lo = np.where(factor < 0, angle, lo)
                    hi = np.where(factor >= 0, angle, hi)
                opposite_roots = starts+0.5*(lo+hi)/omega
        else:
            opposite_roots = np.zeros(0)
        for kind, roots in ((anchor_type, starts), (-anchor_type, opposite_roots)):
            if kind < 0 and not do_troughs:
                continue
            for root in roots:
                if (root < left or root > right or root < times[0] or root > times[-1] or
                        not any(lo <= root <= hi for lo, hi in regions)):
                    continue
                index = np.searchsorted(times, root)
                neighbors = np.array([index-1, index])
                neighbors = neighbors[(neighbors >= 0) & (neighbors < len(times))]
                is_fail, model_values = sinusoid_values(times[neighbors], fit)
                if is_fail:
                    return bad
                index = neighbors[np.argmax(kind*model_values)]
                if blended is not None and not any(lo <= root <= hi for lo, hi in cores):
                    # Blending can shift a turning point within its modeled half-cycle.
                    neighbors = np.flatnonzero(allowed & (times >= left) & (times <= right) &
                                              (np.abs(times-root) <= 0.25*period))
                    if not len(neighbors):
                        continue
                    index = neighbors[np.argmax(kind*blended[neighbors])]
                    if (index == 0 or index == len(times)-1 or
                            not np.all(np.isfinite(blended[index-1:index+2])) or
                            kind*blended[index] <= kind*blended[index-1] or
                            kind*blended[index] < kind*blended[index+1]):
                        continue
                if allowed[index] and left <= times[index] <= right:
                    if kind > 0:
                        peaks.append(index)
                    else:
                        troughs.append(index)
    peaks, troughs = np.unique(peaks).astype(int), np.unique(troughs).astype(int)
    unresolved = np.intersect1d(peaks, troughs)
    return 0, np.setdiff1d(peaks, unresolved), np.setdiff1d(troughs, unresolved), ''


def smooth_interp_flanks(tvalues, current_ts, intervals, core_intervals, med_ival,
                       vertex_times=()):
    """Remove small rapid reversals from added cardiac or respiratory join strips.

Parameters
----------
tvalues : array-like
    Strictly increasing finite sample times on the full recording grid.
current_ts : array-like
    Signal before this interpolation update, including immutable saved data.
intervals, core_intervals : array-like
    Expanded new fit bounds and the originally selected untrustworthy gaps.
med_ival : float
    Positive median peak-to-peak interval in seconds, for card or resp data.
vertex_times : array-like
    Existing peak/trough times.  Their fixed join anchors use zero slope;
    other anchors use a slope estimated from neighboring reliable samples.

Returns
-------
is_fail : int
    0 for success, nonzero for invalid inputs or a failed local fit.
reference : np.ndarray
    Copy of current_ts with noisy added join strips replaced by smooth
    cubic references.  Each cubic preserves the outside anchor value and
    its zero or locally estimated slope.  Selected
    gap samples are never used.  Clean strips, strips with fewer than four
    samples, and strips longer than one period are left unchanged.  This
    reference is used only for blending inside new, unsaved fit bounds.

    """
    try:
        times = np.asarray(tvalues, dtype=float)
        current = np.asarray(current_ts, dtype=float)
        period = float(med_ival)
        vertices = np.asarray(vertex_times, dtype=float)
    except (TypeError, ValueError):
        return 1, np.zeros(0)
    if (times.ndim != 1 or not len(times) or current.shape != times.shape or
            not np.all(np.isfinite(times)) or np.any(np.diff(times) <= 0) or
            not np.isfinite(period) or period <= 0 or vertices.ndim != 1 or
            not np.all(np.isfinite(vertices))):
        return 1, current.copy()
    is_fail, bounds = merge_intervals(intervals)
    if is_fail:
        return 1, current.copy()
    is_fail, cores = merge_intervals(core_intervals)
    if is_fail:
        return 1, current.copy()
    is_fail, bad = interval_mask(times, cores)
    if is_fail:
        return 1, current.copy()
    good = np.isfinite(current) & ~bad
    reference = current.copy()
    for left, right in bounds:
        inside = cores[(cores[:, 1] >= left) & (cores[:, 0] <= right)]
        if not len(inside):
            return 1, current.copy()
        first, last = max(left, inside[0, 0]), min(right, inside[-1, 1])
        anchors = [(max(0, np.searchsorted(times, left)-1), first, 1),
                   (min(len(times)-1, np.searchsorted(times, right, side='right')),
                    last, -1)]
        for anchor, inner, direction in anchors:
            width = direction*(inner-times[anchor])
            if width <= 0 or width > period or not good[anchor]:
                continue
            distance = direction*(times-times[anchor])
            strip = (distance > 0) & (distance < width)
            strip &= (times >= left) & (times <= right) & good
            indices = np.flatnonzero(strip)
            if len(indices) < 4:
                continue
            local = np.sort(np.r_[anchor, indices])
            changes = np.diff(current[local])
            epsilon = 100*np.finfo(float).eps*max(1.0, np.max(np.abs(current[local])))
            changes = changes[np.abs(changes) > epsilon]
            if np.count_nonzero(changes[1:]*changes[:-1] < 0) <= 2:
                continue
            # Estimate a macroscopic slope, rather than a noisy one-sample slope.
            context = good & (direction*(times-times[anchor]) <= 0)
            context &= np.abs(times-times[anchor]) <= 0.1*period
            slope = 0.0
            try:
                if (not np.any(vertices == times[anchor]) and
                        np.count_nonzero(context) >= 3):
                    v = (times[context]-times[anchor])/(0.1*period)
                    design = np.column_stack((np.ones(len(v)), v, v*v))
                    coef, _, _, _ = np.linalg.lstsq(design, current[context], rcond=None)
                    slope = coef[1]/(0.1*period)
                u = distance[indices]/width
                base = current[anchor] + slope*(times[indices]-times[anchor])
                design = np.column_stack((u*u, u*u*u))
                coef, _, rank, _ = np.linalg.lstsq(design, current[indices]-base,
                                                  rcond=1.e-8)
            except np.linalg.LinAlgError:
                return 1, current.copy()
            if rank < 2:
                return 1, current.copy()
            reference[indices] = base + design.dot(coef)
    return 0, reference


def blend_interp_flanks(tvalues, current_ts, interp_ts, intervals, core_intervals,
                        med_ival=None, vertex_times=()):
    """Blend predictions into trustworthy strips added around selected gaps.

Parameters
----------
tvalues : array-like
    Finite sample times on the original full-resolution grid.
current_ts, interp_ts : array-like
    Signal before this update and proposed interpolated signal.
intervals : array-like
    New expanded fit bounds, already excluding saved coverage.
core_intervals : array-like
    Original unsaved selections, whose samples are entirely untrustworthy.
med_ival : float or None
    Median peak interval, when local smoothing of noisy join strips is
    requested.  None retains the original reference samples unchanged.
vertex_times : array-like
    Fixed peak/trough times, used for zero-slope join anchors.

Returns
-------
is_fail : int
    0 for success, nonzero for incompatible arrays or bounds.
blended : np.ndarray
    Full signal, unchanged outside intervals.  Fit weight is one inside
    selected gaps and falls smoothly to zero at each expanded boundary.
    Original reference values, optionally smoothed locally, are used only
    in added flanks, never in selected gaps.
    The excluded outside vertex and its nearby curve remain unchanged or
    mostly original.  Nonfinite flank values use the fit without blending.

    """
    try:
        times = np.asarray(tvalues, dtype=float)
        current = np.asarray(current_ts, dtype=float)
        fitted = np.asarray(interp_ts, dtype=float)
    except (TypeError, ValueError):
        return 1, np.zeros(0)
    is_fail, bounds = merge_intervals(intervals)
    if is_fail or current.shape != times.shape or fitted.shape != times.shape:
        return 1, current.copy()
    is_fail, cores = merge_intervals(core_intervals)
    if is_fail:
        return 1, current.copy()
    is_fail, marked = interval_mask(times, bounds)
    if is_fail:
        return 1, current.copy()
    reference = current
    if med_ival is not None:
        is_fail, reference = smooth_interp_flanks(times, current, bounds, cores,
                                               med_ival, vertex_times=vertex_times)
        if is_fail:
            return 1, current.copy()
    weights = np.zeros(times.shape)
    for left, right in bounds:
        target = (times >= left) & (times <= right)
        have_core = False
        for core_left, core_right in cores:
            if core_right < left or core_left > right:
                continue
            have_core = True
            core_left, core_right = max(core_left, left), min(core_right, right)
            rising = (np.clip((times-left)/(core_left-left), 0, 1)
                      if core_left > left else np.ones(times.shape))
            falling = (np.clip((right-times)/(right-core_right), 0, 1)
                       if core_right < right else np.ones(times.shape))
            weight = np.minimum(rising, falling)
            weight = weight*weight*(3-2*weight)
            weights[target] = np.maximum(weights[target], weight[target])
        if not have_core:
            return 1, current.copy()
    blended = current.copy()
    blended[marked] = fitted[marked]
    mix = marked & (weights < 1) & np.isfinite(reference)
    blended[mix] = weights[mix]*fitted[mix] + (1-weights[mix])*reference[mix]
    return 0, blended


def find_interp_extrema(tvalues, values, intervals, do_troughs=True):
    """Find waveform maxima/minima within the interpolated regions.

Parameters
----------
tvalues : array-like
    Strictly increasing finite sample times in seconds.
values : array-like
    Interpolated/blended signal on the same sampling grid.
intervals : array-like
    Green (left, right) time bounds whose extrema are requested.
do_troughs : bool
    Also return minima for respiratory data; False for cardiac data.

Returns
-------
is_fail : int
    0 for success, nonzero for invalid arrays, bounds or nonfinite samples
    within the requested regions.
peaks, troughs : np.ndarray
    Sorted sample indices where the slope changes from positive to
    negative or negative to positive, respectively.  Flat extrema use
    their midpoint.  Only indices inside the green regions are returned;
    cardiac trough output is empty.  No period or amplitude gate is used.

    """
    empty = np.zeros(0, dtype=int)
    try:
        times = np.asarray(tvalues, dtype=float)
        values = np.asarray(values, dtype=float)
    except (TypeError, ValueError):
        return 1, empty, empty
    is_fail, marked = interval_mask(times, intervals)
    if (is_fail or values.shape != times.shape or
            np.any(np.diff(times) <= 0) or
            not np.all(np.isfinite(values[marked]))):
        return 1, empty, empty
    slopes = np.diff(values)
    nonzero = np.flatnonzero(np.isfinite(slopes) & (slopes != 0))
    peaks, troughs = [], []
    for first, last in zip(nonzero[:-1], nonzero[1:]):
        if not np.all(np.isfinite(slopes[first:last+1])):
            continue
        index = (first+1+last)//2
        if not marked[index]:
            continue
        if slopes[first] > 0 and slopes[last] < 0:
            peaks.append(index)
        elif do_troughs and slopes[first] < 0 and slopes[last] > 0:
            troughs.append(index)
    return 0, np.asarray(peaks, dtype=int), np.asarray(troughs, dtype=int)


def alternate_interp_extrema(tvalues, values, intervals, peaks, troughs,
                              peak_times, trough_times):
    """Keep interpolated respiratory extrema that alternate with fixed neighbors.

Parameters
----------
tvalues : array-like
    Strictly increasing finite sample times in seconds.
values : array-like
    Current fitted signal on the same sampling grid.
intervals : array-like
    Green time bounds whose markers will be replaced.
peaks, troughs : array-like
    Candidate maximum/minimum sample indices inside green regions.
peak_times, trough_times : array-like
    Existing marker times.  Only markers outside all green regions are
    fixed; the nearest fixed marker on each side constrains alternation.

Returns
-------
is_fail : int
    0 for success, nonzero if valid alternation cannot be established.
new_peaks, new_troughs : np.ndarray
    Retained candidate indices.  Consecutive candidates of the same type
    keep the larger maximum or smaller minimum.  Boundary candidates
    matching the adjacent fixed type are omitted.  No outside vertex is
    moved or removed, and no new vertex location is invented.
message : str
    Empty on success; describes incompatible boundary types on failure.

    """
    empty = np.zeros(0, dtype=int)
    bad = (1, empty, empty, 'invalid respiratory extrema arrays')
    try:
        times = np.asarray(tvalues, dtype=float)
        values = np.asarray(values, dtype=float)
        peaks = np.asarray(peaks, dtype=int)
        troughs = np.asarray(troughs, dtype=int)
        peak_times = np.asarray(peak_times, dtype=float)
        trough_times = np.asarray(trough_times, dtype=float)
    except (TypeError, ValueError, OverflowError):
        return bad
    if (times.ndim != 1 or values.shape != times.shape or
            not np.all(np.isfinite(times)) or np.any(np.diff(times) <= 0) or
            any(arr.ndim != 1 for arr in (peaks, troughs, peak_times, trough_times)) or
            not np.all(np.isfinite(peak_times)) or
            not np.all(np.isfinite(trough_times))):
        return bad
    for indices in (peaks, troughs):
        if (np.any(indices < 0) or np.any(indices >= len(times)) or
                not np.all(np.isfinite(values[indices]))):
            return bad
    is_fail, bounds = merge_intervals(intervals)
    if is_fail:
        return bad
    is_fail, inside_p = interval_mask(peak_times, bounds)
    if is_fail:
        return bad
    is_fail, inside_t = interval_mask(trough_times, bounds)
    if is_fail:
        return bad
    fixed_times = np.concatenate((peak_times[~inside_p], trough_times[~inside_t]))
    fixed_types = np.concatenate((np.ones(np.count_nonzero(~inside_p), dtype=int),
                                  -np.ones(np.count_nonzero(~inside_t), dtype=int)))
    order = np.argsort(fixed_times)
    fixed_times, fixed_types = fixed_times[order], fixed_types[order]
    kept_p, kept_t = [], []
    for left, right in bounds:
        before = np.flatnonzero(fixed_times < left)
        after = np.flatnonzero(fixed_times > right)
        left_type = fixed_types[before[-1]] if len(before) else None
        right_type = fixed_types[after[0]] if len(after) else None
        for neighbor in (before[-1:], after[:1]):
            if len(neighbor):
                same_time = fixed_types[fixed_times == fixed_times[neighbor[0]]]
                if len(np.unique(same_time)) > 1:
                    return 1, empty, empty, 'tied fixed respiratory boundary vertices'
        candidates = [(int(idx), 1) for idx in peaks
                      if left <= times[idx] <= right]
        candidates += [(int(idx), -1) for idx in troughs
                       if left <= times[idx] <= right]
        candidates.sort()
        selected = []
        for index, kind in candidates:
            if selected and index == selected[-1][0]:
                return 1, empty, empty, 'tied interpolated respiratory extrema'
            if selected and kind == selected[-1][1]:
                if kind*values[index] > kind*values[selected[-1][0]]:
                    selected[-1] = (index, kind)
            else:
                selected.append((index, kind))
        if selected and selected[0][1] == left_type:
            selected.pop(0)
        if selected and selected[-1][1] == right_type:
            selected.pop()
        if not selected and left_type is not None and left_type == right_type:
            msg = 'no alternating extrema can connect the fixed boundary vertices'
            return 1, empty, empty, msg
        kept_p.extend(index for index, kind in selected if kind == 1)
        kept_t.extend(index for index, kind in selected if kind == -1)
    kept_p, kept_t = np.asarray(kept_p, dtype=int), np.asarray(kept_t, dtype=int)
    # Also check connections between regions; unrelated fixed pairs stay intact.
    all_times = np.concatenate((fixed_times, times[kept_p], times[kept_t]))
    all_types = np.concatenate((fixed_types, np.ones(len(kept_p), dtype=int),
                                -np.ones(len(kept_t), dtype=int)))
    added = np.arange(len(all_times)) >= len(fixed_times)
    order = np.argsort(all_times)
    all_times, all_types, added = all_times[order], all_types[order], added[order]
    conflict = ((all_types[1:] == all_types[:-1]) |
                (all_times[1:] == all_times[:-1])) & (added[1:] | added[:-1])
    if np.any(conflict):
        msg = 'interpolated respiratory extrema would not alternate'
        return 1, empty, empty, msg
    return 0, kept_p, kept_t, ''


def interp_review_stats(tvalues, intervals, peaks, troughs, duration_vol):
    """Summarize saved interpolation regions for the review log.

Parameters
----------
tvalues : array-like
    Finite sample times in seconds.
intervals : array-like
    Successfully interpolated, saved time bounds, excluding pending boxes.
peaks, troughs : array-like
    Final peak/trough sample indices.  Use an empty trough list for card.
duration_vol : float
    Dataset duration in seconds; its time span starts at zero.

Returns
-------
is_fail : int
    0 for success, nonzero for invalid arrays or dataset duration.
region_num : int
    Number of disjoint saved regions across the full recording.
region_time : float
    Total region duration within [0, duration_vol], in seconds.  Overlaps
    are counted once, and pre-scan/post-scan time is excluded.
peak_num, trough_num : int
    Numbers of final vertices within saved regions across the recording.

    """
    bad = (1, 0, 0.0, 0, 0)
    try:
        times = np.asarray(tvalues, dtype=float)
        peaks = np.asarray(peaks, dtype=int)
        troughs = np.asarray(troughs, dtype=int)
        duration = float(duration_vol)
    except (TypeError, ValueError, OverflowError):
        return bad
    if (not np.isfinite(duration) or duration < 0 or
            peaks.ndim != 1 or troughs.ndim != 1):
        return bad
    is_fail, bounds = merge_intervals(intervals)
    if is_fail:
        return bad
    is_fail, marked = interval_mask(times, bounds)
    if is_fail:
        return bad
    for indices in (peaks, troughs):
        if np.any(indices < 0) or np.any(indices >= len(times)):
            return bad
    region_time = sum(max(0.0, min(right, duration)-max(left, 0.0))
                      for left, right in bounds)
    peak_num = np.count_nonzero(marked[np.unique(peaks)])
    trough_num = np.count_nonzero(marked[np.unique(troughs)])
    return 0, len(bounds), float(region_time), int(peak_num), int(trough_num)



#!/usr/bin/env python

# Implementation of adding, subtracting and moving points in
# Matplotlib by leveraging polygon functionality, based on this
# original Python demo:
# https://matplotlib.org/stable/gallery/event_handling/poly_editor.html
# 
# We have added in a constraining line for our particular use case, as
# well as consideration of having multiple populations of vertices
# (peaks and troughs).
#
# 

import sys, copy 
import numpy              as     np
from   matplotlib.artist  import Artist
from   matplotlib.lines   import Line2D
from   matplotlib.patches import Polygon
import matplotlib.pyplot  as     plt

from   afnipy import lib_physio_defs as DEF 

# -------------------------------------------------------------------------

# make plot styles, which are similar
dict_plotP = {
    'marker'   : 7, 
    'mfc'      : 'k', 
    'mec'      : 'k', 
    'ms'       : 8,
    'alpha'    : 0.5,
    'lw'       : 0,
    'animated' : True,
    }
dict_plotT = copy.deepcopy(dict_plotP)
dict_plotT['marker'] = 6

# --------------------------------------------------------------------------

def compile_inter_xcoor(all_inter, label):
    """Take a list of PolygonInteractor objects, all_inter, and get a list
of peak or trough (as chosen with label) indices.  Recall that in
lib_physio_plot.py we added in a far off point in the [0]th slot to
anchor the polygon and be non-selectable: that should be the
alpha+omega and non-selectable, and we have to remove each here.

Parameters
----------
all_inter : list
    a list of PolygonInteractor objects from interactive peak/trough 
    checking
label : str
    can be 'p' or 't', to select peak or trough obj, respectively

Returns
-------
all_x : list
    sorted list of floats, where each int should represent the peak/trough 
    xcoor

    """
    
    ninter = len(all_inter)
    all_x  = []

    for ii in range(ninter):
        inter = all_inter[ii]
        # get xcoord of each pair, *except* the first and last
        # (because of earlier polygonization)
        if inter.poly[label] != None :
            all_x.extend( list(inter.poly[label].get_xy()[1:-1,0]) )
        
    all_x.sort()
    return all_x


# --------------------------------------------------------------------------

TEXT_interact_term_desc =  '''
++ User-interaction for peak/trough vertex updates is ON.
   {tikm}

'''.format(tikm=DEF.TEXT_interact_key_mouse)

class PolygonInteractor:
    """A polygon editor.  Here, the vertices of the polygons being edited
are just made up of 1D arrays of peak and trough locations.

Key+mouse bindings being used:

  '5' : interpolate green regions, refresh vertices, refresh ival bands

  '4' : delete the vertex (peak or trough) nearest to mouse point

  '3' : add a peak vertex

  '2' : add a trough vertex

  '1' : toggle vertex visibility+editability on and off

  Left-click : select closest vertex, which can then be dragged along
        the reference line.

  Shift+left-click and drag : mark a green interval in this panel

  Ctrl+z : undo the last unsaved green interval in this panel

NB: when deleting a vertex, the mouse must be hovering close to the
desired location (within eps_del).  Similarly, when adding a vertex,
the mouse must be close to the reference line (within eps_ref).  When
moving a vertex, the vertex follows the dragged mousepoint as long as
it is close to the reference line (within 2*eps_ref).

Any vertices that have been moved will be constrained to be on a
refline point.  In theory, at the beginning, vertices might not be on
index locations.

NB: The peak/trough arrays should not be considered sorted after this
operation, though we will try to keep adding/subtracting vertices in
approximately sorted order.

There will always be at least one vertex left (which is, in fact, a
'double point', because this is a closed polygon).

    """

    vert_on = True
    eps_ref = 50        # max pixel distance to count as a vertex hit
    eps_del = 75

    def __init__(self, ax):
        """The input here, ax, is an 'matplotlib.axes._subplots.AxesSubplot'
        object, and it must have:
        + one one added line (to be the refline)
        + one or two added patches (polygons, which are lists of peak or
          trough vertices)

        Note that the line and patch objects each get activately
        updated during the running of this interactive matplotlib
        session.  Therefore, the updated point lists and locations can
        be obtained when done with:
        + ax.lines[0].get_xydata()
        + ax.patches[0].get_xy()
        + ax.patches[1].get_xy()

        """

        # ----- initialize all attributes

        self.ax      = None         # subplot axis obj, contains most stuff
        self.refline = None         # reference line, Line2D obj
        self.orig_line = None       # original samples, visual reference only
        self.plot_lines = []        # original, guide and current lines

        # two main ojs: vertex locations
        self.poly = {               # dict of Polygon objs
            'p' : None,             # peaks
            't' : None,             # troughs
        }
        self.line = {               # dict of Line2D objs
            'p' : None,             # peaks
            't' : None,             # troughs
        }

        # could make dict of these, but we never interact with them
        # once they are set
        self.pid = None             # ID for callback for peaks
        self.tid = None             # ID for callback for troughs

        # attributes defining which polygon (if any) is 'active'
        self.act_lab = None         # the label of the active poly
        self.act_ind = None         # the index of the active poly

        # canvas obj
        self.canvas = None
        self.bands = {'p': [], 't': []}  # animated interval rectangles
        self.highlights = {'p': [], 't': []}  # animated outlier regions
        self.nonalt_pts = {'p': None, 't': None}  # larger colored triangles
        self.refresh_bands = None
        self.band_geometry = {'p': None, 't': None}
        self.user_rect_list = []    # completed green interval selections
        self.saved_user_rect_intervals = []  # fitted coverage cannot be undone
        self.user_rect = None        # green rectangle currently being dragged
        self.user_rect_start = None  # starting x coordinate of Shift+drag

        # ----- check input(s) and parse

        tmp0 = self.check_ax(ax)
        tmp1 = self.parse_ax(ax)


    # ----- methods and properties -----

    def check_ax(self, ax):
        """Simple checks that input obj has minimal pieces."""

        npatch = len(ax.patches)
        nlines = len(ax.lines)

        # the ax obj must have at least one patch applied
        if npatch == 0 or ax.patches[0].figure is None:
            etxt = "** ERROR: you must first add the polygon to figure\n"
            etxt+= "   or canvas before defining the interactor"
            raise RuntimeError(etxt)

        if nlines == 0 :
            etxt = "** ERROR: you must have just one refline added to\n"
            etxt+= "   ax object, but you have: {}".format(len(ax.lines))
            raise RuntimeError(etxt)
        
        return 0

    def parse_ax(self, ax):
        """Take main input ax object and store it. Then, also break it up 
        into other useful sub-attributes."""
        
        # fundamental input, contains all else
        self.ax = ax              

        # a main obj: the reference line, to constrain locations of verts.
        ii = self.find_line_refline()
        self.refline = ax.lines[ii]

        # Keep independent original samples; only refline constrains vertices.
        self.orig_line = Line2D([], [])
        self.orig_line.update_from(self.refline)
        self.orig_line.set_data(copy.deepcopy(self.refline.get_data()))
        self.orig_line.set(color='0.8', label='_nolegend_')
        self.plot_lines = [self.orig_line] + list(ax.lines)
        self.ax.add_line(self.orig_line)
        # Draw lines after the yellow and green regions during blitting.
        for line in self.plot_lines:
            line.set_animated(True)

        # ----- setup [0]th polygon obj (-> peaks); is req and defines canvas
        ii = self.find_patch_poly('p')
        if ii < 0 :
            print("** ERROR: could not find patch 'p' in PolygonInteractor")
            sys.exit(4)

        self.poly['p'] = ax.patches[ii]
        x, y           = zip(*self.poly['p'].xy)
        self.line['p'] = Line2D(x, y, **dict_plotP)
        self.ax.add_line(self.line['p'])
        self.pid = self.poly['p'].add_callback(self.poly_changedP)

        # ----- setup [1]th polygon obj (-> troughs); like for peaks, but opt
        if len(ax.patches) > 1 :
            ii = self.find_patch_poly('t')
            if ii >= 0 :
                self.poly['t'] = ax.patches[ii]
                x1, y1         = zip(*self.poly['t'].xy)
                self.line['t'] = Line2D(x1, y1, **dict_plotT)
                self.ax.add_line(self.line['t'])
                self.tid = self.poly['t'].add_callback(self.poly_changedT)

        # define canvas
        canvas = self.poly['p'].figure.canvas
        canvas.mpl_connect('draw_event', self.on_draw)
        canvas.mpl_connect('button_press_event', self.on_button_press)
        canvas.mpl_connect('key_press_event', self.on_key_press)
        canvas.mpl_connect('button_release_event', self.on_button_release)
        canvas.mpl_connect('motion_notify_event', self.on_mouse_move)
        self.canvas = canvas

        return 0

    @property
    def HAVE_T(self):
        """Simple flag"""
        if self.poly['t'] == None :  return False
        else:                        return True

    def find_line_refline(self):
        """Find and define refline, which we have to find by its
        label. Return the index in the lines list."""

        N = len(self.ax.lines)
        ii = 0
        while ii < N :
            if self.ax.lines[ii].get_label() == 'refline' :
                return ii 
            ii+= 1

        print("** ERROR: could not find refline in PolygonInteractor")
        sys.exit(4)

    def find_patch_poly(self, label):
        """Find index of polygon with correct label.  Return the index in the
        lines list; if not found, return a negative number."""
        N = len(self.ax.patches)
        # have to recognize it by its label
        ii = 0
        while ii < N :
            if self.ax.patches[ii].get_label() == label :
                return ii 
            ii+= 1

        return -1

    def nvert(self, label):
        """Return how many vertices there are in this label class."""
        if self.poly[label] == None :  return -1
        else:                          return len(self.poly[label].xy)

    def on_draw(self, event):
        # A draw_event is shared by all subplot editors in this figure.
        # Capture the clean figure once, before the first editor paints any
        # animated bands or markers into the renderer.
        if not hasattr(event, '_physio_figure_background'):
            event._physio_figure_background = self.canvas.copy_from_bbox(
                self.ax.figure.bbox)
        self.figure_background = event._physio_figure_background
        self.background = self.canvas.copy_from_bbox(self.ax.bbox)
        self.draw_animated()
        # do not need to blit here, this will fire before the screen is
        # updated

    def draw_animated(self):
        """Draw regions, bands, lines and markers over the static background."""
        for lab in ('p', 't'):
            for rect in self.highlights[lab]:
                self.ax.draw_artist(rect)
        self.draw_user_rect_list()
        for lab in ('p', 't'):
            for rect in self.bands[lab]:
                self.ax.draw_artist(rect)
        for line in self.plot_lines:
            self.ax.draw_artist(line)
        for lab in ('p', 't'):
            if self.nonalt_pts[lab] is not None:
                self.ax.draw_artist(self.nonalt_pts[lab])
        self.ax.draw_artist(self.poly['p'])
        self.ax.draw_artist(self.line['p'])
        if self.HAVE_T :
            self.ax.draw_artist(self.poly['t'])
            self.ax.draw_artist(self.line['t'])

        # Restore the frame above the interval bands (otherwise the upper
        # boundary of the panel is obscured in interactive mode) 
        for spine in self.ax.spines.values():
            # Drag updates restore only ax.bbox.  Clip the repaint there,
            # so antialiasing outside it does not build up on repeated draws.
            clip_box = spine.get_clip_box()
            spine.set_clip_box(self.ax.bbox)
            self.ax.draw_artist(spine)
            spine.set_clip_box(clip_box)

    def draw_user_rect_list(self):
        """Draw completed and current green selections below the plot lines.

        Each rectangle spans the visible y range between the interval
        colorboxes, when present.  Recompute these bounds on every draw
        so selections follow zooming and changes to the panel limits.
        Stored x coordinates remain unchanged by these redraws.

        """
        bottom, top = sorted(self.ax.get_ylim())
        if self.band_geometry['p'] is not None:
            top = np.clip(self.band_geometry['p'][0], bottom, top)
        if self.band_geometry['t'] is not None:
            bottom = np.clip(sum(self.band_geometry['t']), bottom, top)
        user_rect_list = self.user_rect_list[:]
        if self.user_rect is not None:
            user_rect_list.append(self.user_rect)
        for user_rect in user_rect_list:
            xy = user_rect.get_xy()
            left, right = xy[0, 0], xy[2, 0]
            user_rect.set_xy([(left, bottom), (left, top),
                         (right, top), (right, bottom)])
            self.ax.draw_artist(user_rect)

    def update_user_rect(self, event):
        """Update the draft green rectangle from a mouse position.

        Parameters
        ----------
        event : matplotlib.backend_bases.MouseEvent
            Current motion or release event during a Shift+left drag.
            Positions outside this panel are transformed to its data
            coordinates and clipped to its x limits.  The fixed endpoint
            is user_rect_start.  No samples or extrema are changed.

        """
        if event.x is None or event.y is None:
            return
        if event.inaxes == self.ax:
            xstop = event.xdata
        else:
            xstop = self.ax.transData.inverted().transform(
                (event.x, event.y))[0]
        left, right = sorted(np.clip([self.user_rect_start, xstop],
                                     *sorted(self.ax.get_xlim())))
        xy = [(left, 0), (left, 1), (right, 1), (right, 0)]
        if self.user_rect is None:
            self.user_rect = Polygon(xy, facecolor='lightgreen',
                                    edgecolor='none', alpha=0.4,
                                    zorder=0.75, animated=True)
            self.ax.add_patch(self.user_rect)
        else:
            self.user_rect.set_xy(xy)

    def set_user_rect_list(self, intervals, saved_intervals=None):
        """Replace completed green rectangles with the supplied intervals.

        Parameters
        ----------
        intervals : array-like
            Validated (left, right) time bounds for this panel.  These
            can be merged intervals or previously saved selections.
        saved_intervals : array-like or None
            Successfully fitted bounds clipped to this panel.  Their
            coverage survives Ctrl+z, including a failed merged refit.
            None retains the current saved bounds.

        Returns
        -------
        is_fail : int
            0 for success.  Heights are set by draw_user_rect_list().
            Merged rectangles keep the order of their most recent member,
            so Ctrl+z continues to remove the latest selection first.

        """
        if saved_intervals is not None:
            self.saved_user_rect_intervals = list(saved_intervals)
        bounds = list(intervals)
        for left, right in self.saved_user_rect_intervals:
            if not any(lo <= left and right <= hi for lo, hi in bounds):
                bounds.append((left, right))
        old_bounds = [rect.get_xy()[[0, 2], 0] for rect in self.user_rect_list]
        order = []
        for left, right in bounds:
            matches = [ii for ii, (lo, hi) in enumerate(old_bounds)
                       if right >= lo and left <= hi]
            order.append(max(matches) if matches else -1)
        for user_rect in self.user_rect_list:
            user_rect.remove()
        self.user_rect_list = []
        for ii in np.argsort(order, kind='mergesort'):
            left, right = bounds[ii]
            xy = [(left, 0), (left, 1), (right, 1), (right, 0)]
            user_rect = Polygon(xy, facecolor='lightgreen',
                                edgecolor='none', alpha=0.4,
                                zorder=0.75, animated=True)
            self.ax.add_patch(user_rect)
            self.user_rect_list.append(user_rect)
        return 0

    def set_extrema_xy(self, lab, coords):
        """Replace real extrema while preserving the polygon anchor.

        Parameters
        ----------
        lab : str
            'p' for peaks or 't' for troughs.
        coords : np.ndarray
            Array with shape (N, 2), containing sample times and values
            owned by this panel.  The anchor and closure are not included.

        Returns
        -------
        is_fail : int
            0 for success, nonzero for an invalid label.  A missing trough
            polygon is created when respiratory interpolation adds minima.

        """
        if lab not in ('p', 't'):
            return 1
        anchor = self.poly['p'].get_xy()[0]
        if self.poly[lab] is None:
            poly = Polygon([anchor], color=(0, 0, 0, 0),
                           label=lab, animated=True)
            self.ax.add_patch(poly)
            self.poly[lab] = poly
            style = dict_plotP if lab == 'p' else dict_plotT
            self.line[lab] = Line2D([], [], **style)
            self.ax.add_line(self.line[lab])
            self.line[lab].set_visible(self.vert_on)
            self.tid = poly.add_callback(self.poly_changedT)
        self.poly[lab].set_xy(np.vstack((anchor, coords)))
        xy = self.poly[lab].get_xy()
        self.line[lab].set_data(xy[:, 0], xy[:, 1])
        return 0

    def redraw(self):
        """Refresh this panel after an edit or interval selection.

        Restore its cached background and repaint the interactive layers
        when blitting is supported.  Otherwise request a full draw, which
        also rebuilds the background if one has not yet been captured.

        """
        if not self.canvas.supports_blit or not hasattr(self, 'background'):
            self.canvas.draw_idle()
            return
        self.canvas.restore_region(self.background)
        self.draw_animated()
        self.canvas.blit(self.ax.bbox)

    def poly_changedP(self, poly):
        """This method is called whenever the peak-related pathpatch object is
        called."""
        # only copy the artist props to the line (except visibility)
        vis = self.line['p'].get_visible()
        Artist.update_from(self.line['p'], poly)
        self.line['p'].set_visible(vis)  # don't use the poly visibility state

    def poly_changedT(self, poly):
        """This method is called whenever the trough-related pathpatch object
        is called."""
        # only copy the artist props to the line (except visibility)
        vis = self.line['t'].get_visible()
        Artist.update_from(self.line['t'], poly)
        self.line['t'].set_visible(vis)  # don't use the poly visibility state

    def get_ind_under_point_REFLINE(self, event, eps_fac=1.0):
        """Return the index of the refline point closest to the event
        position or *None* if no point is within ``eps_fac * self.epsilon`` to
        the event position."""

        # get locations as display coords
        A  = self.refline.get_data()
        xy = np.column_stack([A[0],A[1]])

        # just use one polygon for refline coord transform
        xyt    = self.poly['p'].get_transform().transform(xy)
        xt, yt = xyt[:, 0], xyt[:, 1]

        # calc all distances, and get index of minimal one
        d        = np.hypot(xt - event.x, yt - event.y)
        rindseq, = np.nonzero(d == d.min())
        rind     = rindseq[0]

        # are we too far to be selected?
        if d[rind] >= self.eps_ref*eps_fac :
            return None, None, None, None, None

        # return refline index and 2 forms of coord, if selected
        return rind, xt[rind], yt[rind], xy[rind, 0], xy[rind, 1]

    def get_ind_under_point(self, event):
        """Return the dictionary label ('p', 't', etc.) and index of the point
        closest to the event position, or empty string and None if no
        point is within ``self.epsilon`` to the event position."""

        # distance and index in p-list
        lab = 'p'
        dist, ind = self.get_closest_point(event, 'p')

        # dist and idx in t-list, with comparison and possible replacement
        if self.HAVE_T :
            distt, indt = self.get_closest_point(event, 't')

            # if this list is closer, replace all vals
            if distt < dist :
                dist = distt
                ind  = indt
                lab  = 't'

        # case in which we aren't close enough to anything
        if dist >= self.eps_del :
            return '', None
        
        # return label of which vertices are selected, and the index there
        return lab, ind

    def get_closest_point(self, event, label):
        """Return distance and index between event click and closest array
        point in label (='p', 't', etc.) list. Return None if the
        distance is outside prescribed epsilon dist."""

        # display coords
        xy     = np.asarray(self.poly[label].xy)
        xyt    = self.poly[label].get_transform().transform(xy)
        xt, yt = xyt[:, 0], xyt[:, 1]

        # calc distances from vertices to event, and get index of minimal one
        d       = np.hypot(xt - event.x, yt - event.y)
        indseq, = np.nonzero(d == d.min())
        ind     = indseq[0]

        # return distance and the index of that location
        return d[ind], ind

    def on_button_press(self, event):
        """Callback for mouse button presses."""

        if event.inaxes is None :
            return
        # each subplot/axis now only pays attention to clicks within itself
        # (important for efficiency, and for not editing neighboring subplots)
        if event.inaxes != self.ax.axes :
            return
        #else:
        #    print("HEY, inaxes: |{}|".format(event.inaxes))
        #    print("     rect:   |{}|".format(self.ax.axes))        
        if event.button != 1 :
            return
        # In Zoom/Pan mode, user clicks to draw selection rectangle;
        # thus, we want to *not* drag points, too, so just return.
        # Thanks for pointing this out, Josh D!
        if self.ax.get_navigate_mode() != None :
            return

        # Shift+drag selects an interval instead of moving an extremum.
        if event.key and 'shift' in event.key.split('+'):
            self.act_lab, self.act_ind = None, None
            self.user_rect_start = event.xdata
            self.update_user_rect(event)
            self.redraw()
            return
        if not self.vert_on :
            return

        # ... otherwise, update info on label+index that has been selected
        self.act_lab, self.act_ind = self.get_ind_under_point(event)

    def on_button_release(self, event):
        """Callback for mouse button releases."""
        if event.button != 1:
            return
        if self.user_rect_start is not None:
            self.update_user_rect(event)
            xy = self.user_rect.get_xy()
            left, right = xy[0, 0], xy[2, 0]
            saved = any(lo <= left and right <= hi
                        for lo, hi in self.saved_user_rect_intervals)
            if left != right and not saved:
                self.user_rect_list.append(self.user_rect)
            else:
                self.user_rect.remove()  # ignore empty or already saved coverage
            self.user_rect = None
            self.user_rect_start = None
            self.redraw()
            return
        if not self.vert_on:
            return
        self.act_lab, self.act_ind = None, None

    def on_key_press(self, event):
        """Callback for key presses."""
        all_lab = []  # list of labs to update, and for redrawing canvas

        if not event.inaxes :
            return

        # each subplot/axis now only pays attention to clicks within itself
        # (important for efficiency, and for not editing neighboring subplots)
        if event.inaxes != self.ax.axes :
            return

        if event.key == 'ctrl+z':
            for ii in range(len(self.user_rect_list)-1, -1, -1):
                left, right = self.user_rect_list[ii].get_xy()[[0, 2], 0]
                if any(lo <= left and right <= hi
                       for lo, hi in self.saved_user_rect_intervals):
                    continue
                self.user_rect_list.pop(ii).remove()
                bounds = [rect.get_xy()[[0, 2], 0] for rect in self.user_rect_list]
                is_fail = self.set_user_rect_list(bounds)
                if not is_fail:
                    self.redraw()
                break

        elif event.key == '5' and self.refresh_bands is not None:
            is_fail = self.refresh_bands()
            if is_fail:
                return

        elif event.key == '4':
            # delete either 'p' or 't' element
            lab, ind = self.get_ind_under_point(event)
            if ind is not None:
                # we do not allow indices [0] and [-1] to be deleted;
                # they are special polygon closure vertices

                nvert = len(self.poly[lab].xy)
                if ind != 0 and ind != nvert-1 :
                    self.poly[lab].xy = np.delete(self.poly[lab].xy, 
                                                  ind, axis=0)
                    self.line[lab].set_data(zip(*self.poly[lab].xy))
                    all_lab.append(lab)

        elif event.key == '3' :
            # add vertex to 'p'
            is_bad = self.add_vertex(event, 'p')
            all_lab.append('p')

        elif event.key == '2' and self.HAVE_T :
            # add vertex to 't'
            is_bad = self.add_vertex(event, 't')
            all_lab.append('t')

        elif event.key == '1':
            # toggle between: seeing+editing verts, and not doing so.
            self.vert_on = not self.vert_on
            # apply new state to p and t
            self.line['p'].set_visible(self.vert_on)
            all_lab.append('p')
            if self.HAVE_T :
                self.line['t'].set_visible(self.vert_on)
                all_lab.append('t')
            # if we don't see verts, de-select current actionable label
            if not self.vert_on :
                self.act_lab, self.act_ind = None, None

        # make sure canvas updates any changed objects
        for lab in all_lab:
            if self.line[lab].stale :
                self.canvas.draw_idle()

    def add_vertex(self, event, lab):
        """Add one of the lab type of vertices, depending on where the event
        occurred. NB: this version does not try to keep any order
        among added vertices, because it doesn't seem necessary---we
        just sort them later.  Try simply saving performance speed."""

        # get info about nearest location on refline
        rind, xval, yval, xdataval, ydataval \
            = self.get_ind_under_point_REFLINE(event)

        # if close enough to refline, go into action
        if rind != None :

            # Do not add another extremum of this type at the same sample.
            if np.any(self.poly[lab].xy[1:-1, 0] == xdataval):
                return 0

            # instead of searching to put point in order, just add it
            # here.  NB: this can*NOT* be the [0]th or [-1]th
            # entry---those are special in the polygon, and should be
            # undeletable
            ii = 1

            # ... and add it
            self.poly[lab].xy = np.insert(
                self.poly[lab].xy, ii,
                [xdataval, ydataval],
                axis=0)
            self.line[lab].set_data(zip(*self.poly[lab].xy))

        return 0

    def add_vertex_OLD(self, event, lab):
        """Add one of the lab type of vertices, depending on where the event
        occurred. NB: this older version does more work every time a vertex
        is added, to try to put it in order.  That seems unnecessary, and
        reduces performance when there are a lot of points."""

        # get info about nearest location on refline
        rind, xval, yval, xdataval, ydataval \
            = self.get_ind_under_point_REFLINE(event)

        # if close enough to refline, go into action
        if rind != None :
            
            allx = self.poly[lab].xy[:,0]  # all xcoor in this poly
            N    = len(allx)               # num of verts in this polygon

            # search for good place to add vert in polygon list;
            # limits chosen because of polygonization (so we can
            # safely remove first and last later)
            ii    = 1
            FOUND = False
            while ii < N-1 :
                if xdataval < allx[ii] :
                    break
                ii+= 1
                
            # ... and add it
            self.poly[lab].xy = np.insert(
                self.poly[lab].xy, ii,
                [xdataval, ydataval],
                axis=0)
            self.line[lab].set_data(zip(*self.poly[lab].xy))

        return 0

    def on_mouse_move(self, event):
        """Callback for mouse movements."""
        if self.user_rect_start is not None:
            self.update_user_rect(event)
            self.redraw()
            return
        if not self.vert_on:
            return
        if self.act_ind is None:
            return
        if event.inaxes is None:
            return
        if event.button != 1:
            return
        
        # check if we can drop it down to the line
        rind, xval, yval, xdataval, ydataval \
                = self.get_ind_under_point_REFLINE(event, eps_fac=2.0)

        # invalid reference point (point remains at last valid position)
        if rind is None :
            return

        # Reject moves onto another extremum of the same type.
        xy = self.poly[self.act_lab].xy
        other = np.arange(1, len(xy)-1) != self.act_ind
        if np.any((xy[1:-1, 0] == xdataval) & other):
            return

        # constrained motion (occurs when: rind != None)
        x, y = xdataval, ydataval
        self.poly[self.act_lab].xy[self.act_ind] = x, y

        if self.act_ind == 0:
            self.poly[self.act_lab].xy[-1] = x, y
        elif self.act_ind == len(self.poly[self.act_lab].xy) - 1:
            self.poly[self.act_lab].xy[0] = x, y
        self.line[self.act_lab].set_data(zip(*self.poly[self.act_lab].xy))

        # updates in image (keep drawing both p and t each time)
        self.redraw()


if __name__ == '__main__':

    tvalues1 = np.linspace(-2, 2, 500)
    tvalues2 = np.linspace(-2, 2, 30)
    tvalues3 = np.linspace(-2, 2, 20)
    tvalues1b = copy.deepcopy(tvalues1)
    tvalues2b = copy.deepcopy(tvalues2)
    tvalues3b = copy.deepcopy(tvalues3)

    A1 = np.cos(2*np.pi*tvalues1)
    A2 = np.cos(2*np.pi*tvalues2)
    A3 = np.cos(2*np.pi*tvalues3)
    A1b = copy.deepcopy(A1)
    A2b = copy.deepcopy(A2)
    A3b = copy.deepcopy(A3)

    # create poly, and set shape to be transparent; just need [3]rd
    # element to be 0
    poly = Polygon(np.column_stack([tvalues2, A2]), animated=True)
    poly.set_color([0, 0, 0, 0])
    poly2 = Polygon(np.column_stack([tvalues2b, A2b]), animated=True)
    poly2.set_color([0, 0, 0, 0])

    polyT = Polygon(np.column_stack([tvalues3, A3]), animated=True)
    polyT.set_color([0, 0, 0, 0])
    polyT2 = Polygon(np.column_stack([tvalues3b, A3b]), animated=True)
    polyT2.set_color([0, 0, 0, 0])

    # refline - can't provide same one as ulay to both 
    lll  = Line2D(tvalues1, A1)
    lll2 = Line2D(tvalues1b, A1b)

    fff   = plt.figure( 'fname.img', figsize=(12,6) )
    subpl = fff.subplots( 2, 1)

    # --------------------------------
    pp = subpl[0]

    #fig, ax = plt.subplots()
    pp.add_line(lll)
    pp.add_patch(poly)
    pp.add_patch(polyT)
    P0 = PolygonInteractor(pp)

    pp.set_title('Click and drag a point to move it')
    pp.set_xlim((-2, 2))
    pp.set_ylim((-2, 2))

    # --------------------------------
    pp2 = subpl[1]

    #fig, ax = plt.subplots()
    pp2.add_line(lll2)
    pp2.add_patch(poly2)
    pp2.add_patch(polyT2)
    P1 = PolygonInteractor(pp2)

    pp2.set_title('Click and drag a point to move it2')
    pp2.set_xlim((-2, 2))
    pp2.set_ylim((-2, 2))



    #plt.ion()
    plt.show()

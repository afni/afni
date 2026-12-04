#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Created on Tue Dec  2 07:59:59 2025

@author: peterlauren
"""

import numpy as np
import matplotlib.pyplot as plt
from scipy.spatial.distance import pdist, squareform
from collections import defaultdict
import sys
import os
import statistics
from pathlib import Path
from scipy.sparse import csr_matrix
from scipy import sparse
from scipy.sparse.linalg import spsolve
import copy
import datetime
from afnipy import lib_physio_opts    as lpo
from afnipy import lib_physio_funcs   as lpf
from afnipy import lib_physio_reading as lpr
from afnipy import lib_physio_regress as lpreg



MAX_ROWS_PER_IMAGE = 10

# Create a dynamic timestamp string (e.g., "20260923_1320") to break the browser cache permanently
timestamp = datetime.datetime.now().strftime("%Y%m%d_%H%M")
append_str = f"MAHALANOBIS_{timestamp}"

def louvain_phase1(weights, max_iter=100):

    # Convert to sparse CSR format
    W = csr_matrix(weights)
    W.setdiag(1e-6)

    n = W.shape[0]

    # Initial community assignment
    labels = np.arange(n)

    # Node weighted degrees
    k = np.array(W.sum(axis=1)).flatten()

    # Total graph weight *2
    m2 = k.sum()

    # Community total degrees
    comm_tot = k.copy()

    improved = True
    iteration = 0
    
    # Reduce modularity in order to get low end (by size) outlier clusters
    # gamma = 1.001
    gamma = 1.003


    while improved and iteration < max_iter:

        improved = False
        iteration += 1
        total_gain = 0

        for node in np.random.permutation(n):
        
            current_comm = labels[node]
            ki = k[node]
        
            # neighbors
            start = W.indptr[node]
            end = W.indptr[node + 1]
        
            neighbors = W.indices[start:end]
            weights_to_neighbors = W.data[start:end]
        
            # weights from node to neighboring communities
            neigh_comm_wts = {}
        
            for nbr, wt in zip(neighbors, weights_to_neighbors):
        
                nbr_comm = labels[nbr]
        
                neigh_comm_wts[nbr_comm] = (
                    neigh_comm_wts.get(nbr_comm, 0.0) + wt
                )
        
            # remove node from current community
            comm_tot[current_comm] -= ki
        
            best_comm = current_comm
            best_gain = 0.0
        
            for test_comm, ki_in in neigh_comm_wts.items():
        
                # modified Louvain gain
                gain = ki_in - gamma * (comm_tot[test_comm] * ki) / m2
            
                if gain > best_gain:
                    best_gain = gain
                    best_comm = test_comm
        
            # restore/add node to chosen community
            comm_tot[best_comm] += ki
            
            if best_comm != current_comm:
                total_gain += best_gain
                labels[node] = best_comm
                improved = True
        
        print('Num communities = ', len(np.unique(labels)), '. total_gain = ', total_gain)
                    
    clusters = clusters_from_labels(labels)
    return clusters

# Get cluster modulatity (MOD)
def getMOD(weights, clusters):
    
    # Determine m, the normalization factor
    upper_tri_exclusive = np.triu(weights, k=1)
    m = np.sum(upper_tri_exclusive)
    TwoM = m * 2
    
    # get vertex and cluster count
    numVertices = np.shape(weights)[0]
    numClusters = len(clusters)
    
    # Build MOD from clusters
    mod = 0.0
    
    for i in range(numClusters):
    
        cluster = set(clusters[i])   # if not already a set
    
        insum = 0.0
        totSum = 0.0
    
        row = weights[i]
    
        for j in range(numVertices):
            if j != i:
                w = row[j]
                totSum += w
    
                if j in cluster:
                    insum += w
    
        mod += insum / TwoM - (totSum / TwoM) ** 2    
        
    return mod

def clusters_from_labels(labels):

    d = defaultdict(list)

    for v, c in enumerate(labels):
        d[c].append(v)

    return [d[k] for k in sorted(d)]

# Use MOD as basis to merge clusters
def merge_clusters_by_MOD(weights, clusters, rankVector, getMOD):
    numVertices = len(clusters)

    # --- Start with a label per vertex ---
    labels = np.arange(numVertices)
    
    k = np.array(weights.sum(axis=1)).flatten()
    m2 = k.sum()

    # initial modularity
    bestMOD = getMOD(weights, clusters_from_labels(labels))
    
    # --- Process vertices in ranking order ---
    print('Process vertices in ranking order')
    for node in rankVector:
        Cu = labels[node]

        # collect all existing cluster IDs
        clusterIDs = list(set(labels))

        # test merging Cu with every other cluster Cj
        numClusters = len(clusterIDs)
        print('Number of clusters = ', numClusters)
        for Cj in clusterIDs:
            
            if Cj == Cu:
                continue
            
            # copy label state
            new_labels = labels.copy()

            # merge cluster Cj into cluster Cu
            new_labels[ new_labels == Cj ] = Cu

            # compute resulting MOD
            testMOD = getMOD(weights, clusters_from_labels(new_labels))

            # if MOD increases, keep the merge
            if testMOD > bestMOD:
                bestMOD = testMOD
                labels = new_labels  # accept
                # Cu stays the same label, so continue merging into that

        # Break if number of clusters not reduced
        clusterIDs = list(set(labels))
        if (len(clusterIDs) == numClusters): break

    # Rebuild final cluster list
    print('Rebuild final cluster list')
    final_clusters = clusters_from_labels(labels)
    return final_clusters, bestMOD

def cumulatives_weights_low_end_outlier_indices(vectorWeightSums, rankVector, 
                                         cardiacPeaks):

    # Calculate Q1 and Q3
    q1, q3 = np.percentile(vectorWeightSums, [25, 75])
    
    # Calculate IQR
    iqr = q3 - q1
    
    # Define lower bound
    lower_bound = q1 - 1.5 * iqr
    
    # Identify low-end outliers
    low_end_outliers = vectorWeightSums[vectorWeightSums < lower_bound]
    
    # Get outlier peak indices
    outlier_peak_indices = rankVector[-len(low_end_outliers):]
    
    # Get outlier time series indices
    outlier_ts_indices = [cardiacPeaks[i] for i in outlier_peak_indices]
    
    return outlier_ts_indices


def best_lower_multiplier(data, k_values=np.linspace(1.0, 1.6, 601)):
    q1, q3 = np.percentile(data, [25, 75])
    iqr = q3 - q1

    best_k = None
    best_gap = -np.inf

    # Sort values below Q1
    below_q1 = np.sort(data[data < q1])

    for k in k_values:
        cutoff = q1 - k * iqr

        # distance between cutoff and the nearest remaining point
        diffs = below_q1 - cutoff
        diffs = diffs[diffs > 0]  # points above cutoff
        if len(diffs) == 0:
            continue
        smallest_gap = diffs.min()

        # maximize the margin → avoid unstable boundaries
        if smallest_gap > best_gap:
            best_gap = smallest_gap
            best_k = k

    return best_k

def gap_based_multiplier(gaps, base_multiplier=1.5):
    # Ensure gaps is a NumPy array
    gaps = np.asarray(gaps)

    # If no gaps or only one gap, fall back to base multiplier
    if gaps.size < 2:
        return float(base_multiplier)

    # Identify unusually large gaps
    median_gap = np.median(gaps)
    if median_gap == 0:
        return float(base_multiplier)

    ratio = gaps / median_gap
    large_gaps = ratio[ratio > 2.0]  # example threshold

    # If no large gaps, keep baseline
    if large_gaps.size == 0:
        return float(base_multiplier)

    # Compute extra factor from the size of the largest gap
    extra = min(np.max(large_gaps) / 5.0, 1.0)  # clip to avoid extremes

    return float(base_multiplier + extra)

def cumulatives_weights_low_end_outlier_ranges(vectorWeightSums, rankVector, 
                                         cardiacPeaks):

    # Calculate Q1 and Q3
    q1, q3 = np.percentile(vectorWeightSums, [25, 75])
    
    # Calculate IQR
    iqr = q3 - q1
    
    # k_opt = best_lower_multiplier(vectorWeightSums)
    sorted_vals = np.sort(np.asarray(vectorWeightSums))
    real_gaps = np.diff(sorted_vals)    # actual gaps between consecutive points
    k_opt = gap_based_multiplier(real_gaps)
    
    # Define lower bound
    lower_bound = q1 - k_opt * iqr
    
    # Identify low-end outliers
    low_end_outliers = vectorWeightSums[vectorWeightSums < lower_bound]
    
    # Get outlier peak indices
    # num_outliers = len(low_end_outliers)
    if len(low_end_outliers)>0:
        outlier_peak_indices = rankVector[-len(low_end_outliers):]
        outlier_peak_indices.sort()
    else: outlier_peak_indices = []
    
    # Get outlier time series indices
    outlier_ts_indices = []
    if 0 in outlier_peak_indices: 
        outlier_ts_indices += [[cardiacPeaks[0], cardiacPeaks[2]]]
        outlier_peak_indices = outlier_peak_indices[outlier_peak_indices != 0]
    last = len(cardiacPeaks) - 1
    lastM2 = last - 2
    if any(item > lastM2 for item in outlier_peak_indices):
        outlier_ts_indices += [[cardiacPeaks[last-1], cardiacPeaks[last]]]
        outlier_peak_indices = outlier_peak_indices[outlier_peak_indices <= last-2]
    outlier_ts_indices += [[cardiacPeaks[i-2], cardiacPeaks[i+2]]  
        for i in outlier_peak_indices]
    
    return outlier_peak_indices, outlier_ts_indices

def getOutliersFromClusters(cluster_sizes, clusters):

    # Log transform cluster sizes as size distribution tends to be skewed.
    log_sizes = np.log(cluster_sizes)
    
    # Get first and third quartiles
    q1, q3 = np.percentile(log_sizes, [25, 75])
    
    # Get inter-quartile range
    iqr = q3 - q1
    
    # Get lower bound for non-outliers
    lower_bound = q1 - 1.5 * iqr
    
    # Get true outliers
    outliers = []
    for i in range(len(cluster_sizes)):
        if log_sizes[i] < lower_bound:
            outliers.extend(clusters[i])
    
    return outliers

def getCardiacPeaktPeakOutliers(cardiacTimeSeries, cardiacPeaks):

    # Calculate Q1 and Q3
    cardiacPeaks = np.asarray(cardiacPeaks).astype(int)
    q1, q3 = np.percentile(cardiacTimeSeries[cardiacPeaks], [25, 75])
    
    # Calculate IQR
    iqr = q3 - q1
    
    # Define lower bound
    lower_bound = q1 - 2 * iqr
    
    # Get true outliers
    low_outliers = [
    i
    for i in range(len(cardiacPeaks))
    if cardiacTimeSeries[cardiacPeaks[i]] < lower_bound
    ]
    outliers = low_outliers    
    
    # Define lower bound
    lower_bound = q1 - 1.9 * iqr
    
    # Get marginal (just missed out) outliers
    low_outliers = [
    i
    for i in range(len(cardiacPeaks))
    if cardiacTimeSeries[cardiacPeaks[i]] < lower_bound
    ]
    
    return outliers

def compute_respiratory_peaks(
    respiratoryTimeSeriesFile,
    respiratoryPeaksFile,
    respiratoryTroughsFile
):
    ts = np.asarray(respiratoryTimeSeriesFile)
    peaks = np.asarray(respiratoryPeaksFile)
    troughs = np.asarray(respiratoryTroughsFile)

    out_peak_indices = []
    out_peak_values  = []
    out_ranges       = []

    # Ensure sorted
    peaks.sort()
    troughs.sort()

    # Iterate trough-to-trough
    for t0, t1 in zip(troughs[:-1], troughs[1:]):
        
        # Convert trough locations to integers
        t0 = int(np.round(t0))
        t1 = int(np.round(t1))

        # Peaks inside this trough interval
        mask = (peaks > t0) & (peaks < t1)
        seg_peaks = peaks[mask]

        if len(seg_peaks) == 0:
            continue  # no peak in this respiratory cycle

        # ---- Peak aggregation ----
        if len(seg_peaks) == 1:
            peak_idx = int(np.round(seg_peaks[0]))
            peak_val = ts[peak_idx]
        else:
            peak_idx = int(np.round(seg_peaks.mean()))
            peak_val = ts[seg_peaks].mean()
            out_ranges.append((t0, t1))  # ✅ only ambiguous cycles logged

        # ---- Trough values (handle multiple troughs implicitly) ----
        trough_vals = ts[[t0, t1]]
        trough_mean = trough_vals.mean()

        # ---- Adjusted peak height ----
        adjusted_peak = peak_val - trough_mean

        out_peak_indices.append(peak_idx)
        out_peak_values.append(adjusted_peak)

    return (
        np.array(out_peak_indices),
        np.array(out_peak_values),
        out_ranges
    )

def getCardiacAndRespiratoryTimeSeriesPeaksTroughs(directory):
    print('Get cardiac peaks file and respiratory peaks and troughs file')
    cardiacPeaksFile = directory + 'physio_card_peaks_00.1D'
    respiratoryPeaksFile = directory + 'physio_resp_peaks_00.1D'
    respiratoryTroughsFile = directory + 'physio_resp_troughs_00.1D'
    
    # Load cardiac time series
    print('Load cardiac time series')
    with open(cardiacTimeSeriesFile) as f:
        for line in f:
            cardiacTimeSeries=[float(line.strip()) for line in f if line.strip()]            
        
    # Load cardiac peaks
    print('Load cardiac peaks')
    with open(cardiacPeaksFile) as f:
        for line in f:
            cardiacPeaks = [int(line.strip()) for line in f if line.strip()]

    # Median shrink cardiac time series to match cardiac peaks        
    if expand_factor > 1:
        num_blocks = int(len(cardiacTimeSeries)/expand_factor)
        inc = 0
        temp = np.array([])
        for i in range(0,num_blocks):
            start = i * expand_factor
            end = start + expand_factor
            temp = np.append(temp, statistics.median(cardiacTimeSeries[start:end]))
        cardiacTimeSeries = temp
            
    # Load respiratory time series
    print('Load respiratory time series')
    with open(respiratoryTimeSeriesFile) as f:
        for line in f:
            respiratoryTimeSeries=[float(line.strip()) for line in f if line.strip()]

    # Median shrink respiratory time series to match respiratory peaks and troughs
    if expand_factor > 1:
        num_blocks = int(len(respiratoryTimeSeries)/expand_factor)
        inc = 0
        temp = np.array([])
        for i in range(0,num_blocks):
            start = i * expand_factor
            end = start + expand_factor
            temp = np.append(temp, statistics.median(respiratoryTimeSeries[start:end]))
        respiratoryTimeSeries = temp
           
    # Load respiratory peaks
    print('Load respiratory peaks')
    with open(respiratoryPeaksFile) as f:
        for line in f:
            respiratoryPeaks = [int(line.strip()) for line in f if line.strip()]
    
    # Load respiratory troughs
    print('Load respiratory troughs')
    with open(respiratoryTroughsFile) as f:
        for line in f:
            respiratoryTroughs = [int(line.strip()) for line in f if line.strip()]

    return (
        cardiacTimeSeries,
        cardiacPeaks,
        respiratoryTimeSeries,
        respiratoryPeaks,
        respiratoryTroughs,
    )

def outputRespiratoryPlots(respiratoryTimeSeries, respiratoryPeaks, 
                       respiratoryTroughs, samp_freq,
                       peak_outliers, 
                       outlier_ts_ranges, troughPeakMismatchRanges,
                       output_file_name):
    y = respiratoryTimeSeries              # length 
    x = np.arange(len(y))             # original index
    x_scaled = x / samp_freq          # scaled index
    respiratoryPeaks_scaled = np.array(respiratoryPeaks) / samp_freq
    respiratoryTroughs_scaled = np.array(respiratoryTroughs) / samp_freq

    # Limit length of each row for clarity
    print('Limit length of each row for clarity')
    points_per_row = 3000             
    num_rows = int(np.ceil(len(y) / points_per_row))

    # Ensure index array is of integer type
    if respiratoryPeaks.dtype!=int:
        respiratoryPeaks = respiratoryPeaks.astype(int)
      
    # Get peak values
    respiratoryTimeSeries = np.array(respiratoryTimeSeries)
    respiratoryPeaks = np.array(respiratoryPeaks)
    peakVals = respiratoryTimeSeries[respiratoryPeaks.astype(int)]
    respiratoryTroughs = np.array(respiratoryTroughs)
    troughVals = respiratoryTimeSeries[respiratoryTroughs.astype(int)] 
    
    if num_rows <= MAX_ROWS_PER_IMAGE:  # Whole time series in one image
        plotRespiratoryImage(output_file_name, num_rows, x_scaled, 
                             y, respiratoryPeaks_scaled, respiratoryTroughs_scaled,
                             peakVals, troughVals, outlier_ts_ranges, samp_freq)
    else:   # Split time series among several images
        print('******* Num rows = ', num_rows)
        num_full_images = int(np.round(num_rows / MAX_ROWS_PER_IMAGE))
        rows_per_image = MAX_ROWS_PER_IMAGE
        points_per_image = points_per_row * rows_per_image
        for image in range(num_full_images):    # Full images
            offset = image * points_per_image
            start = offset
            end = offset + points_per_image
            respiratoryPeaks_scaled = np.array([val / samp_freq for val in respiratoryPeaks])
            respiratoryTroughs_scaled = [val / samp_freq for val in respiratoryTroughs]
            peakVals = respiratoryTimeSeries[respiratoryPeaks]
            troughVals = respiratoryTimeSeries[respiratoryTroughs]
            imageFileName = output_file_name[:-4] + "_image_" + str(image) + ".pdf"
            num_rows = MAX_ROWS_PER_IMAGE
            plotRespiratoryImage(imageFileName, num_rows,
                        x_scaled[start:end], y[start:end],
                        respiratoryPeaks_scaled,
                        respiratoryTroughs_scaled, peakVals,
                        troughVals, outlier_ts_ranges, samp_freq,
                        offset=offset)

            
        # Output partial image
        if num_full_images * points_per_image < len(respiratoryTimeSeries):
            image = num_full_images
            offset = image * points_per_image
            start = offset
            end = offset + points_per_image
            respiratoryPeaks_scaled = np.array([val / samp_freq for val in respiratoryPeaks])
            respiratoryTroughs_scaled = [val / samp_freq for val in respiratoryTroughs]
            peakVals = respiratoryTimeSeries[respiratoryPeaks]
            troughVals = respiratoryTimeSeries[respiratoryTroughs]
            imageFileName = output_file_name[:-4] + "_image_" + str(image) + ".pdf"
            remaining_points = len(respiratoryTimeSeries) - num_full_images * points_per_image
            num_rows = int(np.ceil(remaining_points / points_per_row))
            plotRespiratoryImage(imageFileName, num_rows, 
                        x_scaled[start:end], y[start:end],
                        respiratoryPeaks_scaled,
                        respiratoryTroughs_scaled, peakVals,
                        troughVals, outlier_ts_ranges, samp_freq,
                        offset=offset)
    return (
        peakVals,
        troughVals
        )

def plotCardiacImage(output_file_name, num_rows, points_per_row,
                      x_scaled, y,
                      cardiacPeaks_scaled, peakVals,
                      cardiacPeaks, cardiacTimeSeries, peak_outliers,
                      outlier_ts_ranges, samp_freq, offset=0):

    fig, axes = plt.subplots(num_rows, 1, figsize=(12, 2.5*num_rows), sharex=False)
    if num_rows == 1:
        axes = [axes]

    windowTitle = 'Cardiac Plots ('+output_file_name+')'
    fig.canvas.manager.set_window_title(windowTitle)
    
    for row in range(num_rows):
        local_start = row * points_per_row
        local_end = min((row + 1) * points_per_row, len(y))
        
        # Global sample indices tracking the actual boundaries of this specific row
        start = local_start + offset
        end = local_end + offset
    
        ax = axes[row]
    
        # 1. Plot the local segment of the continuous signal line
        ax.plot(
            x_scaled[local_start:local_end],
            y[local_start:local_end],
            linewidth=0.5,
            solid_capstyle='butt',
            solid_joinstyle='miter',
            color="black"
        )
    
        # 2. Filter peaks so we ONLY plot dots that genuinely land in this row's window
        local_peak_mask = (cardiacPeaks >= start) & (cardiacPeaks < end)
        row_peaks_scaled = cardiacPeaks_scaled[local_peak_mask]
        row_peak_vals = peakVals[local_peak_mask]
        
        # Plot local blue dots
        ax.plot(row_peaks_scaled, row_peak_vals, "bo")
    
        # 3. Filter outlier peaks belonging uniquely to this row's slice
        # peak_outliers contains indices corresponding to elements inside the cardiacPeaks array
        if len(peak_outliers) > 0:
            actual_outlier_sample_indices = cardiacPeaks[peak_outliers]
            row_outlier_mask = (actual_outlier_sample_indices >= start) & (actual_outlier_sample_indices < end)
            
            row_outliers_scaled = actual_outlier_sample_indices[row_outlier_mask] / samp_freq
            row_outliers_vals = cardiacTimeSeries[actual_outlier_sample_indices[row_outlier_mask]]
            
            # Plot local red dots
            ax.plot(row_outliers_scaled, row_outliers_vals, "ro")
    
        # 4. Plot background pink anomaly bands
        for band_start, band_end in outlier_ts_ranges:
            if band_end <= start or band_start >= end:
                continue
            ax.axvspan(
                max(band_start, start) / samp_freq,
                min(band_end, end) / samp_freq,
                color='red',
                alpha=0.15
            )
    
        ax.set_xlim(x_scaled[local_start], x_scaled[local_end - 1])
        ax.set_ylabel("ECG Amplitude")

    print('Set axes and save plot to file')
    axes[-1].set_xlabel("Time (minutes)")
    plt.tight_layout()
    plt.savefig(output_file_name)
    plt.show()
    
def outputCardiacPlots(cardiacTimeSeries, cardiacPeaks, samp_freq,
                       peak_outliers,
                       outlier_ts_ranges,
                       output_file_name):

    y = cardiacTimeSeries
    x = np.arange(len(y))
    x_scaled = x / samp_freq
    cardiacPeaks_scaled = np.array(cardiacPeaks) / samp_freq

    print('Limit length of each row for clarity')
    points_per_row = 3000
    num_rows = int(np.ceil(len(y) / points_per_row))

    if cardiacPeaks.dtype != int:
        cardiacPeaks = cardiacPeaks.astype(int)

    peakVals = cardiacTimeSeries[cardiacPeaks]

    # FIX: Lock parameters directly inside common_args dictionary container
    common_args = dict(
        cardiacPeaks_scaled=cardiacPeaks_scaled,
        peakVals=peakVals,
        cardiacPeaks=cardiacPeaks,
        cardiacTimeSeries=cardiacTimeSeries,
        peak_outliers=peak_outliers,
        outlier_ts_ranges=outlier_ts_ranges, # Binds cleanly to passed input parameter
        samp_freq=samp_freq,
    )

    if num_rows <= MAX_ROWS_PER_IMAGE:   # Whole time series in one image
        plotCardiacImage(output_file_name, num_rows, points_per_row,
                          x_scaled, y, **common_args)
    else:                                # Split time series among several images
        print('******* Num rows = ', num_rows)
        rows_per_image = MAX_ROWS_PER_IMAGE
        points_per_image = points_per_row * rows_per_image
        num_full_images = num_rows // rows_per_image   # floor, not round

        for image in range(num_full_images):    # Full images
            offset = image * points_per_image
            start, end = offset, offset + points_per_image
            imageFileName = output_file_name[:-4] + "_image_" + str(image) + ".pdf"
            plotCardiacImage(
                imageFileName, rows_per_image, points_per_row,
                x_scaled[start:end], y[start:end],
                offset=offset, **common_args
            )

        if num_full_images * points_per_image < len(y):   # Partial image
            image = num_full_images
            offset = image * points_per_image
            start, end = offset, offset + points_per_image
            imageFileName = output_file_name[:-4] + "_image_" + str(image) + ".pdf"
            remaining_points = len(y) - offset
            partial_num_rows = int(np.ceil(remaining_points / points_per_row))
            
            # FIX: Force the partial row rendering block to unpack common_args cleanly
            # This completely cuts out the hardcoded legacy variable overwrite trap!
            plotCardiacImage(
                imageFileName, partial_num_rows, points_per_row,
                x_scaled[start:end], y[start:end],
                offset=offset, **common_args
            )

    
def PlotCardiacPeaksOnCardiacTimeSeries(cardiacTimeSeries, cardiacPeaks):
    print('Plot cardiac peaks on cardiac time series')
    x = []    
    end = len(cardiacTimeSeries)
    for i in range(0,end): x.append(i)
    plt.subplot(211)
    plt.plot(x, cardiacTimeSeries, "g") #Lines connecting peaks and troughs
    if len(cardiacPeaks) > 0:
        peakVals = []
        # for i in cardiacPeaks: peakVals.append(round(cardiacTimeSeries[i]))
        for i in cardiacPeaks: peakVals.append(round(cardiacTimeSeries[int(i)]))
        plt.xlim(1608,2208)  # Zoom in on plot
        plt.plot(cardiacPeaks, peakVals, "ro") # Peaks
        
def buildCardiacPeakVectors(cardiacPeaks, cardiacTimeSeries):
    # Build an array of vecs, one for each peak.
    print('Build an array of vecs, one for each peak')
    cardiacPeaks = np.asarray(cardiacPeaks)
    cardiacTimeSeries = np.asarray(cardiacTimeSeries)
    vec = np.column_stack([
        cardiacTimeSeries[cardiacPeaks] - np.roll(cardiacTimeSeries[cardiacPeaks], 1),
        np.roll(cardiacTimeSeries[cardiacPeaks], -1) - cardiacTimeSeries[cardiacPeaks],
        cardiacPeaks - np.roll(cardiacPeaks, 1),
        np.roll(cardiacPeaks, -1) - cardiacPeaks
    ])
    vec[0] = vec[1]
    vec[-1] = vec[0]
    
    # Normalize time differences to be in the same range as the value differences
    print('Normalize time differences to be in the same range as the value differences')
    scaleFactor = (vec[:,0:1].max()-vec[:,0:1].min())/(vec[:,2:3].max()-vec[:,2:3].min())
    vec[:,2:4] =vec[:,2:4]*scaleFactor
    
    return (
        cardiacPeaks, 
        cardiacTimeSeries,
        vec
        )

def makeRankVector(vec):
    # Make NxN matrix where N is the number of segments
    # Fill the matrix with the weights
    print('Make weights matrix')
    weights = squareform(pdist(vec, metric='euclidean'))
    weights = np.exp(1/(weights+1))
        
    # make vector of weight sums and get vector of their ranks starting with the highest weight sum
    print('Make weight sum and rank vectors')
    vectorWeightSums = np.sum(weights,axis=1)
    rankVector = np.argsort(vectorWeightSums)[::-1]
    
    return (rankVector, vectorWeightSums, weights)

def getCardiacOutlierBands(distances, cardiacPeaks, cardiacTimeSeries):
    rankVector = np.argsort(distances)[::-1]

    (
        outlier_ts_ranges,
        merged_ranges
    ) =  findAnomalousCardiacBandsFromDistances(distances, rankVector, 
                                                cardiacPeaks)   
                                                
    return merged_ranges

def findAnomalousCardiacBandsFromDistances(distances, rankVector, cardiacPeaks):                                            
    print('Identify outliers on high end of the Mahalanobis distances')
    
    # 1. Get tight window ranges per outlier
    outlier_ts_ranges = distances_high_end_outlier_ranges(distances, rankVector, cardiacPeaks)
    
    if len(outlier_ts_ranges) == 0:
        return [], []
        
    # 2. Sort anomalous bands chronologically based on their START timestamp
    sorted_ts_ranges = sorted(outlier_ts_ranges, key=lambda item: item[0])
    
    # 3. Merge overlapping ranges sequentially
    merged_ranges = []
    for current_range in sorted_ts_ranges:
        if not merged_ranges:
            merged_ranges.append(current_range)
        else:
            prev_start, prev_end = merged_ranges[-1]
            curr_start, curr_end = current_range
            
            # If the current interval overlaps or touches the previous one, merge them
            if curr_start <= prev_end:
                merged_ranges[-1][1] = max(prev_end, curr_end)
            else:
                merged_ranges.append(current_range)
                
    # STRIKE THIS LINE: merged_ranges = merged_ranges[::-1] 
    # Reversing scrambles chronological placement on the plot.

    return outlier_ts_ranges, merged_ranges
    
def buildRespiratoryPeakVectors(resp_peak_values, resp_peak_indices):
    print('Build an array of vecs, one for each peak')

    vec = np.column_stack([
        resp_peak_values - np.roll(resp_peak_values, 1),
        np.roll(resp_peak_values, -1) - resp_peak_values,
        resp_peak_indices - np.roll(resp_peak_indices, 1),
        np.roll(resp_peak_indices, -1) - resp_peak_indices
    ])
    vec[0] = vec[1]
    vec[-1] = vec[0]
    
    # Normalize time differences to be in the same range as the value differences
    print('Normalize time differences to be in the same range as the value differences')
    scaleFactor = (vec[:,0:1].max()-vec[:,0:1].min())/(vec[:,2:3].max()-vec[:,2:3].min())
    vec[:,2:4] =vec[:,2:4]*scaleFactor
    
    return (
        resp_peak_values, 
        resp_peak_indices,
        vec
        )
        
def applyClustering(cardiacPeaks, weights):
    print('clustering')
    
    # Make clusters from weights
    clusters = louvain_phase1(weights)
    
    # Get sizes of clusters
    cluster_sizes = [len(cluster) for cluster in clusters]
    
    # Find low end outliers among the cluster sizes()
    outlier_peak_indices = getOutliersFromClusters(cluster_sizes, clusters)
    
    # Get outlier peak indices
    peakVals = []
    # for i in cardiacPeaks: peakVals.append(round(cardiacTimeSeries[i]))
    for i in cardiacPeaks: peakVals.append(round(cardiacTimeSeries[int(i)]))
    # peakRankVector = np.argsort(peakVals)[::-1]
    cardiacPeaks = np.asarray(cardiacPeaks).astype(int)
    peak_outliers = getCardiacPeaktPeakOutliers(cardiacTimeSeries, cardiacPeaks)
    
    # Get outlier time series indices
    outlier_ts_indices = []
    if 0 in outlier_peak_indices: 
        outlier_ts_indices += [[cardiacPeaks[0], cardiacPeaks[2]]]
        outlier_peak_indices = outlier_peak_indices[outlier_peak_indices != 0]
    last = len(cardiacPeaks) - 1
    lastM2 = last - 2
    if any(item > lastM2 for item in outlier_peak_indices):
        outlier_ts_indices += [[cardiacPeaks[last-1], cardiacPeaks[last]]]
        outlier_peak_indices = outlier_peak_indices[outlier_peak_indices <= last-2]
    outlier_ts_indices += [[cardiacPeaks[i-1], cardiacPeaks[i+2]]  
        for i in outlier_peak_indices]
    
    # Sort anomalous bands in  order of location
    sorted_ts_ranges = sorted(outlier_ts_indices, key=lambda item: item[0])
    
    # Merge overlapping ranges
    num_ranges = len(sorted_ts_ranges)
    i = 0
    merged_ranges = []
    
    while i < num_ranges:
        start, end = sorted_ts_ranges[i]
    
        j = i + 1
        while j < num_ranges and sorted_ts_ranges[j][0] <= end:
            end = max(end, sorted_ts_ranges[j][1])
            j += 1
    
        merged_ranges.append([start, end])
        i = j
        
    # Reverse the orders of the merged ranges
    merged_ranges = merged_ranges[::-1]

    return (
        sorted_ts_ranges,
        peak_outliers,
        merged_ranges,
    )
        
def findAnomalousBands(vectorWeightSums, rankVector, cardiacPeaks):
    # Identify outliers on low end of the cumulative weights
    print('Identify outliers on low end of the cumulatives weights')
    peak_outliers, outlier_ts_ranges = cumulatives_weights_low_end_outlier_ranges(vectorWeightSums, 
                                                    rankVector, cardiacPeaks)
    
    # Find peak outliers
    print('Find peak outliers')
    peakVals = []
    for i in cardiacPeaks: peakVals.append(round(cardiacTimeSeries[int(i)]))
    peak_outliers = getCardiacPeaktPeakOutliers(cardiacTimeSeries, cardiacPeaks)
    
    # Sort anomalous bands in  order of location
    sorted_ts_ranges = sorted(outlier_ts_ranges, key=lambda item: item[0])
    
    # Merge overlapping ranges
    num_ranges = len(sorted_ts_ranges)
    i = 0
    merged_ranges = []
    
    while i < num_ranges:
        start, end = sorted_ts_ranges[i]
    
        j = i + 1
        while j < num_ranges and sorted_ts_ranges[j][0] <= end:
            end = max(end, sorted_ts_ranges[j][1])
            j += 1
    
        merged_ranges.append([start, end])
        i = j
        
    # Reverse the orders of the merged ranges
    merged_ranges = merged_ranges[::-1]

    return (
        outlier_ts_ranges,
        peak_outliers,
        merged_ranges,
    )

def correctCardiacPeaks_Old(cardiacPeaks):
    # Get median cardiac peak spacing
    median_peak_spacing = int(np.median([b - a for a, b in zip(cardiacPeaks[:-1], cardiacPeaks[1:])]))
    
    # Replace cardiac peaks in ranges with peaks spaced at roughly the median spacing
    num_ranges = len(merged_ranges)
    i = 0
    while i < num_ranges:
        width = merged_ranges[i][1] - merged_ranges[i][0]
        num_peaks = int(np.round(width/median_peak_spacing))
        new_peaks = []
        for j in range(1,num_peaks): new_peaks.append(merged_ranges[i][0] + 
                                                      (j*median_peak_spacing))
        
        start, end = merged_ranges[i]
    
        mask = (cardiacPeaks < start) | (cardiacPeaks > end)
        cardiacPeaks = np.concatenate([cardiacPeaks[mask], new_peaks])
        cardiacPeaks.sort()  
        
        i = i + 1
        
    return cardiacPeaks

def compareLECWwithMahalanobis(OutDir, respiratoryTimeSeries,
       LECW_peaks, LECW_troughs, Mahalanobis_peaks, Mahalanobis_troughs, samp_freq, 
       LECW_anomalyRanges, Mahalanobis_anomalyRanges, als_baseline_display):
    
    print('Compare LECW and Mahalonobis respiratory results')

    # Create output directory if it doesn't already exist
    if OutDir[-1] == '/':
        OutDir = OutDir[:-1]
    Path(OutDir).mkdir(parents=True, exist_ok=True)
                
    # append lets a caller (e.g. the Mahalanobis pipeline) route its output to
    # its own file instead of overwriting the clustering/LECW results.
    output_file_name = OutDir + '/respLECWversusMahalonobis_' + '.pdf'

    if als_baseline_display:
        baseline = alsBaseline(respiratoryTimeSeries, lam=1e6, p=0.01)
        displayTimeSeries = respiratoryTimeSeries - baseline
    else:
        displayTimeSeries = respiratoryTimeSeries

    # (
    #  respiratoryPeakVals, 
    #  respiratoryTroughVals,
    #  ) = outputRespiratoryPlots(displayTimeSeries, respiratoryPeaks, 
    #                        respiratoryTroughs, samp_freq,
    #                        peak_outliers,
    #                        outlier_ts_ranges, troughPeakMismatchRanges,
    #                        output_file_name)
    
    # Output comparison
    writeRespiratoryLECWvMahalonobisToFile(respiratoryTimeSeries, 
                LECW_peaks, LECW_troughs, Mahalanobis_peaks, Mahalanobis_troughs, 
                LECW_anomalyRanges, Mahalanobis_anomalyRanges, 
                output_file_name, samp_freq)

def writeRespiratoryResultsToFiles(OutDir, respiratoryTimeSeries, 
            respiratoryPeaks, respiratoryTroughs, samp_freq, peak_outliers, 
            outlier_ts_ranges, troughPeakMismatchRanges, useClustering,
            moveToLocalPeaks, als_baseline_display, append="LECW"):
    
    print('Write respiratory results to files')

    # Create output directory if it doesn't already exist
    if OutDir[-1] == '/':
        OutDir = OutDir[:-1]
    Path(OutDir).mkdir(parents=True, exist_ok=True)
                
    # append lets a caller (e.g. the Mahalanobis pipeline) route its output to
    # its own file instead of overwriting the clustering/LECW results.
    if append is not None:
        output_file_name = OutDir + '/respOutliersWithPeaks_' + append + '.pdf'
    elif useClustering:
        output_file_name = OutDir + '/respOutliersWithPeaks_clustering.pdf'
    else:
        output_file_name = OutDir + '/respOutliersWithPeaks_LECW.pdf'

    if als_baseline_display:
        baseline = alsBaseline(respiratoryTimeSeries, lam=1e6, p=0.01)
        displayTimeSeries = respiratoryTimeSeries - baseline
    else:
        displayTimeSeries = respiratoryTimeSeries

    (
     respiratoryPeakVals, 
     respiratoryTroughVals,
     ) = outputRespiratoryPlots(displayTimeSeries, respiratoryPeaks, 
                           respiratoryTroughs, samp_freq,
                           peak_outliers,
                           outlier_ts_ranges, troughPeakMismatchRanges,
                           output_file_name)
    
    # Make corrected respiratory time series
    (correctedPeaks, correctedTroughs) = makeCorrectedRespiratoryTimeSeries(displayTimeSeries, respiratoryPeaks, 
                respiratoryTroughs, outlier_ts_ranges, OutDir, samp_freq,
                moveToLocalPeaks, append=append)
    
    # Write corrected cardiac peaks to file.
    print('OutDir = '+OutDir)
    np.savetxt(OutDir + '/correctedRespiratoryPeaks_1D.txt', respiratoryPeaks, 
               fmt="%.2f")
    
    return (
     peak_outliers,
     outlier_ts_ranges,
     respiratoryPeakVals, 
     respiratoryTroughs, 
     respiratoryTroughVals,
     correctedPeaks,
     correctedTroughs
     )

def hpfTimeSeries(timeSeries, cutoff=99000, transitionWidth=2000):
    """
    High-pass filter using a Blackman-tapered transition instead of
    an ideal brick-wall cutoff.

    cutoff:           bin index where the filter reaches 1.0 (fully passed)
    transitionWidth:  number of bins over which the filter ramps from 0 to 1
    """
    rawDataLength = len(timeSeries)

    # rfft only returns non-negative frequencies (length N//2 + 1)
    FourierTransform = np.fft.rfft(timeSeries)
    numBins = len(FourierTransform)

    filterArray = np.zeros(numBins)

    # Fully pass everything above cutoff
    filterArray[cutoff:] = 1.0

    # Build the smooth rising edge using the first half of a Blackman window
    # (a full Blackman window rises 0->1 then falls back to 0; the first
    # half alone gives a smooth monotonic 0->1 ramp)
    blackmanWindow = np.blackman(2 * transitionWidth)
    risingEdge = blackmanWindow[:transitionWidth]

    edgeStart = max(cutoff - transitionWidth, 0)
    edgeEnd = cutoff
    # handle case where cutoff is close to 0
    edgeLen = edgeEnd - edgeStart
    filterArray[edgeStart:edgeEnd] = risingEdge[-edgeLen:]

    filteredFT = FourierTransform * filterArray
    filteredRawData = np.fft.irfft(filteredFT, n=rawDataLength)

    return filteredRawData

def alsBaseline(y, lam=1e6, p=0.01, niter=10):
    """
    Asymmetric Least Squares baseline estimation.
    lam:  smoothness of baseline (larger = smoother, slower-varying baseline)
    p:    asymmetry (smaller = baseline hugs the lower envelope more tightly)
    """
    L = len(y)
    D = sparse.diags([1, -2, 1], [0, -1, -2], shape=(L, L - 2))
    D = lam * D.dot(D.transpose())
    w = np.ones(L)
    W = sparse.spdiags(w, 0, L, L)
    for _ in range(niter):
        W.setdiag(w)
        Z = W + D
        baseline = spsolve(Z, w * y)
        w = p * (y > baseline) + (1 - p) * (y < baseline)
    return baseline
    
def writeCardiacResultsToFiles(OutDir, cardiacTimeSeries, cardiacPeaks, samp_freq,
                           peak_outliers, outlier_ts_ranges, 
                           moveToLocalPeaks, als_baseline_display,
                           append = "LECW"):
    
    print('Write cardiac results to files')

    # Create output directory if it doesn't already exist
    if OutDir[-1] == '/':
        OutDir = OutDir[:-1]
    Path(OutDir).mkdir(parents=True, exist_ok=True)
    
    # Write corrected cardiac peaks to file.
    print('OutDir = '+OutDir)
    np.savetxt(OutDir + '/correctedCardiacPeaks_' + append + '_1D.txt', cardiacPeaks, fmt="%.2f")
            
    output_file_name = OutDir + '/cardiacOutliersWithPeaks_' + append + '.pdf'    
        
    if als_baseline_display:
        # displayTimeSeries = hpfTimeSeries(cardiacTimeSeries)
        baseline = alsBaseline(cardiacTimeSeries, lam=1e6, p=0.01)
        displayTimeSeries = cardiacTimeSeries - baseline
    else:
        displayTimeSeries = cardiacTimeSeries

    outputCardiacPlots(displayTimeSeries, cardiacPeaks, samp_freq,
                           peak_outliers,
                           outlier_ts_ranges, 
                           output_file_name)
    
    # Make corrected cardiac time series
    cardiacPeaks = makeCorrectedCardiacTimeSeries(displayTimeSeries, 
            cardiacPeaks, outlier_ts_ranges, OutDir, samp_freq, moveToLocalPeaks)
    
    return cardiacPeaks
    
def merge_ranges(ranges):
    if not ranges:
        return []

    # sort by start value
    ranges = sorted(ranges, key=lambda x: x[0])

    merged = [ranges[0]]

    for current in ranges[1:]:
        previous = merged[-1]

        # overlap (or touching ranges if you use <=)
        if current[0] <= previous[1]:
            previous[1] = max(previous[1], current[1])
        else:
            merged.append(current)

    return merged

def is_cycle_clean(cycle, merged_outlier_ts_ranges):
    """A cycle (p1, t, p2) is 'clean' if no part of it overlaps a bad region."""
    p1, t, p2 = cycle
    for lo, hi in merged_outlier_ts_ranges:
        # cycle overlaps this bad region if their spans intersect at all
        if p1 <= hi and p2 >= lo:
            return False
    return True


def local_typical_amplitude(clean_cycles, ts, near_idx, n_nearby=10):
    """
    Median peak-minus-trough amplitude, biased toward cycles near `near_idx`.
    Falls back to 0 if there are no clean cycles at all (caller should handle).
    """
    if len(clean_cycles) == 0:
        return 0.0

    scored = sorted(
        clean_cycles,
        key=lambda c: min(abs(c[0] - near_idx), abs(c[2] - near_idx))
    )
    nearby = scored[:n_nearby] if len(scored) > n_nearby else scored

    amps = []
    for p1, t, p2 in nearby:
        p1i, ti, p2i = int(round(p1)), int(round(t)), int(round(p2))
        amps.append(ts[p1i] - ts[ti])
        amps.append(ts[p2i] - ts[ti])

    return float(np.median(amps))

def find_anchor_cycle(clean_cycles, bad_region, side, ts, margin):
    """
    Walk outward from a bad region through clean cycles (already sorted by
    position) looking for one with peak-trough amplitude >= margin on the
    relevant side. 'side' is 'before' or 'after'.

    Returns the chosen cycle (p1, t, p2), and a bool for whether the margin
    was actually satisfied (False => fallback / best-effort pick).
    """
    if side == 'before':
        candidates = [c for c in clean_cycles if c[2] <= bad_region[0]]
        candidates.sort(key=lambda c: c[2], reverse=True)  # nearest first
    else:
        candidates = [c for c in clean_cycles if c[0] >= bad_region[1]]
        candidates.sort(key=lambda c: c[0])  # nearest first

    if len(candidates) == 0:
        return None, False

    for cycle in candidates:
        p1, t, p2 = cycle
        p1i, ti, p2i = int(round(p1)), int(round(t)), int(round(p2))
        if (ts[p1i] - ts[ti]) >= margin and (ts[p2i] - ts[ti]) >= margin:
            return cycle, True

    return candidates[0], False
    
def makeCorrectedRespiratoryTimeSeries(respiratoryTimeSeries, respiratoryPeaks, 
            respiratoryTroughs, outlier_ts_ranges, OutDir, samp_freq,
            moveToLocalPeaks, append="LECW"):
    
    # Keep separate list of new points to display added points in green.
    added_peaks = []
    added_troughs = []
    
    # Merge overlapping peaks
    merged_outlier_ts_ranges = merge_ranges(outlier_ts_ranges)

    # Build valid respiratory cycles
    valid_cycles = []
    
    # Impose bijectivity on peaks and troughs    
    events = sorted(
        [(x,'P') for x in respiratoryPeaks] +
        [(x,'T') for x in respiratoryTroughs],
        key=lambda x: x[0]
    )
    
    respiratoryPeaks = np.asarray(respiratoryPeaks)
    respiratoryTroughs = np.asarray(respiratoryTroughs)

    for i in range(len(respiratoryPeaks)-1):
    
        p1 = respiratoryPeaks[i]
        p2 = respiratoryPeaks[i+1]
    
        troughs = respiratoryTroughs[
            (respiratoryTroughs > p1) &
            (respiratoryTroughs < p2)
        ]
    
        if len(troughs) == 1:
            valid_cycles.append(
                (p1, troughs[0], p2)
            )
        
    # calculate respiratory phase once
    peak_to_trough = []
    trough_to_peak = []
    
    for p1,t,p2 in valid_cycles:
        peak_to_trough.append(t-p1)
        trough_to_peak.append(p2-t)
        
    if len(valid_cycles) > 0:
    
        frac = np.median(
            np.array(peak_to_trough) /
            (np.array(peak_to_trough)+np.array(trough_to_peak))
        )
    
    else:
        frac = 0.5   # fallback: trough halfway between peaks    
    
    for bad_region in merged_outlier_ts_ranges:
        
        # Remove existing peaks and troughs in bad region
        mask = (
            (respiratoryPeaks < bad_region[0]) |
            (respiratoryPeaks > bad_region[1])
        )        
        respiratoryPeaks = respiratoryPeaks[mask]
        mask = (
            (respiratoryTroughs < bad_region[0]) |
            (respiratoryTroughs > bad_region[1])
        )        
        respiratoryTroughs = respiratoryTroughs[mask]
        
        # Recompute after removing bad peaks
        resp_intervals = np.diff(respiratoryPeaks)
    
        idx_start = np.searchsorted(respiratoryPeaks,bad_region[0])
        idx_end   = np.searchsorted(respiratoryPeaks,bad_region[1])
    
        before = respiratoryPeaks[idx_start-1] if idx_start>0 else None
        after  = respiratoryPeaks[idx_end] if idx_end<len(respiratoryPeaks) else None
    
        if before is None or after is None:
            continue
    
        local_periods = np.concatenate([
            resp_intervals[max(0,idx_start-5):idx_start],
            resp_intervals[idx_end:min(len(resp_intervals),idx_end+5)]
        ])
        
        if len(local_periods) == 0:
            continue
    
        local_period = np.median(local_periods)
    
        n_cycles = round((after-before)/local_period)
        if n_cycles < 1:
            continue
    
        new_peaks = np.linspace(
            before,
            after,
            n_cycles+1
        )[1:-1]
    
        all_peaks = np.concatenate(([before], new_peaks, [after]))
    
        for p1,p2 in zip(all_peaks[:-1],all_peaks[1:]):
            added_troughs.append(
                round(p1 + frac*(p2-p1))
            )
    
        added_peaks.extend(np.round(new_peaks).astype(int))

    respiratoryPeaks = np.sort(
        np.concatenate((respiratoryPeaks, added_peaks))
    )
    
    respiratoryTroughs = np.sort(
        np.concatenate((respiratoryTroughs, added_troughs))
    )
                                
    # Either move peaks/troughs in bad regions to local maxima/minima or
    # linearly interpolate peak/trough profiles between peak/trough just before
    # and after bad region
    # Build the list of cycles that don't overlap any bad region at all,
    # so a spurious peak/trough pair inside one bad region can't be used
    # to anchor the interpolation for another.
    clean_cycles = [c for c in valid_cycles
                     if is_cycle_clean(c, merged_outlier_ts_ranges)]

    if moveToLocalPeaks:
        print('TODO: Add code')

    else:
        interpolatedPeaks = np.array(respiratoryTimeSeries.copy())
        interpolatedTroughs = np.array(respiratoryTimeSeries.copy())

        MARGIN_FRACTION = 0.3  # how much of the typical amplitude to require

        for bad_region in merged_outlier_ts_ranges:

            region_center = (bad_region[0] + bad_region[1]) / 2
            typical_amp = local_typical_amplitude(
                clean_cycles, respiratoryTimeSeries, region_center
            )
            margin = MARGIN_FRACTION * typical_amp

            before_cycle, before_ok = find_anchor_cycle(
                clean_cycles, bad_region, 'before',
                respiratoryTimeSeries, margin
            )
            after_cycle, after_ok = find_anchor_cycle(
                clean_cycles, bad_region, 'after',
                respiratoryTimeSeries, margin
            )

            if before_cycle is None or after_cycle is None:
                continue

            p_before, t_before, _ = before_cycle
            _, t_after, p_after = after_cycle

            # Cast to plain ints now that we're using these as array indices
            p_before = int(round(p_before))
            t_before = int(round(t_before))
            t_after  = int(round(t_after))
            p_after  = int(round(p_after))
            # PEAKS: straight line between the two anchor peaks
            interpolatedPeaks[p_before + 1:p_after] = np.linspace(
                interpolatedPeaks[p_before],
                interpolatedPeaks[p_after],
                p_after - p_before + 1
            )[1:-1]

            # TROUGHS: straight line between the two anchor troughs
            interpolatedTroughs[t_before + 1:t_after] = np.linspace(
                interpolatedTroughs[t_before],
                interpolatedTroughs[t_after],
                t_after - t_before + 1
            )[1:-1]

            # interpolatedPeaks = np.asarray(respiratoryTimeSeries, dtype=float).copy()
            # interpolatedTroughs = np.asarray(respiratoryTimeSeries, dtype=float).copy()

            # Safety net: even with good anchors, extreme baseline drift could
            # still leave the lines too close (or crossed) somewhere in the
            # overlap. Clip so peaks stay comfortably above troughs everywhere,
            # using the same margin as the search above.
            lo = max(p_before, t_before)
            hi = min(p_after, t_after)
            if hi > lo:
                idx = slice(lo, hi + 1)
                gap = interpolatedPeaks[idx] - interpolatedTroughs[idx]
                violation = gap < margin
                if np.any(violation):
                    shortfall = margin - gap[violation]
                    interpolatedPeaks[idx][violation] += shortfall / 2
                    interpolatedTroughs[idx][violation] -= shortfall / 2

            if not (before_ok and after_ok):
                # Nothing clean enough was found nearby even after searching
                # outward — worth flagging for a human to sanity-check.
                print(f'Warning: no clean peak/trough pair with sufficient '
                      f'amplitude found near region {bad_region}; used best '
                      f'available anchors and clipped to margin.')
                
    # Write out a plot of the corrected time series with green peaks (to show
    # the corrections) and bad regions in pink
    writeCorrectedRespiratoryResultsToFiles(respiratoryTimeSeries, 
                respiratoryPeaks, respiratoryTroughs, outlier_ts_ranges, 
                added_peaks, added_troughs, OutDir, samp_freq,
                interpolatedPeaks, interpolatedTroughs, append=append)
    
    return respiratoryPeaks, respiratoryTroughs
    
def writeCorrectedRespiratoryResultsToFiles(respiratoryTimeSeries, 
                respiratoryPeaks, respiratoryTroughs, outlier_ts_ranges, 
                added_peaks, added_troughs, OutDir, 
                samp_freq, interpolatedPeaks, interpolatedTroughs, append="LECW"):
    
    print('Write corrected respiratory results to files')

    # Create output directory if it doesn't already exist
    if OutDir[-1] == '/':
        OutDir = OutDir[:-1]
    Path(OutDir).mkdir(parents=True, exist_ok=True)
    
    # Write corrected cardiac peaks to file.
    print('OutDir = '+OutDir)
    np.savetxt(OutDir + '/correctedRespiratoryPeaks_' + append + '_1D.txt', respiratoryPeaks, 
               fmt="%.2f")
                
    # append lets a caller (e.g. the Mahalanobis pipeline) route its output to
    # its own file instead of overwriting the clustering/LECW results.
    if append is not None:
        output_file_name = OutDir + '/correctedRespOutliersWithPeaks_' + append + '.pdf'
    elif useClustering:
        output_file_name = OutDir + '/correctedRespOutliersWithPeaks_clustering.pdf'
    else:
        output_file_name = OutDir + '/correctedRespOutliersWithPeaks_LECW.pdf'

    (
     respiratoryPeakVals, 
     respiratoryTroughVals,
     ) = outputCorrectedRespiratoryPlots(respiratoryTimeSeries, respiratoryPeaks, 
                    respiratoryTroughs, samp_freq, added_peaks, 
                    added_troughs, outlier_ts_ranges, 
                    output_file_name, interpolatedPeaks, interpolatedTroughs)
                                         
def writeRespiratoryLECWvMahalonobisToFile(respiratoryTimeSeries, 
            LECW_peaks, LECW_troughs, Mahalanobis_peaks, Mahalanobis_troughs, 
            LECW_anomalyRanges, Mahalanobis_anomalyRanges, 
            output_file_name, samp_freq,  offset=0):
    
    y = respiratoryTimeSeries
    x = np.arange(len(y))
    x_scaled = x / samp_freq
    global_ymax = np.max(y)
    global_ymin = np.min(y)
    points_per_row = 3000
    num_rows = int(np.ceil(len(y) / points_per_row))
    LECW_peaks_scaled = np.array(LECW_peaks) / samp_freq
    LECW_troughs_scaled = np.array(LECW_troughs) / samp_freq
    LECW_peakVals = respiratoryTimeSeries[np.round(LECW_peaks).astype(int)]
    LECW_troughVals = respiratoryTimeSeries[np.round(LECW_troughs).astype(int)]
    Mahalanobis_peaks_scaled = np.array(Mahalanobis_peaks) / samp_freq
    Mahalanobis_troughs_scaled = np.array(Mahalanobis_troughs) / samp_freq
    Mahalanobis_peakVals = respiratoryTimeSeries[np.round(Mahalanobis_peaks).astype(int)]
    Mahalanobis_troughVals = respiratoryTimeSeries[np.round(Mahalanobis_troughs).astype(int)]

    # Evenly divide THIS frame's length into num_rows equal-width chunks,
    # so the frame's full range is used with no leftover/short row.
    boundaries = np.round(np.linspace(0, len(y), num_rows + 1)).astype(int)
    
    if num_rows >= 100:
        first_row = 50
        rows_to_plot = num_rows - first_row
    else:
        first_row = 0
        rows_to_plot = num_rows
    
    fig, axes = plt.subplots(rows_to_plot, 1, figsize=(12, 2.5*rows_to_plot), sharex=False)
    if rows_to_plot == 1:
        axes = [axes]
    
    # ...
    
    for row in range(first_row, num_rows):
        local_start = boundaries[row]
        local_end = boundaries[row + 1]
        start = local_start + offset
        end = local_end + offset
        ax = axes[row - first_row]   # <-- shifted index        
        ax.plot(x_scaled[local_start:local_end], y[local_start:local_end],
                linewidth=0.5, solid_capstyle='butt', solid_joinstyle='miter', color="black")
        ax.plot(Mahalanobis_peaks_scaled, Mahalanobis_peakVals, "ro")
        ax.plot(Mahalanobis_troughs_scaled, Mahalanobis_troughVals, "bo")
        ax.plot(LECW_peaks_scaled, LECW_peakVals, "mo", markerfacecolor='none')
        ax.plot(LECW_troughs_scaled, LECW_troughVals, "go", markerfacecolor='none')
        for band_start, band_end in LECW_anomalyRanges:
            if band_end <= start or band_start >= end:
                continue
            ax.axvspan(max(band_start, start)/samp_freq, min(band_end, end)/samp_freq,
                       color='green', alpha=0.15)
        for bandrange in Mahalanobis_anomalyRanges:
            if bandrange[1] <= start or bandrange[0] >= end:
                continue
            ax.axvspan(max(bandrange[0], start)/samp_freq, min(bandrange[1], end)/samp_freq,
                       color='red', alpha=0.15)
        ax.set_xlim(x_scaled[local_start], x_scaled[local_end - 1])
        ax.set_ylim(global_ymin, global_ymax)
        ax.set_ylabel("Respiratory Amplitude")
    print('Set axes and save plot to file')
    axes[-1].set_xlabel("Time (minutes)")
    plt.tight_layout()
    plt.savefig(output_file_name)
    plt.show()

                                         
def plotCorrectedRespiratoryImage(output_file_name, num_rows,
                                   x_scaled, y,
                                   x_peaks_scaled, y_peaks,
                                   x_troughs_scaled, y_troughs,
                                   respiratoryPeaks_scaled, respiratoryTroughs_scaled,
                                   peakVals, troughVals,
                                   addedPeaks_scaled, addedTroughs_scaled,
                                   addedPeakVals, addedTroughVals,
                                   outlier_ts_ranges, troughPeakMismatchRanges,
                                   samp_freq, offset=0):

    def valuesOutsideOutliers(x_pts, vals):
        """Keep only vals whose x-position (already in scaled/time units)
        does not fall inside any outlier range (converted from sample-index
        ranges to the same time units via samp_freq)."""
        x_pts = np.asarray(x_pts)
        vals = np.asarray(vals)
        if x_pts.size == 0:
            return vals
        mask = np.ones(len(x_pts), dtype=bool)
        for band_start, band_end in outlier_ts_ranges:
            band_start_t = band_start / samp_freq
            band_end_t = band_end / samp_freq
            mask &= ~((x_pts >= band_start_t) & (x_pts <= band_end_t))
        return vals[mask]

    # Gather all peak/trough values (real + added), excluding outlier regions
    peak_vals_clean = np.concatenate([
        valuesOutsideOutliers(respiratoryPeaks_scaled, peakVals),
        valuesOutsideOutliers(addedPeaks_scaled, addedPeakVals),
    ])
    trough_vals_clean = np.concatenate([
        valuesOutsideOutliers(respiratoryTroughs_scaled, troughVals),
        valuesOutsideOutliers(addedTroughs_scaled, addedTroughVals),
    ])

    if peak_vals_clean.size == 0 or trough_vals_clean.size == 0:
        global_ymax = np.max(y)
        global_ymin = np.min(y)
    else:
        global_ymax = np.max(peak_vals_clean)
        global_ymin = np.min(trough_vals_clean)

    fig, axes = plt.subplots(num_rows, 1, figsize=(12, 2.5*num_rows), sharex=False)
    if num_rows == 1:
        axes = [axes]
    windowTitle = 'Corrected Respiratory Peaks ('+output_file_name+')'
    fig.canvas.manager.set_window_title(windowTitle)

    # Evenly divide THIS frame's length into num_rows equal-width chunks,
    # so the frame's full range is used with no leftover/short row.
    boundaries = np.round(np.linspace(0, len(y), num_rows + 1)).astype(int)

    for row in range(num_rows):
        local_start = boundaries[row]
        local_end = boundaries[row + 1]
        # global-index equivalents, for band comparisons/plotting
        start = local_start + offset
        end = local_end + offset
        ax = axes[row]
        ax.plot(x_peaks_scaled[local_start:local_end], y_peaks[local_start:local_end],
                linewidth=0.5, solid_capstyle='butt', solid_joinstyle='miter', color="magenta")
        ax.plot(x_troughs_scaled[local_start:local_end], y_troughs[local_start:local_end],
                linewidth=0.5, solid_capstyle='butt', solid_joinstyle='miter', color="green")
        ax.plot(x_scaled[local_start:local_end], y[local_start:local_end],
                linewidth=0.5, solid_capstyle='butt', solid_joinstyle='miter', color="black")
        ax.plot(respiratoryPeaks_scaled, peakVals, "ro")
        ax.plot(respiratoryTroughs_scaled, troughVals, "bo")
        ax.plot(addedPeaks_scaled, addedPeakVals, "mo")
        ax.plot(addedTroughs_scaled, addedTroughVals, "go")
        for band_start, band_end in outlier_ts_ranges:
            if band_end <= start or band_start >= end:
                continue
            ax.axvspan(max(band_start, start)/samp_freq, min(band_end, end)/samp_freq,
                       color='red', alpha=0.15)
        for bandrange in troughPeakMismatchRanges:
            if bandrange[1] <= start or bandrange[0] >= end:
                continue
            ax.axvspan(max(bandrange[0], start)/samp_freq, min(bandrange[1], end)/samp_freq,
                       color='blue', alpha=0.15)
        ax.set_xlim(x_scaled[local_start], x_scaled[local_end - 1])
        ax.set_ylim(global_ymin, global_ymax)
        ax.set_ylabel("Respiratory Amplitude")
    print('Set axes and save plot to file')
    axes[-1].set_xlabel("Time (minutes)")
    plt.tight_layout()
    plt.savefig(output_file_name)
    plt.show()

    
def outputCorrectedRespiratoryPlots(respiratoryTimeSeries, respiratoryPeaks,
                      respiratoryTroughs, samp_freq, added_peaks,
                      added_troughs, outlier_ts_ranges,
                      output_file_name, interpolatedPeaks, interpolatedTroughs):
    y = respiratoryTimeSeries
    x = np.arange(len(y))
    x_scaled = x / samp_freq
    y_peaks = interpolatedPeaks
    x_peaks_scaled = x_scaled
    y_troughs = interpolatedTroughs
    x_troughs_scaled = x_scaled
    respiratoryPeaks_scaled = np.array(respiratoryPeaks) / samp_freq
    respiratoryTroughs_scaled = np.array(respiratoryTroughs) / samp_freq
    addedPeaks_scaled = np.array(added_peaks) / samp_freq
    addedTroughs_scaled = np.array(added_troughs) / samp_freq
    print('Limit length of each row for clarity')
    points_per_row = 3000   # target only, used to decide row/image counts
    num_rows = int(np.ceil(len(y) / points_per_row))
    if respiratoryPeaks.dtype != int:
        respiratoryPeaks = respiratoryPeaks.astype(int)
    respiratoryTimeSeries = np.array(respiratoryTimeSeries)
    respiratoryPeaks = np.array(respiratoryPeaks)
    peakVals = respiratoryTimeSeries[respiratoryPeaks]
    respiratoryTroughs = np.array(respiratoryTroughs)
    troughVals = respiratoryTimeSeries[respiratoryTroughs.astype(int)]
    addedPeakVals = [interpolatedPeaks[round(v)] for v in added_peaks]
    addedTroughVals = [interpolatedTroughs[round(v)] for v in added_troughs]
    common_args = dict(
        respiratoryPeaks_scaled=respiratoryPeaks_scaled,
        respiratoryTroughs_scaled=respiratoryTroughs_scaled,
        peakVals=peakVals, troughVals=troughVals,
        addedPeaks_scaled=addedPeaks_scaled, addedTroughs_scaled=addedTroughs_scaled,
        addedPeakVals=addedPeakVals, addedTroughVals=addedTroughVals,
        outlier_ts_ranges=outlier_ts_ranges,
        troughPeakMismatchRanges=troughPeakMismatchRanges,
        samp_freq=samp_freq,
    )
    if num_rows <= MAX_ROWS_PER_IMAGE:   # Whole time series in one image
        plotCorrectedRespiratoryImage(output_file_name, num_rows,
                                       x_scaled, y, x_peaks_scaled, y_peaks,
                                       x_troughs_scaled, y_troughs, **common_args)
    else:                                # Split time series among several images
        print('******* Num rows = ', num_rows)
        rows_per_image = MAX_ROWS_PER_IMAGE
        points_per_image = points_per_row * rows_per_image
        num_full_images = num_rows // rows_per_image   # floor, not round
        for image in range(num_full_images):    # Full images
            offset = image * points_per_image
            start, end = offset, offset + points_per_image
            imageFileName = output_file_name[:-4] + "_image_" + str(image) + ".pdf"
            plotCorrectedRespiratoryImage(
                imageFileName, rows_per_image,
                x_scaled[start:end], y[start:end],
                x_peaks_scaled[start:end], y_peaks[start:end],
                x_troughs_scaled[start:end], y_troughs[start:end],
                offset=offset, **common_args
            )
        if num_full_images * points_per_image < len(y):   # Partial image
            image = num_full_images
            offset = image * points_per_image
            start, end = offset, offset + points_per_image
            imageFileName = output_file_name[:-4] + "_image_" + str(image) + ".pdf"
            remaining_points = len(y) - offset
            partial_num_rows = int(np.ceil(remaining_points / points_per_row))
            plotCorrectedRespiratoryImage(
                imageFileName, partial_num_rows,
                x_scaled[start:end], y[start:end],
                x_peaks_scaled[start:end], y_peaks[start:end],
                x_troughs_scaled[start:end], y_troughs[start:end],
                offset=offset, **common_args
            )
    return (peakVals, troughVals)
    
    
def makeCorrectedCardiacTimeSeries(cardiacTimeSeries, cardiacPeaks, 
                                   outlier_ts_ranges, OutDir, samp_freq,
                                   moveToLocalPeaks):
    
    orig = np.array(cardiacPeaks).copy() 
    
    # Keep separate list of new points to display added points in green.
    added_points = []
    
    # Merge overlapping peaks
    merged_outlier_ts_ranges = merge_ranges(outlier_ts_ranges)
    
    print('cardiac correction: %d ranges -> %d merged' % (
      len(outlier_ts_ranges), len(merged_outlier_ts_ranges)))
    
    # In every region identified as bad
    for bad_region in merged_outlier_ts_ranges:
    
        # peaks before and after bad region
        idx_start = np.searchsorted(cardiacPeaks, bad_region[0])
        idx_end   = np.searchsorted(cardiacPeaks, bad_region[1])
        
        before = cardiacPeaks[idx_start-1] if idx_start > 0 else None
        after  = cardiacPeaks[idx_end] if idx_end < len(cardiacPeaks) else None
        
        if before is None or after is None:
            print('  skipped region', bad_region, '(touches recording edge)')
            continue
        
        # Use local RR intervals
        rr_before = np.diff(cardiacPeaks[max(0, idx_start-5):idx_start])
        rr_after  = np.diff(cardiacPeaks[idx_end:idx_end+6])
        
        # Remove cardiac peaks in bad region
        cardiacPeaks = cardiacPeaks[(cardiacPeaks <= before) | (cardiacPeaks >= after)]
        
        # Local estimate of beat interval
        local_rr = np.median(np.concatenate((rr_before, rr_after)))
        
        # Estimate number of missing beats
        N_p = round((after - before) / local_rr)
        
        if N_p < 1:
            print('  skipped region', bad_region, '(N_p < 1)')
            continue
        
        # Phase interpolation
        new_peaks = np.linspace(before, after, N_p+1)[1:-1]
        
        local_rr = np.median(np.concatenate((rr_before, rr_after)))
        N_p = round((after - before) / local_rr)
        if N_p < 1:
            print('  skipped region', bad_region, '(N_p < 1)')
            continue

        # Remove cardiac peaks in bad region (only now that we will replace them)
        cardiacPeaks = cardiacPeaks[(cardiacPeaks <= before) | (cardiacPeaks >= after)]        
        
        if moveToLocalPeaks:
            # Refine interpolated peaks by moving them to the nearest local maximum.
            # Search only a small window around each interpolated location.
            search_radius = max(1, int(0.05 * samp_freq))    # ±50 ms
    
            adjusted_peaks = []
    
            for peak in new_peaks:
    
                peak = int(round(peak))
    
                left = max(0, peak - search_radius)
                right = min(len(cardiacTimeSeries)-1,
                            peak + search_radius)
    
                segment = cardiacTimeSeries[left:right+1]
    
                adjusted_peak = left + np.argmax(segment)
    
                adjusted_peaks.append(adjusted_peak)
            
            added_points.extend(np.round(adjusted_peaks).astype(int))
            
        else:
            added_points.extend(np.round(new_peaks).astype(int))
            
            # Form s atraight clothesline between the good peaks on either side
            cardiacTimeSeries[before+1:after] = np.linspace(
                cardiacTimeSeries[before],
                cardiacTimeSeries[after],
                after - before + 1
            )[1:-1]
            

        
    # Write out a plot of the corrected time series with green peaks (to show
    # the corrections) and bad regions in pink
    writeCorrectedCardiacPeaks(cardiacTimeSeries, cardiacPeaks, 
                outlier_ts_ranges, added_points, OutDir, samp_freq)
    
    # Merge added peaks into peak list
    # cardiacPeaks.extend(np.round(added_points).astype(int))
    cardiacPeaks = np.concatenate((
        cardiacPeaks,
        np.round(added_points).astype(int)
    ))
    cardiacPeaks = np.sort(cardiacPeaks)
    
    print('cardiac correction summary: %d peaks added, %d original peaks gone, '
              '%d output peaks not in original; moveToLocalPeaks=%s, samp_freq=%s' % (
              len(added_points),
              len(np.setdiff1d(orig, cardiacPeaks)),
              len(np.setdiff1d(cardiacPeaks, orig)),
              moveToLocalPeaks, samp_freq))
        
    # Return modified peaks
    return cardiacPeaks
    
def writeCorrectedCardiacPeaks(cardiacTimeSeries, cardiacPeaks, 
            outlier_ts_ranges, added_points, OutDir, samp_freq):
    
    print('Write cardiac results to files')

    # Create output directory if it doesn't already exist
    if OutDir[-1] == '/':
        OutDir = OutDir[:-1]
    Path(OutDir).mkdir(parents=True, exist_ok=True)
    
    # Write corrected cardiac peaks to file.
    print('OutDir = '+OutDir)
    np.savetxt(OutDir + '/correctedCardiacPeaks_1D.txt', cardiacPeaks, fmt="%.2f")
                
    if useClustering:
        output_file_name = OutDir + '/correctedCardiacOutliersWithPeaks_clustering.pdf'
    else:
        output_file_name = OutDir + '/correctedCardiacOutliersWithPeaks_LECW.pdf'

    outputCorrectedCardiacPlots(cardiacTimeSeries, cardiacPeaks, samp_freq,
                           added_points,
                           outlier_ts_ranges, 
                           output_file_name)
    
def plotCorrectedCardiacImage(output_file_name, num_rows, points_per_row,
                               x_scaled, y,
                               cardiacPeaks_scaled, peakVals,
                               addedPeaks_scaled, addedPeakVals,
                               outlier_ts_ranges, samp_freq, offset=0):

    fig, axes = plt.subplots(num_rows, 1, figsize=(12, 2.5*num_rows), sharex=False)
    if num_rows == 1:
        axes = [axes]

    windowTitle = 'Corrected Cardiac Peaks ('+output_file_name+')'
    fig.canvas.manager.set_window_title(windowTitle)

    for row in range(num_rows):
        local_start = row * points_per_row
        local_end = min((row + 1) * points_per_row, len(y))
        # global-index equivalents, for band comparisons/plotting
        start = local_start + offset
        end = local_end + offset

        ax = axes[row]

        ax.plot(
            x_scaled[local_start:local_end],
            y[local_start:local_end],
            linewidth=0.5,
            solid_capstyle='butt',
            solid_joinstyle='miter',
            color="black"
        )

        ax.plot(cardiacPeaks_scaled, peakVals, "bo")
        ax.plot(addedPeaks_scaled, addedPeakVals, "r+")

        for band_start, band_end in outlier_ts_ranges:
            if band_end <= start or band_start >= end:
                continue
            ax.axvspan(
                max(band_start, start) / samp_freq,
                min(band_end, end) / samp_freq,
                color='red',
                alpha=0.15
            )

        ax.set_xlim(x_scaled[local_start], x_scaled[local_end - 1])
        ax.set_ylabel("ECG Amplitude")

    print('Set axes and save plot to file')
    axes[-1].set_xlabel("Time (minutes)")
    plt.tight_layout()
    plt.savefig(output_file_name)
    plt.show()


def outputCorrectedCardiacPlots(cardiacTimeSeries, cardiacPeaks, samp_freq,
                       added_points,
                       outlier_ts_ranges,
                       output_file_name):

    y = cardiacTimeSeries
    x = np.arange(len(y))
    x_scaled = x / samp_freq
    cardiacPeaks_scaled = np.array(cardiacPeaks) / samp_freq
    addedPeaks_scaled = np.array(added_points) / samp_freq

    print('Limit length of each row for clarity')
    points_per_row = 3000
    num_rows = int(np.ceil(len(y) / points_per_row))

    if cardiacPeaks.dtype != int:
        cardiacPeaks = cardiacPeaks.astype(int)

    peakVals = cardiacTimeSeries[cardiacPeaks]
    addedPeakVals = cardiacTimeSeries[added_points]

    common_args = dict(
        cardiacPeaks_scaled=cardiacPeaks_scaled,
        peakVals=peakVals,
        addedPeaks_scaled=addedPeaks_scaled,
        addedPeakVals=addedPeakVals,
        outlier_ts_ranges=outlier_ts_ranges,
        samp_freq=samp_freq,
    )

    if num_rows <= MAX_ROWS_PER_IMAGE:   # Whole time series in one image
        plotCorrectedCardiacImage(output_file_name, num_rows, points_per_row,
                                   x_scaled, y, **common_args)
    else:                                # Split time series among several images
        print('******* Num rows = ', num_rows)
        rows_per_image = MAX_ROWS_PER_IMAGE
        points_per_image = points_per_row * rows_per_image
        num_full_images = num_rows // rows_per_image   # floor, not round

        for image in range(num_full_images):    # Full images
            offset = image * points_per_image
            start, end = offset, offset + points_per_image
            imageFileName = output_file_name[:-4] + "_image_" + str(image) + ".pdf"
            plotCorrectedCardiacImage(
                imageFileName, rows_per_image, points_per_row,
                x_scaled[start:end], y[start:end],
                offset=offset, **common_args
            )

        if num_full_images * points_per_image < len(y):   # Partial image
            image = num_full_images
            offset = image * points_per_image
            start, end = offset, offset + points_per_image
            imageFileName = output_file_name[:-4] + "_image_" + str(image) + ".pdf"
            remaining_points = len(y) - offset
            partial_num_rows = int(np.ceil(remaining_points / points_per_row))
            plotCorrectedCardiacImage(
                imageFileName, partial_num_rows, points_per_row,
                x_scaled[start:end], y[start:end],
                offset=offset, **common_args
            )
    
def correctRespiratoryBijectivity(respiratoryPeaks, respiratoryTroughs):
    
    # Build valid respiratory cycles
    valid_cycles = []
    
    # Impose bijectivity on peaks and troughs    
    events = sorted(
        [(x,'P') for x in respiratoryPeaks] +
        [(x,'T') for x in respiratoryTroughs],
        key=lambda x: x[0]
    )
    
    respiratoryPeaks = np.asarray(respiratoryPeaks)
    respiratoryTroughs = np.asarray(respiratoryTroughs)

    for i in range(len(respiratoryPeaks)-1):
    
        p1 = respiratoryPeaks[i]
        p2 = respiratoryPeaks[i+1]
    
        troughs = respiratoryTroughs[
            (respiratoryTroughs > p1) &
            (respiratoryTroughs < p2)
        ]
    
        if len(troughs) == 1:
            valid_cycles.append(
                (p1, troughs[0], p2)
            )
        
    # calculate respiratory phase once
    peak_to_trough = []
    trough_to_peak = []
    
    for p1,t,p2 in valid_cycles:
        peak_to_trough.append(t-p1)
        trough_to_peak.append(p2-t)
        
    if len(valid_cycles) > 0:
    
        frac = np.median(
            np.array(peak_to_trough) /
            (np.array(peak_to_trough)+np.array(trough_to_peak))
        )
    
    else:
        frac = 0.5   # fallback: trough halfway between peaks    
   
    # Identify lack of bijectivity on peaks and troughs
    events = sorted(
        [(x,'P') for x in respiratoryPeaks] +
        [(x,'T') for x in respiratoryTroughs],
        key=lambda x: x[0]
    )
    
    # Identify  double peaks and double troughs
    bad_events = []
    for i in range(len(events)-1):
        if events[i][1] == events[i+1][1]:
            bad_events.append(events[i:i+2])
    
    # Record peaks and troughs to add
    added_peaks = []
    added_troughs = []
    for i in range(len(events)-1):
    
        x1, type1 = events[i]
        x2, type2 = events[i+1]
    
        if type1 == type2:
    
            if type1 == 'P':
                # PP: missing trough
                trough = round(x1 + frac*(x2-x1))
                added_troughs.append(trough)
    
            else:
                # TT: missing peak
                # approximate inverse phase
                peak = round(x1 - frac*(x1-x2))
                added_peaks.append(peak)
    
    # Add peaks to list of respiratory peaks
    respiratoryPeaks = np.sort(
        np.concatenate((respiratoryPeaks, added_peaks))
    )
    
    # Add troughs to list of respiratory troughs
    respiratoryTroughs = np.sort(
        np.concatenate((respiratoryTroughs, added_troughs))
    )
    
    return(
        respiratoryPeaks,
        respiratoryTroughs,
        added_peaks,
        added_troughs
        )

def dsplayBijectivityCcorrection(OutDir, respiratoryTimeSeries, respiratoryPeaks, 
                        respiratoryTroughs, added_peaks, added_troughs, samp_freq):
    
    output_file_name = OutDir + '/BijectivityCcorrection.pdf'
                
    y = respiratoryTimeSeries              # length 
    x = np.arange(len(y))             # original index
    x_scaled = x / samp_freq          # scaled index
    y_peaks = respiratoryTimeSeries              # length 
    x_peaks = np.arange(len(y))             # original index
    x_peaks_scaled = x / samp_freq          # scaled index
    y_troughs = respiratoryTimeSeries              # length 
    x_troughs = np.arange(len(y))             # original index
    x_troughs_scaled = x / samp_freq          # scaled index
    
    respiratoryPeaks_scaled = np.array(respiratoryPeaks) / samp_freq
    respiratoryTroughs_scaled = np.array(respiratoryTroughs) / samp_freq
    addedPeaks_scaled = np.array(added_peaks) / samp_freq
    addedTroughs_scaled = np.array(added_troughs) / samp_freq

    # Limit length of each row for clarity
    print('Limit length of each row for clarity')
    # points_per_row = 3000             
    points_per_row = 3000000/len(respiratoryPeaks)             
    num_rows = min(20, int(np.ceil(len(y) / points_per_row)))

    fig, axes = plt.subplots(num_rows, 1, figsize=(12, 2.5*num_rows), sharex=False)
    if num_rows == 1:
        axes = [axes]

    #set window title
    windowTitle = 'Respiratory Bijectivity Correction ('+output_file_name+')'
    fig.canvas.manager.set_window_title(windowTitle)

    # Ensure index array is of integer type
    if respiratoryPeaks.dtype!=int:
        respiratoryPeaks = respiratoryPeaks.astype(int)
      
    # Get peak and trough values
    respiratoryTimeSeries = np.array(respiratoryTimeSeries)
    respiratoryPeaks = np.array(respiratoryPeaks)
    peakVals = respiratoryTimeSeries[respiratoryPeaks]
    respiratoryTroughs = np.array(respiratoryTroughs)
    troughVals = respiratoryTimeSeries[respiratoryTroughs.astype(int)]    
    addedPeakVals = [respiratoryTimeSeries[round(x)] for x in added_peaks]
    addedTroughVals = [respiratoryTimeSeries[round(x)] for x in added_troughs]

    # Output rows
    for row in range(num_rows):

        start = round(row * points_per_row)
        end = round(min((row + 1) * points_per_row, len(y)))
    
        ax = axes[row]
    
        # --- plot scaled x for peaks ---
        ax.plot(
            x_peaks_scaled[start:end],
            y_peaks[start:end],
            linewidth=0.5,
            solid_capstyle='butt',
            solid_joinstyle='miter',
            color="magenta"
        )
    
        # --- plot scaled x for troughs ---
        ax.plot(
            x_troughs_scaled[start:end],
            y_troughs[start:end],
            linewidth=0.5,
            solid_capstyle='butt',
            solid_joinstyle='miter',
            color="green"
        )
    
        # --- plot scaled x ---
        ax.plot(
            x_scaled[start:end],
            y[start:end],
            linewidth=0.5,
            solid_capstyle='butt',
            solid_joinstyle='miter',
            color="black"
        )
    
        # Peaks and troughs
        ax.plot(respiratoryPeaks_scaled, peakVals, "ro")
        ax.plot(respiratoryTroughs_scaled, troughVals, "bo")

        # Added peaks and troughs
        ax.plot(addedPeaks_scaled, addedPeakVals, "mo")
        ax.plot(addedTroughs_scaled, addedTroughVals, "go")
    
        # --- Draw generically bad regions bands (also scaled) ---
        for bandrange in troughPeakMismatchRanges:
            # print("DEBUG:", bandrange)
            if bandrange[1] <= start or bandrange[0] >= end:
                continue
            ax.axvspan(
                max(bandrange[0], start) / samp_freq,
                min(bandrange[1], end) / samp_freq,
                color='blue',
                alpha=0.15
            )
        # --- scaled limits ---
        ax.set_xlim(x_scaled[start], x_scaled[end - 1])
        ax.set_ylim(min(y[start:end]), 
                    max(y[start:end]))
        ax.set_ylabel("Respiratory Amplitude")

    # Set axes and save plot to file
    print('Set axes and save plot to file')
    ax.set_xlabel(f"Time (minutes)")
    axes[-1].set_xlabel("Time (minutes)")
    plt.tight_layout()

    plt.savefig(output_file_name)
    plt.show()
    
def plotRespiratoryImage(output_file_name, num_rows, x_scaled,
                          y, respiratoryPeaks_scaled, respiratoryTroughs_scaled,
                          peakVals, troughVals, outlier_ts_ranges, samp_freq,
                          offset=0):
    fig, axes = plt.subplots(num_rows, 1, figsize=(12, 2.5*num_rows), sharex=False)
    if num_rows == 1:
        axes = [axes]
    windowTitle = 'Respiratory ('+output_file_name+')'
    fig.canvas.manager.set_window_title(windowTitle)

    # Equal-width rows within THIS frame only; other frames compute their
    # own boundaries independently, so widths can differ frame-to-frame.
    boundaries = np.round(np.linspace(0, len(y), num_rows + 1)).astype(int)

    for row in range(num_rows):
        local_start = boundaries[row]
        local_end = boundaries[row + 1]
        start = local_start + offset
        end = local_end + offset
        ax = axes[row]
        ax.plot(
            x_scaled[local_start:local_end],
            y[local_start:local_end],
            linewidth=0.5,
            solid_capstyle='butt',
            solid_joinstyle='miter',
            color="black"
        )
        ax.plot(respiratoryPeaks_scaled, peakVals, "ro")
        ax.plot(respiratoryTroughs_scaled, troughVals, "bo")
        for band_start, band_end in outlier_ts_ranges:
            if band_end <= start or band_start >= end:
                continue
            ax.axvspan(max(band_start, start) / samp_freq, min(band_end, end) / samp_freq,
                       color='red', alpha=0.15)
        for bandrange in troughPeakMismatchRanges:
            if bandrange[1] <= start or bandrange[0] >= end:
                continue
            ax.axvspan(max(bandrange[0], start) / samp_freq, min(bandrange[1], end) / samp_freq,
                       color='blue', alpha=0.15)
        ax.set_xlim(x_scaled[local_start], x_scaled[local_end - 1])
        ax.set_ylabel("Respiratory Amplitude")

    print('Set axes and save plot to file')
    axes[-1].set_xlabel("Time (minutes)")
    plt.tight_layout()
    plt.savefig(output_file_name)
    plt.show()
    
def extract_cardiac_metrics(peaks, signal, fs):
    """
    Extracts 8 optimized, detrended metrics from cardiac peak data.
    Ensures that all cycles up to the final peak are fully evaluated.
    """
    N = len(peaks)
    features = []
    feature_peak_idx = []   # BUGFIX: explicit row -> original peak index map

    # Pre-calculate detrended heights for all peaks
    detrended_heights = np.zeros(N)
    for i in range(N):
        idx = int(round(peaks[i]))
        idx_start = int(round(peaks[max(0, i-1)]))
        segment = signal[idx_start:idx+1] if idx > idx_start else [signal[idx]]
        detrended_heights[i] = signal[idx] - np.min(segment)

    # FIX 1: Run loop up to N-1 to ensure the final intervals are fully captured!
    for i in range(1, N - 1):
        idx_prev = int(round(peaks[i-1]))
        idx_curr = int(round(peaks[i]))
        idx_next = int(round(peaks[i+1]))
        
        # 1. Peak Interval (in seconds)
        interval = (idx_curr - idx_prev) / fs
        
        # 2. DETRENDED Relative Peak Height
        height = detrended_heights[i]
        
        # 3. Peak Width (FWHM)
        between_peaks_segment = signal[idx_prev:idx_curr]
        preceding_trough_idx = idx_prev + np.argmin(between_peaks_segment)
        cycle = signal[preceding_trough_idx:idx_curr+1]
        
        if len(cycle) < 3:
            # BUGFIX: previously this silently skipped the row, which desynced
            # every later row index from its true peak index (row k stopped
            # equaling peak k+1). That misalignment compounds with every
            # further skip, so anomalies detected later in the recording get
            # attributed to the wrong peak / wrong time window.
            # Skipping the row is fine, as long as we never skip *recording*
            # which peak the next appended row belongs to.
            continue
            
        peak_val = signal[idx_curr]
        baseline_val = signal[preceding_trough_idx]
        half_max = baseline_val + (peak_val - baseline_val) / 2.0
        above_half_max = np.where(cycle >= half_max)[0]
        
        if len(above_half_max) > 0:
            width = (above_half_max[-1] - above_half_max[0]) / fs
            peak_loc_in_cycle = len(cycle) - 1
            symmetry = (peak_loc_in_cycle - above_half_max[0]) / max(1, above_half_max[-1] - peak_loc_in_cycle)
        else:
            width = 0.0
            symmetry = 1.0
            
        # 4. Height difference relative to left neighbor
        diff_left = detrended_heights[i] - detrended_heights[i-1]
        
        # 5. Height difference relative to right neighbor
        diff_right = detrended_heights[i] - detrended_heights[i+1]
            
        # 6. Local interval symmetry ratio
        next_interval = (idx_next - idx_curr) / fs
        interval_ratio = interval / max(0.01, next_interval)
        
        # 7. Local Height Variance proxy
        local_height_std = np.std([detrended_heights[i-1], detrended_heights[i], detrended_heights[i+1]])
            
        features.append([interval, height, width, symmetry, diff_left, 
                         diff_right, interval_ratio, local_height_std])
        feature_peak_idx.append(i)   # BUGFIX: record which peak this row is for
        
    return np.array(features), np.array(feature_peak_idx, dtype=int)

def calculate_robust_local_mahalanobis(X, window_size=60):
    N = len(X)
    distances = np.zeros(N)
    
    for i in range(N):
        start = max(0, i - window_size // 2)
        end = min(N, i + window_size // 2)
        local_window = X[start:end]
        
        local_mean = np.median(local_window, axis=0)
        
        diffs = local_window - local_mean
        euclidean_norms = np.linalg.norm(diffs, axis=1)
        
        # RESTORED: Use 75% to ensure a healthy population size for covariance tracking
        clean_indices = euclidean_norms < np.percentile(euclidean_norms, 75)
        clean_window = local_window[clean_indices]
        
        if len(clean_window) < 5:
            clean_window = local_window
            
        local_cov = np.cov(clean_window, rowvar=False)
        local_inv_cov = np.linalg.pinv(local_cov)
        
        diff = X[i] - local_mean
        distances[i] = np.sqrt(diff @ local_inv_cov @ diff)
        
    return distances

def calculate_local_mahalanobis(X, window_size=60):
    N = len(X)
    distances = np.zeros(N)
    for i in range(N):
        # Center the window around the current peak index i
        start = max(0, i - window_size // 2)
        end = min(N, i + window_size // 2)
        
        local_window = X[start:end]
        local_mean = np.mean(local_window, axis=0)
        local_cov = np.cov(local_window, rowvar=False)
        local_inv_cov = np.linalg.pinv(local_cov)
        
        diff = X[i] - local_mean
        distances[i] = np.sqrt(diff @ local_inv_cov @ diff)
    return distances

def calculate_mahalanobis_distance(X):
    """
    Computes the Mahalanobis Distance for a feature matrix X.
    Automatically handles differing units by scaling with inverse covariance.
    """
    # Calculate distribution parameters
    mean = np.mean(X, axis=0)
    cov = np.cov(X, rowvar=False)
    
    # Use pseudo-inverse (pinv) for maximum numerical stability against zero-variance
    inv_cov = np.linalg.pinv(cov) 
    
    # Vectorized calculation for fast computation
    diff = X - mean
    squared_mahalanobis = np.sum(diff @ inv_cov * diff, axis=1)
    
    return np.sqrt(squared_mahalanobis)

def extract_respiratory_metrics(peaks, troughs, signal, fs):
    """
    Extracts 4 unit-free metrics from respiratory cycles, incorporating
    local baseline correction using adjacent troughs.
    
    Parameters:
    - peaks: array of indices where breathing peaks occur
    - troughs: array of indices where breathing troughs occur
    - signal: 1D array of the raw respiratory time-series data
    - fs: sampling frequency of the signal (Hz)
    
    Returns:
    - Y: numpy array of shape (M, 4) containing the 4 feature metrics
    """
    N = min(len(peaks), len(troughs)) - 1
    features = []
    feature_peak_idx = []   # explicit row -> original peak index map (see cardiac fix)
    
    # We iterate through peaks that have both a preceding and succeeding trough
    # to accurately calculate your local average baseline condition.
    for i in range(1, N):
        idx_prev = round(peaks[i-1])
        idx_curr = round(peaks[i])
        idx_next = round(peaks[i+1])
        idx_prev_trough = round(troughs[i-1])
        idx_curr_trough = round(troughs[i])
        idx_next_trough = round(troughs[i+1])
        
        # Find the adjacent preceding and succeeding troughs
        pre_troughs = troughs[troughs < idx_curr]
        post_troughs = troughs[troughs > idx_curr]
        
        # Ensure the peak is safely nested between two troughs
        if len(pre_troughs) == 0 or len(post_troughs) == 0:
            continue
            
        t_pre_idx = round(pre_troughs[-1])   # Closest preceding trough
        t_post_idx = round(post_troughs[0])   # Closest succeeding trough
        
        # 1. Respiratory Interval (Breath-to-breath time from previous peak in seconds)
        if i > 0:
            interval = (idx_curr - peaks[i-1]) / fs
        else:
            # Fallback for the very first peak: use total breath cycle duration
            interval = (t_post_idx - t_pre_idx) / fs

        # 2. Relative Amplitude (Peak height minus mean height of adjacent troughs)
        v_pre = signal[t_pre_idx]
        v_post = signal[t_post_idx]
        baseline = (v_pre + v_post) / 2.0
        relative_amplitude = signal[idx_curr] - baseline
        
        # Isolate the current breathing cycle segment for morphological metrics
        cycle = signal[t_pre_idx:t_post_idx+1]
        if len(cycle) < 3:
            continue
            
        # 3. Breath Width (Full Width at Half Maximum relative to local baseline)
        half_max = baseline + (relative_amplitude / 2.0)
        above_half_max = np.where(cycle >= half_max)[0]
        
        if len(above_half_max) > 0:
            width = (above_half_max[-1] - above_half_max[0]) / fs
            
            # 4. Inspiratory-to-Expiratory (I:E) Ratio proxy
            # Samples from preceding trough to peak vs peak to succeeding trough
            peak_loc_in_cycle = idx_curr - t_pre_idx
            insp_samples = peak_loc_in_cycle
            exp_samples = t_post_idx - idx_curr
            ie_ratio = insp_samples / max(1, exp_samples)
        else:
            width = 0.0
            ie_ratio = 0.5 # standard physiological rest baseline default
            
        # 5. Difference from peak on left
        diff_left = signal[idx_curr] - signal[idx_prev]
            
        # 6. Difference from peak on right
        diff_right = signal[idx_curr] - signal[idx_next]
            
        # 7. Distance to peak on right
        dist2right = (idx_next - idx_curr) / fs
            
        # 8. Difference from trough to trough on left
        diff_trough_left = signal[idx_curr_trough] - signal[idx_prev_trough]
            
        # 9. Difference from trough to trough  right
        diff_trough_right = signal[idx_curr_trough] - signal[idx_next_trough]
            
        # 10. Distance from trough to trough on left
        dist2trough_left = (idx_curr_trough - idx_prev_trough) / fs
            
        # 11. Distance from trough to trough on right
        dist2trough_right = (idx_next_trough - idx_curr_trough) / fs
            
        features.append([interval, relative_amplitude, width, ie_ratio,
                        diff_left, diff_right, dist2right, diff_trough_left,
                        diff_trough_right, dist2trough_left, dist2trough_right])
        feature_peak_idx.append(i)   # record which peak this row is for
        
    return np.array(features), np.array(feature_peak_idx, dtype=int)

def detect_deep_trough_artifacts(signal, peaks, troughs, half_window=15,
                                 kappa=4.0, min_excess_frac=0.5,
                                  global_half_window=150):
    """
    Flags troughs that are abnormally deep (sharp downward spikes).

    Each trough's DEPTH is measured against the peaks on either side of it:
        depth_j = mean(height of peak before, peak after) - trough height
    Peaks are barely affected by these spikes and drift together with the
    troughs, so depth is drift-free, and it is a per-trough quantity: a
    single deep trough moves it by its full size rather than by half (as in
    relative_amplitude) or by a term a windowed covariance can absorb.

    A trough is flagged when its depth exceeds the local median depth
    (+/- half_window troughs) by more than
        max(kappa * 1.4826 * MAD, min_excess_frac * median depth).
    Median/MAD tolerate contamination up to ~50%, so runs of artifacts do
    not become 'normal' the way they can with a windowed sample covariance.

    Returns: (is_flagged boolean array over troughs, depth array)
    """
    peaks = np.asarray(peaks, dtype=float)
    troughs = np.asarray(troughs, dtype=float)
    n = len(troughs)
    depth = np.full(n, np.nan)
    if len(peaks) == 0 or n == 0:
        return np.zeros(n, dtype=bool), depth

    peak_vals = np.array([signal[int(round(p))] for p in peaks])
    for j in range(n):
        t = troughs[j]
        k = np.searchsorted(peaks, t)          # first peak after the trough
        neighbours = []
        if k - 1 >= 0:
            neighbours.append(peak_vals[k - 1])
        if k < len(peaks):
            neighbours.append(peak_vals[k])
        if neighbours:
            depth[j] = np.mean(neighbours) - signal[int(round(t))]

    is_flagged = np.zeros(n, dtype=bool)
    for j in range(n):
        if np.isnan(depth[j]):
            continue
        win = depth[max(0, j - half_window):min(n, j + half_window + 1)]
        win = win[~np.isnan(win)]
        med = np.median(win)
        mad = np.median(np.abs(win - med))
        thresh = max(kappa * 1.4826 * mad, min_excess_frac * abs(med))
        if depth[j] > med + thresh:
            is_flagged[j] = True

    for j in range(n):
        if np.isnan(depth[j]):
            continue
        local_win = depth[max(0, j-half_window):min(n, j+half_window+1)]
        local_win = local_win[~np.isnan(local_win)]
        global_win = depth[max(0, j-global_half_window):min(n, j+global_half_window+1)]
        global_win = global_win[~np.isnan(global_win)]

        def _thresh(win):
            med = np.median(win)
            mad = np.median(np.abs(win - med))
            return med, max(kappa * 1.4826 * mad, min_excess_frac * abs(med))

        med_l, exc_l = _thresh(local_win)
        med_g, exc_g = _thresh(global_win)
        if depth[j] > med_l + exc_l or depth[j] > med_g + exc_g:
            is_flagged[j] = True

    return is_flagged, depth

def distances_high_end_outlier_ranges(distances, rankVector, cardiacPeaks):
    q1, q3 = np.percentile(distances, [25, 75])
    iqr = q3 - q1
    
    sorted_vals = np.sort(np.asarray(distances))
    real_gaps = np.diff(sorted_vals)
    k_opt = gap_based_multiplier(real_gaps)
    
    upper_bound = q3 + k_opt * iqr
    
    # Count exact anomalies exceeding threshold
    num_outliers = np.sum(distances > upper_bound)
    if num_outliers == 0:
        return []
        
    # rankVector is ordered DESCENDING: [extreme_outlier_idx, ..., normal_idx]
    # Extract the top 'num_outliers' indices from the feature grid
    outlier_feature_indices = rankVector[:num_outliers]
    
    outlier_ts_indices = []
    last_peak_idx = len(cardiacPeaks) - 1
    
    for k in outlier_feature_indices:
        # Distance feature metric index 'k' belongs to the interval ending at peak k+1
        target_peak_idx = k + 1
        
        # Build an explicit local bounding frame around the anomalous cycle
        # Looking 1 peak back and 1 peak forward captures the anomaly cycle precisely
        start_idx = max(0, target_peak_idx - 1)
        end_idx = min(last_peak_idx, target_peak_idx + 1)
        
        start_ts = cardiacPeaks[start_idx]
        end_ts = cardiacPeaks[end_idx]
        
        outlier_ts_indices.append([start_ts, end_ts])
        
    return outlier_ts_indices

def getDeepTroughOutliers(peak_outliers_list, 
                    mahal_ts_ranges, respiratoryTimeSeries, 
                    half_window=15, kappa=4.0, min_excess_frac=0.5):

    trough_arr = np.asarray(respiratoryTroughs, dtype=float)
    peak_arr = np.asarray(respiratoryPeaks, dtype=float)
    is_deep_trough, trough_depth = detect_deep_trough_artifacts(
        respiratoryTimeSeries, peak_arr, trough_arr,
        half_window=15, kappa=4.0, min_excess_frac=0.5)
    last_trough_idx = len(trough_arr) - 1
    for j in np.where(is_deep_trough)[0]:
        nearest_peak = int(np.argmin(np.abs(peak_arr - trough_arr[j])))
        peak_outliers_list.append(nearest_peak)
        mahal_ts_ranges.append([trough_arr[max(0, j - 1)],
                                trough_arr[min(last_trough_idx, j + 1)]])
    print(f"Deep-trough tracker flagged {int(np.sum(is_deep_trough))} of {len(trough_arr)} troughs")
    
    return peak_outliers_list, mahal_ts_ranges

# Options used only by findBadSegments.py (value = number of arguments
# that follow the option).  lib_physio_opts doesn't know these and would
# reject them, so they are removed before the argv is handed to it.
FBS_ONLY_OPTS = {
    '-directory'            : 1,
    '-expand_factor'        : 1,
    '-do_use_clustering'    : 0,
    '-save_proc_peaks'      : 0,
    '-save_proc_troughs'    : 0,
    '-save_proc_filtered_ts': 0,
    '-moveToLocalPeaks'     : 0,
    '-als_baseline_display' : 0,
}

def filterArgvForPhysioOpts(argv):
    """Return a copy of argv (program name kept at index 0) without the
    findBadSegments-only options, suitable for
    lpo.main_option_processing()."""
    out = [argv[0]]
    i = 1
    while i < len(argv):
        if argv[i] in FBS_ONLY_OPTS:
            i += 1 + FBS_ONLY_OPTS[argv[i]]
        else:
            out.append(argv[i])
            i += 1
    return out

def checkRequiredPhysioOpts(argv):
    """Print a WARNING (never exit) if the command line lacks options that
    some AFNI versions of lib_physio_opts need to build args_dict.  The
    required set varies by AFNI version, so this is only a hint for
    diagnosing a bare KeyError (e.g. 'dset_tr')."""
    have = set(a for a in argv if a.startswith('-'))
    missing = []
    if '-dset_epi' not in have:
        for o in ['-dset_tr', '-dset_nslice', '-dset_nt']:
            if o not in have:
                missing.append(o)
    if '-dset_slice_times' not in have and '-dset_slice_pattern' not in have:
        missing.append('-dset_slice_times or -dset_slice_pattern')
    for o in ['-freq', '-out_dir']:
        if o not in have:
            missing.append(o)
    if not (have & {'-card_file', '-resp_file', '-phys_file'}):
        missing.append('-card_file/-resp_file (or -phys_file/-phys_json)')
    if missing:
        print("WARNING: these options are not on the command line and "
              "may be needed by lib_physio_opts: " + ", ".join(missing))

def outputRegressors(cardiacPeaks, respiratoryPeaks, respiratoryTroughs, 
                 cardiacTimeSeries, samp_freq, args_dict, tag=''):
    # tag : short label (e.g. 'LECW', 'MAHALANOBIS') appended to the output
    #       prefix, so regressors from different peak/trough corrections are
    #       written to different files/dirs instead of overwriting each other
    
    verb = False
    
    # args_dict must be the dictionary produced by AFNI's option processing,
    # NOT a raw argv list.  If a list (e.g. sys.argv) comes in, convert it,
    # after removing options that belong only to findBadSegments.py
    if isinstance(args_dict, (list, tuple)):
        args_orig = copy.deepcopy(list(args_dict))
        physio_argv = filterArgvForPhysioOpts(args_orig)
        checkRequiredPhysioOpts(physio_argv)
        args_dict = lpo.main_option_processing(physio_argv)
    else:
        args_orig = copy.deepcopy(sys.argv)
    if tag:
        args_dict = copy.deepcopy(args_dict)
        args_dict['prefix'] = (args_dict.get('prefix') or 'physio') + '_' + tag
    pcobj = lpr.pcalc_obj( args_dict, args_orig=args_orig )

    # ------------- Use the corrected peaks/troughs -------------
    # pcobj holds the physio data at its ORIGINAL sampling rate, and its
    # peaks/troughs are indices into pcobj.data[label].ts_orig.  Our
    # corrected extrema may be indices into the shrunken time series
    # (see expand_factor), so convert them back to original-rate indices.
    def toOrigIndices(ext, nts):
        ext = np.unique(np.asarray(ext).astype(int))   # sorted + unique
        if expand_factor > 1:
            # each shrunken sample is the median of a block of
            # expand_factor original samples; use the block centre
            ext = ext * expand_factor + expand_factor // 2
        return [int(x) for x in ext if 0 <= x < nts]

    if pcobj.data['card']:
        n = pcobj.data['card'].n_ts_orig
        pcobj.data['card'].peaks = toOrigIndices(cardiacPeaks, n)
    if pcobj.data['resp']:
        n = pcobj.data['resp'].n_ts_orig
        pcobj.data['resp'].peaks   = toOrigIndices(respiratoryPeaks, n)
        pcobj.data['resp'].troughs = toOrigIndices(respiratoryTroughs, n)

    # Run the steps physio_calc normally does between peak finding and
    # regressor calculation, so phases/RVT/HR use the peaks set above.
    # (getattr guards: skip any step your afnipy version does not have)
    for label in lpf.PO_all_label:
        if not (pcobj.data[label] and pcobj.do_calc_phys[label]):
            continue
        for fname in ['calc_timing_selection_phys',
                      'calc_timing_selection_volbase',
                      'calc_time_series_phases']:
            func = getattr(lpf, fname, None)
            if func is not None and func(pcobj, label=label, verb=verb):
                print('** ERROR: {} failed for {}'.format(fname, label))
                sys.exit(1)
    if pcobj.data['resp'] and pcobj.do_calc_rvt:
        lpf.calc_time_series_rvt(pcobj, label='resp', verb=verb)
    if pcobj.data['card'] and pcobj.do_calc_hr:
        lpf.calc_time_series_hr(pcobj, label='card', verb=verb)
    
    # ------------- Calculate regressors ------------------

    # Regressors, for all physio inputs
    for label in lpf.PO_all_label:
        if pcobj.data[label] and pcobj.do_calc_phys[label] :
            lpf.calc_regress_retroicor( pcobj, label=label)

    # make a plot of the retroicor regressors
    # tmp = lpplt.plot_regressors_retro(pcobj)

    # Resp-derived volbase regressors (plot is made within this func)
    label = 'resp'
    if pcobj.data[label] :
        # make RVT regressor 
        if pcobj.do_calc_rvt :
            lpf.calc_regress_rvt( pcobj, label=label, verb=verb )

        # make RVTRRF regressor (can only be done after RVT one is made)
        if pcobj.do_calc_rvtrrf :
            lpf.calc_regress_rvtrrf( pcobj, label=label, verb=verb )

    # Card-derived volbase regressors
    label = 'card'
    if pcobj.data[label] and pcobj.do_calc_hr :
        lpf.calc_regress_hr( pcobj, label=label, verb=verb )

    # ------------- Write out regressors ------------------

    # optional (not recommended; testing only): older RetroTS.py format
    if pcobj.do_slibase_out :
        lpreg.write_regressor_file_OLD(pcobj)

    # modern output format, separate slice-based and volume-wise regressors
    lpreg.write_regressor_file_sli(pcobj)
    lpreg.write_regressor_file_vol(pcobj)

    
#################### MAIN  ##########################################
    
# Defaults
expand_factor = 1 # Reverses the rudtion cause by -prefilt_max_freq in physio_calc
directory = os.getcwd()

#Whether to use clustering which tends to be slow
print('Set clustering to false')
useClustering = False

# Whether to move peaks (and troughs) to local maximia (and minima)
moveToLocalPeaks = False 

# Whether to apply a mild high pass filter to time series in output to remove
# slow drift
als_baseline_display = False 

# Read arguments
print('Read arguments')
OutDir = ''
# args_orig = copy.deepcopy(sys.argv)
# args_dict = lpo.main_option_processing( sys.argv )
# pcobj = lpr.pcalc_obj( args_dict, args_orig=args_orig )
i = 1
import sys

while i < len(sys.argv):
    if (sys.argv[i]=="-directory"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -directory requires an argument")
                sys.exit()
            directory = sys.argv[i]
            i += 1
            
    elif (sys.argv[i]=="-card_file"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -card_file requires an argument")
                sys.exit()
            cardiacTimeSeriesFile = sys.argv[i]
            i += 1

    elif (sys.argv[i]=="-resp_file"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -resp_file requires an argument")
                sys.exit()
            respiratoryTimeSeriesFile = sys.argv[i]
            i += 1

    elif (sys.argv[i]=="-freq"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -freq requires an argument")
                sys.exit()
            samp_freq = float(sys.argv[i])
            i += 1
            
    elif (sys.argv[i]=="-expand_factor"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -expand_factor requires an argument")
                sys.exit()
            expand_factor = int(sys.argv[i])
            i += 1
            
    elif (sys.argv[i]=="-dset_tr"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -dset_tr requires an argument")
                sys.exit()
            vol_tr = float(sys.argv[i])
            i += 1

    elif (sys.argv[i]=="-dset_nt"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -dset_nt requires an argument")
                sys.exit()
            vol_nv = float(sys.argv[i])
            i += 1

    elif (sys.argv[i]=="-dset_nslice"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -dset_nslice requires an argument")
                sys.exit()
            dset_nslice = float(sys.argv[i])
            i += 1

    elif (sys.argv[i]=="-prefilt_max_freq"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -prefilt_max_freq requires an argument")
                sys.exit()
            prefilt_max_freq = int(sys.argv[i])
            i += 1

    elif (sys.argv[i]=="-dset_slice_pattern"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -dset_slice_pattern requires an argument")
                sys.exit()
            dset_slice_pattern = str(sys.argv[i])
            i += 1

    elif (sys.argv[i]=="-prefilt_mode"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -prefilt_mode requires an argument")
                sys.exit()
            dset_slice_pattern = str(sys.argv[i])
            i += 1

    elif (sys.argv[i]=="-out_dir"):
            i += 1
            if i >= len(sys.argv):
                print("Error: -out_dir requires an argument")
                sys.exit()
            OutDir = str(sys.argv[i])
            i += 1

    elif (sys.argv[i]=="-do_fix_nan"):
            do_fix_nan = 1
            i += 1
            
    elif (sys.argv[i]=="-do_use_clustering"):
            useClustering = True
            i += 1

    elif (sys.argv[i]=="-save_proc_peaks"):
            save_proc_peaks = 1
            i += 1

    elif (sys.argv[i]=="-save_proc_troughs"):
            save_proc_troughs = 1
            i += 1

    elif (sys.argv[i]=="-save_proc_troughs"):
            save_proc_troughs = 1
            i += 1

    elif (sys.argv[i]=="-save_proc_filtered_ts"):
            save_proc_filtered_ts = 1
            i += 1
            
    elif (sys.argv[i]=="-moveToLocalPeaks"):
            moveToLocalPeaks = True
            i += 1
            
    elif (sys.argv[i]=="-als_baseline_display"):
            als_baseline_display = True
            i += 1

    elif (sys.argv[i]=="-help"):
            print("Usage:\n python ./findBadSegments.py -directory <directory>")
            print("\t[-freq <samp_freq>]\n")
            print('where "directory" is the "physio_physio_extras/" directory ') 
            print('produced by physio_calc.py.  samp_freq is the sampling frequency') 
            print('in Hertz') 
            sys.exit()

    elif (sys.argv[i]=="-h"):
            print("-h not recognized.  Did you mean -help?")
            sys.exit()

    else:
            print(f"Unrecognized option: {sys.argv[i]}")
            print('Use "-help" for correct usage.')
            sys.exit()
            
# Load cardiac and respiratory peaks, troughs and time series
(
    cardiacTimeSeries,
    cardiacPeaks,
    respiratoryTimeSeries,
    respiratoryPeaks,
    respiratoryTroughs,
) = getCardiacAndRespiratoryTimeSeriesPeaksTroughs(directory)

# Backup original variables cleanly using strict unique pointers
originalCardiacTimeSeries = copy.deepcopy(cardiacTimeSeries)
originalCardiacPeaks = copy.deepcopy(cardiacPeaks)
originalRespiratoryTimeSeries = copy.deepcopy(respiratoryTimeSeries)
originalRespiratoryPeaks = copy.deepcopy(respiratoryPeaks)
originalRespiratoryTroughs = copy.deepcopy(respiratoryTroughs) # <-- FIXED!

#################################
# Process cardiac data with LECW
#################################

# Plot cardiac peaks on cardiac time series
PlotCardiacPeaksOnCardiacTimeSeries(cardiacTimeSeries, cardiacPeaks)

# Build an array of vecs, one for each peak.
(
    cardiacPeaks, 
    cardiacTimeSeries,
    vec
    ) = buildCardiacPeakVectors(cardiacPeaks, cardiacTimeSeries)

# Make cardiac rank vector
print('Make cardiac rank vector')
(rankVector, vectorWeightSums, weights) = makeRankVector(vec)

# Use clustering if required
if useClustering:   # Not the default as it's very slow
    print('Use clustering for cardiac data')
    (
        outlier_ts_ranges,
        peak_outliers,
        merged_ranges,
    ) = applyClustering(cardiacPeaks, weights)
    cardiacPeaks = writeCardiacResultsToFiles(OutDir, cardiacTimeSeries, 
                cardiacPeaks, samp_freq, peak_outliers, outlier_ts_ranges, 
                moveToLocalPeaks, als_baseline_display, append = 'clustering')
else:
    # Identify outliers on low end of the cumulative weights
    (
        outlier_ts_ranges,
        peak_outliers,
        merged_ranges,
    ) = findAnomalousBands(vectorWeightSums, rankVector, cardiacPeaks)
    cardiacPeaks = writeCardiacResultsToFiles(OutDir, cardiacTimeSeries, 
                cardiacPeaks, samp_freq, peak_outliers, outlier_ts_ranges, 
                moveToLocalPeaks, als_baseline_display)

# If peaks have been moved to local maximia, repeat identification of bad regions,
# and subsequent correction without moving to local maxima
if moveToLocalPeaks:

    # Build an array of vecs, one for each peak.
    (
        cardiacPeaks, 
        cardiacTimeSeries,
        vec
        ) = buildCardiacPeakVectors(cardiacPeaks, cardiacTimeSeries)
    
    # Make cardiac rank vector
    print('Make cardiac rank vector')
    (rankVector, vectorWeightSums, weights) = makeRankVector(vec)
    
    # Use clustering if required
    if useClustering:   # Not the default as it's very slow
        print('Use clustering for cardiac data')
        (
            outlier_ts_ranges,
            peak_outliers,
            merged_ranges,
        ) = applyClustering(cardiacPeaks, weights)
    else:
        # Identify outliers on low end of the cumulative weights
        (
            outlier_ts_ranges,
            peak_outliers,
            merged_ranges,
        ) = findAnomalousBands(vectorWeightSums, rankVector, cardiacPeaks)
    
    cardiacPeaks = writeCardiacResultsToFiles(OutDir, cardiacTimeSeries, 
                    cardiacPeaks, samp_freq, peak_outliers, outlier_ts_ranges, 
                    False, als_baseline_display)
        
####################################
# Process respiratory data with LECW
####################################

# Identify peak-trough mismatches (only applies to respiratory data)
print('Identify peak-trough mismatches')
respiratoryPeaks_scaled = np.array(respiratoryPeaks) / samp_freq
respiratoryTroughs_scaled = np.array(respiratoryTroughs) / samp_freq
left = np.searchsorted(respiratoryTroughs, respiratoryPeaks[:-1], 
                       side='right')
right = np.searchsorted(respiratoryTroughs, respiratoryPeaks[1:], 
                        side='left')
troughsBetweenPeaks = right - left
mask = troughsBetweenPeaks != 1
respiratoryPeaks = np.array(respiratoryPeaks)
troughPeakMismatchRanges = list(zip(respiratoryPeaks[:-1][mask], 
                  respiratoryPeaks[1:][mask]))

# Fix peak-trough mismatches
(
    respiratoryPeaks,
    respiratoryTroughs,
    added_peaks,
    added_troughs
    ) = correctRespiratoryBijectivity(respiratoryPeaks, respiratoryTroughs)

# Display bijectivity correction
if als_baseline_display:
    baseline = alsBaseline(respiratoryTimeSeries, lam=1e6, p=0.01)
    displayTimeSeries = respiratoryTimeSeries - baseline
else:
    displayTimeSeries = respiratoryTimeSeries
    
dsplayBijectivityCcorrection(OutDir, displayTimeSeries, respiratoryPeaks, 
                             respiratoryTroughs, added_peaks, added_troughs,
                             samp_freq)

# Get modified peaks (original peaks minus the mean of the adjacent troughs)
print('Get modified peaks (original peaks minus the mean of the adjacent troughs)')
resp_peak_indices, resp_peak_values, resp_outliers = compute_respiratory_peaks(respiratoryTimeSeries, 
    respiratoryPeaks, respiratoryTroughs)

# Build an array of vecs, one for each peak.
(
    resp_peak_values, 
    resp_peak_indices,
    vec
    ) = buildRespiratoryPeakVectors(resp_peak_values, resp_peak_indices)

# Make respiratory rank vector
print('Make respiratory rank vector')
(rankVector, vectorWeightSums, weights) = makeRankVector(vec)

# Use clustering if required.  Currently applied only to peaks
if useClustering:   # Not the default as it's very slow
    print('Use clustering for respiratory data')
    (
        outlier_ts_ranges,
        peak_outliers,
        merged_ranges,
    ) = applyClustering(resp_peak_indices, weights)
else:
    # Identify outliers on low end of the cumulative weights
    (
        outlier_ts_ranges,
        peak_outliers,
        merged_ranges,
    ) = findAnomalousBands(vectorWeightSums, rankVector, respiratoryPeaks)

    # Identify outliers on low end of the cumulative weights
    print('Identify outliers on low end of the cumulatives weights')
    peak_outliers_list, outlier_ts_ranges = cumulatives_weights_low_end_outlier_ranges(vectorWeightSums, 
                                                rankVector, resp_peak_indices)

# --- TRACKER C: abnormally deep troughs (sharp downward spike artifacts) ---
# The multivariate score only sees a deep trough as half of relative_amplitude
# or as a trough-to-trough difference, and in artifact-dense stretches the
# windowed covariance absorbs it. This robust per-trough depth check does not.
if type(peak_outliers_list) == list:
    peak_outliers_list, outlier_ts_ranges = getDeepTroughOutliers(peak_outliers_list, 
                    outlier_ts_ranges, respiratoryTimeSeries, 
                    half_window=15, kappa=4.0, min_excess_frac=0.5)
else:
    peak_outliers_list, outlier_ts_ranges = getDeepTroughOutliers(peak_outliers_list.tolist(), 
                    outlier_ts_ranges, respiratoryTimeSeries, 
                    half_window=15, kappa=4.0, min_excess_frac=0.5)

# Plot respiratory results
(
 respiratoryPeakOutliers,
 respiratoryOutlier_ts_ranges,
 respiratoryPeakVals, 
 respiratoryTroughs, 
 respiratoryTroughVals,
 LECW_resp_peaks,
 LECW_resp_troughs
 ) = writeRespiratoryResultsToFiles(OutDir, respiratoryTimeSeries, 
            respiratoryPeaks, respiratoryTroughs, samp_freq, peak_outliers, 
            outlier_ts_ranges, troughPeakMismatchRanges, useClustering,
            moveToLocalPeaks, als_baseline_display)   
                                    
LECW_anomalyRanges = outlier_ts_ranges
# LECW_resp_peaks = respiratoryPeaks
# LECW_resp_troughs = respiratoryTroughs

# 9. Output regressors using uncorrected peaks and troughs
outputRegressors(originalCardiacPeaks, originalRespiratoryPeaks, 
                 originalRespiratoryTroughs, cardiacTimeSeries, samp_freq, 
                 sys.argv, tag='Uncorrected')

print('LECW card: orig %d peaks, corrected %d peaks, identical = %s' % (
      len(originalCardiacPeaks), len(cardiacPeaks),
      np.array_equal(originalCardiacPeaks, cardiacPeaks)))

# 10. Output regressors using LECW corrected peaks and troughs
outputRegressors(cardiacPeaks, LECW_resp_peaks, LECW_resp_troughs, 
                 cardiacTimeSeries, samp_freq, sys.argv, tag='LECW')


#################################################
# Restore original peaks, troughs and time series
#################################################
plt.close('all')

# FIX 1: Enforce strict deep copies from your original immutable backup arrays
# This prevents previous legacy modifications from corrupting the raw input timeline.
cardiacTimeSeries = np.array(copy.deepcopy(originalCardiacTimeSeries))
cardiacPeaks = np.array(copy.deepcopy(originalCardiacPeaks), dtype=int)

respiratoryTimeSeries = np.array(copy.deepcopy(originalRespiratoryTimeSeries))
respiratoryPeaks = np.array(copy.deepcopy(originalRespiratoryPeaks))
respiratoryTroughs = np.array(copy.deepcopy(originalRespiratoryTroughs))

# Output LECW cardiac peaks
if OutDir[-1]=='/':
    np.savetxt(OutDir + "LECW_CardiacPeaks.1D", cardiacPeaks, fmt="%.1f")
else:
    np.savetxt(OutDir + "/LECW_CardiacPeaks.1D", cardiacPeaks, fmt="%.1f")

# Output LECW respiratory peaks
if OutDir[-1]=='/':
    np.savetxt(OutDir + "LECW_RespiratoryPeaks.1D", respiratoryPeaks, fmt="%.1f")
else:
    np.savetxt(OutDir + "/LECW_RespiratoryPeaks.1D", respiratoryPeaks, fmt="%.1f")

# Output LECW respiratory troughs
if OutDir[-1]=='/':
    np.savetxt(OutDir + "LECW_RespiratoryTroughs.1D", respiratoryTroughs, fmt="%.1f")
else:
    np.savetxt(OutDir + "/LECW_RespiratoryTroughs.1D", respiratoryTroughs, fmt="%.1f")

##################################################
# Mahalanobis Distance analysis for cardiac data
##################################################
print("Computing Completely Detrended Local Mahalanobis Matrix...")

# FIX 1: Compute a clean, robust baseline correction upfront using your existing ALS algorithm.
# This eliminates the 15-minute slow drift footprint before any features are generated.
cardiac_baseline = alsBaseline(cardiacTimeSeries, lam=1e6, p=0.01)
detrended_cardiac_signal = cardiacTimeSeries - cardiac_baseline

# 1. Extract the metrics using the clean, detrended signal line directly!
# BUGFIX: extract_cardiac_metrics now also returns feature_peak_idx, the
# explicit row -> original-peak-index map, since rows can be skipped
# (len(cycle) < 3) and a fixed "row k == peak k+1" offset silently desyncs
# after the first skip.
feature_matrix, feature_peak_idx = extract_cardiac_metrics(cardiacPeaks, detrended_cardiac_signal, samp_freq)

# 2. SEPARATE INTO DISTINCT FUNCTIONAL SUB-SPACES
rhythm_features = feature_matrix[:, 0:2]
morphology_features = feature_matrix[:, 2:]

# 3. Calculate Independent Robust Local Distances
distances_rhythm = calculate_robust_local_mahalanobis(rhythm_features, window_size=60)
distances_morph = calculate_robust_local_mahalanobis(morphology_features, window_size=60)

# 4. COMBINE DISTANCES (Take the maximum risk score from either sub-space)
distances = np.maximum(distances_rhythm, distances_morph)
rankVector = np.argsort(distances)[::-1]

# 5. Standard Adaptive Threshold on Combined Distances
q1, q3 = np.percentile(distances, [25, 75])
iqr = q3 - q1
sorted_vals = np.sort(np.asarray(distances))
real_gaps = np.diff(sorted_vals)
k_opt = gap_based_multiplier(real_gaps)
adaptive_upper_bound = q3 + k_opt * iqr

# 6. Extract PURE Time Intervals (Column 0 of your feature matrix)
pure_intervals = feature_matrix[:, 0]
N_feat = len(pure_intervals)
is_dropped_beat = np.zeros(N_feat, dtype=bool)
assert len(feature_peak_idx) == N_feat  # BUGFIX: keep the row->peak map in sync

# Window loop to isolate pure relative timing spikes (dropped beats)
window_size = 60
for i in range(N_feat):
    start = max(0, i - window_size // 2)
    end = min(N_feat, i + window_size // 2)
    local_intervals = pure_intervals[start:end]
    
    local_median = np.median(local_intervals)
    local_mad = np.median(np.abs(local_intervals - local_median))
    
    # TUNED: Lowering from 3.2 to 2.5 makes the detector responsive to subtle drops
    if pure_intervals[i] > (local_median + 2.5 * max(local_mad, 0.05)):
        is_dropped_beat[i] = True
        
# 3. Combine Outliers using an "OR" logical condition
is_artifact = distances > adaptive_upper_bound
is_dropped_beat_flag = is_dropped_beat

# 4. FIX: Process separate index trackers to prevent index-shift cross-contamination
mahal_ts_ranges = []
peak_outliers_list = []
last_peak_idx = len(cardiacPeaks) - 1

# --- TRACKER A: Extract High-Dimensional Shape Metrics ---
if np.sum(is_artifact) > 0:
    flagged_art_rows = np.where(is_artifact)[0]
    for k in flagged_art_rows:
        # BUGFIX: use the explicit row->peak map, not a fixed "+1" offset,
        # since rows can be skipped in extract_cardiac_metrics.
        target_peak_idx = int(feature_peak_idx[k])
        peak_outliers_list.append(target_peak_idx)
        
        start_idx = max(0, target_peak_idx - 1)
        end_idx = min(last_peak_idx, target_peak_idx + 1)
        mahal_ts_ranges.append([cardiacPeaks[start_idx], cardiacPeaks[end_idx]])

# --- TRACKER B: Extract Pure 1D Rhythm Timing Breaks ---
# This explicitly captures the dropped beats at 7.0, 8.5, 11.5, and 13.0 minutes
if np.sum(is_dropped_beat_flag) > 0:
    flagged_rhythm_rows = np.where(is_dropped_beat_flag)[0]
    for k in flagged_rhythm_rows:
        # BUGFIX: an interval spike at feature row k maps to whichever peak
        # that row was actually built from (feature_peak_idx[k]), not
        # necessarily k+1 -- rows can be skipped upstream, which used to
        # desync this offset for every row after the first skip.
        target_peak_idx = int(feature_peak_idx[k])
        peak_outliers_list.append(target_peak_idx)
        
        # Expand the timing frame slightly (2 peaks back/forward) to cleanly encapsulate 
        # the skipped cycle gap at 7.0, 8.5, 11.5, and 13.0 minutes visually
        start_idx = max(0, target_peak_idx - 2)
        end_idx = min(last_peak_idx, target_peak_idx + 2)
        mahal_ts_ranges.append([cardiacPeaks[start_idx], cardiacPeaks[end_idx]])

# Ensure clean numpy formatting and uniqueness
peak_outliers = np.unique(peak_outliers_list).astype(int)

# 5. Chronological sorting and gap merging
sorted_ts_ranges = sorted(mahal_ts_ranges, key=lambda item: item[0])
outlier_ts_ranges = []
for current_range in sorted_ts_ranges:
    if not outlier_ts_ranges:
        outlier_ts_ranges.append(list(current_range))
    else:
        prev_start, prev_end = outlier_ts_ranges[-1]
        curr_start, curr_end = current_range
        
        # Check if the current interval overlaps or touches the previous one
        if curr_start <= prev_end:
            outlier_ts_ranges[-1][1] = max(prev_end, curr_end)
        else:
            outlier_ts_ranges.append(list(current_range))

# 6. Type-cast to numpy integer array safely to prevent plot script attribute errors
cardiacPeaks_arr = np.array(cardiacPeaks, dtype=int)

# 7. Run execution pipeline under the clean unique filename tag
cardiacPeaks = writeCardiacResultsToFiles(
    OutDir, 
    cardiacTimeSeries, 
    cardiacPeaks_arr, 
    samp_freq,
    peak_outliers, 
    outlier_ts_ranges,  # Chronologically locked bounds passed cleanly
    moveToLocalPeaks, 
    als_baseline_display, 
    append = "MAHALANOBIS"
)

# 8. Force close active layout windows
plt.close('all')
                                    
####################################################
# Mahalanobis Distance analysis for respiratory data
####################################################

# Identify peak-trough mismatches (only applies to respiratory data)
print('Identify peak-trough mismatches')
respiratoryPeaks_scaled = np.array(respiratoryPeaks) / samp_freq
respiratoryTroughs_scaled = np.array(respiratoryTroughs) / samp_freq
left = np.searchsorted(respiratoryTroughs, respiratoryPeaks[:-1], 
                       side='right')
right = np.searchsorted(respiratoryTroughs, respiratoryPeaks[1:], 
                        side='left')
troughsBetweenPeaks = right - left
mask = troughsBetweenPeaks != 1
respiratoryPeaks = np.array(respiratoryPeaks)
troughPeakMismatchRanges = list(zip(respiratoryPeaks[:-1][mask], 
                  respiratoryPeaks[1:][mask]))

# Fix peak-trough mismatches
(
    respiratoryPeaks,
    respiratoryTroughs,
    added_peaks,
    added_troughs
    ) = correctRespiratoryBijectivity(respiratoryPeaks, respiratoryTroughs)

# Display bijectivity correction
if als_baseline_display:
    baseline = alsBaseline(respiratoryTimeSeries, lam=1e6, p=0.01)
    displayTimeSeries = respiratoryTimeSeries - baseline
else:
    displayTimeSeries = respiratoryTimeSeries
    
dsplayBijectivityCcorrection(OutDir, displayTimeSeries, respiratoryPeaks, 
                             respiratoryTroughs, added_peaks, added_troughs,
                             samp_freq)

# 1. Extract the metrics incorporating your baseline subtraction rule.
# feature_peak_idx is the explicit row -> original respiratoryPeaks index map
# (rows can be skipped inside extract_respiratory_metrics, e.g. when a peak
# isn't cleanly bracketed by two troughs, so we never assume row k == peak k+1
# -- see the cardiac fix for why that assumption silently desyncs detections).
respiratory_features, feature_peak_idx = extract_respiratory_metrics(
    respiratoryPeaks, respiratoryTroughs, respiratoryTimeSeries, samp_freq)
print(f"Respiratory Feature Matrix Shape: {respiratory_features.shape}")

# 2. SEPARATE INTO DISTINCT FUNCTIONAL SUB-SPACES, same idea as the cardiac
# split: timing/rate columns vs. shape/amplitude columns. Column order from
# extract_respiratory_metrics is:
#   0 interval, 1 relative_amplitude, 2 width, 3 ie_ratio, 4 diff_left,
#   5 diff_right, 6 dist2right, 7 diff_trough_left, 8 diff_trough_right,
#   9 dist2trough_left, 10 dist2trough_right
rhythm_cols = [0, 6, 9, 10]                       # breath timing / rate
morphology_cols = [1, 2, 3, 4, 5, 7, 8]           # breath shape / amplitude
rhythm_features = respiratory_features[:, rhythm_cols]
morphology_features = respiratory_features[:, morphology_cols]

# 3. Calculate Independent Robust Local Distances (same windowed, median/
# robust-covariance approach used for the cardiac data, reused as-is since
# it's generic over any feature matrix).
resp_window_size = 60
distances_rhythm = calculate_robust_local_mahalanobis(rhythm_features, window_size=resp_window_size)
distances_morph = calculate_robust_local_mahalanobis(morphology_features, window_size=resp_window_size)

# 4. COMBINE DISTANCES (take the maximum risk score from either sub-space)
distances = np.maximum(distances_rhythm, distances_morph)
rankVector = np.argsort(distances)[::-1]

print("Respiratory Mahalanobis Distances:\n", distances)

# Display histogram of distances
plt.figure()
plt.hist(distances)
plt.title('Respiratory local Mahalanobis distance distribution')
plt.xlabel('Distance')
plt.ylabel('Count')

# 5. Standard Adaptive Threshold on Combined Distances
q1, q3 = np.percentile(distances, [25, 75])
iqr = q3 - q1
sorted_vals = np.sort(np.asarray(distances))
real_gaps = np.diff(sorted_vals)
k_opt = gap_based_multiplier(real_gaps)
adaptive_upper_bound = q3 + k_opt * iqr

# 6. Extract PURE breath-to-breath intervals (column 0) to catch missed/
# skipped breaths (e.g. apnea events), the respiratory analog of a dropped
# cardiac beat.
pure_intervals = respiratory_features[:, 0]
N_feat = len(pure_intervals)
is_missed_breath = np.zeros(N_feat, dtype=bool)
assert len(feature_peak_idx) == N_feat  # keep the row->peak map in sync

resp_dropped_window = 60
for i in range(N_feat):
    start = max(0, i - resp_dropped_window // 2)
    end = min(N_feat, i + resp_dropped_window // 2)
    local_intervals = pure_intervals[start:end]

    local_median = np.median(local_intervals)
    local_mad = np.median(np.abs(local_intervals - local_median))

    # Breath-interval spikes tend to be smaller in relative terms than a
    # dropped cardiac beat, so this stays responsive to a single skipped
    # breath rather than only very large apneas; tune 2.5 / 0.05 if needed.
    if pure_intervals[i] > (local_median + 2.5 * max(local_mad, 0.05)):
        is_missed_breath[i] = True

# 7. Combine outliers using an "OR" logical condition
is_artifact = distances > adaptive_upper_bound

# 8. Process separate index trackers to prevent index-shift cross-contamination
mahal_ts_ranges = []
peak_outliers_list = []
last_peak_idx = len(respiratoryPeaks) - 1

# --- TRACKER A: high-dimensional shape/rhythm outliers ---
if np.sum(is_artifact) > 0:
    flagged_art_rows = np.where(is_artifact)[0]
    for k in flagged_art_rows:
        target_peak_idx = int(feature_peak_idx[k])
        peak_outliers_list.append(target_peak_idx)

        start_idx = max(0, target_peak_idx - 1)
        end_idx = min(last_peak_idx, target_peak_idx + 1)
        mahal_ts_ranges.append([respiratoryPeaks[start_idx], respiratoryPeaks[end_idx]])

# --- TRACKER B: pure 1D breath-timing breaks (missed/skipped breaths) ---
if np.sum(is_missed_breath) > 0:
    flagged_rhythm_rows = np.where(is_missed_breath)[0]
    for k in flagged_rhythm_rows:
        target_peak_idx = int(feature_peak_idx[k])
        peak_outliers_list.append(target_peak_idx)

        start_idx = max(0, target_peak_idx - 2)
        end_idx = min(last_peak_idx, target_peak_idx + 2)
        mahal_ts_ranges.append([respiratoryPeaks[start_idx], respiratoryPeaks[end_idx]])

# --- TRACKER C: abnormally deep troughs (sharp downward spike artifacts) ---
# The multivariate score only sees a deep trough as half of relative_amplitude
# or as a trough-to-trough difference, and in artifact-dense stretches the
# windowed covariance absorbs it. This robust per-trough depth check does not.
peak_outliers_list, mahal_ts_ranges = getDeepTroughOutliers(peak_outliers_list, 
                    mahal_ts_ranges, respiratoryTimeSeries, 
                    half_window=15, kappa=4.0, min_excess_frac=0.5)

# Ensure clean numpy formatting and uniqueness
peak_outliers = np.unique(peak_outliers_list).astype(int)

# 9. Chronological sorting and gap merging
sorted_ts_ranges = sorted(mahal_ts_ranges, key=lambda item: item[0])
outlier_ts_ranges = []
for current_range in sorted_ts_ranges:
    if not outlier_ts_ranges:
        outlier_ts_ranges.append(list(current_range))
    else:
        prev_start, prev_end = outlier_ts_ranges[-1]
        curr_start, curr_end = current_range

        if curr_start <= prev_end:
            outlier_ts_ranges[-1][1] = max(prev_end, curr_end)
        else:
            outlier_ts_ranges.append(list(current_range))

# 10. Write plots + corrected time series, same helper the LECW/clustering
# path already uses, routed to its own file via append=.
(
 respiratoryPeakOutliers,
 respiratoryOutlier_ts_ranges,
 respiratoryPeakVals,
 respiratoryTroughs,
 respiratoryTroughVals,
 Mahalanobis_resp_peaks,
 Mahalanobis_resp_troughs
 ) = writeRespiratoryResultsToFiles(OutDir, respiratoryTimeSeries,
        respiratoryPeaks, respiratoryTroughs, samp_freq, peak_outliers,
        outlier_ts_ranges, troughPeakMismatchRanges, useClustering,
        moveToLocalPeaks, als_baseline_display, append="MAHALANOBIS")
                                    
plt.close('all')

Mahalanobis_anomalyRanges = outlier_ts_ranges
# Mahalanobis_resp_peaks = respiratoryPeaks
# Mahalanobis_resp_troughs = respiratoryTroughs

# Compare bad regions, found by Mahalonobis, with those found by LECW
compareLECWwithMahalanobis(OutDir, respiratoryTimeSeries,
       LECW_resp_peaks, LECW_resp_troughs, Mahalanobis_resp_peaks, 
       Mahalanobis_resp_troughs, samp_freq, LECW_anomalyRanges, 
       Mahalanobis_anomalyRanges, als_baseline_display)

# Output regressors using the Mahalanobis-corrected respiratory peaks and
# troughs (cardiac peaks are the same as for LECW)
# outputRegressors(cardiacPeaks, Mahalanobis_resp_peaks, Mahalanobis_resp_troughs, 
#                  cardiacTimeSeries, samp_freq, sys.argv, tag='MAHALANOBIS')

# Output Mahalanobis cardiac peaks
if OutDir[-1]=='/':
    np.savetxt(OutDir + "Mahalanobis_CardiacPeaks.1D", cardiacPeaks, fmt="%.1f")
else:
    np.savetxt(OutDir + "/Mahalanobis_CardiacPeaks.1D", cardiacPeaks, fmt="%.1f")

# Output Mahalanobis respiratory peaks
if OutDir[-1]=='/':
    np.savetxt(OutDir + "Mahalanobis_RespiratoryPeaks.1D", respiratoryPeaks, fmt="%.1f")
else:
    np.savetxt(OutDir + "/Mahalanobis_RespiratoryPeaks.1D", respiratoryPeaks, fmt="%.1f")

# Output Mahalanobis respiratory troughs
if OutDir[-1]=='/':
    np.savetxt(OutDir + "Mahalanobis_RespiratoryTroughs.1D", respiratoryTroughs, fmt="%.1f")
else:
    np.savetxt(OutDir + "/Mahalanobis_RespiratoryTroughs.1D", respiratoryTroughs, fmt="%.1f")

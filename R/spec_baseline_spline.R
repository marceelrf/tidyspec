# =============================================================================
# Spline-based baseline estimation / correction
#
#   spec_bl_splineAnchor()  / spec_blc_splineAnchor()
#   spec_bl_splineIter()    / spec_blc_splineIter()
#
# Only 'stats' is used for the numerics; dplyr/purrr/tibble/rlang are already
# in Imports.
# =============================================================================


# -----------------------------------------------------------------------------
# Internal helpers (not exported)
# -----------------------------------------------------------------------------

# Shared validation + subsetting, mirrors the other spec_bl*/spec_blc* functions.
# Returns a list with the (subset) data, wn_col and the spectral column names.
.spec_bl_prepare <- function(.data, wn_col, wn_min, wn_max, is_abs) {

  if (!is.data.frame(.data)) {
    stop("The argument '.data' must be a data.frame or tibble.")
  }

  if (is.null(wn_col)) {
    wn_col <- get0(".wn_col_default", envir = tidyspec_env, ifnotfound = NULL)
    if (is.null(wn_col)) {
      stop("The 'wn_col' argument was not specified and no default was defined with set_spec_wn().")
    }
  }

  if (!wn_col %in% names(.data)) {
    stop(paste0("Column '", wn_col, "' was not found in '.data'."))
  }

  if (!is.numeric(.data[[wn_col]])) {
    stop(paste0("Column '", wn_col, "' must contain numeric values."))
  }

  wn_values <- .data[[wn_col]]
  if (is.null(wn_min)) wn_min <- min(wn_values, na.rm = TRUE)
  if (is.null(wn_max)) wn_max <- max(wn_values, na.rm = TRUE)

  if (wn_min >= wn_max) {
    stop("'wn_min' must be less than 'wn_max'.")
  }

  mat <- .data[.data[[wn_col]] >= wn_min & .data[[wn_col]] <= wn_max, ]

  if (nrow(mat) == 0) {
    stop("No data found in the specified wavenumber range (wn_min to wn_max).")
  }

  num_cols <- setdiff(names(mat), wn_col)
  num_cols <- num_cols[vapply(mat[num_cols], is.numeric, logical(1))]
  if (length(num_cols) == 0) {
    stop("No numeric column was found besides 'wn_col'.")
  }

  if (!is.logical(is_abs) || length(is_abs) != 1 || is.na(is_abs)) {
    stop("The 'is_abs' argument must be TRUE or FALSE.")
  }

  if (!is_abs) {
    mat <- spec_trans2abs(mat, wn_col = wn_col)
  }

  list(mat = mat, wn_col = wn_col, num_cols = num_cols)
}


# Apply a per-spectrum baseline function to every spectral column.
# 'bl_fun' must have signature function(y, x) and return a vector of length(y).
.spec_bl_apply <- function(prep, bl_fun, corrected = FALSE) {

  mat      <- prep$mat
  wn_col   <- prep$wn_col
  num_cols <- prep$num_cols
  x        <- mat[[wn_col]]

  out <- purrr::map_dfc(mat[num_cols], function(col) {
    if (all(is.na(col))) return(col)
    bl <- bl_fun(col, x)
    if (corrected) col - bl else bl
  })

  out[[wn_col]] <- x
  tibble::as_tibble(out[c(wn_col, num_cols)])
}


# Anchor-point spline baseline for ONE spectrum.
#   anchors   : numeric vector of wavenumbers, or NULL for automatic selection
#   n_windows : number of windows for automatic selection (min of each window)
#   anchor_halfwidth : if > 0, the anchor value is the minimum of y within
#                      +/- anchor_halfwidth (wavenumber units) around each
#                      anchor, instead of the value at the nearest point
#   spline_method    : passed to stats::spline() ("natural" or "fmm")
.bl_spline_anchor_vec <- function(y, x,
                                  anchors = NULL,
                                  n_windows = 20,
                                  anchor_halfwidth = 0,
                                  spline_method = "natural") {

  ok <- !is.na(y) & !is.na(x)
  xo <- x[ok]
  yo <- y[ok]

  if (length(yo) < 3) {
    return(rep(mean(yo), length(y)))
  }

  # work in increasing-x order (IR data is often stored descending)
  ord <- order(xo)
  xo  <- xo[ord]
  yo  <- yo[ord]
  n   <- length(yo)

  if (is.null(anchors)) {
    # --- automatic: minimum of each window + both ends ---------------------
    n_windows <- max(1L, min(as.integer(n_windows), n))
    win_id    <- cut(seq_len(n), breaks = n_windows, labels = FALSE)
    idx <- vapply(split(seq_len(n), win_id),
                  function(i) i[which.min(yo[i])],
                  integer(1))
    idx <- sort(unique(c(1L, idx, n)))
    xa  <- xo[idx]
    ya  <- yo[idx]
  } else {
    # --- user-defined anchors ----------------------------------------------
    anchors <- sort(unique(anchors[anchors >= min(xo) & anchors <= max(xo)]))
    if (length(anchors) < 2) {
      stop("At least two 'anchors' must fall inside the wavenumber range.")
    }
    ya <- vapply(anchors, function(a) {
      if (anchor_halfwidth > 0) {
        sel <- abs(xo - a) <= anchor_halfwidth
        if (any(sel)) return(min(yo[sel]))
      }
      yo[which.min(abs(xo - a))]
    }, numeric(1))
    xa <- anchors
  }

  if (length(xa) < 4) {
    bl <- stats::approx(xa, ya, xout = xo, rule = 2)$y
  } else {
    bl <- stats::spline(xa, ya, xout = xo, method = spline_method)$y
  }

  # back to original order / length (NAs stay NA)
  out <- rep(NA_real_, length(y))
  out[which(ok)[ord]] <- bl
  out
}


# Iterative smoothing-spline baseline for ONE spectrum.
# Spline analogue of IModPoly (Zhao et al. 2007): at each iteration a
# smoothing spline is fitted and points above fit + threshold * sd(residuals)
# are clipped to that level, so peaks are progressively removed. Converges on
# the relative change of sd(residuals). threshold = 1 is IModPoly; lower values
# push the baseline down (useful in band-dense regions); 0 behaves like ModPoly.
.bl_spline_iter_vec <- function(y, x,
                                df = 10,
                                spar = NULL,
                                threshold = 1,
                                max_iter = 100,
                                tol = 1e-4) {

  ok <- !is.na(y) & !is.na(x)
  xo <- x[ok]
  yo <- y[ok]

  if (length(yo) < 4) {
    return(rep(mean(yo), length(y)))
  }

  fit_spline <- function(yy) {
    if (is.null(spar)) {
      df_use <- min(df, length(unique(xo)) - 1)
      stats::smooth.spline(xo, yy, df = df_use)
    } else {
      stats::smooth.spline(xo, yy, spar = spar)
    }
  }

  # first pass: fit and remove points above the fit (peak removal)
  y_work <- yo
  bl     <- stats::predict(fit_spline(y_work), xo)$y
  dev    <- stats::sd(y_work - bl)
  y_work <- pmin(y_work, bl)
  delta  <- Inf

  for (i in seq_len(max_iter)) {
    bl      <- stats::predict(fit_spline(y_work), xo)$y
    dev_new <- stats::sd(y_work - bl)

    # IModPoly rule: points above fit + threshold * DEV are clipped to that
    # level, so the baseline stays within the noise instead of sinking below it
    y_work <- pmin(y_work, bl + threshold * dev_new)

    delta <- abs(dev_new - dev) / max(dev_new, .Machine$double.eps)
    dev   <- dev_new
    if (delta < tol) break
  }

  if (i == max_iter && delta >= tol) {
    warning(sprintf("spline iteration did not converge in %d iterations (delta = %.2e).",
                    max_iter, delta), call. = FALSE)
  }

  out <- rep(NA_real_, length(y))
  out[ok] <- bl
  out
}


# Argument checks shared by the anchor functions
.check_anchor_args <- function(anchors, n_windows, anchor_halfwidth, spline_method) {
  if (!is.null(anchors) && (!is.numeric(anchors) || length(anchors) < 2)) {
    stop("'anchors' must be NULL or a numeric vector with at least two wavenumbers.")
  }
  if (is.null(anchors) && (!is.numeric(n_windows) || length(n_windows) != 1 || n_windows < 1)) {
    stop("'n_windows' must be a single positive number.")
  }
  if (!is.numeric(anchor_halfwidth) || length(anchor_halfwidth) != 1 || anchor_halfwidth < 0) {
    stop("'anchor_halfwidth' must be a single non-negative number.")
  }
  match.arg(spline_method, c("natural", "fmm"))
}

# Argument checks shared by the iterative functions
.check_iter_args <- function(df, spar, threshold, max_iter, tol) {
  if (!is.numeric(threshold) || length(threshold) != 1 || threshold < 0) {
    stop("'threshold' must be a single non-negative number.")
  }
  if (is.null(spar) && (!is.numeric(df) || length(df) != 1 || df <= 1)) {
    stop("'df' must be a single number greater than 1.")
  }
  if (!is.null(spar) && (!is.numeric(spar) || length(spar) != 1)) {
    stop("'spar' must be NULL or a single number (usually between 0 and 1).")
  }
  if (!is.numeric(max_iter) || length(max_iter) != 1 || max_iter < 1) {
    stop("'max_iter' must be a single positive integer.")
  }
  if (!is.numeric(tol) || length(tol) != 1 || tol <= 0) {
    stop("'tol' must be a single positive number.")
  }
  invisible(TRUE)
}


# -----------------------------------------------------------------------------
# Anchor-point spline
# -----------------------------------------------------------------------------

#' Extract Anchor-Point Spline Baseline from Spectral Data
#'
#' Estimates the baseline of each spectrum by interpolating a cubic spline
#' through a set of anchor points assumed to lie on the baseline. Anchors can
#' be supplied by the user (wavenumbers of band-free regions) or selected
#' automatically as the minimum intensity within equally sized windows.
#' Returns only the baseline, not the corrected data.
#'
#' @param .data A `data.frame` or `tibble` containing spectral data.
#' @param wn_col A character string with the name of the wavenumber column. If
#'   `NULL`, the default defined with [set_spec_wn()] is used.
#' @param wn_min,wn_max Numeric limits of the wavenumber range to process. If
#'   `NULL`, the full range is used.
#' @param anchors Optional numeric vector of wavenumbers used as anchor points.
#'   If `NULL` (default), anchors are selected automatically.
#' @param n_windows Number of windows used for automatic anchor selection
#'   (ignored when `anchors` is given). More windows follow the baseline more
#'   closely but may cut into broad bands. Default is 20.
#' @param anchor_halfwidth Non-negative number. When `anchors` is given and this
#'   is greater than zero, the anchor intensity is the minimum within
#'   +/- `anchor_halfwidth` (in wavenumber units) around each anchor, which makes
#'   it less sensitive to noise. Default is 0 (value at the nearest point).
#' @param spline_method Spline type passed to [stats::spline()]: `"natural"`
#'   (default) or `"fmm"`.
#' @param is_abs Logical. If `TRUE`, data are used as absorbance; if `FALSE`,
#'   data are converted to absorbance with [spec_trans2abs()] first.
#'
#' @return A `tibble` with the wavenumber column and the estimated baseline for
#'   each spectral column.
#'
#' @seealso [spec_blc_splineAnchor()], [spec_bl_splineIter()],
#'   [spec_bl_rubberband()]
#'
#' @importFrom stats spline approx
#' @importFrom purrr map_dfc
#' @importFrom tibble as_tibble
#'
#' @examples
#' data("CoHAspec")
#' # automatic anchors
#' spec_bl_splineAnchor(CoHAspec, wn_col = "Wavenumber", n_windows = 25)
#'
#' # user-defined anchors in band-free regions
#' spec_bl_splineAnchor(CoHAspec, wn_col = "Wavenumber",
#'                      anchors = c(400, 800, 1800, 2500, 3800),
#'                      anchor_halfwidth = 10)
#'
#' @export
spec_bl_splineAnchor <- function(.data,
                                 wn_col = NULL,
                                 wn_min = NULL,
                                 wn_max = NULL,
                                 anchors = NULL,
                                 n_windows = 20,
                                 anchor_halfwidth = 0,
                                 spline_method = c("natural", "fmm"),
                                 is_abs = TRUE) {

  spline_method <- .check_anchor_args(anchors, n_windows, anchor_halfwidth, spline_method)
  prep <- .spec_bl_prepare(.data, wn_col, wn_min, wn_max, is_abs)

  .spec_bl_apply(prep, function(y, x) {
    .bl_spline_anchor_vec(y, x,
                          anchors = anchors,
                          n_windows = n_windows,
                          anchor_halfwidth = anchor_halfwidth,
                          spline_method = spline_method)
  }, corrected = FALSE)
}


#' Apply Anchor-Point Spline Baseline Correction to Spectral Data
#'
#' Subtracts the baseline estimated by [spec_bl_splineAnchor()] from each
#' spectrum.
#'
#' @inheritParams spec_bl_splineAnchor
#'
#' @return A `tibble` with the wavenumber column and the baseline-corrected
#'   spectral columns.
#'
#' @seealso [spec_bl_splineAnchor()], [spec_blc_splineIter()]
#'
#' @examples
#' data("CoHAspec")
#' CoHAspec |>
#'   spec_blc_splineAnchor(wn_col = "Wavenumber", n_windows = 25) |>
#'   spec_smartplot(wn_col = "Wavenumber")
#'
#' @export
spec_blc_splineAnchor <- function(.data,
                                  wn_col = NULL,
                                  wn_min = NULL,
                                  wn_max = NULL,
                                  anchors = NULL,
                                  n_windows = 20,
                                  anchor_halfwidth = 0,
                                  spline_method = c("natural", "fmm"),
                                  is_abs = TRUE) {

  spline_method <- .check_anchor_args(anchors, n_windows, anchor_halfwidth, spline_method)
  prep <- .spec_bl_prepare(.data, wn_col, wn_min, wn_max, is_abs)

  .spec_bl_apply(prep, function(y, x) {
    .bl_spline_anchor_vec(y, x,
                          anchors = anchors,
                          n_windows = n_windows,
                          anchor_halfwidth = anchor_halfwidth,
                          spline_method = spline_method)
  }, corrected = TRUE)
}


# -----------------------------------------------------------------------------
# Iterative smoothing spline
# -----------------------------------------------------------------------------

#' Extract Iterative Smoothing-Spline Baseline from Spectral Data
#'
#' Estimates the baseline of each spectrum by iteratively fitting a smoothing
#' spline ([stats::smooth.spline()]) and clipping the points that lie above
#' the fit plus `threshold` standard deviations of the residuals. Peaks are
#' progressively removed until the residual standard deviation stabilises.
#' This is the spline analogue of the improved modified polynomial fitting
#' (IModPoly) approach and copes better with irregular baselines than a single
#' low-order polynomial. Returns only the baseline.
#'
#' @inheritParams spec_bl_splineAnchor
#' @param df Equivalent degrees of freedom of the smoothing spline. Lower values
#'   give stiffer baselines that do not follow bands; higher values follow
#'   curvature more closely but may enter broad bands. Default is 10. Ignored
#'   when `spar` is given.
#' @param spar Optional smoothing parameter passed to [stats::smooth.spline()]
#'   (typically between 0 and 1; higher is smoother). Overrides `df`.
#' @param threshold Non-negative number. Points above the fit plus
#'   `threshold` residual standard deviations are clipped at each iteration.
#'   The default, 1, is the IModPoly rule and keeps the baseline within the
#'   noise. Lower values (e.g. 0.25-0.5) push the baseline down and help in
#'   narrow, band-dense regions such as 900-1800 cm-1, usually at the cost of
#'   more iterations; 0 behaves like the original ModPoly.
#' @param max_iter Maximum number of iterations. Default is 100.
#' @param tol Convergence tolerance on the relative change of the residual
#'   standard deviation between iterations. Default is `1e-4`.
#'
#' @return A `tibble` with the wavenumber column and the estimated baseline for
#'   each spectral column.
#'
#' @seealso [spec_blc_splineIter()], [spec_bl_splineAnchor()]
#'
#' @references
#' Lieber, C. A. and Mahadevan-Jansen, A. (2003). Automated method for
#' subtraction of fluorescence from biological Raman spectra. Applied
#' Spectroscopy, 57(11), 1363-1367. \doi{10.1366/000370203322554518}
#'
#' Zhao, J., Lui, H., McLean, D. I. and Zeng, H. (2007). Automated
#' autofluorescence background subtraction algorithm for biomedical Raman
#' spectroscopy. Applied Spectroscopy, 61(11), 1225-1232.
#' \doi{10.1366/000370207782597003}
#'
#' @importFrom stats smooth.spline predict sd
#' @importFrom purrr map_dfc
#' @importFrom tibble as_tibble
#'
#' @examples
#' data("CoHAspec")
#' spec_bl_splineIter(CoHAspec, wn_col = "Wavenumber", df = 8)
#'
#' # band-dense fingerprint region: stiffer spline, lower threshold
#' CoHAspec |>
#'   spec_bl_splineIter(wn_col = "Wavenumber", wn_min = 900, wn_max = 1800,
#'                      df = 4, threshold = 0.5, max_iter = 200)
#'
#' @export
spec_bl_splineIter <- function(.data,
                               wn_col = NULL,
                               wn_min = NULL,
                               wn_max = NULL,
                               df = 10,
                               spar = NULL,
                               threshold = 1,
                               max_iter = 100,
                               tol = 1e-4,
                               is_abs = TRUE) {

  .check_iter_args(df, spar, threshold, max_iter, tol)
  prep <- .spec_bl_prepare(.data, wn_col, wn_min, wn_max, is_abs)

  .spec_bl_apply(prep, function(y, x) {
    .bl_spline_iter_vec(y, x, df = df, spar = spar, threshold = threshold,
                        max_iter = max_iter, tol = tol)
  }, corrected = FALSE)
}


#' Apply Iterative Smoothing-Spline Baseline Correction to Spectral Data
#'
#' Subtracts the baseline estimated by [spec_bl_splineIter()] from each
#' spectrum.
#'
#' @inheritParams spec_bl_splineIter
#'
#' @return A `tibble` with the wavenumber column and the baseline-corrected
#'   spectral columns.
#'
#' @seealso [spec_bl_splineIter()], [spec_blc_splineAnchor()]
#'
#' @examples
#' data("CoHAspec")
#' CoHAspec |>
#'   spec_blc_splineIter(wn_col = "Wavenumber", df = 8) |>
#'   spec_smartplot(wn_col = "Wavenumber")
#'
#' @export
spec_blc_splineIter <- function(.data,
                                wn_col = NULL,
                                wn_min = NULL,
                                wn_max = NULL,
                                df = 10,
                                spar = NULL,
                                threshold = 1,
                                max_iter = 100,
                                tol = 1e-4,
                                is_abs = TRUE) {

  .check_iter_args(df, spar, threshold, max_iter, tol)
  prep <- .spec_bl_prepare(.data, wn_col, wn_min, wn_max, is_abs)

  .spec_bl_apply(prep, function(y, x) {
    .bl_spline_iter_vec(y, x, df = df, spar = spar, threshold = threshold,
                        max_iter = max_iter, tol = tol)
  }, corrected = TRUE)
}

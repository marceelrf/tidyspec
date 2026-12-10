# Changelog

## tidyspec 0.5.0

### New functions

#### `spec_bl_splineAnchor()` / `spec_blc_splineAnchor()`

- **Anchor-point spline baseline**: Estimate (`spec_bl_`) or subtract
  (`spec_blc_`) a baseline by interpolating a cubic spline through
  anchor points
- **Automatic anchors**: Minimum intensity within `n_windows` equally
  sized windows (default), always including both spectral ends
- **User-defined anchors**: Supply wavenumbers of band-free regions via
  `anchors`
- **Noise-robust anchors**: `anchor_halfwidth` takes the local minimum
  within +/- a wavenumber window around each anchor
- **Spline type**: `"natural"` (default) or `"fmm"` via `spline_method`

#### `spec_bl_splineIter()` / `spec_blc_splineIter()`

- **Iterative smoothing-spline baseline**: Spline analogue of the
  improved modified polynomial fitting (IModPoly; Zhao et al., 2007)
- **Peak removal**: At each iteration, points above the fit plus one
  residual standard deviation are clipped, so the baseline stays within
  the noise instead of sinking below it
- **Smoothness control**: `df` (default 10) or `spar`, passed to
  [`stats::smooth.spline()`](https://rdrr.io/r/stats/smooth.spline.html)
- **Convergence control**: `max_iter` and `tol`, with a warning if
  convergence is not reached
- **Irregular baselines**: Handles curved or fluorescence-like
  backgrounds better than a single low-order polynomial

### Enhancements

- All new functions follow the existing `spec_bl_*` / `spec_blc_*`
  conventions (`wn_col`, `wn_min`, `wn_max`, `is_abs`) and integrate
  with
  [`set_spec_wn()`](https://marceelrf.github.io/tidyspec/reference/set_spec_wn.md)
- `spec_blc_*` functions are computed as the original spectrum minus the
  corresponding `spec_bl_*` baseline, ensuring consistency between both
  outputs
- Splines are fitted on the actual wavenumber values, so they work with
  ascending or descending wavenumber order and with missing values
  (`NA`)
- No new package dependencies (only `stats`)

### Bug fixes

- Fixed the `is_abs = FALSE` path in
  [`spec_bl_rollingBall()`](https://marceelrf.github.io/tidyspec/reference/spec_bl_rollingBall.md),
  [`spec_blc_rollingBall()`](https://marceelrf.github.io/tidyspec/reference/spec_blc_rollingBall.md),
  [`spec_bl_rubberband()`](https://marceelrf.github.io/tidyspec/reference/spec_bl_rubberband.md)
  and
  [`spec_blc_rubberband()`](https://marceelrf.github.io/tidyspec/reference/spec_blc_rubberband.md),
  which passed `!!rlang::sym(wn_col)` to
  [`spec_trans2abs()`](https://marceelrf.github.io/tidyspec/reference/spec_trans2abs.md)
  outside a tidy-eval context

## tidyspec 0.4.0

### New functions

#### `spec_join()`

- **Join multiple spectral tibbles**: Combine two or more spectral
  datasets that share the same wavenumber column
- **Flexible join types**: Support for “full” (default), “inner”, and
  “left” joins
- **Conflict handling**: Automatic suffix handling for duplicate column
  names
- **Validation**: Comprehensive checks for input tibbles and wavenumber
  column consistency
- **Integration**: Full compatibility with the tidyspec workflow and
  [`set_spec_wn()`](https://marceelrf.github.io/tidyspec/reference/set_spec_wn.md)
  global settings

#### `spec_values_at()`

- **Extract values at specific wavenumbers**: Retrieve spectral
  intensities at user-defined wavenumber positions
- **Multiple extraction methods**:
  - `"closest"`: Find nearest wavenumber matches (default)
  - `"exact"`: Return only exact matches, NA for non-matches
  - `"interpolate"`: Use linear interpolation between adjacent data
    points
- **Flexible output formats**:
  - `"wide"`: Wavenumbers as rows, samples as columns (default)
  - `"long"`: Tidy format with wavenumber, sample, and value columns
- **Tolerance control**: Set maximum allowed difference for closest
  matching
- **Use cases**: Ideal for peak analysis, sample comparison, and
  creating datasets for statistical analysis

### Enhancements

- Both new functions follow tidyspec conventions with consistent
  parameter naming and behavior
- Integration with the global wavenumber column system
  ([`set_spec_wn()`](https://marceelrf.github.io/tidyspec/reference/set_spec_wn.md))
- Comprehensive input validation and informative error messages
- Support for the standard tidyspec warning system for parameter
  defaults

### Documentation

- Added comprehensive documentation with examples for both new functions
- Detailed parameter descriptions and method explanations
- Usage examples covering common spectroscopy workflows

## tidyspec 0.3.0

### New Features

#### Spectral Interpolation Functions

- Added
  [`spec_interpolate_left()`](https://marceelrf.github.io/tidyspec/reference/spec_interpolate_left.md)
  for interpolating spectral data to match reference wavenumber grids
  (left join style)
- Added
  [`spec_interpolate_right()`](https://marceelrf.github.io/tidyspec/reference/spec_interpolate_right.md)
  for combining datasets with interpolated reference data (right join
  style)
- Added
  [`spec_interpolate_regular()`](https://marceelrf.github.io/tidyspec/reference/spec_interpolate_regular.md)
  for creating regular wavenumber grids with specified resolution
- Support for multiple interpolation methods:
  - `"linear"` - Linear interpolation (base R)
  - `"pchip"` - Piecewise Cubic Hermite Interpolating Polynomial
    (requires `pracma`)
  - `"spline"` - Cubic spline interpolation (base R)
  - `"akima"` - Akima spline interpolation (requires `akima`)
- Optional extrapolation control with `extrapolate` parameter
- Automatic handling of overlapping column names with customizable
  suffixes
- Consistent integration with tidyspec environment for automatic
  wavenumber column detection

### Dependencies

- Added `pracma` and `akima` to Suggests for advanced interpolation
  methods
- Functions gracefully handle missing optional dependencies with
  informative error messages

### Documentation

- Comprehensive documentation for all interpolation functions with usage
  examples
- Clear explanation of join-style behavior for spectral data alignment

## tidyspec 0.2.0

### New Features

#### Baseline Correction Functions

- Added
  [`spec_blc_rubberband()`](https://marceelrf.github.io/tidyspec/reference/spec_blc_rubberband.md)
  function for rubberband baseline correction of spectral data
- Added
  [`spec_bl_rubberband()`](https://marceelrf.github.io/tidyspec/reference/spec_bl_rubberband.md)
  function to extract rubberband baseline from spectral data
- Rubberband method provides automatic baseline correction by connecting
  local minima points
- Both functions support customizable segment length and baseline
  smoothing options

### Improvements

- Enhanced baseline correction options with rubberband algorithm
  alongside existing rolling ball method
- Consistent API design between rolling ball and rubberband baseline
  functions

### Documentation

- Added a `NEWS.md` file to track changes to the package

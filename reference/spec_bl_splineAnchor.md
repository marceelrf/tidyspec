# Extract Anchor-Point Spline Baseline from Spectral Data

Estimates the baseline of each spectrum by interpolating a cubic spline
through a set of anchor points assumed to lie on the baseline. Anchors
can be supplied by the user (wavenumbers of band-free regions) or
selected automatically as the minimum intensity within equally sized
windows. Returns only the baseline, not the corrected data.

## Usage

``` r
spec_bl_splineAnchor(
  .data,
  wn_col = NULL,
  wn_min = NULL,
  wn_max = NULL,
  anchors = NULL,
  n_windows = 20,
  anchor_halfwidth = 0,
  spline_method = c("natural", "fmm"),
  is_abs = TRUE
)
```

## Arguments

- .data:

  A \`data.frame\` or \`tibble\` containing spectral data.

- wn_col:

  A character string with the name of the wavenumber column. If
  \`NULL\`, the default defined with \[set_spec_wn()\] is used.

- wn_min, wn_max:

  Numeric limits of the wavenumber range to process. If \`NULL\`, the
  full range is used.

- anchors:

  Optional numeric vector of wavenumbers used as anchor points. If
  \`NULL\` (default), anchors are selected automatically.

- n_windows:

  Number of windows used for automatic anchor selection (ignored when
  \`anchors\` is given). More windows follow the baseline more closely
  but may cut into broad bands. Default is 20.

- anchor_halfwidth:

  Non-negative number. When \`anchors\` is given and this is greater
  than zero, the anchor intensity is the minimum within +/-
  \`anchor_halfwidth\` (in wavenumber units) around each anchor, which
  makes it less sensitive to noise. Default is 0 (value at the nearest
  point).

- spline_method:

  Spline type passed to \[stats::spline()\]: \`"natural"\` (default) or
  \`"fmm"\`.

- is_abs:

  Logical. If \`TRUE\`, data are used as absorbance; if \`FALSE\`, data
  are converted to absorbance with \[spec_trans2abs()\] first.

## Value

A \`tibble\` with the wavenumber column and the estimated baseline for
each spectral column.

## See also

\[spec_blc_splineAnchor()\], \[spec_bl_splineIter()\],
\[spec_bl_rubberband()\]

## Examples

``` r
data("CoHAspec")
# automatic anchors
spec_bl_splineAnchor(CoHAspec, wn_col = "Wavenumber", n_windows = 25)
#> # A tibble: 1,868 × 5
#>    Wavenumber CoHA01 CoHA025 CoHA05 CoHA100
#>         <dbl>  <dbl>   <dbl>  <dbl>   <dbl>
#>  1       399.  0.871    1.36  1.17    1.05 
#>  2       401.  0.859    1.34  1.15    1.03 
#>  3       403.  0.847    1.32  1.13    1.01 
#>  4       405.  0.835    1.30  1.11    0.988
#>  5       407.  0.823    1.27  1.09    0.968
#>  6       409.  0.811    1.25  1.07    0.947
#>  7       411.  0.799    1.23  1.05    0.927
#>  8       413.  0.788    1.21  1.04    0.906
#>  9       415.  0.776    1.19  1.02    0.886
#> 10       417.  0.765    1.17  0.998   0.866
#> # ℹ 1,858 more rows

# user-defined anchors in band-free regions
spec_bl_splineAnchor(CoHAspec, wn_col = "Wavenumber",
                     anchors = c(400, 800, 1800, 2500, 3800),
                     anchor_halfwidth = 10)
#> # A tibble: 1,868 × 5
#>    Wavenumber CoHA01 CoHA025 CoHA05 CoHA100
#>         <dbl>  <dbl>   <dbl>  <dbl>   <dbl>
#>  1       399.  0.872    1.14  0.937   0.829
#>  2       401.  0.871    1.14  0.936   0.828
#>  3       403.  0.871    1.13  0.936   0.827
#>  4       405.  0.871    1.13  0.935   0.825
#>  5       407.  0.870    1.13  0.935   0.824
#>  6       409.  0.870    1.13  0.934   0.823
#>  7       411.  0.870    1.13  0.934   0.822
#>  8       413.  0.869    1.13  0.933   0.821
#>  9       415.  0.869    1.12  0.933   0.820
#> 10       417.  0.869    1.12  0.932   0.819
#> # ℹ 1,858 more rows
```

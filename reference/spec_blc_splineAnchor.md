# Apply Anchor-Point Spline Baseline Correction to Spectral Data

Subtracts the baseline estimated by \[spec_bl_splineAnchor()\] from each
spectrum.

## Usage

``` r
spec_blc_splineAnchor(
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

A \`tibble\` with the wavenumber column and the baseline-corrected
spectral columns.

## See also

\[spec_bl_splineAnchor()\], \[spec_blc_splineIter()\]

## Examples

``` r
data("CoHAspec")
CoHAspec |>
  spec_blc_splineAnchor(wn_col = "Wavenumber", n_windows = 25) |>
  spec_smartplot(wn_col = "Wavenumber")
#> Warning: xmin not specified. Using default value: 399.1992.
#> This message is shown at most once every 2 hours.
#> Warning: xmax not specified. Using default value: 3999.706.
#> This message is shown at most once every 2 hours.

```

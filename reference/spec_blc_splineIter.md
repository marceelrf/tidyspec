# Apply Iterative Smoothing-Spline Baseline Correction to Spectral Data

Subtracts the baseline estimated by \[spec_bl_splineIter()\] from each
spectrum.

## Usage

``` r
spec_blc_splineIter(
  .data,
  wn_col = NULL,
  wn_min = NULL,
  wn_max = NULL,
  df = 10,
  spar = NULL,
  threshold = 1,
  max_iter = 100,
  tol = 1e-04,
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

- df:

  Equivalent degrees of freedom of the smoothing spline. Lower values
  give stiffer baselines that do not follow bands; higher values follow
  curvature more closely but may enter broad bands. Default is 10.
  Ignored when \`spar\` is given.

- spar:

  Optional smoothing parameter passed to \[stats::smooth.spline()\]
  (typically between 0 and 1; higher is smoother). Overrides \`df\`.

- threshold:

  Non-negative number. Points above the fit plus \`threshold\` residual
  standard deviations are clipped at each iteration. The default, 1, is
  the IModPoly rule and keeps the baseline within the noise. Lower
  values (e.g. 0.25-0.5) push the baseline down and help in narrow,
  band-dense regions such as 900-1800 cm-1, usually at the cost of more
  iterations; 0 behaves like the original ModPoly.

- max_iter:

  Maximum number of iterations. Default is 100.

- tol:

  Convergence tolerance on the relative change of the residual standard
  deviation between iterations. Default is \`1e-4\`.

- is_abs:

  Logical. If \`TRUE\`, data are used as absorbance; if \`FALSE\`, data
  are converted to absorbance with \[spec_trans2abs()\] first.

## Value

A \`tibble\` with the wavenumber column and the baseline-corrected
spectral columns.

## See also

\[spec_bl_splineIter()\], \[spec_blc_splineAnchor()\]

## Examples

``` r
data("CoHAspec")
CoHAspec |>
  spec_blc_splineIter(wn_col = "Wavenumber", df = 8) |>
  spec_smartplot(wn_col = "Wavenumber")

```

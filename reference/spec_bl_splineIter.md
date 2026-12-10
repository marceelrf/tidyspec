# Extract Iterative Smoothing-Spline Baseline from Spectral Data

Estimates the baseline of each spectrum by iteratively fitting a
smoothing spline (\[stats::smooth.spline()\]) and clipping the points
that lie above the fit plus \`threshold\` standard deviations of the
residuals. Peaks are progressively removed until the residual standard
deviation stabilises. This is the spline analogue of the improved
modified polynomial fitting (IModPoly) approach and copes better with
irregular baselines than a single low-order polynomial. Returns only the
baseline.

## Usage

``` r
spec_bl_splineIter(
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

A \`tibble\` with the wavenumber column and the estimated baseline for
each spectral column.

## References

Lieber, C. A. and Mahadevan-Jansen, A. (2003). Automated method for
subtraction of fluorescence from biological Raman spectra. Applied
Spectroscopy, 57(11), 1363-1367.
[doi:10.1366/000370203322554518](https://doi.org/10.1366/000370203322554518)

Zhao, J., Lui, H., McLean, D. I. and Zeng, H. (2007). Automated
autofluorescence background subtraction algorithm for biomedical Raman
spectroscopy. Applied Spectroscopy, 61(11), 1225-1232.
[doi:10.1366/000370207782597003](https://doi.org/10.1366/000370207782597003)

## See also

\[spec_blc_splineIter()\], \[spec_bl_splineAnchor()\]

## Examples

``` r
data("CoHAspec")
spec_bl_splineIter(CoHAspec, wn_col = "Wavenumber", df = 8)
#> # A tibble: 1,868 × 5
#>    Wavenumber CoHA01 CoHA025 CoHA05 CoHA100
#>         <dbl>  <dbl>   <dbl>  <dbl>   <dbl>
#>  1       399.  0.736   0.786  0.680   0.525
#>  2       401.  0.736   0.786  0.681   0.525
#>  3       403.  0.737   0.787  0.682   0.526
#>  4       405.  0.737   0.787  0.683   0.527
#>  5       407.  0.737   0.787  0.684   0.528
#>  6       409.  0.738   0.787  0.685   0.528
#>  7       411.  0.738   0.788  0.686   0.529
#>  8       413.  0.738   0.788  0.687   0.530
#>  9       415.  0.739   0.788  0.688   0.530
#> 10       417.  0.739   0.788  0.689   0.531
#> # ℹ 1,858 more rows

# band-dense fingerprint region: stiffer spline, lower threshold
CoHAspec |>
  spec_bl_splineIter(wn_col = "Wavenumber", wn_min = 900, wn_max = 1800,
                     df = 4, threshold = 0.5, max_iter = 200)
#> # A tibble: 467 × 5
#>    Wavenumber CoHA01 CoHA025 CoHA05 CoHA100
#>         <dbl>  <dbl>   <dbl>  <dbl>   <dbl>
#>  1       901.   1.03    1.14   1.10   0.996
#>  2       903.   1.03    1.14   1.10   0.995
#>  3       904.   1.03    1.14   1.10   0.995
#>  4       906.   1.03    1.13   1.10   0.994
#>  5       908.   1.03    1.13   1.10   0.993
#>  6       910.   1.03    1.13   1.10   0.993
#>  7       912.   1.02    1.13   1.10   0.992
#>  8       914.   1.02    1.13   1.10   0.992
#>  9       916.   1.02    1.13   1.10   0.991
#> 10       918.   1.02    1.13   1.10   0.990
#> # ℹ 457 more rows
```

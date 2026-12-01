# Obtain posterior draws of meta-d' model parameters

Given a data frame and a meta-d' model, adds estimates of all model
parameters. For `linpred_draws_metad` and `add_linpred_draws_metad`,
parameters are returned in a tidy tibble with one row per posterior
draw. For `linpred_rvars_metad` and `add_linpred_rvars_metad`,
parameters are returned as
[posterior::rvar](https://mc-stan.org/posterior/reference/rvar.html)s,
with one row per row in `newdata`.

## Usage

``` r
linpred_draws_metad(object, newdata, ..., pivot_longer = FALSE)

add_linpred_draws_metad(newdata, object, ..., pivot_longer = FALSE)

linpred_rvars_metad(object, newdata, ..., pivot_longer = FALSE)

add_linpred_rvars_metad(newdata, object, ..., pivot_longer = FALSE)
```

## Arguments

- object:

  The `brms` model with the `metad` family

- newdata:

  A data frame from which to generate posterior predictions

- ...:

  Additional arguments passed to
  [tidybayes::add_linpred_draws](https://mjskay.github.io/tidybayes/reference/add_predicted_draws.html)
  or
  [tidybayes::add_linpred_rvars](https://mjskay.github.io/tidybayes/reference/add_predicted_rvars.html)

- pivot_longer:

  Return the draws in long format?

  - if `TRUE`, resulting data frame has one row per posterior draw per
    model parameter

  - if `FALSE` (default), resulting data frame has one row per posterior
    draw

## Value

a tibble containing posterior draws of model parameters with the
following columns:

- `.row`: the row of `newdata`

- `.chain`, `.iteration`, `.draw`: for `linpred_draws_metad`,
  identifiers for the posterior sample

- `.variable`, `.value`: if `pivot_longer=TRUE`, `.variable` identifies
  different meta-d' model parameters and `.value` stores posterior
  samples

- `M`, `dprime`, `c`, `meta_dprime`, `meta_c`, `meta_c2_0_<k>`,
  `meta_c2_1_<k>`: if `pivot_longer=FALSE`, posterior samples of all
  meta-d' model parameters. If `response_specific=TRUE`, uses `M_0`,
  `M_1`, `meta_dprime_0`, `meta_dprime_1`, `meta_c_0`, `meta_c_1`
  instead of `M`, `meta_dprime`, and `meta_c`.

## See also

[`tidybayes::linpred_draws()`](https://mjskay.github.io/tidybayes/reference/add_predicted_draws.html),
[`tidybayes::linpred_rvars()`](https://mjskay.github.io/tidybayes/reference/add_predicted_rvars.html)

## Examples

``` r
# \donttest{
newdata <- tidyr::tibble(.row = 1)

# obtain model parameters (wide format)
# equivalent to `add_linpred_draws_metad(newdata, example_model())`
linpred_draws_metad(example_model(), newdata)
#> # A tibble: 1,000 × 15
#> # Groups:   .row [1]
#>     .row .chain .iteration .draw     M dprime         c meta_dprime    meta_c
#>    <int>  <int>      <int> <int> <dbl>  <dbl>     <dbl>       <dbl>     <dbl>
#>  1     1     NA         NA     1 1.21   0.889 -0.0127         1.08  -0.0127  
#>  2     1     NA         NA     2 0.921  1.08   0.0822         0.998  0.0822  
#>  3     1     NA         NA     3 1.15   1.14   0.0448         1.31   0.0448  
#>  4     1     NA         NA     4 1.39   0.780  0.0374         1.08   0.0374  
#>  5     1     NA         NA     5 1.07   1.07   0.000171       1.14   0.000171
#>  6     1     NA         NA     6 1.01   1.04  -0.0394         1.05  -0.0394  
#>  7     1     NA         NA     7 0.928  1.03  -0.0487         0.951 -0.0487  
#>  8     1     NA         NA     8 1.05   1.09  -0.0515         1.14  -0.0515  
#>  9     1     NA         NA     9 0.979  1.08  -0.0271         1.05  -0.0271  
#> 10     1     NA         NA    10 1.03   0.975  0.00744        1.01   0.00744 
#> # ℹ 990 more rows
#> # ℹ 6 more variables: meta_c2_0_1 <dbl>, meta_c2_0_2 <dbl>, meta_c2_0_3 <dbl>,
#> #   meta_c2_1_1 <dbl>, meta_c2_1_2 <dbl>, meta_c2_1_3 <dbl>

# obtain model parameters (long format)
# equivalent to `add_linpred_draws_metad(newdata, example_model(), pivot_longer = TRUE)`
linpred_draws_metad(example_model(), newdata, pivot_longer = TRUE)
#> # A tibble: 11,000 × 6
#> # Groups:   .row, .variable [11]
#>     .row .chain .iteration .draw .variable    .value
#>    <int>  <int>      <int> <int> <chr>         <dbl>
#>  1     1     NA         NA     1 M            1.21  
#>  2     1     NA         NA     1 meta_dprime  1.08  
#>  3     1     NA         NA     1 meta_c      -0.0127
#>  4     1     NA         NA     1 meta_c2_0_1 -0.396 
#>  5     1     NA         NA     1 meta_c2_0_2 -0.962 
#>  6     1     NA         NA     1 meta_c2_0_3 -1.63  
#>  7     1     NA         NA     1 meta_c2_1_1  0.475 
#>  8     1     NA         NA     1 meta_c2_1_2  1.02  
#>  9     1     NA         NA     1 meta_c2_1_3  1.60  
#> 10     1     NA         NA     1 dprime       0.889 
#> # ℹ 10,990 more rows

# obtain model parameters (wide format, posterior::rvar)
# equivalent to `add_linpred_rvars_metad(newdata, example_model())`
linpred_rvars_metad(example_model(), newdata)
#> # A tibble: 1 × 12
#> # Groups:   .row [1]
#>    .row           M     dprime              c meta_dprime         meta_c
#>   <dbl>  <rvar[1d]> <rvar[1d]>     <rvar[1d]>  <rvar[1d]>     <rvar[1d]>
#> 1     1  1.1 ± 0.15  1 ± 0.086  0.023 ± 0.043  1.1 ± 0.11  0.023 ± 0.043
#> # ℹ 6 more variables: meta_c2_0_1 <rvar[1d]>, meta_c2_0_2 <rvar[1d]>,
#> #   meta_c2_0_3 <rvar[1d]>, meta_c2_1_1 <rvar[1d]>, meta_c2_1_2 <rvar[1d]>,
#> #   meta_c2_1_3 <rvar[1d]>

# obtain model parameters (long format, posterior::rvar)
# equivalent to `add_linpred_rvars_metad(newdata, example_model(), pivot_longer = TRUE)`
linpred_rvars_metad(example_model(), newdata, pivot_longer = TRUE)
#> # A tibble: 11 × 3
#> # Groups:   .row, .variable [11]
#>     .row .variable            .value
#>    <dbl> <chr>            <rvar[1d]>
#>  1     1 M             1.100 ± 0.147
#>  2     1 meta_dprime   1.117 ± 0.114
#>  3     1 meta_c        0.023 ± 0.043
#>  4     1 meta_c2_0_1  -0.455 ± 0.044
#>  5     1 meta_c2_0_2  -0.970 ± 0.050
#>  6     1 meta_c2_0_3  -1.603 ± 0.065
#>  7     1 meta_c2_1_1   0.504 ± 0.043
#>  8     1 meta_c2_1_2   1.042 ± 0.051
#>  9     1 meta_c2_1_3   1.587 ± 0.064
#> 10     1 dprime        1.023 ± 0.086
#> 11     1 c             0.023 ± 0.043
# }
```

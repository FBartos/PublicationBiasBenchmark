# PET-PEESE (Precision-Effect Test and Precision-Effect Estimate with Standard Errors) Method

Implements the Precision-Effect Test and Precision-Effect Estimate with
Standard Errors (PET-PEESE) regresses effect sizes against standard
errors (PET) or standard errors^2 (PEESE) to correct for publication
bias. The intercept represents the bias-corrected effect size estimate.
Its confidence interval and p-value use the t distribution with the
residual degrees of freedom of the selected regression (k - 2). See
Stanley and Doucouliagos (2014) for details.

## Usage

``` r
# S3 method for class 'PETPEESE'
method(method_name, data, settings)
```

## Arguments

- method_name:

  Method name (automatically passed)

- data:

  Data frame with yi (effect sizes) and sei (standard errors)

- settings:

  List of method settings (see Details)

## Value

Data frame with PET-PEESE results

## Details

The following settings are implemented

- `"default"`:

  (`conditional_alpha = 0.10`) reports the PEESE estimate when PET's
  effect is positive and its two-sided p-value is at most 0.10 (a
  one-sided test of a positive effect at 0.05), and the PET estimate
  otherwise, including when PET's effect is significantly negative. This
  is the rule of the simulation code of Carter et al. (2019) and Hong
  and Reed (2021) .

## References

Carter EC, Schönbrodt FD, Gervais WM, Hilgard J (2019). “Correcting for
bias in psychology: A comparison of meta-analytic methods.” *Advances in
Methods and Practices in Psychological Science*, **2**(2), 115-144.
[doi:10.1177/2515245919847196](https://doi.org/10.1177/2515245919847196)
.  
  
Hong S, Reed WR (2021). “Using Monte Carlo experiments to select
meta-analytic estimators.” *Research Synthesis Methods*, **12**(2),
192-215. [doi:10.1002/jrsm.1467](https://doi.org/10.1002/jrsm.1467) .  
  
Stanley TD, Doucouliagos H (2014). “Meta-regression approximations to
reduce publication selection bias.” *Research Synthesis Methods*,
**5**(1), 60–78.
[doi:10.1002/jrsm.1095](https://doi.org/10.1002/jrsm.1095) .

## Author

František Bartoš <f.bartos96@gmail.com>

## Examples

``` r
# Generate some example data
data <- data.frame(
  yi = c(0.2, 0.3, 0.1, 0.4, 0.25),
  sei = c(0.1, 0.15, 0.08, 0.12, 0.09)
)

# Apply PETPEESE method
result <- run_method("PETPEESE", data)
print(result)
#>               method   estimate standard_error   ci_lower ci_upper   p_value BF
#> (Intercept) PETPEESE -0.1360294      0.1863442 -0.7290598 0.457001 0.5182334 NA
#>             convergence note bias_coefficient bias_p_value selected_method
#> (Intercept)        TRUE   NA          3.59473     0.147487             PET
#>             method_setting
#> (Intercept)        default
```

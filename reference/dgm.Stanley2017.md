# Stanley, Doucouliagos, and Ioannidis (2017) Data-Generating Mechanism

Simulates two scenarios for meta-analysis of treatment effects. In the
binary-outcome scenario, effects are specified and estimated as log odds
ratios. In the continuous-outcome scenario, effects are specified and
estimated as Cohen's d. Both scenarios allow for varying sample sizes
and publication selection regimes, affecting the inclusion of study
estimates based on their statistical significance and sign.

The description and code is based on Hong and Reed (2021) . The
data-generating mechanism was introduced in Stanley et al. (2017) .

## Usage

``` r
# S3 method for class 'Stanley2017'
dgm(dgm_name, settings)
```

## Arguments

- dgm_name:

  DGM name (automatically passed)

- settings:

  List containing

  environment

  :   Type of the simulation environment. One of `"logOR"` or `"SMD"`.

  mean_effect

  :   Nominal log odds ratio at the central event probabilities in the
      `"logOR"` scenario, or mean Cohen's d in the `"SMD"` scenario.

  effect_heterogeneity

  :   For `"logOR"`, heterogeneity in log odds ratio units at the 10%
      control risk, using a first-order conversion. For `"SMD"`, the
      study-level standard deviation on the Cohen's d scale.

  bias

  :   Proportion of studies affected by publication bias

  n_studies

  :   Number of effect size estimates

  sample_sizes

  :   Sample sizes of the effect size estimates. A vector of sample
      sizes needs to be supplied. The sample sizes in the vector are
      sequentially reused until all effect size estimates are generated.

## Value

Data frame with

- yi:

  effect size

- sei:

  standard error

- ni:

  sample size

- es_type:

  effect size type

## Details

This function simulates two meta-analysis scenarios to evaluate the
effect of a binary treatment variable (`treat = {0, 1}`) on study
outcomes, incorporating both effect heterogeneity and publication
selection mechanisms.

In the `"logOR"` scenario, the control group has a 10% probability of
success. The preset nominal log odds ratios of approximately 0, 0.30,
and 0.54 give treatment probabilities of 0.10, 0.13, and 0.16 before
study-level heterogeneity. In the absence of publication selection, a
mean-zero normal random effect is added to the treatment probability
with standard deviation `0.09 * effect_heterogeneity`. The reference
conversion uses the slope of the logit at a probability of 0.10. The
actual study-level log odds ratio spread varies with the treatment
probability. Each study reports a log odds ratio computed from its
observed event counts and the corresponding standard error. Earlier
versions accepted a risk difference for `mean_effect`. To use the same
setting, convert the old input with
`qlogis(0.10 + risk_difference) - qlogis(0.10)`. Divide an earlier
probability-scale heterogeneity setting by 0.09 to retain the same
spread.

In the Cohen's d (`"SMD"`) scenario, the outcome variable is continuous.
The treatment effect is modeled as a fixed effect (alpha1) plus a random
component (variance sigma2_h). Each study computes Cohen's d, the
standardized mean difference between treatment and control groups. Study
sample sizes vary, affecting the standard errors of d.

Publication selection is modeled in two regimes: (1) no selection, and
(2) 50% selection. Under 50% selection, each estimate has a 50% chance
of being evaluated for inclusion. If selected, only positive and
statistically significant estimates are published; otherwise, new
estimates are generated until this criterion is met. This process
continues until the meta-analyst’s sample reaches its predetermined
size.

## References

Hong S, Reed WR (2021). “Using Monte Carlo experiments to select
meta-analytic estimators.” *Research Synthesis Methods*, **12**(2),
192-215. [doi:10.1002/jrsm.1467](https://doi.org/10.1002/jrsm.1467) .  
  
Stanley TD, Doucouliagos H, Ioannidis JP (2017). “Finding the power to
reduce publication bias.” *Statistics in Medicine*, **36**(10),
1580-1598. [doi:10.1002/sim.7228](https://doi.org/10.1002/sim.7228) .

## See also

[`dgm()`](https://fbartos.github.io/PublicationBiasBenchmark/reference/dgm.md),
[`validate_dgm_setting()`](https://fbartos.github.io/PublicationBiasBenchmark/reference/validate_dgm_setting.md)

## Author

František Bartoš <f.bartos96@gmail.com> (adapted from Hong and Reed
2021)

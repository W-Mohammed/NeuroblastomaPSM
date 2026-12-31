# Sensitivity Analysis parameters

This list contains the raw parameters used for the probabilistic
sensitivity analysis (PSA) and deterministic sensitivity analysis (DSA).
Each parameter includes its mean, standard error (se), lower and upper
bounds of the 95% confidence interval, and the distribution type.

## Usage

``` r
l_sensitivity_parameters
```

## Format

A list with the following components:

- body_weight:

  A list with the following elements:

  mean

  :   Mean body weight.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "normal".

- GD2_unit_price:

  A list with the following elements:

  mean

  :   Mean unit price for GD2.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- TT_unit_price:

  A list with the following elements:

  mean

  :   Mean unit price for TT.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- prob_anemia:

  A list with the following elements:

  mean

  :   Mean probability of anemia.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_leukopenia:

  A list with the following elements:

  mean

  :   Mean probability of leukopenia.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_neutropenia:

  A list with the following elements:

  mean

  :   Mean probability of neutropenia.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_thrombocytopenia:

  A list with the following elements:

  mean

  :   Mean probability of thrombocytopenia.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_fever:

  A list with the following elements:

  mean

  :   Mean probability of fever.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_urticaria:

  A list with the following elements:

  mean

  :   Mean probability of urticaria.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_immunotherapy_related_pain:

  A list with the following elements:

  mean

  :   Mean probability of immunotherapy related pain.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_diarrhea:

  A list with the following elements:

  mean

  :   Mean probability of diarrhea.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_hypotension:

  A list with the following elements:

  mean

  :   Mean probability of hypotension.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_vomiting:

  A list with the following elements:

  mean

  :   Mean probability of vomiting.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_infection:

  A list with the following elements:

  mean

  :   Mean probability of infection.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_hypersensitivity_reaction:

  A list with the following elements:

  mean

  :   Mean probability of hypersensitivity reaction.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- prob_capillary_leak:

  A list with the following elements:

  mean

  :   Mean probability of capillary leak.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- cost_anemia:

  A list with the following elements:

  mean

  :   Mean cost of anemia.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_leukopenia:

  A list with the following elements:

  mean

  :   Mean cost of leukopenia.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_neutropenia:

  A list with the following elements:

  mean

  :   Mean cost of neutropenia.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_thrombocytopenia:

  A list with the following elements:

  mean

  :   Mean cost of thrombocytopenia.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_fever:

  A list with the following elements:

  mean

  :   Mean cost of fever.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_urticaria:

  A list with the following elements:

  mean

  :   Mean cost of urticaria.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_immunotherapy_related_pain:

  A list with the following elements:

  mean

  :   Mean cost of immunotherapy related pain.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_diarrhea:

  A list with the following elements:

  mean

  :   Mean cost of diarrhea.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_hypotension:

  A list with the following elements:

  mean

  :   Mean cost of hypotension.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_vomiting:

  A list with the following elements:

  mean

  :   Mean cost of vomiting.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_infection:

  A list with the following elements:

  mean

  :   Mean cost of infection.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_hypersensitivity_reaction:

  A list with the following elements:

  mean

  :   Mean cost of hypersensitivity reaction.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_capillary_leak:

  A list with the following elements:

  mean

  :   Mean cost of capillary leak.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_pain:

  A list with the following elements:

  mean

  :   Mean cost of pain.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_laboratory:

  A list with the following elements:

  mean

  :   Mean cost of laboratory services.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- cost_hospitalisation:

  A list with the following elements:

  mean

  :   Mean cost of hospitalisation.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- Temo_unit_price:

  A list with the following elements:

  mean

  :   Mean unit price for Temo.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- Iri_unit_price:

  A list with the following elements:

  mean

  :   Mean unit price for Iri.

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "gamma".

- u_EFS:

  A list with the following elements:

  mean

  :   Mean utility for Event-Free Survival (EFS).

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

- u_PPS:

  A list with the following elements:

  mean

  :   Mean utility for Post-Progression Survival (PPS).

  se

  :   Standard error of the mean.

  lower_ci

  :   Lower bound of the 95% confidence interval.

  upper_ci

  :   Upper bound of the 95% confidence interval.

  distribution

  :   Distribution type, here "beta".

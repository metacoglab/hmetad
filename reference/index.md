# Package index

## Fitting the meta-d’ model

Run the meta-d’ model on aggregated or non-aggregated data using `brms`

- [`fit_metad()`](https://metacoglab.github.io/hmetad/reference/fit_metad.md)
  :

  Fit the meta-d' model using `brms` package

- [`metad()`](https://metacoglab.github.io/hmetad/reference/metad.md) :

  `brms` family for the metad' model

- [`metac2_parameters()`](https://metacoglab.github.io/hmetad/reference/metac2_parameters.md)
  :

  Obtain a vector of the names of the `K-1` parameters representing the
  differences between successive confidence criteria for the meta-d'
  model with `K` levels of confidence.

- [`stanvars_metad()`](https://metacoglab.github.io/hmetad/reference/stanvars_metad.md)
  : Generate Stan code for the meta-d' model

## Processing data for model fitting

Transform data between common formats used in metacognition research

- [`to_signed()`](https://metacoglab.github.io/hmetad/reference/signed.md)
  [`to_unsigned()`](https://metacoglab.github.io/hmetad/reference/signed.md)
  : Convert binary variable \\x\\ between \\\\0, 1\\\\ and \\\\-1, 1\\\\

- [`joint_response()`](https://metacoglab.github.io/hmetad/reference/responses.md)
  [`type1_response()`](https://metacoglab.github.io/hmetad/reference/responses.md)
  [`type2_response()`](https://metacoglab.github.io/hmetad/reference/responses.md)
  : Convert between separate and joint type 1/type 2 responses

- [`aggregate_metad()`](https://metacoglab.github.io/hmetad/reference/aggregate_metad.md)
  :

  Aggregate `data` by `response`, `confidence`, and other columns

- [`type1_probabilities()`](https://metacoglab.github.io/hmetad/reference/type1_probabilities.md)
  : Calculate empirical type 1 response probabilities

- [`type2_probabilities()`](https://metacoglab.github.io/hmetad/reference/type2_probabilities.md)
  : Calculate empirical type 2 response probabilities

- [`joint_probabilities()`](https://metacoglab.github.io/hmetad/reference/joint_probabilities.md)
  : Calculate empirical joint type 1/type 2 response probabilities

- [`roc1()`](https://metacoglab.github.io/hmetad/reference/roc1.md) :
  Calculate empirical pseudo-type 1 receiver operating characteristic
  curves

- [`roc2()`](https://metacoglab.github.io/hmetad/reference/roc2.md) :
  Calculate empirical type 2 receiver operating characteristic curve

- [`auroc1()`](https://metacoglab.github.io/hmetad/reference/auroc1.md)
  : Calculate area under the empirical pseudo-type 1 receiver operating
  characteristic curve

- [`auroc2()`](https://metacoglab.github.io/hmetad/reference/auroc2.md)
  : Calculate the area under empirical type 2 receiver operating
  characteristic curves

- [`mean_confidence()`](https://metacoglab.github.io/hmetad/reference/mean_confidence.md)
  : Calculate empirical mean confidence

## Extracting model estimates

Obtain model parameters, posterior expectations, and implied quantities
from fitted models.

- [`linpred_draws_metad()`](https://metacoglab.github.io/hmetad/reference/linpred_draws_metad.md)
  [`add_linpred_draws_metad()`](https://metacoglab.github.io/hmetad/reference/linpred_draws_metad.md)
  [`linpred_rvars_metad()`](https://metacoglab.github.io/hmetad/reference/linpred_draws_metad.md)
  [`add_linpred_rvars_metad()`](https://metacoglab.github.io/hmetad/reference/linpred_draws_metad.md)
  : Obtain posterior draws of meta-d' model parameters
- [`epred_draws_metad()`](https://metacoglab.github.io/hmetad/reference/epred_draws_metad.md)
  [`add_epred_draws_metad()`](https://metacoglab.github.io/hmetad/reference/epred_draws_metad.md)
  [`epred_rvars_metad()`](https://metacoglab.github.io/hmetad/reference/epred_draws_metad.md)
  [`add_epred_rvars_metad()`](https://metacoglab.github.io/hmetad/reference/epred_draws_metad.md)
  : Obtain posterior draws of joint response probabilities
- [`predicted_draws_metad()`](https://metacoglab.github.io/hmetad/reference/predicted_draws_metad.md)
  [`add_predicted_draws_metad()`](https://metacoglab.github.io/hmetad/reference/predicted_draws_metad.md)
  [`predicted_rvars_metad()`](https://metacoglab.github.io/hmetad/reference/predicted_draws_metad.md)
  [`add_predicted_rvars_metad()`](https://metacoglab.github.io/hmetad/reference/predicted_draws_metad.md)
  : Obtain posterior predictions of joint responses
- [`mean_confidence_draws()`](https://metacoglab.github.io/hmetad/reference/mean_conf_draws.md)
  [`add_mean_confidence_draws()`](https://metacoglab.github.io/hmetad/reference/mean_conf_draws.md)
  [`mean_confidence_rvars()`](https://metacoglab.github.io/hmetad/reference/mean_conf_draws.md)
  [`add_mean_confidence_rvars()`](https://metacoglab.github.io/hmetad/reference/mean_conf_draws.md)
  : Obtain posterior draws of mean confidence
- [`metacognitive_bias_draws()`](https://metacoglab.github.io/hmetad/reference/bias_draws.md)
  [`add_metacognitive_bias_draws()`](https://metacoglab.github.io/hmetad/reference/bias_draws.md)
  [`metacognitive_bias_rvars()`](https://metacoglab.github.io/hmetad/reference/bias_draws.md)
  [`add_metacognitive_bias_rvars()`](https://metacoglab.github.io/hmetad/reference/bias_draws.md)
  : Obtain posterior draws of an index of metacognitive bias
- [`type1_draws()`](https://metacoglab.github.io/hmetad/reference/type1_draws.md)
  [`add_type1_draws()`](https://metacoglab.github.io/hmetad/reference/type1_draws.md)
  [`type1_rvars()`](https://metacoglab.github.io/hmetad/reference/type1_draws.md)
  [`add_type1_rvars()`](https://metacoglab.github.io/hmetad/reference/type1_draws.md)
  : Calculate posterior draws of type 1 response probabilities
- [`type2_draws()`](https://metacoglab.github.io/hmetad/reference/type2_draws.md)
  [`add_type2_draws()`](https://metacoglab.github.io/hmetad/reference/type2_draws.md)
  [`type2_rvars()`](https://metacoglab.github.io/hmetad/reference/type2_draws.md)
  [`add_type2_rvars()`](https://metacoglab.github.io/hmetad/reference/type2_draws.md)
  : Calculate posterior draws of type 2 response probabilities
- [`roc1_draws()`](https://metacoglab.github.io/hmetad/reference/roc1_draws.md)
  [`add_roc1_draws()`](https://metacoglab.github.io/hmetad/reference/roc1_draws.md)
  [`roc1_rvars()`](https://metacoglab.github.io/hmetad/reference/roc1_draws.md)
  [`add_roc1_rvars()`](https://metacoglab.github.io/hmetad/reference/roc1_draws.md)
  : Obtain posterior draws of the pseudo type 1 receiver operating
  characteristic (ROC) curve.
- [`roc2_draws()`](https://metacoglab.github.io/hmetad/reference/roc2_draws.md)
  [`add_roc2_draws()`](https://metacoglab.github.io/hmetad/reference/roc2_draws.md)
  [`roc2_rvars()`](https://metacoglab.github.io/hmetad/reference/roc2_draws.md)
  [`add_roc2_rvars()`](https://metacoglab.github.io/hmetad/reference/roc2_draws.md)
  : Obtain posterior draws of the response-specific type 2 receiver
  operating characteristic (ROC) curves.
- [`auroc1_draws()`](https://metacoglab.github.io/hmetad/reference/auroc1_draws.md)
  [`add_auroc1_draws()`](https://metacoglab.github.io/hmetad/reference/auroc1_draws.md)
  [`auroc1_rvars()`](https://metacoglab.github.io/hmetad/reference/auroc1_draws.md)
  [`add_auroc1_rvars()`](https://metacoglab.github.io/hmetad/reference/auroc1_draws.md)
  : Obtain posterior draws of the area under the pseudo type 1 receiver
  operating characteristic (ROC) curve.
- [`auroc2_draws()`](https://metacoglab.github.io/hmetad/reference/auroc2_draws.md)
  [`add_auroc2_draws()`](https://metacoglab.github.io/hmetad/reference/auroc2_draws.md)
  [`auroc2_rvars()`](https://metacoglab.github.io/hmetad/reference/auroc2_draws.md)
  [`add_auroc2_rvars()`](https://metacoglab.github.io/hmetad/reference/auroc2_draws.md)
  : Obtain posterior draws of the area under the type 2 receiver
  operating characteristic (ROC) curve.

## Simulating from the meta-d’ model

Generate simulated type 1 responses and confidence ratings from the
meta-d’ model

- [`sim_metad()`](https://metacoglab.github.io/hmetad/reference/sim_metad.md)
  : Simulate from the meta-d' model
- [`sim_metad_condition()`](https://metacoglab.github.io/hmetad/reference/sim_metad_condition.md)
  : Simulate from the meta-d' model across separate conditions
- [`sim_metad_participant()`](https://metacoglab.github.io/hmetad/reference/sim_metad_participant.md)
  : Simulate from the hierarchical meta-d' model
- [`sim_metad_participant_condition()`](https://metacoglab.github.io/hmetad/reference/sim_metad_participant_condition.md)
  : Simulate from the hierarchical meta-d' model across
  within-participant conditions

## Working with common distributions

Calculate model log likelihood, response probabilities, or sample from
distributions

- [`normal_lcdf()`](https://metacoglab.github.io/hmetad/reference/normal_dist.md)
  [`normal_lccdf()`](https://metacoglab.github.io/hmetad/reference/normal_dist.md)
  : Normal cumulative distribution functions

- [`metad_pmf()`](https://metacoglab.github.io/hmetad/reference/metad_pmf.md)
  : Generate (log) probability simplex over the joint type 1/type 2
  responses

- [`rsmetad_pmf()`](https://metacoglab.github.io/hmetad/reference/rsmetad_pmf.md)
  : Generate (log) probability simplex over the joint type 1/type 2
  responses

- [`cov_matrix()`](https://metacoglab.github.io/hmetad/reference/cov_matrix.md)
  : Generate a covariance matrix.

- [`cor_matrix()`](https://metacoglab.github.io/hmetad/reference/cor_matrix.md)
  :

  Generate a correlation matrix with all off-diagonal values equal to
  `r`

- [`rmatrixnorm()`](https://metacoglab.github.io/hmetad/reference/rmatrixnorm.md)
  : Sample from a matrix-normal distribution

## Example data and model

Inspect an example dataset and fitted meta-d’ model

- [`example_data()`](https://metacoglab.github.io/hmetad/reference/example_data.md)
  : Simulated data for example model fitting
- [`example_model()`](https://metacoglab.github.io/hmetad/reference/example_model.md)
  : Example meta-d' model for model post-processing

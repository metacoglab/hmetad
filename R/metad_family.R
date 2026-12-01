#' Generate Stan code for the meta-d' model
#'
#' @param K The number of confidence levels
#' @param distribution The noise distribution to use. Should be a parameter-free
#'   distribution, i.e., one that is mean-centered without additional
#'   variance/shape parameters. If the distribution is not already available in
#'   stan, you must additionally provide two functions to Stan (one for
#'   `<distribution>_lcdf` and one for `<distribution>_lccdf`).
#' @param metac_absolute Should the type 2 criterion (metac) be fixed to the
#'   absolute type 1 criterion (c)? If `TRUE`, the model will set `metac = c`.
#'   Otherwise, it will set `metac = M * c`, such that the type 2 criterion is
#'   _relatively_ equal to the type 1 criterion (i.e., `meta_c/meta_dprime =
#'   c/dprime`)
#' @param categorical If `FALSE` (default), use the multinomial likelihood over
#'   aggregated data. If `TRUE`, use the categorical likelihood over individual
#'   trials.
#' @param logit If `TRUE` (default), use the logit parameterization of the
#'   likelihood over the log joint response probabilities. If `FALSE`, use the
#'   standard parameterization of the likelihood over the actual joint response
#'   probabilities. In most cases, the logit parameterization should provide
#'   more stable numerical computations, but the standard parameterization might
#'   be preferable in some settings.
#' @param response_specific If `FALSE` (default), use a shared M-ratio for both
#'   type 1 responses. If `TRUE`, the main parameter is the M-ratio for `"1"`
#'   responses, and an additional parameter `Mzero` is used
#'   for the `"0"` responses.
#' @returns A string containing Stan code defining the likelihood for the metad'
#'   model with `K` confidence levels, signal distributed according to the
#'   distribution `distribution`, and where `metac = c` if
#'   `metac_absolute==TRUE`, and `metac = M*c` otherwise.
#' @keywords internal
#' @noRd
stancode_metad <- function(
  K, distribution = "normal", metac_absolute = TRUE,
  categorical = FALSE, logit = TRUE, response_specific = FALSE
) {
  if (!is.numeric(K) || K <= 1) {
    stop("Number of confidence levels must be an integer greater than 1")
  }
  k <- K - 1

  dist_fun <- function(x, mean, fun = "lcdf") {
    if (distribution == "normal") {
      paste0("std_normal_", fun, "(", x, " - ", mean, ")")
    } else {
      paste0(distribution, "_", fun, "(", x, " | ", mean, ")")
    }
  }

  paste0(
    "
  // Convert a binary int x from {0, 1} to {-1, 1}
  int to_signed(int x) {
    return 2*x - 1;
  }

  // P(response, confidence | stimulus) given as simplex
  // [P(resp=0, conf=K), .... P(resp=0, conf=1),
  //  P(resp=1, conf=1), ... P(resp=1, conf=K)]
  vector metad_", distribution, "_pmf(int stimulus, real dprime, real c, ",
    ifelse(
      response_specific,
      "real meta_dprime_0, real meta_dprime_1, real meta_c_0, real meta_c_1, ",
      "real meta_dprime, real meta_c, "
    ),
    "vector meta_c2_0, vector meta_c2_1) {
    // number of confidence levels
    int K = size(meta_c2_0) + 1;

    // type-1 response probabilities
    real lp_1 = ", dist_fun("c", "to_signed(stimulus)*dprime/2", "lccdf"), ";
    real lp_0 = ", dist_fun("c", "to_signed(stimulus)*dprime/2", "lcdf"), ";

    // means of type-2 distributions
    ",
    ifelse(
      response_specific,
      "real meta_mu_0 = to_signed(stimulus) * meta_dprime_0/2;
    real meta_mu_1 = to_signed(stimulus) * meta_dprime_1/2;",
      "real meta_mu = to_signed(stimulus) * meta_dprime/2;"
    ),
    "
    vector[K] lp2_1;         // CDFs (response == 1)
    vector[K] lp2_0;         // CDFs (response == 0)
    vector[2*K] log_theta;   // joint (type-1 x type-2) response probabilities

    lp2_1[1] = ",
    ifelse(response_specific,
      dist_fun("meta_c_1", "meta_mu_1", "lccdf"),
      dist_fun("meta_c", "meta_mu", "lccdf")
    ), ";
    lp2_0[1] = ",
    ifelse(response_specific,
      dist_fun("meta_c_0", "meta_mu_0", "lcdf"),
      dist_fun("meta_c", "meta_mu", "lcdf")
    ), ";
    for (k in 2:K) {
      lp2_1[k] = ", dist_fun(
      "meta_c2_1[k-1]",
      ifelse(response_specific, "meta_mu_1", "meta_mu"), "lccdf"
    ), ";
      lp2_0[k] = ", dist_fun(
      "meta_c2_0[k-1]",
      ifelse(response_specific, "meta_mu_0", "meta_mu"), "lcdf"
    ), ";

      log_theta[K-k+2] = log_diff_exp(lp2_0[k-1], lp2_0[k]);
      log_theta[K+k-1] = log_diff_exp(lp2_1[k-1], lp2_1[k]);
    }
    log_theta[1] = lp2_0[K];
    log_theta[2*K] = lp2_1[K];

    // weight by P(response|stimulus) and normalize
    log_theta[1:K] += lp_0 - lp2_0[1];
    log_theta[(K+1):(2*K)] += lp_1 - lp2_1[1];
",
    ifelse(logit, "    return log_theta;", "    return exp(log_theta);"),
    "
}

  real ", ifelse(response_specific, "rs", ""),
    "metad__", K, "__", distribution, "__",
    ifelse(metac_absolute, "absolute", "relative"),
    "__", ifelse(categorical, "categorical", "multinomial"),
    "_lpmf(",
    ifelse(categorical, "int y", "array[] int Y"),
    ", ", ifelse(response_specific, "real M_1, real M_0, ", "real M, "),
    "real dprime, real c, ",
    paste0("real z_meta_c2_0_", 1:k, collapse = ", "), ", ",
    paste0("real z_meta_c2_1_", 1:k, collapse = ", "),
    ifelse(categorical, ", int stimulus", ""),
    ") {
  int K = ", K, "; // number of confidence levels

  ", ifelse(response_specific,
      paste0(
        "real meta_dprime_0 = M_0 * dprime;
  real meta_dprime_1 = M_1 * dprime;
  real meta_c_0 = ", ifelse(metac_absolute, "c", "M_0 * c"), ";
  real meta_c_1 = ", ifelse(metac_absolute, "c", "M_1 * c"), ";"
      ),
      paste0(
        "real meta_dprime = M * dprime;
  real meta_c = ", ifelse(metac_absolute, "c", "M * c"), ";"
      )
    ),
    "
  vector[K-1] meta_c2_0 = ",
    ifelse(response_specific, "meta_c_0", "meta_c"), " - cumulative_sum([",
    paste0("z_meta_c2_0_", 1:k, collapse = ", "),
    "]');
  vector[K-1] meta_c2_1 = ",
    ifelse(response_specific, "meta_c_1", "meta_c"), " + cumulative_sum([",
    paste0("z_meta_c2_1_", 1:k, collapse = ", "),
    "]');
",
    ifelse(categorical,
      paste0(
        "
  // use categorical likelihood
  return categorical", ifelse(logit, "_logit", ""),
        "_lpmf(y | metad_", distribution, "_pmf(", "stimulus, dprime, c,
                                                     ",
        ifelse(
          response_specific,
          "meta_dprime_0, meta_dprime_1, meta_c_0, meta_c_1",
          "meta_dprime, meta_c"
        ),
        ",
                                                     meta_c2_0, meta_c2_1));
"
      ),
      paste0(
        "
  // use multinomial likelihood
  return multinomial", ifelse(logit, "_logit", ""),
        "_lpmf(Y[1:(2*K)] | metad_", distribution, "_pmf(0, dprime, c,
                                                              ",
        ifelse(
          response_specific,
          "meta_dprime_0, meta_dprime_1, meta_c_0, meta_c_1,",
          "meta_dprime, meta_c,"
        ),
        "
                                                              meta_c2_0, meta_c2_1)) +
    multinomial", ifelse(logit, "_logit", ""), "_lpmf(Y[(2*K+1):(4*K)] |  metad_", distribution, "_pmf(1, dprime, c,
                                                                ",
        ifelse(
          response_specific,
          "meta_dprime_0, meta_dprime_1, meta_c_0, meta_c_1,",
          "meta_dprime, meta_c,"
        ),
        "
                                                                meta_c2_0, meta_c2_1));
"
      )
    ),
    "}"
  )
}

#' Generate Stan code for the meta-d' model
#'
#' @param K The number of confidence levels
#' @param distribution The noise distribution to use. Should be a parameter-free
#'   distribution, i.e., one that is mean-centered without additional
#'   variance/shape parameters. If the distribution is not already available in
#'   stan, you must additionally provide two functions to Stan (one for
#'   `<distribution>_lcdf` and one for `<distribution>_lccdf`).
#' @param metac_absolute Should the type 2 criterion (metac) be fixed to the
#'   absolute type 1 criterion (c)? If `TRUE`, the model will set `metac = c`.
#'   Otherwise, it will set `metac = M * c`, such that the type 2 criterion is
#'   _relatively_ equal to the type 1 criterion (i.e., `meta_c/meta_dprime =
#'   c/dprime`)
#' @param categorical If `FALSE` (default), use the multinomial likelihood over
#'   aggregated data. If `TRUE`, use the categorical likelihood over individual
#'   trials.
#' @param logit If `TRUE` (default), use the logit parameterization of the
#'   likelihood over the log joint response probabilities. If `FALSE`, use the
#'   standard parameterization of the likelihood over the actual joint response
#'   probabilities. In most cases, the logit parameterization should provide
#'   more stable numerical computations, but the standard parameterization might
#'   be preferable in some settings.
#' @param response_specific If `FALSE` (default), use a shared M-ratio for both
#'   type 1 responses. If `TRUE`, the main parameter is the M-ratio for `"1"`
#'   responses, and an additional parameter `Mzero` is used
#'   for the `"0"` responses.
#' @returns A [brms::stanvar] object containing Stan code defining the
#'   likelihood for the metad' model with `K` confidence levels, signal
#'   distributed according to the distribution `distribution`, and where `metac
#'   = c` if `metac_absolute==TRUE`, and `metac = M*c` otherwise.
#' @examples
#' # create stancode for the meta-d' model
#' # using the normal distribution and 3 levels of confidence
#' stanvars_metad(3)
#'
#' # create stancode for the meta-d' model with meta_c = M * c
#' stanvars_metad(3, metac_absolute = FALSE)
#'
#' # create stancode for the meta-d' model with
#' # an alternative distribution
#' # note: cumulative distribution functions must be defined
#' # in R and in Stan using [brms::stanvar()]
#' stanvars_metad(4, distribution = "gumbel_min")
#'
#' @export
stanvars_metad <- function(
  K, distribution = "normal",
  metac_absolute = TRUE, categorical = FALSE,
  logit = TRUE, response_specific = FALSE
) {
  stanvar(
    scode = stancode_metad(K,
      distribution = distribution,
      metac_absolute = metac_absolute,
      categorical = categorical,
      logit = logit,
      response_specific = response_specific
    ),
    block = "functions"
  )
}

#' Check whether model is a brmsfit with the metad family
#' @param model The `brms` model to get distribution functions for
#' @keywords internal
#' @noRd
is_metad <- function(model) {
  "family" %in% names(model) &
    "family" %in% names(model$family) &
    "name" %in% names(model$family) &
    model$family$family == "custom" &
    (stringr::str_starts(model$family$name, "metad") ||
      stringr::str_starts(model$family$name, "rsmetad"))
}

#' Get the R function for the model's underlying distribution functions
#' @param model The `brms` model to get distribution functions for
#' @param fun The distribution function to return.
#' @returns An R function with the name `distribution_{fun}`.
#' @details Will throw an error if this function does not exist
#' @keywords internal
#' @noRd
get_dist <- function(model, fun = "lcdf") {
  if (!is_metad(model)) {
    stop("Model must use the `metad` family.")
  }
  dist <- stringr::str_match(
    model$family$name,
    "metad__[[:digit:]]*__(.*)__[[:alpha:]]*__[[:alpha:]]*"
  )[, 2]

  paste0(dist, "_", fun) |>
    sym() |>
    eval()
}

#' Get the parameterization of `meta_c` in `model`
#' @param model The `brms` model to get the parameterization for
#' @returns A character vector, either `"absolute"` or `"relative"`.
#' @keywords internal
#' @noRd
get_metac <- function(model) {
  if (!is_metad(model)) {
    stop("Model must use the `metad` family.")
  }

  stringr::str_match(
    model$family$name,
    "metad__[[:digit:]]*__.*__([[:alpha:]]*)__[[:alpha:]]*"
  )[, 2]
}

#' Get the likelihood parameterization in `model`
#' @param model The `brms` model to get the parameterization for
#' @returns A character vector, either `"multinomial"` or `"categorical"`.
#' @keywords internal
#' @noRd
get_ll <- function(model) {
  if (!is_metad(model)) {
    stop("Model must use the `metad` family.")
  }

  stringr::str_match(
    model$family$name,
    "metad__[[:digit:]]*__.*__[[:alpha:]]*__([[:alpha:]]*)"
  )[, 2]
}

#' Check whether `model` uses the response-specific parameterization
#' @param model The `brms` model to get the parameterization for
#' @returns `TRUE` if `model` is response-specific, `FALSE` otherwise
#' @keywords internal
#' @noRd
is_rs <- function(model) {
  if (!is_metad(model)) {
    stop("Model must use the `metad` family.")
  }

  stringr::str_starts(model$family$name, "rsmetad")
}

#' Get the stimulus variable in `model`
#' @param model The `brms` model to get the variable for
#' @param .default return this value for multinomial models
#' @returns A character vector.
#' @keywords internal
#' @noRd
get_stimulus <- function(model, .default = NULL) {
  if (is.null(.default)) {
    .default <- "stimulus"
  }

  if (get_ll(model) == "categorical") {
    if (is.null(brmsterms(model$formula)$adforms$vint)) {
      stop("Error: couldn't find a 'stimulus' variable for categorical model")
    }

    return(all.vars(brmsterms(model$formula)$adforms$vint)[1])
  }

  .default
}

#' Normal cumulative distribution functions
#' @param x The quantile to evaluate the l(c)cdf at
#' @param mu The mean of the normal distribution
#' @returns \eqn{log(P(X < x))} (for `normal_lcdf`) or \eqn{log(P(X > x))}
#' (for `normal_lccdf`) where \eqn{X} is sampled from a normal distribution
#' with mean `mu` and standard deviation of \eqn{1}
#' @examples
#' normal_lcdf(0, mu = 1)
#' normal_lccdf(0, mu = 1)
#'
#' @rdname normal_dist
#' @export
normal_lcdf <- function(x, mu) pnorm(x, mean = mu, log.p = TRUE)

#' @rdname normal_dist
#' @export
normal_lccdf <-
  function(x, mu) pnorm(x, mean = mu, log.p = TRUE, lower.tail = FALSE)

#' Generate (log) probability simplex over the joint type 1/type 2 responses
#' using the response-specific meta-d' model
#' @param stimulus the stimulus (0 or 1)
#' @param dprime the type 1 sensitivity
#' @param c the type 1 response criterion
#' @param meta_dprime_0,meta_dprime_1 the type 2 sensitivity
#' for `"0"` and `"1"` responses
#' @param meta_c_0,meta_c_1 the type 1 criterion for generating
#' confidence ratings for `"0"` and `"1"` responses
#' @param meta_c2_0 the type 2 response criteria for `"0"` responses, indexed by
#' increasing confidence levels
#' @param meta_c2_1 the type 2 response criteria for `"1"` responses, indexed by
#' increasing confidence levels
#' @param lcdf The log cumulative distribution function
#' for the underlying distribution in the metad' model.
#' By default, uses the normal distribution with a standard deviation of `1`.
#' @param lccdf The log complement cumulative distribution function
#' for the underlying distribution in the metad' model.
#' By default, uses the normal distribution with a standard deviation of `1`.
#' @param log if TRUE, return log probabilities instead of probabilities
#' @returns A probability simplex
#' \deqn{\begin{bmatrix} P(R=0, C=K \vert S=0), \ldots, P(R=0, C=1 \vert S=0),
#' P(R=0, C=1 \vert S=1), \ldots, P(R=1, C=1 \vert S=1)\end{bmatrix}}
#' for response \eqn{R} and confidence \eqn{C} given stimulus \eqn{S},
#' as defined by the meta-d' model.
#' @examples
#' rsmetad_pmf(
#'   stimulus = 0, dprime = 2, c = .5,
#'   meta_dprime_0 = 1, meta_dprime_1 = 1,
#'   meta_c_0 = .5, meta_c_1 = .5,
#'   meta_c2_0 = c(0, -.5), meta_c2_1 = c(1, 1.5)
#' )
#' @export
rsmetad_pmf <- function(
  stimulus, dprime, c,
  meta_dprime_0, meta_dprime_1,
  meta_c_0, meta_c_1, meta_c2_0, meta_c2_1,
  lcdf = normal_lcdf, lccdf = normal_lccdf,
  log = FALSE
) {
  if (!is.numeric(stimulus) || stimulus < 0 || stimulus > 1 ||
    (stimulus > 0 && stimulus < 1)) {
    stop(paste0("Stimulus should be `0` or `1`, but is ", stimulus))
  }
  if (!all(
    length(dprime) == 1, length(c) == 1,
    length(meta_dprime_0) == 1, length(meta_dprime_1) == 1,
    length(meta_c_0) == 1, length(meta_c_1) == 1,
    is.numeric(dprime), is.numeric(c),
    is.numeric(meta_dprime_0), is.numeric(meta_dprime_1),
    is.numeric(meta_c_0), is.numeric(meta_c_1)
  )) {
    stop("Error: `dprime`, `c`, `meta_dprime_0`, `meta_dprime_1`, `meta_c_0`, and `meta_c_1` must be single numbers.")
  }
  if (!is.numeric(meta_c2_0) || !is.numeric(meta_c2_1) ||
    length(meta_c2_0) != length(meta_c2_1) ||
    !all(diff(c(meta_c_0, meta_c2_0)) < 0) ||
    !all(diff(c(meta_c_1, meta_c2_1)) > 0)) {
    stop("Error: `meta_c2_0` and meta_c2_1` must be ordered vectors of the same length constrained by `meta_c_0` and `meta_c_1`.")
  }

  # number of confidence levels
  K <- length(meta_c2_0) + 1

  # type-1 response probabilities
  lp_1 <- lccdf(c, to_signed(stimulus) * dprime / 2)
  lp_0 <- lcdf(c, to_signed(stimulus) * dprime / 2)

  # calculate normal cdfs (log scale)
  lp2_1 <- lccdf(
    c(meta_c_1, meta_c2_1),
    to_signed(stimulus) * meta_dprime_1 / 2
  )
  lp2_0 <- lcdf(
    c(meta_c_0, meta_c2_0),
    to_signed(stimulus) * meta_dprime_0 / 2
  )

  # response probabilities
  log_theta <- rep(0, 2 * K)
  for (k in 1:(K - 1)) {
    log_theta[K - k + 1] <- log(exp(lp2_0[k]) - exp(lp2_0[k + 1]))
    log_theta[K + k] <- log(exp(lp2_1[k]) - exp(lp2_1[k + 1]))
  }
  log_theta[1] <- lp2_0[K]
  log_theta[2 * K] <- lp2_1[K]

  # weight by P(response|stimulus) and normalize
  log_theta[1:K] <- log_theta[1:K] + lp_0 - lp2_0[1]
  log_theta[(K + 1):(2 * K)] <- log_theta[(K + 1):(2 * K)] + lp_1 - lp2_1[1]

  if (log) {
    log_theta
  } else {
    exp(log_theta)
  }
}

#' Generate (log) probability simplex over the joint type 1/type 2 responses
#' @param stimulus the stimulus (0 or 1)
#' @param dprime the type 1 sensitivity
#' @param c the type 1 response criterion
#' @param meta_dprime the type 2 sensitivity
#' @param meta_c the type 1 criterion for generating confidence ratings
#' @param meta_c2_0 the type 2 response criteria for `"0"` responses, indexed by
#' increasing confidence levels
#' @param meta_c2_1 the type 2 response criteria for `"1"` responses, indexed by
#' increasing confidence levels
#' @param lcdf The log cumulative distribution function
#' for the underlying distribution in the metad' model.
#' By default, uses the normal distribution with a standard deviation of `1`.
#' @param lccdf The log complement cumulative distribution function
#' for the underlying distribution in the metad' model.
#' By default, uses the normal distribution with a standard deviation of `1`.
#' @param log if TRUE, return log probabilities instead of probabilities
#' @returns A probability simplex
#' \deqn{\begin{bmatrix} P(R=0, C=K \vert S=0), \ldots, P(R=0, C=1 \vert S=0),
#' P(R=0, C=1 \vert S=1), \ldots, P(R=1, C=1 \vert S=1)\end{bmatrix}}
#' for response \eqn{R} and confidence \eqn{C} given stimulus \eqn{S},
#' as defined by the meta-d' model.
#' @examples
#' metad_pmf(
#'   stimulus = 0, dprime = 2, c = .5, meta_dprime = 1, meta_c = .5,
#'   meta_c2_0 = c(0, -.5), meta_c2_1 = c(1, 1.5)
#' )
#' @export
metad_pmf <- function(
  stimulus, dprime, c,
  meta_dprime, meta_c,
  meta_c2_0, meta_c2_1,
  lcdf = normal_lcdf, lccdf = normal_lccdf,
  log = FALSE
) {
  if (!is.numeric(stimulus) || stimulus < 0 || stimulus > 1 ||
    (stimulus > 0 && stimulus < 1)) {
    stop(paste0("Stimulus should be `0` or `1`, but is ", stimulus))
  }
  if (!all(
    length(dprime) == 1, length(c) == 1,
    length(meta_dprime) == 1, length(meta_c) == 1,
    is.numeric(dprime), is.numeric(c),
    is.numeric(meta_dprime), is.numeric(meta_c)
  )) {
    stop("Error: `dprime`, `c`, `meta_dprime`, and `meta_c` must be single numbers.")
  }
  if (!is.numeric(meta_c2_0) || !is.numeric(meta_c2_1) ||
    length(meta_c2_0) != length(meta_c2_1) ||
    !all(diff(c(meta_c, meta_c2_0)) < 0) ||
    !all(diff(c(meta_c, meta_c2_1)) > 0)) {
    stop("Error: `meta_c2_0` and meta_c2_1` must be ordered vectors of the same length constrained by `meta_c`.")
  }

  rsmetad_pmf(
    stimulus = stimulus, dprime = dprime, c = c,
    meta_dprime_0 = meta_dprime, meta_dprime_1 = meta_dprime,
    meta_c_0 = meta_c, meta_c_1 = meta_c,
    meta_c2_0 = meta_c2_0, meta_c2_1 = meta_c2_1,
    lcdf = lcdf, lccdf = lccdf, log = log
  )
}


#' Generate posterior predictions for the metad' model
#' @param prep an object containing the data and model draws
#' @returns A `[D x N x K*4]` array containing posterior samples of
#' the joint probability of a type 1/type 2 response,
#' where `D` is the number of posterior draws,
#' `N` is the number of rows in the data, and
#' `K` is the number of confidence levels.
#' @keywords internal
#' @noRd
posterior_epred_metad <- function(prep) {
  # get (potentially) response-specific M-ratios
  M_0 <- NULL
  M_1 <- NULL
  if (is_rs(prep)) {
    M_0 <- get_dpar(prep, "Mzero")
    M_1 <- get_dpar(prep, "mu")
  } else {
    M_0 <- get_dpar(prep, "mu")
    M_1 <- get_dpar(prep, "mu")
  }

  dprime <- get_dpar(prep, "dprime")
  c1 <- get_dpar(prep, "c")

  # align dimensions
  n_obs <- dim(M_0)[2]
  if (is.vector(dprime)) {
    dprime <- replicate(n_obs, dprime)
  }
  if (is.vector(c1)) {
    c1 <- replicate(n_obs, c1)
  }

  meta_dprime_0 <- M_0 * dprime
  meta_dprime_1 <- M_1 * dprime
  meta_c_0 <- NULL
  meta_c_1 <- NULL
  if (get_metac(prep) == "absolute") {
    meta_c_0 <- c1
    meta_c_1 <- c1
  } else {
    meta_c_0 <- M_0 * c1
    meta_c_1 <- M_1 * c1
  }

  # determine confidence thresholds
  dpars <- names(prep$dpars)
  meta_c2_0 <- NULL
  meta_c2_1 <- NULL

  if (is.vector(get_dpar(prep, "metac2zero1diff"))) {
    if (length(dpars[stringr::str_detect(dpars, "metac2zero")]) == 1) {
      meta_c2_0 <- get_dpar(prep, "metac2zero1diff")
      meta_c2_0 <- array(meta_c2_0, dim = c(length(meta_c2_0), 1, 1))
    } else {
      meta_c2_0 <- dpars[stringr::str_detect(dpars, "metac2zero")] |>
        sapply(function(s) get_dpar(prep, s)) |>
        apply(1, cumsum) |>
        t() |>
        replicate(last(dim(meta_c_0)), expr = _) |>
        aperm(c(1, 3, 2))
    }
  } else {
    if (length(dpars[stringr::str_detect(dpars, "metac2zero")]) == 1) {
      meta_c2_0 <- dpars[stringr::str_detect(dpars, "metac2zero")] |>
        lapply(function(s) get_dpar(prep, s)) |>
        abind::abind(along = 3)
      meta_c2_0 <- meta_c2_0 |>
        apply(1:2, cumsum) |>
        array(dim = dim(meta_c2_0))
    } else {
      meta_c2_0 <- dpars[stringr::str_detect(dpars, "metac2zero")] |>
        lapply(function(s) get_dpar(prep, s)) |>
        abind::abind(along = 3) |>
        apply(1:2, cumsum) |>
        aperm(c(2, 3, 1))
    }
  }

  if (is.vector(get_dpar(prep, "metac2one1diff"))) {
    if (length(dpars[stringr::str_detect(dpars, "metac2one")]) == 1) {
      meta_c2_1 <- get_dpar(prep, "metac2one1diff")
      meta_c2_1 <- array(meta_c2_1, dim = c(length(meta_c2_1), 1, 1))
    } else {
      meta_c2_1 <- dpars[stringr::str_detect(dpars, "metac2one")] |>
        sapply(function(s) get_dpar(prep, s)) |>
        apply(1, cumsum) |>
        t() |>
        replicate(last(dim(meta_c_1)), expr = _) |>
        aperm(c(1, 3, 2))
    }
  } else {
    if (length(dpars[stringr::str_detect(dpars, "metac2one")]) == 1) {
      meta_c2_1 <- dpars[stringr::str_detect(dpars, "metac2one")] |>
        lapply(function(s) get_dpar(prep, s)) |>
        abind::abind(along = 3)
      meta_c2_1 <- meta_c2_1 |>
        apply(1:2, cumsum) |>
        array(dim = dim(meta_c2_1))
    } else {
      meta_c2_1 <- dpars[stringr::str_detect(dpars, "metac2one")] |>
        lapply(function(s) get_dpar(prep, s)) |>
        abind::abind(along = 3) |>
        apply(1:2, cumsum) |>
        aperm(c(2, 3, 1))
    }
  }

  # calculate number of confidence thresholds
  k <- last(dim(meta_c2_0))
  K <- k + 1

  # calculate confidence threhsolds
  meta_c2_0 <- replicate(k, meta_c_0) - meta_c2_0
  meta_c2_1 <- replicate(k, meta_c_1) + meta_c2_1


  # calculate joint response & confidence probabilities
  lcdf <- get_dist(prep, fun = "lcdf")
  lccdf <- get_dist(prep, fun = "lccdf")

  ll <- get_ll(prep)
  p <- NULL
  if (ll == "multinomial") {
    p <- array(dim = c(dim(dprime), 4 * K))
    for (s in seq_len(first(dim(dprime)))) {
      for (i in seq_len(last(dim(dprime)))) {
        p[s, i, 1:(2 * K)] <-
          rsmetad_pmf(
            0, dprime[s, i], c1[s, i],
            meta_dprime_0[s, i], meta_dprime_1[s, i],
            meta_c_0[s, i], meta_c_1[s, i],
            meta_c2_0[s, i, ], meta_c2_1[s, i, ],
            lcdf = lcdf, lccdf = lccdf
          )
        p[s, i, (2 * K + 1):(4 * K)] <-
          rsmetad_pmf(
            1, dprime[s, i], c1[s, i],
            meta_dprime_0[s, i], meta_dprime_1[s, i],
            meta_c_0[s, i], meta_c_1[s, i],
            meta_c2_0[s, i, ], meta_c2_1[s, i, ],
            lcdf = lcdf, lccdf = lccdf
          )
      }
    }
  } else if (ll == "categorical") {
    p <- array(dim = c(dim(dprime), 2 * K))
    for (s in seq_len(first(dim(dprime)))) {
      for (i in seq_len(last(dim(dprime)))) {
        p[s, i, ] <-
          rsmetad_pmf(
            prep$data$vint1[i], dprime[s, i], c1[s, i],
            meta_dprime_0[s, i], meta_dprime_1[s, i],
            meta_c_0[s, i], meta_c_1[s, i],
            meta_c2_0[s, i, ], meta_c2_1[s, i, ],
            lcdf = lcdf, lccdf = lccdf
          )
      }
    }
  }

  p
}

#' Calculate the log probability simplex of the metad' model
#' @param i an observation index
#' @param prep an object containing the data and model draws
#' @returns A vector of joint type 1/type 2 response probabilties
#' for observation `i` in `prep`
#' @keywords internal
#' @noRd
lp_metad <- function(i, prep) {
  # get (potentially) response-specific M-ratios
  M_0 <- NULL
  M_1 <- NULL
  if (is_rs(prep)) {
    M_0 <- get_dpar(prep, "Mzero", i = i)
    M_1 <- get_dpar(prep, "mu", i = i)
  } else {
    M_0 <- get_dpar(prep, "mu", i = i)
    M_1 <- get_dpar(prep, "mu", i = i)
  }

  dprime <- get_dpar(prep, "dprime", i = i)
  c1 <- get_dpar(prep, "c", i = i)
  meta_dprime_0 <- M_0 * dprime
  meta_dprime_1 <- M_1 * dprime
  meta_c_0 <- NULL
  meta_c_1 <- NULL
  if (get_metac(prep) == "absolute") {
    meta_c_0 <- c1
    meta_c_1 <- c1
  } else {
    meta_c_0 <- M_0 * c1
    meta_c_0 <- M_0 * c1
  }

  # determine confidence thresholds
  dpars <- names(prep$dpars)
  meta_c2_0 <- dpars[stringr::str_detect(dpars, "metac2zero")] |>
    sapply(function(s) get_dpar(prep, s, i = i))
  if (is.vector(meta_c2_0)) {
    meta_c2_0 <- matrix(meta_c2_0, ncol = length(meta_c2_0))
  }
  meta_c2_0 <- apply(meta_c2_0, 1, cumsum)
  if (is.vector(meta_c2_0)) {
    meta_c2_0 <- matrix(meta_c2_0, nrow = length(meta_c2_0))
  } else {
    meta_c2_0 <- t(meta_c2_0)
  }

  meta_c2_1 <- dpars[stringr::str_detect(dpars, "metac2one")] |>
    sapply(function(s) get_dpar(prep, s, i = i))
  if (is.vector(meta_c2_1)) {
    meta_c2_1 <- matrix(meta_c2_1, ncol = length(meta_c2_1))
  }
  meta_c2_1 <- apply(meta_c2_1, 1, cumsum)
  if (is.vector(meta_c2_1)) {
    meta_c2_1 <- matrix(meta_c2_1, nrow = length(meta_c2_1))
  } else {
    meta_c2_1 <- t(meta_c2_1)
  }

  meta_c2_0 <- meta_c_0 - meta_c2_0
  meta_c2_1 <- meta_c_1 + meta_c2_1
  meta_c2_0 <- split(meta_c2_0, row(meta_c2_0))
  meta_c2_1 <- split(meta_c2_1, row(meta_c2_1))

  # calculate joint response & confidence probabilities
  lcdf <- get_dist(prep, fun = "lcdf")
  lccdf <- get_dist(prep, fun = "lccdf")
  PMF <- Vectorize(rsmetad_pmf,
    vectorize.args = c(
      "stimulus", "dprime", "c", "meta_dprime_0", "meta_dprime_1",
      "meta_c_0", "meta_c_1", "meta_c2_0", "meta_c2_1"
    )
  )
  lp_0 <- PMF(
    0, dprime, c1, meta_dprime_0, meta_dprime_1,
    meta_c_0, meta_c_1, meta_c2_0, meta_c2_1,
    log = TRUE, lcdf = lcdf, lccdf = lccdf
  )
  lp_1 <- PMF(
    1, dprime, c1, meta_dprime_0, meta_dprime_1,
    meta_c_0, meta_c_1, meta_c2_0, meta_c2_1,
    log = TRUE, lcdf = lcdf, lccdf = lccdf
  )

  t(rbind(lp_0, lp_1))
}

#' Generate a function to calculate the log likelihood of the metad' model
#' @param i an observation index
#' @param prep an object containing the data and model draws
#' @returns A `[D x K*4]` array containing posterior samples of
#' the joint probability of a type 1/type 2 response,
#' where `D` is the number of posterior draws,
#' `N` is the number of rows in the data, and
#' `K` is the number of confidence levels.
#' @keywords internal
#' @noRd
log_lik_metad <- function(i, prep) {
  if (get_ll(prep) == "categorical") {
    return(
      lp_metad(i, prep)[, prep$data$Y[i] + prep$data$vint1[i] * prep$data$ncat]
    )
  }

  if (any(is.na(prep$data$Y))) {
    stop("Error: please provide sample data y with trial counts")
  }

  p <- exp(lp_metad(i, prep))
  y <- prep$data$Y[i, ]

  # calculate multinomial response probabilities
  apply(
    p[, 1:(ncol(p) / 2), drop = FALSE], 1,
    function(prob) {
      dmultinom(y[1:(length(y) / 2)],
        prob = prob, log = TRUE
      )
    }
  ) +
    apply(
      p[, (ncol(p) / 2 + 1):ncol(p), drop = FALSE], 1,
      function(prob) {
        dmultinom(y[(length(y) / 2 + 1):length(y)],
          prob = prob, log = TRUE
        )
      }
    )
}

#' Simulate posterior predictions from the metad' model
#' @param i an observation index
#' @param prep an object containing the data and model draws
#' @param ... Additional arguments. Not currently used.
#' @returns A `[D x K*4]` array containing posterior samples of
#' counts of joint type 1/type 2 responses,
#' where `D` is the number of posterior draws,
#' `N` is the number of rows in the data, and
#' `K` is the number of confidence levels.
#' @keywords internal
#' @noRd
posterior_predict_metad <- function(i, prep, ...) {
  if (get_ll(prep) == "categorical") {
    p <- lp_metad(i, prep)[
      , 1:prep$data$ncat + prep$data$vint1[i] * prep$data$ncat
    ]
    return(apply(
      exp(p), 1,
      function(prob) sample.int(prep$data$ncat, size = 1, prob = prob)
    ))
  }

  p <- exp(lp_metad(i, prep))

  ## multinomial model needs trial counts
  if (any(is.na(prep$data$Y))) {
    stop("Error: please provide sample data y with trial counts")
  }

  ## get trial counts
  y <- NULL
  if (is.matrix(prep$data$Y)) {
    y <- prep$data$Y[i, ]
  } else {
    y <- prep$data$Y
  }

  N_0 <- as.integer(sum(y[1:(length(y) / 2)]))
  N_1 <- as.integer(sum(y[(length(y) / 2 + 1):length(y)]))

  # simulate from a multinomial distribution
  rbind(
    apply(
      p[, 1:(ncol(p) / 2), drop = FALSE],
      1, rmultinom,
      n = 1, size = N_0
    ),
    apply(
      p[, (ncol(p) / 2 + 1):ncol(p), drop = FALSE],
      1, rmultinom,
      n = 1, size = N_1
    )
  ) |>
    t()
}

#' `brms` family for the metad' model
#' @param K The number of confidence levels
#' @param distribution The noise distribution to use for the signal detection
#'   model
#' @param metac_absolute If `TRUE`, fix the type 2 criterion to be equal to the
#'   type 1 criterion. Otherwise, equate the criteria relatively such that
#'   \deqn{\frac{\textrm{meta-}c}{\textrm{meta-}d'} = \frac{c}{d'}}
#' @param categorical If `FALSE` (default), use the multinomial likelihood over
#'   aggregated data. If `TRUE`, use the categorical likelihood over individual
#'   trials.
#' @param allow_negative_values If `FALSE` (default), M-ratio is modeled on the
#'   logarithmic scale to prevent negative values.
#'   If `TRUE`, M-ratio is modeled on the
#'   identity scale which allows for `M <= 0`.
#' @param response_specific If `FALSE` (default), use a shared M-ratio for both
#'   type 1 responses. If `TRUE`, the main parameter is the M-ratio for `"1"`
#'   responses, and an additional parameter `Mzero`
#'   is used for the `"0"` responses.
#' @returns A `brms` family for the metad' model with \eqn{K} confidence levels
#' @examples
#' # create a family using the normal distribution and 3 levels of confidence
#' metad(3)
#'
#' # create a family with meta_c = M * c
#' metad(3, metac_absolute = FALSE)
#'
#' # create a family with an alternative distribution
#' # note: cumulative distribution functions must be defined
#' # in R and in Stan using [brms::stanvar()]
#' metad(4, distribution = "gumbel_min")
#' @export
metad <- function(
  K, distribution = "normal", metac_absolute = TRUE,
  categorical = FALSE, allow_negative_values = FALSE,
  response_specific = FALSE
) {
  k <- K - 1

  # if categorical=TRUE, use categorical likelihood with
  # stimulus as a stanvar
  vars <- NULL
  specials <- "multinomial"
  if (categorical) {
    vars <- "vint1[n]"
    specials <- "categorical"
  }

  # set link function and lower bounds for m-ratio
  link <- "log"
  lb <- 0
  if (allow_negative_values) {
    link <- "identity"
    lb <- NA
  }

  dpars <- c(
    "dprime", "c", paste0("metac2zero", 1:k, "diff"),
    paste0("metac2one", 1:k, "diff")
  )
  links <- c("identity", "identity", rep("log", 2 * k))
  lbs <- c(NA, NA, rep(0, 2 * k))

  if (response_specific) {
    dpars <- c("mu", "Mzero", dpars)
    links <- c(link, link, links)
    lbs <- c(lb, lb, lbs)
  } else {
    dpars <- c("mu", dpars)
    links <- c(link, links)
    lbs <- c(lb, lbs)
  }

  custom_family(
    name = paste0(
      ifelse(response_specific, "rs", ""),
      "metad__", K, "__", distribution, "__",
      ifelse(metac_absolute, "absolute", "relative"), "__",
      ifelse(categorical, "categorical", "multinomial")
    ),
    dpars = dpars, links = links, lb = lbs, type = "int",
    vars = vars, specials = specials,
    log_lik = log_lik_metad,
    posterior_predict = posterior_predict_metad,
    posterior_epred = posterior_epred_metad
  )
}

#' Obtain a vector of the names of the `K-1` parameters representing the
#' differences between successive confidence criteria for the meta-d' model with
#' `K` levels of confidence.
#' @param K The number of confidence levels
#' @param response If "both", list confidence criteria parameters for both "0"
#'   and "1" responses. If "zero" or "0", list only confidence criteria for the
#'   "0" response. If "one" or "1", list only confidence criteria for the "1"
#'   response.
#' @examples
#' # list confidence criteria parameters for K=3 confidence levels
#' metac2_parameters(K = 3)
#'
#' # list parameters for "0" responses
#' metac2_parameters(K = 3, response = "zero")
#'
#' # useful for setting model priors
#' set_prior("normal(0, 1)", class = "b", dpar = metac2_parameters(K = 4))
#'
#' @export
metac2_parameters <- function(K, response = "both") {
  k <- K - 1
  metac2_zero <- paste0(paste0("metac2zero", seq_len(K - 1), "diff"))
  metac2_one <- paste0(paste0("metac2one", seq_len(K - 1), "diff"))

  if (response == "both") {
    c(metac2_zero, metac2_one)
  } else if (response %in% c("zero", "0")) {
    metac2_zero
  } else if (response %in% c("one", "1")) {
    metac2_one
  } else {
    stop('response argument must be one of "both", "zero", "0", "one", or "1".')
  }
}

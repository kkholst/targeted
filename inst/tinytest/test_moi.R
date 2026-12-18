library("tinytest")

## gaussian missing-outcome sim; columns (y, a, x).
sim_missing <- function(n) {
  x <- rnorm(n)
  a <- rbinom(n, 1, 0.5)
  y <- 1 + a + x + rnorm(n)
  delta <- rbinom(n, 1, lava::expit(1 + x))
  data.frame(y = ifelse(delta == 1, y, NA), a = a, x = x)
}

## gaussian missing-outcome sim with an id column; columns (id, a, x, y).
sim_missing_id <- function(n) {
  d <- data.frame(id = seq_len(n), a = rbinom(n, 1, 0.5), x = rnorm(n))
  d$y <- 1 + d$a + d$x + rnorm(n)
  delta <- rbinom(n, 1, lava::expit(1 + d$x))
  d$y <- ifelse(delta == 1, d$y, NA)
  d
}

## post-randomization sim; columns (id, y, z, a, x). `w` is an unmeasured
## baseline covariate, `x` a baseline covariate, `a` the treatment, and `z`
## a post-randomization variable. binary = TRUE gives a binomial outcome,
## otherwise a gaussian outcome.
sim_complex <- function(n, binary = FALSE) {
  w <- rnorm(n)
  x <- rnorm(n) - 0.5 * w
  a <- rbinom(n, 1, 0.5)
  z <- x + a * w^2 + (1 - a) * sin(w) + rnorm(n)
  delta <- rbinom(n = n, size = 1, prob = lava::expit(2 + z))
  if (binary) {
    prob <- lava::expit(1 + a + x - a * x + w + a * w + z)
    y <- rbinom(n = n, size = 1, prob = prob)
  } else {
    y <- 1 + a + x - a * x + w + a * w + z + rnorm(n)
  }
  y <- ifelse(delta == 1, y, NA)
  data.frame(id = n:1, y = y, z = z, a = a, x = x)
}

## Analytic influence-function reference for E[U(X,A,Z;theta)|A=a, Delta=0],
## decomposed as IC1 (missing-outcome plug-in) + IC2 (imputation-coefficient
## uncertainty). `imp_mod` is a learner_glm; it is
## estimated here on the full data (weights encode the subset).
ic_reference <- function(data, delta, imp_mod) {
  imp_mod$estimate(data = data)
  pred <- imp_mod$predict(newdata = data, type = "response")
  design_matrix <- imp_mod$design(data = data,
                                  intercept = TRUE,
                                  response = FALSE)$x
  IC_epsilon <- IC(imp_mod$fit)
  fam <- family(imp_mod$fit)
  if (fam$family == "binomial" && fam$link == "logit") {
    nabla <- pred * (1 - pred)
  } else if (fam$family == "gaussian" && fam$link == "identity") {
    nabla <- 1
  } else {
    stop("Unsupported family/link combination")
  }
  nabla <- nabla * design_matrix

  A <- data$a
  id <- data$id
  fun <- function(a) {
    g <- mean(A == a)
    S <- mean((delta == 1)[A == a])

    ## plug-in estimate
    est <- mean(pred[delta == 0 & A == a])

    IC1 <- (A == a) * (delta == 0) /
      (g * (1 - S)) * (pred - est)

    IC2 <- t(colMeans(nabla[A == a & delta == 0, ]) %*%
             t(IC_epsilon))

    estimate(coef = est,
             IC = IC1 + IC2,
             id = id,
             labels = paste0("E[u(", a, ")|d=0]"))
  }
  do.call("merge", lapply(c(1, 0), fun))
}

test_moi_nfolds_indirect <- function() {
  ## simulate a small dataset with missing outcomes
  set.seed(42)
  n <- 200
  d <- sim_missing(n)

  ## default (no cross-fitting)
  res1 <- moi(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    missing.model = learner_glm(~ a + x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)"
  )
  expect_true(inherits(res1, "moi.targeted"))
  expect_true(all(is.finite(coef(res1))))

  ## integer nfolds: same partition reused for both internal cate() calls.
  res5 <- moi(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    missing.model = learner_glm(~ a + x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)",
    nfolds = 5
  )
  expect_true(inherits(res5, "moi.targeted"))
  expect_true(all(is.finite(coef(res5))))

  ## pre-specified list of folds: deterministic partition, reused for both
  ## internal cate() calls.
  custom_folds <- split(seq_len(n), rep(1:4, length.out = n))
  custom_folds <- lapply(custom_folds, sort)
  res_custom <- moi(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    missing.model = learner_glm(~ a + x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)",
    nfolds = custom_folds
  )
  expect_true(inherits(res_custom, "moi.targeted"))
  expect_true(all(is.finite(coef(res_custom))))
}
test_moi_nfolds_indirect()

test_moi_cate_passthrough_indirect <- function() {
  ## simulate a small dataset with missing outcomes
  set.seed(42)
  d <- sim_missing(200)

  ## exercise silent / stratify / second.order forwarding to cate().
  ## mc.cores left at NULL default to keep the test CRAN-friendly.
  ## With stratify = TRUE, response.model and missing.model are fit per
  ## treatment arm; we drop `a` from their RHS to avoid rank-deficient fits.
  res <- moi(
    data = d,
    response.model = learner_glm(y ~ x),
    treatment.model = a ~ 1,
    missing.model = learner_glm(~ x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)",
    nfolds = 3,
    silent = TRUE,
    stratify = TRUE,
    second.order = FALSE
  )
  expect_true(inherits(res, "moi.targeted"))
  expect_true(all(is.finite(coef(res))))
}
test_moi_cate_passthrough_indirect()

test_moi_rep_direct <- function() {
  ## `rep` repeats the cross-fitting of the (direct) one-step estimator and
  ## averages the estimates and influence functions of the replications
  set.seed(7)
  d <- sim_missing(300)
  args <- list(
    data = d,
    response.model = y ~ a + x,
    treatment.model = a ~ 1,
    imputation.model = y ~ a + x,
    imputation.subset = "!is.na(y)",
    nfolds = 5,
    silent = TRUE
  )
  set.seed(1)
  res1 <- do.call(moi, c(args, list(rep = 1)))
  set.seed(1)
  res3 <- do.call(moi, c(args, list(rep = 3)))
  expect_true(all(is.finite(coef(res3$estimate))))
  expect_equal(dim(IC(res3$estimate)), dim(IC(res1$estimate)))
  ## the replications use different folds
  expect_false(isTRUE(all.equal(coef(res1$estimate), coef(res3$estimate))))

  ## the folds of the first cate() call are reused by the sub-target estimator
  expect_error(
    moi(data = d,
        response.model = y ~ a + x,
        treatment.model = a ~ 1,
        imputation.model = y ~ a + x,
        imputation.subset = "!is.na(y)",
        missing.model = ~ a + x,
        type = "indirect",
        nfolds = 3,
        rep = 2,
        silent = TRUE),
    pattern = "only supported with type = 'direct'"
  )
}
test_moi_rep_direct()

test_moi_print_summary <- function() {
  set.seed(13)
  d <- sim_missing(300)

  res <- moi(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    missing.model = learner_glm(~ a + x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)"
  )

  ## class structure
  expect_true(inherits(res, "moi.targeted"))
  expect_true(inherits(res, "targeted"))

  ## three coef rows: per-level (a=1, a=0) plus the ATE contrast
  cf <- coef(res)
  expect_equal(length(cf), 3L)
  expect_true(all(is.finite(cf)))

  ## per-arm and contrast labels follow the cate() convention:
  ##   E[\tilde y(a)] for per-arm; [E[\tilde y(1)]] - [E[\tilde y(0)]] for ATE.
  ty <- if (isTRUE(l10n_info()[["UTF-8"]])) "\u1ef9" else "tildeY"
  expect_equal(names(cf)[1], paste0("E[", ty, "(1)]"))
  expect_equal(names(cf)[2], paste0("E[", ty, "(0)]"))
  expect_equal(
    names(cf)[3],
    paste0("[E[", ty, "(1)]] - [E[", ty, "(0)]]")
  )

  ## guard against regression to the obsolete `|A=` label format
  expect_false(any(grepl("|A=", names(cf), fixed = TRUE)))

  ## summary structure
  s <- summary(res)
  expect_true(inherits(s, "summary.moi.targeted"))
  expect_true(all(c("estimate", "call", "ate") %in% names(s)))

  ## printed summary contains "Average Treatment Effect:" header
  out <- capture.output(print(s))
  expect_true(any(grepl("Average Treatment Effect:", out, fixed = TRUE)))
  ## printed summary contains the tilde-y label
  expect_true(any(grepl(ty, out, fixed = TRUE)))

  ## the default summary does not change the standard errors
  expect_equal(s$estimate$coefmat[, "Std.Err"],
               summary(res$estimate)$coefmat[, "Std.Err"])

  ## additional arguments are passed on to lava::summary.estimate
  s_hc3 <- summary(res, type = "hc3")
  expect_equal(s_hc3$estimate$coefmat,
               summary(res$estimate, type = "hc3")$coefmat)
  expect_true(all(s_hc3$estimate$coefmat[, "Std.Err"] >
                    s$estimate$coefmat[, "Std.Err"]))
  expect_true(s_hc3$ate$coefmat[, "Std.Err"] > s$ate$coefmat[, "Std.Err"])
  ## the point estimates are unchanged
  expect_equal(s_hc3$estimate$coefmat[, "Estimate"],
               s$estimate$coefmat[, "Estimate"])
  s_level <- summary(res, level = 0.9)
  expect_equal(colnames(s_level$estimate$coefmat)[3:4], c("5%", "95%"))
  out_hc3 <- capture.output(print(s_hc3))
  expect_true(any(grepl("Average Treatment Effect:", out_hc3, fixed = TRUE)))
}
test_moi_print_summary()

test_moi_missing_IC <- function() {
  set.seed(1)
  data <- sim_complex(1e2)
  delta <- !is.na(data$y)

  imp_mod <- learner_glm(y ~ a + x,
                         weights = as.numeric(!is.na(data$y)),
                         na.action = lava::na.pass0)
  est_ref <- ic_reference(data, delta, imp_mod)

  moi_est <- targeted:::moi_missing(data = data,
                                    delta = delta,
                                    id = data$id,
                                    treatment.model = learner_glm(a ~ 1, family = binomial()),
                                    imputation.model = learner_glm(y ~ a + x),
                                    imputation.subset = "!is.na(y)")

  expect_equal(coef(est_ref), coef(moi_est$estimate), tolerance = 1e-14)
  expect_equal(IC(est_ref), IC(moi_est$estimate), tolerance = 1e-14)

}
test_moi_missing_IC()

test_moi_missing_IC_2 <- function() {
  set.seed(1)
  data <- sim_complex(1e2, binary = TRUE)
  delta <- !is.na(data$y)

  imp_mod <- learner_glm(y ~ a + x,
                         family = binomial(),
                         weights = as.numeric(!is.na(data$y)),
                         na.action = lava::na.pass0)
  est_ref <- ic_reference(data, delta, imp_mod)

  moi_est <- targeted:::moi_missing(data = data,
                                    delta = delta,
                                    id = data$id,
                                    treatment.model = learner_glm(a ~ 1, family = binomial()),
                                    imputation.model = learner_glm(y ~ a + x, family = binomial()),
                                    imputation.subset = "!is.na(y)")

  expect_equal(coef(est_ref), coef(moi_est$estimate), tolerance = 1e-14)
  expect_equal(IC(est_ref), IC(moi_est$estimate), tolerance = 1e-14)

}
test_moi_missing_IC_2()

test_moi_missing_IC_reference_lava <- function() {
  set.seed(1)
  data <- sim_complex(1e2)
  delta <- !is.na(data$y)

  moi_est <- targeted:::moi_missing(data = data,
                                    delta = delta,
                                    id = seq_len(nrow(data)),
                                    treatment.model = learner_glm(a ~ 1, family = binomial()),
                                    imputation.model = learner_glm(y ~ a + x),
                                    imputation.subset = "!is.na(y)")

  ## test the imputation model parameter influence function IC using lava
  imp_mod <- glm(y ~ a + x,
                 data = data,
                 weights = as.numeric(!is.na(data$y)),
                 na.action = lava::na.pass0) 
  lava_IC_epsilon <- IC(imp_mod)

  ## expect_true(max(abs(moi_est$IC_epsilon - lava_IC_epsilon)) < 1e-14)

  ## test the imputation model prediction influence function using lava

  ## relies on numerical deriv
  lava_pred_IC <- estimate(imp_mod,
                           function(p, data) {
                             p["(Intercept)"] + p["x"] * data$x + p["a"] * data$a
                           },
                           data = data,
                           average = FALSE) |> IC()

  ## exact deriv
  lava_pred_IC_2 <- estimate(imp_mod,
                           function(p, data) {
                             pred <- p["(Intercept)"] + p["x"] * data$x + p["a"] * data$a
                             structure(pred, grad = cbind(1, data$a, data$x))
                           },
                           data = data,
                           average = FALSE) |> IC()

  ## exact deriv
  lava_pred_IC_3 <- estimate(imp_mod,
                             lava::predict_glm,
                             data = data,
                             average = FALSE) |> IC()

  expect_true(
    max(abs(lava_pred_IC - lava_pred_IC_2)) < 1e-8
  )

  expect_true(
    max(abs(lava_pred_IC_3 - lava_pred_IC_2)) == 0
  )

  est1 <- lava::expectation(object=imp_mod,
                   lava::predict_glm,
                   data = data,
                   subset = (data$a == 1) & (delta == FALSE),                   
                   id = 1:nrow(data))

  est0 <- lava::expectation(object=imp_mod,
                   lava::predict_glm,
                   data = data,
                   subset = (data$a == 0) & (delta == FALSE),
                   id = 1:nrow(data))

  expect_true(
    max(abs(
      coef(moi_est$estimate) -
      coef(c(est1,est0)))) == 0
  )

  ic1 <- IC(est1)
  ic0 <- IC(est0)
  expect_true(
    max(abs(moi_est$estimate$IC[, 1, drop = FALSE] - ic1)) < 1e-14
  )
  expect_true(
    max(abs(moi_est$estimate$IC[, 2, drop = FALSE] - ic0)) < 1e-14
  )
}
test_moi_missing_IC_reference_lava()

test_moi_treatment_model_validation <- function() {
  ## Validates treatment.model input handling in moi():
  set.seed(1)
  d <- sim_missing_id(100)

  args_common <- list(
    data = d,
    response.model = learner_glm(y ~ a + x),
    missing.model = learner_glm(~ a + x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)"
  )

  ## (1) bare formula a ~ 1 is the canonical accepted form (positive control)
  res_ok <- do.call(
    moi,
    c(args_common, list(treatment.model = a ~ 1))
  )
  expect_true(inherits(res_ok, "moi.targeted"))

  ## (2) learner objects are no longer accepted
  expect_error(
    do.call(
      moi,
      c(args_common,
        list(treatment.model = learner_glm(a ~ 1, family = binomial())))
    ),
    "must be a base R stats formula"
  )

  ## (3) subclassed formulas are rejected (the `identical(class(...))` check)
  f_subclass <- a ~ 1
  class(f_subclass) <- c("Foo", "formula")
  expect_error(
    do.call(
      moi,
      c(args_common, list(treatment.model = f_subclass))
    ),
    "must be a base R stats formula"
  )

  ## (4) character strings are rejected
  expect_error(
    do.call(
      moi,
      c(args_common, list(treatment.model = "a ~ 1"))
    ),
    "must be a base R stats formula"
  )

  ## (5) formulas with predictor variables on the RHS are rejected
  expect_error(
    do.call(
      moi,
      c(args_common, list(treatment.model = a ~ x))
    ),
    "only an intercept"
  )
}
test_moi_treatment_model_validation()

test_moi_weights <- function() {
  ## Verifies the merge logic for user-supplied weights x imputation.subset.
  set.seed(2)
  n <- 100
  d <- sim_missing_id(n)

  ## (a) baseline: no user weights, subset only
  args <- list(
    delta = !is.na(d$y), id = d$id,
    treatment.model = learner_glm(a ~ 1, family = binomial()),
    imputation.subset = "!is.na(y)"
  )
  moi_missing <- targeted:::moi_missing
  res_a <- do.call(
    moi_missing,
    c(args, list(data = d, imputation.model = learner_glm(y ~ a + x)))
  )
  expect_true(all(is.finite(coef(res_a$estimate))))

  ## (b) user weights merge: user_w * model_rows reproduces a manual fit
  # incorrect way of handling user weights in imputation.model
  user_w <- runif(n, 0.5, 1.5)
  args_extra <- list(
    data = d, imputation.model = learner_glm(y ~ a + x, weights = user_w)
  )
  expect_warning(
    res_b_ref <- do.call(moi_missing, c(args, args_extra)),
    pattern = "Provide imputation.model 'weights'"
  )

  # correct way of handling user weights in imputation.model
  args_extra <- list(
    data = cbind(d, user_w),
    imputation.model = learner_glm(
      y ~ a + x + weights(user_w),
      learner.args = list(specials = "weights")
  ))

  res_b <- do.call(moi_missing, c(args, args_extra))
  expect_equal(res_b_ref$coefmat, res_b$coefmat)

  ref_fit <- glm(y ~ a + x, data = d[!is.na(d$y), ],
                 weights = user_w[!is.na(d$y)],
                 na.action = lava::na.pass0)

  expect_equal(unname(coef(res_b$imputation.model$fit)),
               unname(coef(ref_fit)),
               tolerance = 1e-12)

  ## (c) length mismatch is rejected
  # suppress warning about incorrect way of providing user weights to
  # imputation.model
  args_extra <- list(
    data = d,
    imputation.model = learner_glm(y ~ a + x, weights = runif(n - 1))
  )
  expect_error(
    do.call(moi_missing, c(args, args_extra)) |> suppressWarnings(),
    pattern = "length"
  )

  ## (d) NA in user weights is rejected
  bad_na <- user_w
  bad_na[1] <- NA
  args_extra <- list(
    data = d,
    imputation.model = learner_glm(y ~ a + x, weights = bad_na)
  )
  expect_error(
    do.call(moi_missing, c(args, args_extra)) |> suppressWarnings(),
    pattern = "must not contain NA"
  )

  args_extra <- list(
    data = cbind(d, bad_na),
    imputation.model = learner_glm(
        y ~ a + x + weights(bad_na), learner.args = list(specials = "weights")
    )
  )
  expect_error(
    do.call(moi_missing, c(args, args_extra)),
    pattern = "must not contain NA"
  )

  ## (e) negative user weights rejected
  bad_neg <- user_w
  bad_neg[1] <- -0.1
  args_extra <- list(
    data = d,
    imputation.model = learner_glm(y ~ a + x, weights = bad_neg)
  )
  expect_error(
    do.call(moi_missing, c(args, args_extra)) |> suppressWarnings(),
    pattern = "non-negative"
  )

  args_extra <- list(
    data = cbind(d, bad_neg),
    imputation.model = learner_glm(
      y ~ a + x + weights(bad_neg),
      learner.args = list(specials = "weights")
    )
  )
  expect_error(
    do.call(moi_missing, c(args, args_extra)),
    pattern = "non-negative"
  )
}
test_moi_weights()

test_moi_missing_subset_zeroweight_equivalence <- function() {
  ## Verifies that subsetting and zero-weighting
  ## are equivalent at both the bare-glm level and the learner_glm level.
  ## This underpins moi_missing()'s use of an
  ## `imputation.subset`-derived 0/1 weight vector to fit the imputation
  ## model on a subset of the data.
  set.seed(3)
  n <- 200
  d <- data.frame(a = rbinom(n, 1, 0.5), x = rnorm(n))
  d$y <- 1 + d$a + d$x + rnorm(n)
  incl <- rep(c(TRUE, FALSE), c(150, 50))

  ## --- Tier 1: bare glm() ---
  fit_subset <- glm(y ~ a + x, data = d[incl, ])
  fit_zerow  <- glm(y ~ a + x, data = d, weights = as.numeric(incl))
  ## coefs match
  expect_equal(unname(coef(fit_subset)),
               unname(coef(fit_zerow)),
               tolerance = 1e-12)
  ## standard errors match (suppress the expected
  ## "observations with zero weight" dispersion warning from summary.glm)
  se_subset <- sqrt(diag(vcov(fit_subset)))
  se_zerow  <- suppressWarnings(sqrt(diag(vcov(fit_zerow))))
  expect_equal(unname(se_subset), unname(se_zerow), tolerance = 1e-10)
  ## excluded rows in the zero-weighted fit contribute zero to the IC
  ic_zerow <- IC(fit_zerow)
  expect_true(all(ic_zerow[!incl, ] == 0))
  ## the implied vcov (crossprod(IC) / n^2) matches across both fits.
  ## Note: lava::IC.glm normalizes by the actual sample size used in the
  ## fit, so per-row IC values differ by the ratio of n's, but the
  ## resulting variance estimate is identical.
  ic_subset <- IC(fit_subset)
  vcov_from_ic_subset <- crossprod(ic_subset) / nrow(ic_subset)^2
  vcov_from_ic_zerow  <- crossprod(ic_zerow)  / nrow(ic_zerow)^2
  expect_equal(unname(diag(vcov_from_ic_subset)),
               unname(diag(vcov_from_ic_zerow)),
               tolerance = 1e-12)

  ## --- Tier 2: learner_glm wrapped in moi_missing-style fit ---
  lr_subset <- learner_glm(y ~ a + x)
  lr_subset$estimate(data = d[incl, ], na.action = lava::na.pass0)
  lr_zerow  <- learner_glm(y ~ a + x)
  lr_zerow$estimate(data = d, weights = as.numeric(incl),
                    na.action = lava::na.pass0)
  expect_equal(unname(coef(lr_subset$fit)),
               unname(coef(lr_zerow$fit)),
               tolerance = 1e-12)
  se_lr_subset <- sqrt(diag(vcov(lr_subset$fit)))
  se_lr_zerow  <- suppressWarnings(sqrt(diag(vcov(lr_zerow$fit))))
  expect_equal(unname(se_lr_subset),
               unname(se_lr_zerow),
               tolerance = 1e-12)
}
test_moi_missing_subset_zeroweight_equivalence()

test_moi_no_missing_anywhere <- function() {
  ## Case B: full data, no missingness anywhere. moi() should short-circuit
  ## to a standard cate() call and produce identical per-level and ATE
  ## estimates.
  set.seed(11)
  n <- 300
  d <- data.frame(a = rbinom(n, 1, 0.5), x = rnorm(n))
  d$y <- 1 + d$a + d$x + rnorm(n)

  res_moi <- moi(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    missing.model = learner_glm(~ a + x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)"
  )
  res_cate <- cate(cate.model = ~ 1,
                   response.model = y ~ a + x,
                   treatment.model = a ~ 1,
                   data = d)

  cf_moi <- coef(res_moi)
  cf_cate <- coef(res_cate$estimate)
  expect_true(all(is.finite(cf_moi)))
  ## Per-level  rows match
  expect_equal(unname(cf_moi[1:2]), unname(cf_cate[1:2]),
               tolerance = 1e-12)
  ## ATE row in moi (row 3) equals (Intercept) row in cate (row 3)
  expect_equal(unname(cf_moi[3]), unname(cf_cate[3]),
               tolerance = 1e-12)

  ## IC
  expect_equal(
    IC(res_moi),
    IC(res_cate),
    check.attributes = FALSE
  )
}
test_moi_no_missing_anywhere()

test_moi_no_missing_in_one_arm <- function() {
  ## Case A: level 0 fully observed, level 1 has missingness.
  ## E[ỹ(0)] should equal the cate estimate for level 0
  ## since no imputation is needed
  ## for that level.
  set.seed(12)
  n <- 300
  a <- rbinom(n, 1, 0.5)
  x <- rnorm(n)
  y_full <- 1 + a + x + rnorm(n)
  delta <- ifelse(a == 0, 1L, rbinom(n, 1, lava::expit(0.5 + x)))
  y <- ifelse(delta == 1, y_full, NA)
  d <- data.frame(y = y, a = a, x = x)

  res <- moi(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    missing.model = learner_glm(~ a + x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)"
  )
  cf <- coef(res)
  expect_true(all(is.finite(cf)))
  expect_false(any(is.nan(cf)))

  ## E[ỹ(0)] (row 2) should equal the cate() E[Y(0)] estimate exactly,
  res_cate <- cate(cate.model = ~ 1,
                   response.model = learner_glm(y ~ a + x),
                   treatment.model = a ~ 1,
                   data = within(d, y[is.na(y)] <- 0))
  ## Note: if the response model is not stratified on treatment level,
  ## missing outcomes of Y(1) will effect the estimate E[Y(0)].
  cf_cate <- coef(res_cate$estimate)
  expect_equal(unname(cf[2]), unname(cf_cate[2]), tolerance = 1e-10)
  ## IC
  expect_equal(
    IC(res)[, 2],
    IC(res_cate)[, 2]
  )

}
test_moi_no_missing_in_one_arm()

test_moi_all_missing_in_one_arm <- function() {
  ## Boundary: arm 1 fully missing. moi() should warn and return finite
  ## estimates with E[ỹ(1)] identified solely by the imputation model.
  set.seed(13)
  n <- 300
  a <- rbinom(n, 1, 0.5)
  x <- rnorm(n)
  y_full <- 1 + a + x + rnorm(n)
  delta <- ifelse(a == 0, 1L, 0L)
  y <- ifelse(delta == 1, y_full, NA)
  d <- data.frame(y = y, a = a, x = x)

  ## Capture all warnings; assert the moi-specific warning is among them.
  ## The all-missing-in-arm scenario also triggers several upstream
  ## warnings (glm.fit non-convergence, rank-deficient predictions, lava
  ## IC mean-zero checks); we are only interested in moi()'s own.
  ww <- list()
  res <- withCallingHandlers(
    moi(
      data = d,
      response.model = learner_glm(y ~ a + x),
      treatment.model = a ~ 1,
      missing.model = learner_glm(~ a + x, family = binomial()),
      type = "indirect",
      imputation.model = learner_glm(y ~ a + x),
      imputation.subset = "!is.na(y)"
    ),
    warning = function(w) {
      ww[[length(ww) + 1L]] <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("All outcomes are missing in arm",
                        unlist(ww), fixed = TRUE)))
  expect_true(all(is.finite(coef(res))))
}
test_moi_all_missing_in_one_arm()

test_moi_missing_NA_coef <- function() {
  ## Provoke NA coefficients in the imputation model by introducing an
  ## exactly-collinear predictor (duplicate column). The underlying glm.fit
  ## sets the redundant coefficient to NA. The expected behavior
  ## is that `moi_missing()` produces estimates
  ## numerically equivalent to running with the rank-deficient column
  ## removed (since an NA coef is functionally zero).
  set.seed(1)
  data <- sim_missing_id(100)
  data$x_dup <- data$x  # exact collinearity with `x`

  ## sanity: confirm the underlying glm has a NA coef
  imp_fit <- glm(y ~ a + x + x_dup,
                 data = data,
                 weights = as.numeric(!is.na(data$y)),
                 na.action = lava::na.pass0)
  expect_true(any(is.na(coef(imp_fit))))

  ## reference run: full-rank specification (no x_dup)
  res_full_rank <- targeted:::moi_missing(
    data = data,
    delta = !is.na(data$y),
    id = data$id,
    treatment.model = learner_glm(a ~ 1, family = binomial()),
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)"
  )

  ## test run: rank-deficient specification (x_dup duplicates x).
  expect_warning(
    res_rank_def <- targeted:::moi_missing(
      data = data,
      delta = !is.na(data$y),
      id = data$id,
      treatment.model = learner_glm(a ~ 1, family = binomial()),
      imputation.model = learner_glm(y ~ a + x + x_dup),
      imputation.subset = "!is.na(y)"
    )
  )

  ## coefficients and IC should be numerically equivalent across the two runs
  expect_equal(
    coef(res_rank_def$estimate),
    coef(res_full_rank$estimate),
  )
  expect_equal(
    IC(res_rank_def$estimate),
    IC(res_full_rank$estimate)
  )
}
test_moi_missing_NA_coef()

test_moi_augmentation <- function() {
  ## Exercises the imputation.augmentation = TRUE path through moi(),
  ## supplying imputation.augmentation.model as both a formula and an
  ## equivalent learner. This is a regression guard for the
  ## formula -> learner_glm conversion in moi(): the two forms must agree.
  ## Augmentation is keyed off imputation.augmentation.model being supplied.
  set.seed(7)
  n <- 300
  x <- rnorm(n)
  a <- rbinom(n, 1, 0.5)
  z <- x + rnorm(n)
  y <- 1 + a + x + z + rnorm(n)
  delta <- rbinom(n, 1, lava::expit(1 + x))
  y <- ifelse(delta == 1, y, NA)
  d <- data.frame(y = y, a = a, x = x, z = z)

  common <- list(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    missing.model = learner_glm(~ a + x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x + z),
    imputation.subset = "!is.na(y)"
  )

  ## (a) augmentation model supplied as a formula
  res_f <- do.call(
    moi,
    c(common, list(imputation.augmentation.model = ~ a + x))
  )
  expect_true(inherits(res_f, "moi.targeted"))
  expect_true(all(is.finite(coef(res_f))))

  ## (b) augmentation model supplied as the equivalent learner object
  res_l <- do.call(
    moi,
    c(common, list(imputation.augmentation.model = learner_glm(~ a + x)))
  )
  expect_true(inherits(res_l, "moi.targeted"))

  ## formula and learner forms must produce identical estimates
  expect_equal(coef(res_f), coef(res_l), tolerance = 1e-12)

  ## (c) no augmentation model => no augmentation term, different estimate
  res_none <- do.call(moi, common)
  expect_true(inherits(res_none, "moi.targeted"))
  expect_true(all(is.finite(coef(res_none))))
  expect_false(isTRUE(all.equal(coef(res_none), coef(res_f))))
}
test_moi_augmentation()

test_moi_id <- function() {
  set.seed(1)
  data <- sim_complex(1e2, binary = TRUE)

  moi_est <- moi(data = data,
                 id = NULL,
                 response.model = learner_glm(y ~ x, family = binomial()),
                 missing.model = learner_glm(~ x, family = binomial()),
                 type = "indirect",
                 stratify = TRUE,
                 treatment.model = a ~ 1,
                 imputation.model = learner_glm(y ~ a + x, family = binomial()),
                 imputation.subset = "!is.na(y)")

  id <- paste0("a", seq_len(length.out = nrow(data)))

  moi_est_id <- moi(data = data,
                    id = id,
                    response.model = learner_glm(y ~ x, family = binomial()),
                    missing.model = learner_glm(~ x, family = binomial()),
                    type = "indirect",
                    stratify = TRUE,
                    treatment.model = a ~ 1,
                    imputation.model = learner_glm(y ~ a + x, family = binomial()),
                    imputation.subset = "!is.na(y)")

  expect_equal(
    id,
    moi_est_id$estimate$id
  )

  expect_equal(
    coef(moi_est),
    coef(moi_est_id)
  )

  expect_equal(
    IC(moi_est),
    IC(moi_est_id),
    check.attributes = FALSE
  )
}
test_moi_id()

test_moi_direct_dispatch <- function() {
  ## When missing.model is NULL, moi() uses the direct one-step imputation
  ## estimator (supplementary material C). Check the result shape and labels.
  set.seed(42)
  d <- sim_missing(300)

  res <- moi(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    imputation.model = learner_glm(y ~ x),
    imputation.subset = "!is.na(y)"
  )
  expect_true(inherits(res, "moi.targeted"))
  cf <- coef(res)
  expect_equal(length(cf), 3L)
  expect_true(all(is.finite(cf)))

  ## per-arm and contrast labels follow the cate() tilde-y convention
  ty <- if (isTRUE(l10n_info()[["UTF-8"]])) "\u1ef9" else "tildeY"
  expect_equal(names(cf)[1], paste0("E[", ty, "(1)]"))
  expect_equal(names(cf)[2], paste0("E[", ty, "(0)]"))
  expect_equal(names(cf)[3], paste0("[E[", ty, "(1)]] - [E[", ty, "(0)]]"))
}
test_moi_direct_dispatch()

test_moi_direct_reduces_to_cate <- function() {
  ## With no missingness anywhere, the imputed outcome equals the observed
  ## outcome and the theta-correction vanishes (the subset {A=a, Delta=0} is
  ## empty in both arms). moi_direct() must then reduce exactly to cate().
  set.seed(11)
  n <- 300
  d <- data.frame(a = rbinom(n, 1, 0.5), x = rnorm(n))
  d$y <- 1 + d$a + d$x + rnorm(n)
  id <- as.character(seq_len(n))
  delta <- !is.na(d$y)

  response.model <- learner_glm(y ~ a + x)$clone()
  response <- response.model$response(d, na.action = stats::na.pass)
  direct <- targeted:::moi_direct(
    data = d, id = id, delta = delta, response = response,
    response.model = response.model,
    treatment.model = learner_glm(a ~ 1, family = binomial()),
    imputation.model = learner_glm(y ~ x),
    imputation.subset = "!is.na(y)"
  )

  ## per_level must equal the uncorrected cate() per-arm estimate exactly
  expect_equal(coef(direct$per_level), coef(direct$intermediate))
  expect_equal(IC(direct$per_level), IC(direct$intermediate))
}
test_moi_direct_reduces_to_cate()

test_moi_direct_theta_correction <- function() {
  ## The theta-estimation correction (term 3 of the IF, supplement C) obtained
  ## from lava::expectation(..., details = TRUE) / g(a) must equal the
  ## closed-form E[S / g(a) nabla U(theta)] %*% epsilon with
  ## S = {A=a, Delta=0}.
  set.seed(2)
  n <- 800
  d <- sim_missing_id(n)
  delta <- !is.na(d$y)
  A <- d$a

  lr <- learner_glm(y ~ x)
  lr$estimate(data = d, weights = as.numeric(delta),
              na.action = lava::na.pass0)

  design_matrix <- lr$design(data = d,
                             intercept = TRUE,
                             response = FALSE)$x
  po <- lava::predict_glm(lr$fit, data = d)
  nabla <- attr(po, "grad")

  expect_equal(
    design_matrix,
    nabla,
    check.attributes = FALSE
  )

  IC_epsilon <- IC(lr$fit)
  obj <- estimate(lr$fit, id = seq_len(n))
  for (a in c(1, 0)) {
    g <- mean(A == a)
    ## direct: attr(ic.theta) / g
    ex <- lava::expectation(f = predict, object = obj, data = d,
                            subset = (A == a) & (!delta),
                            id = seq_len(n), details = TRUE)
    direct_ic <- attr(ex, "ic.theta")[, 1] / g
    ## closed form
    v <- colMeans(nabla[A == a & !delta, , drop = FALSE])
    p_d0 <- mean((!delta)[A == a])
    closed_ic <- as.vector(t(p_d0 * v %*% t(IC_epsilon)))
    expect_equal(unname(direct_ic), unname(closed_ic), tolerance = 1e-12)
  }
}
test_moi_direct_theta_correction()

test_moi_direct_degenerate_arm <- function() {
  ## Arm with no missing outcomes: the theta-correction must be exactly zero
  ## (not NaN from dividing by an empty subset) and estimates finite.
  set.seed(12)
  n <- 300
  a <- rbinom(n, 1, 0.5)
  x <- rnorm(n)
  y_full <- 1 + a + x + rnorm(n)
  ## arm 0 fully observed; arm 1 has missingness
  delta <- ifelse(a == 0, 1L, rbinom(n, 1, lava::expit(0.5 + x)))
  y <- ifelse(delta == 1, y_full, NA)
  d <- data.frame(y = y, a = a, x = x)

  res <- moi(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    imputation.model = learner_glm(y ~ x),
    imputation.subset = "!is.na(y)"
  )
  cf <- coef(res)
  expect_true(all(is.finite(cf)))
  expect_false(any(is.nan(cf)))
}
test_moi_direct_degenerate_arm()

test_moi_direct_guards <- function() {
  set.seed(1)
  d <- sim_missing_id(100)

  ## (1) the removed 'imputation.augmentation' argument is rejected rather
  ## than silently partial-matched to 'imputation.augmentation.model'
  expect_error(
    moi(data = d,
        response.model = learner_glm(y ~ a + x),
        treatment.model = a ~ 1,
        imputation.model = learner_glm(y ~ x),
        imputation.subset = "!is.na(y)",
        imputation.augmentation = TRUE),
    "must be a formula or a learner"
  )

  ## (2) a pre-existing 'imputed_response' column is rejected
  d2 <- d
  d2$imputed_response <- 0
  expect_error(
    moi(data = d2,
        response.model = learner_glm(y ~ a + x),
        treatment.model = a ~ 1,
        imputation.model = learner_glm(y ~ x),
        imputation.subset = "!is.na(y)"),
    "imputed_response"
  )
}
test_moi_direct_guards()

test_moi_return_all_indirect <- function() {
  ## return.all = TRUE on the sub-target (indirect) estimator exposes the
  ## intermediate estimates. Verify the shape, that the first three rows match
  ## the default output exactly, and that the sub-targets genuinely compose
  ## into the reported per-arm estimates.
  set.seed(42)
  d <- sim_missing(400)

  args <- list(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    missing.model = learner_glm(~ a + x, family = binomial()),
    type = "indirect",
    imputation.model = learner_glm(y ~ a + x),
    imputation.subset = "!is.na(y)"
  )
  res <- do.call(moi, c(args, list(return.all = TRUE)))
  ref <- do.call(moi, args)

  expect_true(inherits(res, "moi.targeted"))
  cf <- coef(res)
  ## 3 target rows (per-arm + ATE) + 6 intermediate rows
  expect_equal(length(cf), 9L)
  expect_true(all(is.finite(cf)))

  ## first three rows identical (coef and IC) to the default return
  expect_equal(unname(cf[1:3]), unname(coef(ref)), tolerance = 1e-12)
  expect_equal(IC(res)[, 1:3], IC(ref), check.attributes = FALSE)

  ## intermediate row labels present
  expect_equal(
    names(cf)[4:9],
    c("E[dy(1)]", "E[dy(0)]", "P(1-d(1))", "P(1-d(0))",
      "E[u(1)|d=0]", "E[u(0)|d=0]")
  )

  ## decomposition reconstruction:
  ## E[ty|A=a] = E[dy|A=a] + P(1-d|A=a) * E[u|A=a, d=0]
  expect_equal(unname(cf[1]), unname(cf[4] + cf[6] * cf[8]),
               tolerance = 1e-10)
  expect_equal(unname(cf[2]), unname(cf[5] + cf[7] * cf[9]),
               tolerance = 1e-10)
}
test_moi_return_all_indirect()

test_moi_return_all_direct <- function() {
  ## return.all = TRUE on the direct estimator exposes the uncorrected per-arm
  ## outcome-regression means. The corrected per-arm coefs equal the
  ## intermediate coefs (the theta-correction has coef 0), while the standard
  ## errors are not smaller (the correction only inflates variance).
  set.seed(42)
  d <- sim_missing(400)

  args <- list(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    imputation.model = learner_glm(y ~ x),
    imputation.subset = "!is.na(y)"
  )
  res <- do.call(moi, c(args, list(return.all = TRUE)))
  ref <- do.call(moi, args)

  expect_true(inherits(res, "moi.targeted"))
  cf <- coef(res)
  ## 3 target rows (per-arm + ATE) + 2 intermediate rows
  expect_equal(length(cf), 5L)
  expect_true(all(is.finite(cf)))

  ## first three rows identical to the default return
  expect_equal(unname(cf[1:3]), unname(coef(ref)), tolerance = 1e-12)

  ## intermediate (uncorrected) per-arm regression means
  expect_equal(
    names(cf)[4:5],
    c("E[imputed_response(1)]", "E[imputed_response(0)]")
  )

  ## corrected per-arm coefs equal the intermediate coefs (correction coef = 0)
  expect_equal(unname(cf[1]), unname(cf[4]), tolerance = 1e-12)
  expect_equal(unname(cf[2]), unname(cf[5]), tolerance = 1e-12)

  ## the theta-correction does not reduce the standard errors
  se <- res$estimate$coefmat[, 2]
  expect_true(se[1] >= se[4] - 1e-10)
  expect_true(se[2] >= se[5] - 1e-10)
}
test_moi_return_all_direct()

test_moi_return_all_short_circuit <- function() {
  ## When no outcomes are missing, moi() short-circuits to a plain cate() call.
  ## There are no intermediate estimates in this case, so return.all = TRUE
  ## returns the same three rows as the default. Characterises current
  ## behaviour.
  set.seed(11)
  n <- 300
  d <- data.frame(a = rbinom(n, 1, 0.5), x = rnorm(n))
  d$y <- 1 + d$a + d$x + rnorm(n)

  args <- list(
    data = d,
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    imputation.model = learner_glm(y ~ x),
    imputation.subset = "!is.na(y)"
  )
  res <- do.call(moi, c(args, list(return.all = TRUE)))
  ref <- do.call(moi, args)

  expect_true(inherits(res, "moi.targeted"))
  ## no intermediates available on the short-circuit path: 3 rows only
  expect_equal(length(coef(res)), 3L)
  expect_equal(coef(res), coef(ref), tolerance = 1e-12)
}
test_moi_return_all_short_circuit()

test_moi_type <- function() {
  ## The `type` argument selects the estimator. "direct" (default) uses no
  ## missingness model; "indirect" selects the sub-target estimator, which
  ## requires `missing.model`.
  set.seed(42)
  d <- sim_missing(300)

  base_args <- list(
    response.model = learner_glm(y ~ a + x),
    treatment.model = a ~ 1,
    imputation.model = learner_glm(y ~ x),
    imputation.subset = "!is.na(y)",
    data = d
  )
  mmod <- list(missing.model = learner_glm(~ a + x, family = binomial()))

  ## default is the direct estimator
  res_default <- do.call(moi, base_args)
  res_direct <- do.call(moi, c(base_args, list(type = "direct")))
  expect_equal(coef(res_default), coef(res_direct))

  ## direct and sub-target are genuinely different estimators
  res_ind <- do.call(moi, c(base_args, mmod, list(type = "indirect")))
  expect_false(isTRUE(all.equal(coef(res_direct), coef(res_ind))))

  ## match.arg partial matching is accepted
  res_pmatch <- do.call(moi, c(base_args, mmod, list(type = "ind")))
  expect_equal(coef(res_pmatch), coef(res_ind))
  expect_equal(IC(res_pmatch), IC(res_ind))

  ## `missing.model` is required for the sub-target estimator
  expect_error(
    do.call(moi, c(base_args, list(type = "indirect"))),
    "'missing.model' is required"
  )

  ## unknown type is rejected
  expect_error(do.call(moi, c(base_args, list(type = "bogus"))))

  ## a `type` of length > 1 is rejected
  expect_error(
    do.call(moi, c(base_args, mmod, list(type = c("indirect", "direct")))),
    "must be of length 1"
  )

  ## arguments unused by the direct estimator are ignored with a warning
  expect_warning(
    do.call(moi, c(base_args, mmod, list(type = "direct"))),
    "ignored when type = 'direct'"
  )
  expect_warning(
    do.call(moi, c(base_args,
                   list(imputation.augmentation.model = ~ a + x))),
    "ignored when type = 'direct'"
  )
}
test_moi_type()

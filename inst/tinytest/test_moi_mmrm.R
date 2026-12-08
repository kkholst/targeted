library("tinytest")
if (!requireNamespace("mmrm", quietly = TRUE)) {
  exit_file("mmrm not available")
}

## Longitudinal data in long format: `n` subjects observed at `ntimes` visits,
## with the outcome of the last visit missing at random for some subjects.
simdata <- function(n = 3e2, ntimes = 3) {
  K <- ntimes + 1
  visit <- rep(seq(0, ntimes), length.out = n * K)
  idv <- rep(1:n, each = K)
  u0 <- rep(rnorm(n), each = K)
  u1 <- rep(rnorm(n), each = K)
  a <- rbinom(n, 1, 0.5)
  at <- unlist(sapply(a, \(x) c(0, rep(x, ntimes)), simplify = FALSE))
  w <- rep(rnorm(n), each = K)
  y <- 5 * at + w + u0 + 0.5 * visit * u1 + rnorm(n, sd = 0.2)
  long <- data.frame(id = paste0("subj", idv), num = visit, a = at, w, y) |>
    transform(num = factor(num), id = factor(id), a = factor(a))
  dat <- subset(long, num != 0) |>
    transform(y0 = rep(subset(long, num == 0)$y, each = ntimes)) |>
    droplevels()
  rt <- rbinom(nrow(dat), 1, plogis(1 + (as.numeric(dat$a) - 1) + dat$y0))
  dat$y[rt == 0] <- NA
  return(dat)
}
set.seed(2)
d <- simdata()

ctrl <- mmrm::mmrm_control(
  optimizer = "nlminb",
  optimizer_control = list(eval.max = 2000, iter.max = 2000, abs.tol = 1e-13)
)
## reference based imputation model: fitted on the control arm only, and
## without a treatment term
mk <- function(formula = y ~ -1 + num + us(num | id)) {
  learner_mmrm(formula, control = ctrl)
}

test_moi_mmrm_direct_reference <- function() {
  ## moi() must reproduce the explicit one-step imputation pipeline: impute the
  ## missing outcomes at the target visit with the mmrm model, apply
  ## cate(cate.model = ~ 1) to the imputed outcome, and add the influence
  ## function correction for the imputation parameter.
  l <- mk()
  l$estimate(data = d[d$a == "0", ])
  e <- l$fit
  out <- subset(d, num == 3)
  delta <- !is.na(out$y)

  imp <- out
  imp$y[!delta] <- predict(e, newdata = d)[!delta]
  ec <- estimate(cate(response.model = learner_glm(y ~ a * (w + y0)),
                      treatment.model = a ~ 1,
                      cate.model = ~ 1,
                      data = imp,
                      id = as.character(imp$id)))[c(1, 2)]
  fun <- function(level) {
    ex <- lava::expectation(f = predict, object = e, data = d,
                            subset = (out$a == level) & !delta,
                            id = as.character(out$id), details = TRUE)
    ic <- attr(ex, "ic.theta") / mean(d$a == level)
    estimate(coef = 0, IC = ic[, 1], id = rownames(ic),
             labels = paste0("a", level))
  }
  ref <- ec + merge(fun("1"), fun("0"))

  res <- moi(response.model = y ~ a * (w + y0),
             treatment.model = a ~ 1,
             imputation.model = mk(),
             imputation.subset = "a == 0",
             data = d,
             visit = "3")
  got <- res$estimate[1:2]

  expect_equal(coef(ref), coef(got), check.attributes = FALSE)
  expect_equal(IC(ref), IC(got), check.attributes = FALSE)
  ## the correction increases the standard errors relative to cate() alone
  expect_true(all(sqrt(diag(vcov(got))) > sqrt(diag(vcov(ec)))))
}
test_moi_mmrm_direct_reference()

test_moi_mmrm_visit_is_a_label <- function() {
  ## `visit` is a level of the visit variable and not its position. The
  ## `time` argument of predict.estimate.mmrm indexes levels(visit), so the two
  ## only agree when the levels happen to be sorted
  args <- list(response.model = y ~ a * (w + y0),
               treatment.model = a ~ 1,
               imputation.subset = "a == 0")
  ref <- do.call(moi, c(args, list(imputation.model = mk(), data = d,
                                   visit = "3")))

  ## same data, visit levels in reverse order. Here visit '3' is the *first*
  ## level, so the estimate (and in particular the influence function of the
  ## imputation parameter) must not depend on the position of the level
  d2 <- d
  d2$num <- factor(as.character(d2$num), levels = c("3", "2", "1"))
  got <- do.call(moi, c(args, list(imputation.model = mk(), data = d2,
                                   visit = "3")))
  expect_equal(coef(ref$estimate), coef(got$estimate))
  expect_equal(IC(ref$estimate), IC(got$estimate))
  expect_equal(vcov(ref$estimate), vcov(got$estimate))

  ## the first level is a different target
  other <- do.call(moi, c(args, list(imputation.model = mk(), data = d2,
                                     visit = "1")))
  expect_false(isTRUE(all.equal(coef(ref$estimate), coef(other$estimate))))
}
test_moi_mmrm_visit_is_a_label()

test_moi_mmrm_correction_visit <- function() {
  ## The influence function correction for the imputation parameter must be
  ## evaluated at the target visit. predict.estimate.mmrm defaults to the last
  ## visit, so the visit has to travel with the prediction function that is
  ## passed to lava::expectation (and not only with the point predictions).
  reference <- function(visit, time) {
    l <- mk()
    l$estimate(data = d[d$a == "0", ])
    e <- l$fit
    out <- subset(d, num == visit)
    delta <- !is.na(out$y)
    pred <- l$predict(newdata = d, time = time)
    pred <- pred[match(as.character(out$id), names(pred))]
    imp <- out
    imp$y[!delta] <- pred[!delta]
    ec <- estimate(cate(response.model = learner_glm(y ~ a * (w + y0)),
                        treatment.model = a ~ 1,
                        cate.model = ~ 1,
                        data = imp,
                        id = as.character(imp$id)))[c(1, 2)]
    fun <- function(level) {
      ex <- lava::expectation(f = predict, object = e, data = d,
                              subset = (out$a == level) & !delta,
                              id = as.character(out$id), details = TRUE,
                              time = time)
      ic <- attr(ex, "ic.theta") / mean(d$a == level)
      estimate(coef = 0, IC = ic[, 1], id = rownames(ic),
               labels = paste0("a", level))
    }
    ec + merge(fun("1"), fun("0"))
  }

  for (visit in 1:3) {
    res <- moi(response.model = y ~ a * (w + y0),
               treatment.model = a ~ 1,
               imputation.model = mk(),
               imputation.subset = "a == 0",
               data = d,
               visit = as.character(visit))
    got <- res$estimate[1:2]
    expect_equal(IC(got), IC(reference(visit, visit)),
                 check.attributes = FALSE, info = paste("visit", visit))
    if (visit != 3) {
      ## would be the result of falling back to the last visit
      expect_false(isTRUE(all.equal(IC(got), IC(reference(visit, 3)),
                                    check.attributes = FALSE)))
    }
  }
}
test_moi_mmrm_correction_visit()

test_moi_mmrm_row_order <- function() {
  ## predictions of the imputation model are aligned by subject id and not by
  ## position: the row order of `data` must not change the estimates
  args <- list(response.model = y ~ a * (w + y0),
               treatment.model = a ~ 1,
               imputation.subset = "a == 0",
               visit = "3")
  ref <- do.call(moi, c(args, list(imputation.model = mk(), data = d)))
  set.seed(5)
  dshuffled <- d[sample(nrow(d)), ]
  got <- do.call(moi, c(args, list(imputation.model = mk(),
                                   data = dshuffled)))
  expect_equal(coef(ref$estimate), coef(got$estimate))
}
test_moi_mmrm_row_order()

test_moi_mmrm_subset_is_not_weighted <- function() {
  ## `imputation.subset` subsets the rows of the long format data (mmrm weights
  ## are precision weights, so a zero weight is not an excluded observation)
  setup <- targeted:::.moi_mmrm_setup(data = d, id = NULL,
                                      imputation.model = mk(), visit = "3")
  imp <- targeted:::.moi_imputation(
    data = setup$data, id = setup$id,
    imputation.model = mk(), imputation.subset = "a == 0",
    imputation.data = setup$imputation.data, visit = setup$visit
  )
  ref <- mk()
  ref$estimate(data = d[d$a == "0", ])
  expect_equal(coef(imp$model$fit), coef(ref$fit))

  ## the influence function of the imputation parameter has one row per subject
  ## the model was fitted on, and keeps the 'estimate.mmrm' class (which
  ## carries the predict method used by lava::expectation)
  expect_true(inherits(imp$object, "estimate.mmrm"))
  expect_equal(nrow(IC(imp$object)), nrow(IC(ref$fit)))
  ## mmrm drops subjects without any observed outcome, so this is fewer than
  ## the number of subjects of the control arm. Predictions are still made for
  ## every subject, and merging the estimates by id rescales the influence
  ## function to the full sample
  dctrl <- subset(d, a == "0")
  observed <- tapply(!is.na(dctrl$y), as.character(dctrl$id), any)
  expect_equal(nrow(IC(imp$object)), sum(observed))
  expect_true(nrow(IC(imp$object)) < length(observed))

  ## predictions are one per subject of the outcome frame, aligned to `id`
  expect_equal(length(imp$pred), nrow(setup$data))
  expect_equal(names(imp$pred), setup$id)
  ## `data` passed on to lava::expectation is the long format data
  expect_equal(nrow(imp$data), nrow(d))
}
test_moi_mmrm_subset_is_not_weighted()

test_moi_mmrm_id <- function() {
  args <- list(response.model = y ~ a * (w + y0),
               treatment.model = a ~ 1,
               imputation.subset = "a == 0",
               data = d, visit = "3")
  ## ids default to the subject variable of the imputation model
  ref <- do.call(moi, c(args, list(imputation.model = mk())))
  got <- do.call(moi, c(args, list(imputation.model = mk(),
                                   id = as.character(d$id))))
  expect_equal(coef(ref$estimate), coef(got$estimate))
  expect_equal(IC(ref$estimate), IC(got$estimate))

  ## ids that are not identical to the subject variable are rejected
  expect_error(
    do.call(moi, c(args, list(imputation.model = mk(),
                              id = seq_len(nrow(d))))),
    pattern = "must be identical to the subject variable"
  )
}
test_moi_mmrm_id()

test_moi_mmrm_input_checks <- function() {
  args <- list(response.model = y ~ a * (w + y0),
               treatment.model = a ~ 1,
               imputation.subset = "a == 0")

  ## default visit is the last one, and is reported
  expect_message(
    do.call(moi, c(args, list(imputation.model = mk(), data = d))),
    pattern = "using the last visit"
  )

  ## unknown visit
  expect_error(
    do.call(moi, c(args, list(imputation.model = mk(), data = d,
                              visit = "17"))),
    pattern = "must be a single level"
  )

  ## `visit` is only used with an mmrm imputation model
  expect_error(
    moi(response.model = y ~ a * (w + y0), treatment.model = a ~ 1,
        imputation.model = y ~ a + w, imputation.subset = "!is.na(y)",
        data = subset(d, num == 3), visit = "3"),
    pattern = "only used with a 'learner_mmrm'"
  )

  ## mmrm imputation models require type = "direct"
  expect_error(
    do.call(moi, c(args, list(imputation.model = mk(), data = d,
                              type = "indirect", missing.model = ~ a + w))),
    pattern = "only supported with"
  )

  ## several rows per subject at the target visit
  ddup <- rbind(d, subset(d, num == 3))
  expect_error(
    do.call(moi, c(args, list(imputation.model = mk(), data = ddup,
                              visit = "3"))),
    pattern = "single row per subject"
  )

  ## the visit variable must be a factor
  dnum <- transform(d, num = as.numeric(as.character(num)))
  expect_error(
    do.call(moi, c(args, list(imputation.model = mk(), data = dnum,
                              visit = "3"))),
    pattern = "must be a factor"
  )

  ## the target visit must be present in the fitted imputation model. Here the
  ## subset removes the last visit, which mmrm then drops
  expect_error(
    moi(response.model = y ~ a * (w + y0),
        treatment.model = a ~ 1,
        imputation.model = mk(),
        data = d,
        imputation.subset = "a == 0 & num != 3",
        visit = "3"),
    pattern = "not present in the fitted imputation model"
  )
}
test_moi_mmrm_input_checks()

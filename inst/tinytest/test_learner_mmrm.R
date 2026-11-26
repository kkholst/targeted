library("tinytest")
if (!requireNamespace("mmrm", quietly = TRUE)) {
  exit_file("mmrm not available")
}

simdata <- function(n = 1e3, ntimes = 3) {
  K <- ntimes+1
  visit <- rep(seq(0, ntimes), length.out=n*K)
  id <- rep(1:n, each=K)
  u0 <- rep(rnorm(n), each=K) # random intercept
  u1 <- rep(rnorm(n), each=K) # random slope
  a <- rbinom(n, 1, 0.5) # binary treatment
  at <- unlist(sapply(a, \(x) c(0, rep(x, ntimes)), simplify=FALSE)) # a0=0
  w <- rep(rnorm(n), each=K) # baseline covariate
  y <- 5 * at + w + u0 + 0.5 * visit * u1 + rnorm(n, sd=0.2)
  long <- data.frame(id = paste0("subj", id), num = visit, a = at, w, y) |>
    transform(num = factor(num), id = factor(id), a = factor(a))
  dat <- subset(long, num!=0) |>
    transform(y0 = rep(subset(long, num==0)$y, each=ntimes)) |>
    droplevels()
  y0 <- subset(dat, num==1L)$y0
  ## y1 <- subset(dat, num==ntimes-1)$y
  rt <- rbinom(nrow(dat), 1, plogis(1 + (as.numeric(dat$a) - 1) + dat$y0))
  ## rt <- unlist(sapply(r, \(x) c(rep(1, ntimes-1), x), simplify=FALSE)) # a0=0
  dat$r <- rt
  dat$y[rt==0] <- NA

  return(dat)
}
set.seed(42)
d <- simdata()

test_mmrm_fit <- function() {

  set.seed(1)
  ref <- mmrm::mmrm(
    formula = y ~ -1 + num + a : num + us(num | id),
    data = d,
    reml = FALSE,
    optimizer = "nlminb",
    optimizer_control = list(
      eval.max = 2000,
      iter.max = 2000,
      abs.tol = 1e-13
    )
  )
  pred_id <- unique(d$id)[1:500]
  newdata <- d[d$id %in% pred_id, ]
  ref_pred <- newdata$y
  ref_pred[is.na(ref_pred)] <- predict(object = ref,
                                       newdata = newdata,
                                       conditional = TRUE)[is.na(ref_pred)]

  set.seed(1)
  l <- learner_mmrm(formula = y ~ -1 + num + a : num + us(num | id),
                    control = list(optimizer = "nlminb",
                                   optimizer_control = list(eval.max = 2000,
                                                            iter.max = 2000,
                                                            abs.tol = 1e-13)))
  l$estimate(data = d)

  ## same coefficients:
  expect_equal(
    ref$beta_est,
    l$fit$fit$beta_est
  )
  expect_equal(
    ref$theta_est,
    l$fit$fit$theta_est
  )

  ## default predictions
  pred <- predict(object = l, newdata = newdata)

  expect_equal(
    ref_pred[newdata$num == 3],
    pred,
    check.attributes = FALSE
  )

  ## predictions at time 2 provided to the predict method
  pred <- predict(object = l, newdata = newdata, time = 2)
  expect_equal(
    ref_pred[newdata$num == 2],
    pred,
    check.attributes = FALSE
  )

  ## predictions at time 2 provided to the learner constructor
  set.seed(1)
  l2 <- learner_mmrm(formula = y ~ -1 + num + a : num + us(num | id),
                     control = list(optimizer = "nlminb",
                                    optimizer_control = list(eval.max = 2000,
                                                             iter.max = 2000,
                                                             abs.tol = 1e-13)),
                     time = 2)

  l2$estimate(data = d)
  expect_equal(
    pred,
    predict(object = l2, newdata = newdata)
  )

  ## `time` of the predict method precedes `time` of the constructor
  expect_equal(
    predict(object = l, newdata = newdata), # default to time 3
    predict(object = l2, newdata = newdata, time = 3)
  )

  ## optional parameter vector is forwarded to the prediction method
  p0 <- coef(l$fit)
  expect_equal(
    predict(object = l, newdata = newdata),
    predict(object = l, newdata = newdata, p = p0)
  )
  expect_false(
    all(predict(object = l, newdata = newdata) ==
          predict(object = l, newdata = newdata, p = p0 * 1.1))
  )
}
test_mmrm_fit()

test_mmrm_expectation <- function() {

  set.seed(1)
  l <- learner_mmrm(formula = y ~ -1 + num + a : num + us(num | id),
                    control = list(optimizer = "nlminb",
                                   optimizer_control = list(eval.max = 2000,
                                                            iter.max = 2000,
                                                            abs.tol = 1e-13)))
  l$estimate(data = d)

  f <- stats::predict

  expect_true(FALSE) # should expectation work on the learner_mmrm object directly?"
  ex <- lava::expectation(f = f, object = l$fit, data = d)

  expect_true(inherits(ex, "estimate"))
  expect_equal(
    as.numeric(coef(ex)),
    mean(l$predict(newdata = d))
  )

}
test_mmrm_expectation()

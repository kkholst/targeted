library("tinytest")
library("targeted")
library("lava")
library("mmrm")
library("future.apply")

## Simulation study for the direct one-step imputation estimator with a
## reference based MMRM imputation model, i.e. moi(type = "direct") with a
## learner_mmrm imputation model fitted on the control arm only. Checks bias,
## SE/SD and coverage of E[tilde Y(a)] at the last visit.

## Longitudinal data in long format. The outcome of a visit is missing with a
## probability depending on the treatment and the baseline outcome. The
## treatment effect is `beta` from the first post-baseline visit on.
simdata <- function(n = 1e3, ntimes = 3, beta = 5) {
  K <- ntimes + 1
  visit <- rep(seq(0, ntimes), length.out = n * K)
  idv <- rep(1:n, each = K)
  u0 <- rep(rnorm(n), each = K) # random intercept
  u1 <- rep(rnorm(n), each = K) # random slope
  a <- rbinom(n, 1, 0.5)
  at <- unlist(sapply(a, \(x) c(0, rep(x, ntimes)), simplify = FALSE))
  w <- rep(rnorm(n), each = K)
  y <- beta * at + w + u0 + 0.5 * visit * u1 + rnorm(n, sd = 0.2)
  long <- data.frame(id = paste0("subj", idv), num = visit, a = at, w, y) |>
    transform(num = factor(num), id = factor(id), a = factor(a))
  dat <- subset(long, num != 0) |>
    transform(y0 = rep(subset(long, num == 0)$y, each = ntimes)) |>
    droplevels()
  rt <- rbinom(nrow(dat), 1, plogis(1 + (as.numeric(dat$a) - 1) + dat$y0))
  dat$y[rt == 0] <- NA
  return(dat)
}

test_moi_mmrm_direct_reference <- function() {
  ntimes <- 3
  beta <- 5
  visit <- as.character(ntimes)
  ctrl <- mmrm::mmrm_control(
    optimizer = "nlminb",
    optimizer_control = list(eval.max = 2000, iter.max = 2000,
                             abs.tol = 1e-13)
  )
  imputation.model <- function() {
    ## reference based: no treatment term, fitted on the control arm only, so
    ## a missing outcome is imputed under the control regime
    learner_mmrm(y ~ -1 + num + us(num | id), control = ctrl)
  }

  ## The target E[tilde Y(a)] is defined by the imputation model and has no
  ## simple closed form (missingness depends on the baseline outcome, and the
  ## imputation is the conditional mean given the observed visits). It is
  ## approximated by the plug-in estimator at a large sample size.
  plugin <- function(n) {
    d <- simdata(n = n, ntimes = ntimes, beta = beta)
    lr <- imputation.model()
    lr$estimate(data = d[d$a == "0", ])
    last <- subset(d, num == ntimes)
    pred <- lr$predict(newdata = d, time = ntimes)
    pred <- pred[match(as.character(last$id), names(pred))]
    c(mean(pred[last$a == "1"]), mean(pred[last$a == "0"]))
  }

  onerun <- function(n) {
    d <- simdata(n = n, ntimes = ntimes, beta = beta)
    est <- tryCatch(
      moi(response.model = learner_glm(y ~ a * (w + y0)),
          treatment.model = a ~ 1,
          imputation.model = imputation.model(),
          imputation.subset = "a == 0",
          data = d,
          visit = visit,
          type = "direct"),
      error = function(e) NULL
    )
    if (is.null(est)) return(NULL)
    ## discard replications where mmrm did not converge
    if (est$imputation.model$fit$fit$opt_details$convergence != 0) {
      return(NULL)
    }
    estimate(est$estimate)[c(1, 2)]
  }

  library(progressr)
  handlers(global = TRUE)
  plan(tweak("multicore", workers = 6))
  set.seed(1)
  targets0 <- rowMeans(future_replicate(24, plugin(1e4), future.seed = TRUE))
  res <- sim(onerun, R = 1e3, seed = 1, args = list(n = 1e3))
  plan("sequential")

  sumres <- summary(res, estimate = 1:2, se = 3:4, true = targets0)

  ## The estimator has an O(1/n) finite sample bias: at n = 1e3 the bias is
  ## about 0.02 (a quarter of the standard deviation) and drops to about 0.006
  ## at n = 4e3, where the coverage is 0.95. The bias tolerance below is
  ## therefore larger than for the glm imputation models of test_moi.R.
  lapply(sumres["Bias", ],
         function(x) expect_equivalent(x, 0, tolerance = 0.04))
  lapply(sumres["SE/SD", ],
         function(x) expect_equivalent(x, 1, tolerance = 0.05))
  lapply(sumres["Coverage", ],
         function(x) expect_equivalent(x, 0.95, tolerance = 0.03))
}

test_moi_mmrm_direct_reference()

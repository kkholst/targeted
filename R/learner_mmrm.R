learner_mmrm <- function(formula,
                         covariance = NULL,
                         contrast = NULL,
                         reml = FALSE,
                         control = mmrm_control(),
                         time = NULL,
                         info = "mmrm",
                         learner.args = NULL) {
  if (!requireNamespace("mmrm", quietly = TRUE)) {
      stop("mmrm library required")
  }
  args <- c(learner.args, list(formula = formula,
                               info = info))
  args$estimate.args <- c(list(covariance = covariance,
                               contrast = contrast,
                               reml = reml),
                          control)
  args$predict.args <- list(time = time)


  args$estimate <- function(formula, data, ...) {
    dots <- list(...)
    args <- c(list(formula = formula, data = data), dots)
    model <- do.call(mmrm::mmrm, args)
    model$call <- bquote(
      mmrm::mmrm(.(formula), data = data, ..(symbolize_dots(dots))),
        splice = TRUE
      )
    est <- lava::estimate(model, sigma = TRUE)
    return(est)
  }
  args$predict <- function(object, newdata, p = coef(object), ...) {
    ## time is included in dots, default NULL
    browser()
    dots <- list(...)
    args <- c(list(object, newdata = newdata), dots)
    do.call(stats::predict, args)
  }
  mod <- do.call(learner$new, args)
  class(mod) <- c("learner_mmrm", class(mod))
  return(mod)
}

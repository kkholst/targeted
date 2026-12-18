#' @description Constructs a [learner] class object for fitting mixed models for
#'   repeated measures (MMRM) with [mmrm::mmrm]. The fitted model is returned as
#'   a [lava::estimate] object (with `sigma = TRUE`), such that both the mean
#'   parameters and the (transformed) covariance parameters are available with
#'   their influence functions. Predictions are conditional means at a single
#'   visit, where observed responses are returned as-is and missing responses
#'   are imputed from the response pattern of the remaining visits (see
#'   `predict.estimate.mmrm` of the lava package).
#' @inherit learner_glm title return
#' @inheritParams learner_glm formula info learner.args
#' @inheritParams mmrm::mmrm
#' @details The visit to predict at is not part of the model specification. It
#'   is given to the prediction method as `time` (the position of the visit in
#'   `levels()` of the visit variable), and defaults to the last visit, see
#'   `predict.estimate.mmrm` of the lava package.
#' @export
#' @examples
#' lr <- learner_mmrm(FEV1 ~ ARMCD * AVISIT + us(AVISIT | USUBJID))
#' lr$estimate(mmrm::fev_data)
#' lr$fit
#' head(lr$predict(mmrm::fev_data))
#'
#' # predictions at the second visit
#' head(lr$predict(mmrm::fev_data, time = 2))
learner_mmrm <- function(formula,
                         covariance = NULL,
                         contrasts = NULL,
                         reml = FALSE,
                         control = mmrm::mmrm_control(),
                         info = "mmrm::mmrm",
                         learner.args = NULL) {
  if (!requireNamespace("mmrm", quietly = TRUE)) {
    stop("mmrm library required")
  }
  args <- c(learner.args, list(formula = formula,
                               info = info))
  args$estimate.args <- c(list(covariance = covariance,
                               contrasts = contrasts,
                               reml = reml),
                          control)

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
  args$predict <- function(object, newdata = NULL, p = coef(object), ...) {
    ## `p` must remain an explicit formal and be forwarded explicitly (not be
    ## absorbed by the ellipsis): lava::expectation() requires `p` among the
    ## arguments of the prediction function (lava:::checkarg) when the fit is
    ## used as an imputation model. `time` (the visit to predict at) and `data`
    ## (alias of `newdata`, resolved by lava::resolve_newdata) are forwarded
    ## via `...`.
    args <- c(list(object, newdata = newdata, p = p), list(...))
    do.call(stats::predict, args)
  }
  mod <- do.call(learner$new, args)
  class(mod) <- c("learner_mmrm", class(mod))
  return(mod)
}

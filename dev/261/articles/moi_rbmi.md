# One-step imputation with `moi()` compared to `rbmi`

## Introduction

In longitudinal clinical trials, outcomes after an intercurrent event
(ICE), such as discontinuation of study treatment, are often handled by
*reference-based* imputation. Under **copy reference (CR)** the missing
outcomes of a subject are imputed from the distribution of the reference
(control) arm, conditionally on the subject’s own observed outcomes.

The [`moi()`](../reference/moi.md) function of `targeted` estimates the
treatment effect with a *one-step imputation* estimator: the imputed
outcome \tilde Y = \Delta Y + (1 - \Delta)\\ U(X, A, Z; \hat\theta),
where U is the conditional mean of the missing outcome under the
imputation model, is analysed with a one-step (AIPW) estimator, and the
uncertainty of the imputation parameter \hat\theta enters through an
additional influence function term. Standard errors are therefore
obtained from a single model fit. The imputation model is a mixed model
for repeated measures (MMRM) fitted with the
[`mmrm`](https://CRAN.R-project.org/package=mmrm) package via
[`learner_mmrm()`](../reference/learner_mmrm.md). Copy reference is
obtained by fitting the imputation model on the reference arm only
(`imputation.subset`), without a treatment term.

The [`rbmi`](https://CRAN.R-project.org/package=rbmi) package implements
reference-based imputation. With conditional mean imputation, `rbmi`
replaces each missing outcome by the same conditional mean, analyses the
completed data with an ANCOVA at each visit and obtains standard errors
with the jackknife.

This vignette applies [`moi()`](../reference/moi.md) to the
antidepressant trial of the `rbmi` documentation, and compares it with
an `rbmi` analysis with the same copy reference imputation model.

## Data

We use the `antidepressant_data` of `rbmi`: the change from baseline in
the HAMD-17 score (`CHANGE`) at visits 4 to 7 for 172 patients
randomised to `DRUG` or `PLACEBO`, adjusted for the baseline score
`BASVAL`. Patients who discontinue have no rows after the
discontinuation, so the data are first expanded to all patient and visit
combinations with
[`lava::complete_visits()`](https://kkholst.github.io/lava/reference/complete_visits.html).

One patient (3618) has an intermittent missing value at visit 5 that is
not related to an ICE, which `rbmi` would impute under missing at
random. To ease the comparison of the imputation methods, this patient
is removed, such that all missing outcomes occur after discontinuation
(monotone missingness).

``` r

library("rbmi")
library("mmrm")
library("lava")

data("antidepressant_data", package = "rbmi")
dat <- complete_visits(data = antidepressant_data,
                       id = "PATIENT",
                       time = "VISIT",
                       response = "CHANGE")
dat <- as.data.frame(dat)
dat <- droplevels(dat[dat$PATIENT != "3618", ])
dat <- dat[order(dat$PATIENT, dat$VISIT), ]

dim(dat)
```

    [1] 684  11

``` r

## number of missing outcomes per visit and treatment arm
with(dat, table(VISIT, THERAPY, missing = is.na(CHANGE)))[, , "TRUE"]
```

         THERAPY
    VISIT DRUG PLACEBO
        4    0       0
        5    6       7
        6   11      12
        7   20      23

## `moi()`

For [`moi()`](../reference/moi.md) the data stay in long format. The
imputation model is an MMRM without treatment term, fitted on the
placebo arm only (copy reference). The subject and visit variables are
taken from the covariance structure `us(VISIT | PATIENT)` of the model
formula, and `visit = "7"` defines the target. The response model is a
linear model with treatment and the baseline score, and the treatment
model is an intercept only model for the (factor) treatment `THERAPY`.

The influence function of the imputation parameter is based on the score
of the likelihood, so the MMRM is fitted with maximum likelihood
(`reml = FALSE`, the default of
[`learner_mmrm()`](../reference/learner_mmrm.md)). The optimizer
tolerance is tightened to make sure that the maximum of the likelihood
is reached.

``` r

control <- mmrm_control(
  optimizer = "nlminb",
  optimizer_control = list(eval.max = 2000, iter.max = 2000, abs.tol = 1e-13)
)

time_moi <- system.time(
  fit_moi <- moi(
    response.model = CHANGE ~ THERAPY + BASVAL,
    treatment.model = THERAPY ~ 1,
    imputation.model = learner_mmrm(CHANGE ~ BASVAL * VISIT +
                                      us(VISIT | PATIENT),
                                    control = control),
    imputation.subset = "THERAPY == 'PLACEBO'",
    data = dat,
    visit = "7"
  )
)
fit_moi$estimate
```

                              Estimate Std.Err    2.5%  97.5%   P-value
    E[ỹ(PLACEBO)]               -4.821  0.7344 -6.2603 -3.381 5.227e-11
    E[ỹ(DRUG)]                  -7.300  0.7659 -8.8008 -5.798 1.567e-21
    [E[ỹ(PLACEBO)]] - [E[....    2.479  0.9728  0.5721  4.385 1.083e-02

The first two rows are the means in the `PLACEBO` and `DRUG` arm at
visit 7, and the last row is their difference `PLACEBO` minus `DRUG`.

The standard errors above are based on the empirical variance of the
influence function, which tends to be too small in small samples. `lava`
provides small sample adjustments through the `type` argument of
[`summary()`](https://rdrr.io/r/base/summary.html) (see
[`?lava::summary.estimate`](https://kkholst.github.io/lava/reference/summary.estimate.html)).
Here we use the HC3-type adjustment, which inflates the influence
function of each patient according to its leverage and approximates the
jackknife:

``` r

summary(fit_moi$estimate, type = "hc3")$coefmat
```

                                    Estimate   Std.Err       2.5%     97.5%
    E[ỹ(PLACEBO)]                  -4.820868 0.7504232 -6.2916706 -3.350066
    E[ỹ(DRUG)]                     -7.299611 0.7824176 -8.8331207 -5.766100
    [E[ỹ(PLACEBO)]] - [E[ỹ(DRUG)]]  2.478742 0.9937034  0.5311194  4.426365
                                        P-value
    E[ỹ(PLACEBO)]                  1.325653e-10
    E[ỹ(DRUG)]                     1.063127e-20
    [E[ỹ(PLACEBO)]] - [E[ỹ(DRUG)]] 1.261529e-02

## `rbmi`

`rbmi` needs a data set describing the ICEs: the first visit with a
missing outcome and the imputation strategy. As the missingness is
monotone, the ICE is the first visit with a missing outcome for every
patient with missing data.

``` r

dat_ice <- do.call(rbind, lapply(split(dat, dat$PATIENT), function(x) {
  first <- which(is.na(x$CHANGE))
  if (length(first) > 0) x[first[1], c("PATIENT", "VISIT")]
}))
dat_ice$strategy <- "CR"
nrow(dat_ice)
```

    [1] 43

`rbmi` fits a single MMRM to both arms. To obtain the copy reference
imputation model of [`moi()`](../reference/moi.md), all mean parameters
depend on the arm (`BASVAL * VISIT * THERAPY`), the covariance matrices
are arm specific (`same_cov = FALSE`) and the model is estimated with ML
(`REML = FALSE`). The placebo part of this model is then the imputation
model of [`moi()`](../reference/moi.md). The completed data are analysed
with an ANCOVA with `BASVAL` at each visit, and standard errors are
obtained with the jackknife.

``` r

vars <- set_vars(outcome = "CHANGE",
                 visit = "VISIT",
                 subjid = "PATIENT",
                 group = "THERAPY",
                 covariates = "BASVAL*VISIT*THERAPY")
method <- method_condmean(covariance = "us",
                          same_cov = FALSE,
                          REML = FALSE,
                          type = "jackknife")

set.seed(987)
time_rbmi <- system.time({
  draw_obj <- draws(data = dat, data_ice = dat_ice, vars = vars,
                    method = method, quiet = TRUE)
  impute_obj <- impute(draw_obj,
                       references = c("DRUG" = "PLACEBO",
                                      "PLACEBO" = "PLACEBO"))
  ana_obj <- analyse(impute_obj, ancova,
                     vars = set_vars(subjid = "PATIENT",
                                     outcome = "CHANGE",
                                     visit = "VISIT",
                                     group = "THERAPY",
                                     covariates = "BASVAL"))
  pool_obj <- as.data.frame(pool(ana_obj))
})
pool_obj[grepl("_7$", pool_obj$parameter), 1:5]
```

       parameter       est        se        lci       uci
    10     trt_7  2.478729 0.9923508  0.5337573  4.423701
    11 lsm_ref_7 -7.299621 0.7696581 -8.8081229 -5.791119
    12 lsm_alt_7 -4.820892 0.7624589 -6.3152837 -3.326500

The ANCOVA uses the first level of `THERAPY` as reference, so
`lsm_ref_7` and `lsm_alt_7` are the means in the `DRUG` and `PLACEBO`
arm at visit 7, and `trt_7` is the difference `PLACEBO` minus `DRUG`.

## Imputations

The imputed values at visit 7 of `rbmi` can be compared directly with
the imputation function of [`moi()`](../reference/moi.md):

``` r

## completed data of the first imputation (the full data set), with the
## original patient ids
imputed <- extract_imputed_dfs(impute_obj, index = 1, idmap = TRUE)[[1]]
imputed$PATIENT <- attr(imputed, "idmap")[as.character(imputed$PATIENT)]
imputed <- imputed[imputed$VISIT == "7", ]

## predict.estimate.mmrm uses the position of the visit in levels(VISIT)
U <- fit_moi$imputation.model$predict(newdata = dat,
                                      time = match("7", levels(dat$VISIT)))
visit7 <- dat[dat$VISIT == "7", ]
missing7 <- as.character(visit7$PATIENT[is.na(visit7$CHANGE)])

diff_imp <- setNames(imputed$CHANGE, imputed$PATIENT)[missing7] - U[missing7]
summary(diff_imp)
```

          Min.    1st Qu.     Median       Mean    3rd Qu.       Max.
    -7.766e-04 -2.903e-04 -8.695e-05 -6.808e-05  2.971e-06  1.238e-03 

The imputations agree up to 0.0012. The remaining difference is due to
the optimizer tolerance: `rbmi` fits the MMRM with the default settings
of
[`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html),
which cannot be changed, while [`moi()`](../reference/moi.md) used the
tightened tolerance. Refitting the joint model of `rbmi` with `mmrm`
shows that the default fit reproduces `rbmi`, and that the tightened fit
attains a (slightly) higher likelihood, at which the placebo covariance
matrix equals that of [`moi()`](../reference/moi.md):

``` r

formula_joint <- CHANGE ~ BASVAL * VISIT * THERAPY +
  us(VISIT | THERAPY / PATIENT)
joint_default <- mmrm(formula_joint, data = dat, reml = FALSE)
joint_tight <- mmrm(formula_joint, data = dat, reml = FALSE,
                    control = control)

sigma_rbmi <- draw_obj$samples[[1]]$sigma$PLACEBO
sigma_moi <- VarCorr(fit_moi$imputation.model$fit$fit)

c(
  "rbmi vs mmrm (default)" =
    max(abs(sigma_rbmi - VarCorr(joint_default)$PLACEBO)),
  "rbmi vs mmrm (tight)" =
    max(abs(sigma_rbmi - VarCorr(joint_tight)$PLACEBO)),
  "moi vs mmrm (tight)" =
    max(abs(sigma_moi - VarCorr(joint_tight)$PLACEBO))
)
```

    rbmi vs mmrm (default)   rbmi vs mmrm (tight)    moi vs mmrm (tight)
              4.760636e-13           5.050447e-03           9.311307e-10 

``` r

## gain in log-likelihood of the tightened fit over the default fit
as.numeric(logLik(joint_tight) - logLik(joint_default))
```

    [1] 4.228633e-06

## Comparison

``` r

parameters <- c("E[Y(PLACEBO)]", "E[Y(DRUG)]", "PLACEBO - DRUG")
p <- pool_obj[match(c("lsm_alt_7", "lsm_ref_7", "trt_7"),
                    pool_obj$parameter), ]
est_moi <- fit_moi$estimate
comparison <- data.frame(
  parameter = parameters,
  moi = coef(est_moi),
  rbmi = p$est,
  se.moi = sqrt(diag(vcov(est_moi))),
  se.moi.hc3 = summary(est_moi, type = "hc3")$coefmat[, "Std.Err"],
  se.rbmi = p$se
)
rownames(comparison) <- NULL
comparison[, -1] <- round(comparison[, -1], 3)
comparison
```

           parameter    moi   rbmi se.moi se.moi.hc3 se.rbmi
    1  E[Y(PLACEBO)] -4.821 -4.821  0.734      0.750   0.762
    2     E[Y(DRUG)] -7.300 -7.300  0.766      0.782   0.770
    3 PLACEBO - DRUG  2.479  2.479  0.973      0.994   0.992

``` r

c(moi = time_moi[["elapsed"]], rbmi = time_rbmi[["elapsed"]])
```

       moi   rbmi
     1.433 27.624 

The point estimates of [`moi()`](../reference/moi.md) and `rbmi`
coincide up to the optimizer tolerance. This is expected: both analyse
the same imputed outcomes with a linear model in treatment and `BASVAL`,
and for such a model the one-step estimator of
[`moi()`](../reference/moi.md) and the ANCOVA least squares means agree.
The differences between the two analyses are:

- **Standard errors.** `rbmi` uses the jackknife, which refits the MMRM
  once per patient, while [`moi()`](../reference/moi.md) uses the
  influence function of a single fit. The jackknife standard errors are
  slightly larger than the unadjusted standard errors of
  [`moi()`](../reference/moi.md); the HC3 adjustment brings them close
  to the jackknife, in particular for the treatment difference.
- **Estimation of the imputation model.** The influence function of
  [`moi()`](../reference/moi.md) is derived from the likelihood score,
  so [`moi()`](../reference/moi.md) requires ML. With REML the empirical
  mean of the influence function is not zero, which is flagged by
  `lava`.
- **Imputation strategy.** `rbmi` applies copy reference only after the
  ICE and imputes intermittent missing values under MAR, whereas
  [`moi()`](../reference/moi.md) imputes every missing outcome at the
  target visit with the reference model. With the monotone missingness
  of this data set the two strategies coincide.
- **Computation time.** With the jackknife `rbmi` fits the MMRM 172
  times, [`moi()`](../reference/moi.md) once. Most of the computation
  time of [`moi()`](../reference/moi.md) is not spent on fitting the
  MMRM, but on numerical derivatives of the conditional mean predictions
  with respect to the MMRM parameters, which are needed for the
  influence function of the imputation parameter. Once exact (analytic)
  derivatives are implemented, the computation time of
  [`moi()`](../reference/moi.md) will be considerably shorter.

## Limitations

- Only copy reference can be expressed by [`moi()`](../reference/moi.md)
  at present, as it amounts to fitting the imputation model on the
  reference arm. Jump to reference and the other `rbmi` strategies
  combine the reference model with the subject’s own arm before the ICE
  and require a different imputation function.
- [`learner_mmrm()`](../reference/learner_mmrm.md) imputation models are
  only supported with `type = "direct"`.

## Disclosure

Parts of this vignette (code and text) were drafted with the assistance
of an AI coding assistant (Claude, Anthropic) and were reviewed,
verified and edited by the author, who takes full responsibility for the
content.

## Session information

``` r

sessionInfo()
```

    R version 4.6.2 (2026-10-29)
    Platform: x86_64-pc-linux-gnu
    Running under: Ubuntu 26.04.1 LTS

    Matrix products: default
    BLAS:   /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3
    LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.32.so;  LAPACK version 3.12.0

    locale:
     [1] LC_CTYPE=C.UTF-8       LC_NUMERIC=C           LC_TIME=C.UTF-8
     [4] LC_COLLATE=C.UTF-8     LC_MONETARY=C.UTF-8    LC_MESSAGES=C.UTF-8
     [7] LC_PAPER=C.UTF-8       LC_NAME=C              LC_ADDRESS=C
    [10] LC_TELEPHONE=C         LC_MEASUREMENT=C.UTF-8 LC_IDENTIFICATION=C

    time zone: UTC
    tzcode source: system (glibc)

    attached base packages:
    [1] stats     graphics  grDevices utils     datasets  methods   base

    other attached packages:
    [1] future_1.83.0       lava_1.11.9000      mmrm_0.3.19
    [4] rbmi_1.7.1          targeted_0.9.0.9000

    loaded via a namespace (and not attached):
     [1] Matrix_1.7-6        future.apply_1.21.0 jsonlite_2.0.0
     [4] compiler_4.6.2      Rcpp_1.1.2          stringr_1.6.0
     [7] parallel_4.6.2      assertthat_0.2.1    globals_0.20.0
    [10] splines_4.6.2       yaml_2.3.12         fastmap_1.2.0
    [13] lattice_0.23-1      R6_2.6.1            generics_0.1.4
    [16] knitr_1.52          rbibutils_2.4.1     backports_1.5.1
    [19] checkmate_2.3.4     TMB_1.9.25          rlang_1.3.0
    [22] stringi_1.8.9       xfun_0.63           otel_0.3.0
    [25] cli_3.6.6           magrittr_2.0.5      Rdpack_2.6.6
    [28] digest_0.6.39       grid_4.6.2          lifecycle_1.0.5
    [31] nlme_3.1-171        glue_1.8.1          evaluate_1.0.5
    [34] numDeriv_2016.8-1.1 listenv_1.1.0       codetools_0.2-20
    [37] survival_3.8-12     parallelly_1.50.0   rmarkdown_2.32
    [40] tools_4.6.2         htmltools_0.5.9    

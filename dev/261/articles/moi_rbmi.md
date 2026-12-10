# One-step imputation with `moi()` compared to `rbmi`

## Introduction

In longitudinal clinical trials, missing outcomes are often handled by
**reference-based** imputation, accounting for relevant
post-randomization information such as intercurrent events and
intermediate outcomes.

Mixed models for repeated measures (MMRM) are a common choice of
imputation model for continuous outcomes. In this vignette, we show how
to use this model for **copy-reference** imputation ([Carpenter et al.,
2013](https://doi.org/10.1080/10543406.2013.834911)).

For illustrative purposes, assume that we observe baseline covariates X,
treatment A, and outcomes Y_1 and Y_2. Both Y_1 and Y_2 can be missing.
Let \Delta_1 and \Delta_2 denote the associated non-missingness
indicators. Using the notation introduced in the [Nordland et al.,
2026](https://arxiv.org/abs/2606.07174), we let Z = (\Delta_1, \Delta_1
Y_1), \Delta = \Delta_2 and Y = Y_2.

We are interested in the average treatment effect on the imputed outcome
\tilde Y, defined as \tilde Y(\theta^\ast) = \Delta Y + (1 - \Delta)\\
U(X, Z; \theta^\ast), where U is the reference-based imputation model
parametrized in \theta.

Specifically, we construct a copy-reference imputation model based on a
linear model for (Y_1, Y_2) given X in the reference arm \begin{align\*}
\begin{pmatrix} Y_1\\ Y_2 \end{pmatrix} \mid X, A = 0 \sim
\mathcal{N}\Big(\mu(X; \beta), \Sigma \Big), \end{align\*} where \mu(X;
\beta) = (\mu_1(X;\beta), \mu_2(X;\beta))^\top is a known function
parameterized by \beta, and \Sigma is the covariance matrix with entries
(\sigma_1^2, \sigma_2^2, \sigma\_{12}). Under a missing-at-random
assumption in the reference arm, the model can be fitted by maximum
likelihood.

The copy-reference imputation model is then given by the
conditional-mean predictions implied by the above linear model
\begin{align\*} U(X,Z; \theta) = \begin{cases} \mu_2(X; \beta) &
\text{if } \Delta_1 = 0, \\ \mu_2(X; \beta) + \sigma\_{12}\\
\sigma_1^{-2}\\Y_1 - \mu_1(X;\beta)\\ & \text{if } \Delta_1 = 1.
\end{cases} \end{align\*}

The [`moi()`](../reference/moi.md) function of `targeted` estimates the
imputed average treatment effect using a one-step (AIPW) estimator,
accounting for the uncertainty of the estimated imputation parameter
\hat\theta.

The mixed model for repeated measures is fitted using the
[`mmrm`](https://CRAN.R-project.org/package=mmrm) package via
[`learner_mmrm()`](../reference/learner_mmrm.md). Copy reference is
obtained by fitting the imputation model on the reference arm only
(`imputation.subset`).

The [`rbmi`](https://CRAN.R-project.org/package=rbmi) package implements
reference-based imputation. With conditional mean imputation, `rbmi`
replaces each missing outcome by its conditional mean under the same
imputation model, analyzes the completed data with an ANCOVA at each
visit and obtains standard errors with the jackknife.

This vignette applies [`moi()`](../reference/moi.md) to the
antidepressant trial of the `rbmi` documentation, and compares it with
an `rbmi` analysis using the same copy-reference imputation model.

## Data

We use the `antidepressant_data` of `rbmi`: the change from baseline in
the HAMD-17 score (`CHANGE`) at visits 4 to 7 for 172 patients
randomized to `DRUG` or `PLACEBO`, adjusted for the baseline score
`BASVAL`. Patients who discontinue have no rows after the
discontinuation, so the data are first expanded to all patient and visit
combinations with
[`lava::complete_visits()`](https://kkholst.github.io/lava/reference/complete_visits.html).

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
dat <- dat[order(dat$PATIENT, dat$VISIT), ]

dim(dat)
```

    [1] 688  11

``` r

## number of missing outcomes per visit and treatment arm
with(dat, table(VISIT, THERAPY, missing = is.na(CHANGE)))[, , "TRUE"]
```

         THERAPY
    VISIT DRUG PLACEBO
        4    0       0
        5    7       7
        6   11      12
        7   20      23

## `moi()`

The imputation model is an MMRM without treatment term, fitted on the
placebo arm only (copy-reference). The subject and visit variables are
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
    E[ỹ(PLACEBO)]               -4.815  0.7354 -6.2560 -3.373 5.857e-11
    E[ỹ(DRUG)]                  -7.195  0.7620 -8.6888 -5.702 3.626e-21
    [E[ỹ(PLACEBO)]] - [E[....    2.381  0.9699  0.4796  4.282 1.411e-02

The first two rows are the means in the `PLACEBO` and `DRUG` arm at
visit 7, and the last row is their difference `PLACEBO` minus `DRUG`.

## `rbmi`

`rbmi` needs a data set describing the imputation strategy for each
missing visit outcome. The intercurrent event (ICE) is the
discontinuation, i.e., the first missing visit of a patient whose
outcomes are missing at all later visits. One patient (3618) has an
intermittent missing value at visit 5 that is followed by observed
outcomes. This is not an ICE, so the patient is not included in the data
set, and `rbmi` imputes the missing value under missing at random (MAR).

``` r

dat_ice <- do.call(rbind, lapply(split(dat, dat$PATIENT), function(x) {
  missing <- which(is.na(x$CHANGE))
  ## discontinuation: all outcomes from the first missing visit are missing
  if (length(missing) > 0 && all(is.na(x$CHANGE[missing[1]:nrow(x)]))) {
    x[missing[1], c("PATIENT", "VISIT")]
  }
}))
dat_ice$strategy <- "CR" # copy-reference
nrow(dat_ice)
```

    [1] 43

`rbmi` fits a single MMRM to both arms. To obtain the copy-reference
imputation model of [`moi()`](../reference/moi.md), all mean parameters
depend on the arm (`BASVAL * VISIT * THERAPY`), the covariance matrices
are arm specific (`same_cov = FALSE`) and the model is estimated with ML
(`REML = FALSE`). The placebo part of this model is then the imputation
model of [`moi()`](../reference/moi.md). The completed data are analyzed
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
    10     trt_7  2.380572 0.9885086  0.4431305  4.318013
    11 lsm_ref_7 -7.195356 0.7657476 -8.6961943 -5.694519
    12 lsm_alt_7 -4.814785 0.7626294 -6.3095109 -3.320059

The ANCOVA uses the first level of `THERAPY` as reference, so
`lsm_ref_7` and `lsm_alt_7` are the means in the `DRUG` and `PLACEBO`
arm at visit 7, and `trt_7` is the difference `PLACEBO` minus `DRUG`.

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
  se.rbmi = p$se
)
rownames(comparison) <- NULL
comparison[, -1] <- round(comparison[, -1], 3)
comparison
```

           parameter    moi   rbmi se.moi se.rbmi
    1  E[Y(PLACEBO)] -4.815 -4.815  0.735   0.763
    2     E[Y(DRUG)] -7.195 -7.195  0.762   0.766
    3 PLACEBO - DRUG  2.381  2.381  0.970   0.989

``` r

c(moi = time_moi[["elapsed"]], rbmi = time_rbmi[["elapsed"]])
```

       moi   rbmi
     1.112 21.636 

The point estimates of [`moi()`](../reference/moi.md) and `rbmi`
coincide. This is expected: both analyze the same imputed outcomes with
a linear model in treatment and `BASVAL`, and for such a model the
one-step estimator of [`moi()`](../reference/moi.md) and the ANCOVA
least squares means agree. Any remaining difference is due to the
optimizer settings: `rbmi` fits the MMRM with the default settings of
[`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html),
which cannot be changed, while [`moi()`](../reference/moi.md) uses a
tightened tolerance. The differences between the two analyses are:

- **Standard errors.** `rbmi` uses the jackknife, which refits the MMRM
  once per patient, while [`moi()`](../reference/moi.md) uses the
  influence function of a single fit. The jackknife standard errors are
  slightly larger than the standard errors of
  [`moi()`](../reference/moi.md) in this example.
- **Estimation of the imputation model.** The influence function of
  [`moi()`](../reference/moi.md) is derived from the likelihood score,
  so [`moi()`](../reference/moi.md) requires ML. With REML the empirical
  mean of the influence function is not zero, which is flagged by
  `lava`.
- **Imputation strategy.** `rbmi` applies copy reference only after the
  ICE and imputes intermittent missing values under MAR (patient 3618 at
  visit 5), whereas [`moi()`](../reference/moi.md) imputes every missing
  outcome at the target visit with the reference model. At the target
  visit (visit 7) all missing outcomes are discontinuations, so the two
  strategies coincide.
- **Computation time.** With the jackknife `rbmi` fits the MMRM 173
  times, [`moi()`](../reference/moi.md) once. Most of the computation
  time of [`moi()`](../reference/moi.md) is not spent on fitting the
  MMRM, but on numerical derivatives of the conditional mean predictions
  with respect to the MMRM parameters, which are needed for the
  influence function of the imputation parameter. Once exact (analytic)
  derivatives are implemented, the computation time of
  [`moi()`](../reference/moi.md) will be considerably shorter.

## Limitations

- Only copy-reference can be expressed by [`moi()`](../reference/moi.md)
  at present, as it amounts to fitting the imputation model on the
  reference arm. Jump-to-reference and the other `rbmi` strategies
  combine the reference model with the subject’s own arm before the
  missing outcome and require a different imputation function.
- At the moment [`moi()`](../reference/moi.md) cannot handle different
  imputation strategies for different missing outcomes depending on
  intercurrent events.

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
    [19] checkmate_2.3.4     TMB_1.9.27          rlang_1.3.0
    [22] stringi_1.8.9       xfun_0.63           otel_0.3.0
    [25] cli_3.6.6           magrittr_2.0.5      Rdpack_2.6.6
    [28] digest_0.6.39       grid_4.6.2          lifecycle_1.0.5
    [31] nlme_3.1-171        glue_1.8.1          evaluate_1.0.5
    [34] numDeriv_2016.8-1.1 listenv_1.1.0       codetools_0.2-20
    [37] survival_3.8-12     parallelly_1.50.0   rmarkdown_2.32
    [40] tools_4.6.2         htmltools_0.5.9    

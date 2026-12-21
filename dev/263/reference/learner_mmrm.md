# Construct a learner

Constructs a [learner](learner.md) class object for fitting mixed models
for repeated measures (MMRM) with
[mmrm::mmrm](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html).
The fitted model is returned as a
[lava::estimate](https://kkholst.github.io/lava/reference/estimate.default.html)
object (with `sigma = TRUE`), such that both the mean parameters and the
(transformed) covariance parameters are available with their influence
functions. Predictions are conditional means at a single visit, where
observed responses are returned as-is and missing responses are imputed
from the response pattern of the remaining visits (see
`predict.estimate.mmrm` of the lava package).

## Usage

``` r
learner_mmrm(
  formula,
  covariance = NULL,
  contrasts = NULL,
  reml = FALSE,
  control = mmrm::mmrm_control(),
  info = "mmrm::mmrm",
  learner.args = NULL
)
```

## Arguments

- formula:

  (formula) Formula specifying response and design matrix.

- covariance:

  (`cov_struct`)  
  a covariance structure type definition as produced with
  [`cov_struct()`](https://openpharma.github.io/mmrm/latest-tag/reference/cov_struct.html),
  or value that can be coerced to a covariance structure using
  [`as.cov_struct()`](https://openpharma.github.io/mmrm/latest-tag/reference/as.cov_struct.html).
  If no value is provided, a structure is derived from the provided
  formula.

- contrasts:

  (`list` or `NULL`)  
  an optional named list of contrast matrices or contrast functions
  (like [stats::contr.sum](https://rdrr.io/r/stats/contrast.html) or
  [stats::contr.poly](https://rdrr.io/r/stats/contrast.html)) for
  specific factor variables, matching the `contrasts` argument in
  [`stats::lm()`](https://rdrr.io/r/stats/lm.html). The list names must
  correspond to factor variable names in the model formula. When `NULL`
  (the default), the contrasts set on the factor variables in `data` are
  used. If a contrast matrix has rownames that include levels not
  present in `data`, those levels are preserved and the corresponding
  model matrix columns are marked as aliased (not estimable), enabling
  prediction on new data containing those levels.

- reml:

  (`flag`)  
  whether restricted maximum likelihood (REML) estimation is used,
  otherwise maximum likelihood (ML) is used.

- control:

  (`mmrm_control`)  
  fine-grained fitting specifications list created with
  [`mmrm_control()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm_control.html).

- info:

  (character) Optional information to describe the instantiated
  [learner](learner.md) object.

- learner.args:

  (list) Additional arguments to [learner\$new()](learner.md).

## Value

[learner](learner.md) object.

## Details

The visit to predict at is not part of the model specification. It is
given to the prediction method as `time` (the position of the visit in
[`levels()`](https://rdrr.io/r/base/levels.html) of the visit variable),
and defaults to the last visit, see `predict.estimate.mmrm` of the lava
package.

## Examples

``` r
lr <- learner_mmrm(FEV1 ~ ARMCD * AVISIT + us(AVISIT | USUBJID))
lr$estimate(mmrm::fev_data)
lr$fit
#>                     Estimate Std.Err    2.5%   97.5%   P-value
#> (Intercept)          32.7056  0.7064 31.3211  34.090 0.000e+00
#> ARMCDTRT              4.4655  1.1098  2.2903   6.641 5.731e-05
#> AVISITVIS2            4.8959  0.7111  3.5021   6.290 5.782e-12
#> AVISITVIS3           10.3072  0.7881  8.7626  11.852 4.343e-39
#> AVISITVIS4           15.2674  1.2341 12.8486  17.686 3.745e-35
#> ARMCDTRT:AVISITVIS2  -0.2666  1.1180 -2.4577   1.925 8.115e-01
#> ARMCDTRT:AVISITVIS3  -0.8246  1.2059 -3.1881   1.539 4.941e-01
#> ARMCDTRT:AVISITVIS4   0.5032  1.8406 -3.1044   4.111 7.846e-01
#> sigma1               44.5100  5.4017 33.9228  55.097 1.723e-16
#> sigma2               18.4553  3.2264 12.1316  24.779 1.065e-08
#> sigma3               29.6474  3.2400 23.2972  35.998 5.667e-20
#> sigma4                9.5785  3.1706  3.3641  15.793 2.520e-03
#> sigma5                6.9431  2.5330  1.9786  11.908 6.124e-03
#> sigma6               20.1387  2.4670 15.3034  24.974 3.266e-16
#> sigma7               19.1691  8.3622  2.7794  35.559 2.189e-02
#> sigma8               12.4873  4.6490  3.3754  21.599 7.231e-03
#> sigma9                8.5336  4.0011  0.6916  16.376 3.294e-02
#> sigma10             101.1444 13.9682 73.7672 128.522 4.453e-13
#> 
#> mmrm fit
#> 
#> Data:        data (used 537 observations from 197 subjects with maximum 4 
#> timepoints)
#> Covariance:  unstructured (10 variance parameters)
#> Inference:   ML
#> Deviance:    3460.145
#> 
#> Coefficients: 
#>         (Intercept)            ARMCDTRT          AVISITVIS2          AVISITVIS3 
#>          32.7056463           4.4655497           4.8958650          10.3071850 
#>          AVISITVIS4 ARMCDTRT:AVISITVIS2 ARMCDTRT:AVISITVIS3 ARMCDTRT:AVISITVIS4 
#>          15.2673956          -0.2665708          -0.8246408           0.5031905 
#> 
#> Model Inference Optimization:
#> Converged with code 0 and message: convergence: rel_reduction_of_f <= factr*epsmch
#> Covariance structure:
#> $sigma
#>           [,1]      [,2]      [,3]       [,4]
#> [1,] 44.510017 18.455334  9.578459  19.169097
#> [2,] 18.455334 29.647403  6.943145  12.487290
#> [3,]  9.578459  6.943145 20.138691   8.533572
#> [4,] 19.169097 12.487290  8.533572 101.144444
#> 
head(lr$predict(mmrm::fev_data))
#>      PT1      PT2      PT3      PT4      PT5      PT6 
#> 20.48379 48.80809 37.16444 54.45055 41.71154 46.28291 

# predictions at the second visit
head(lr$predict(mmrm::fev_data, time = 2))
#>      PT1      PT2      PT3      PT4      PT5      PT6 
#> 39.97105 31.45522 35.98699 33.74637 37.78213 36.22637 
```

# jaspRegression Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
>
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspModuleTemplate (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.).
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)`).
> * **Format Categories:** >   * **Added:** New template features, QML examples, or build tools.
>   * **Changed:** Updates to default configurations, boilerplate code, or dependencies.
>   * **Fixed:** Bug fixes in the build pipeline, R wrappers, or QML layouts.
>   * **Deprecated / Removed:** Outdated template components or legacy code.


---

# jaspRegression (development version)

## Changed
* Bayesian Linear and Logistic Regression: added the model prior "Uniform over model size", which is now the default (identical to the previous default, Beta binomial with a = 1 and b = 1); "Uniform" was renamed "Uniform over models" for clarity.
* Bayesian Linear and Logistic Regression: the g-prior now defaults to g = n (the unit-information prior) instead of g = 3, with a choice between g = n and a supplied value. In Bayesian Linear Regression, the g-prior, hyper-g, hyper-g-Laplace, and hyper-g-n priors now each have their own parameter instead of one shared alpha restricted to (2, 4).

## Added
* Added a "Descriptives Plots" section to Linear Regression for visualizing predictor–outcome relationships. Continuous predictors on the horizontal axis are shown as scatter plots with regression lines; categorical (or binned continuous) predictors are shown as group-means line plots, with optional "Separate Lines"/"Separate Plots" stratification, configurable scale-predictor grouping (SD or percentile), and confidence intervals.
* Linear Regression descriptives plots: the labels of the groups that covariates are split into can now be edited ("Group labels"), and the data points in the scatter plot can be hidden ("Show data points", on by default).
* Logistic Regression and Generalized Linear Model (except Firth logistic regression): the Model Summary table now reports the degrees of freedom of the model comparison (the change in model fit, `df`) next to the (Δ)Χ², analogous to df1 in Linear Regression. The existing column is relabelled "Residual df".
* Generalized Linear Model: added the Brant test for the proportional odds (parallel lines) assumption in ordinal logistic regression, with an omnibus test and a test per predictor. The test is not available for models with weights or an offset.

## Fixed
* Correlation: bootstrapped confidence intervals now respect one-sided alternatives (`greater` and `less`) instead of always computing two-sided intervals.
* Logistic Regression: `Wald Statistic` now uses the robust standard errors when "Robust standard errors" is enabled, and fixed a `ReferenceError: False is not defined` typo (`visible: false`) in `RegressionLogistic.qml`.
* Linear Regression: increased `lmtest::dwtest()` exact p-value iterations from the default 15 to 100 so Durbin-Watson p-values remain accurate for `N` in `[60, 99]` near `DW ≈ 2`.
* Linear Regression: fixed VIF and Tolerance when a model contains factors; `.linregGetVIFAndTolerance()` previously reported `GVIF^(1/(2*Df))` (i.e., `sqrt(VIF)` for 1-df predictors) instead of `GVIF` matching the help documentation, Logistic Regression, and Generalized Linear Model.
* Bayesian Logistic Regression: fixed all-`NaN` posterior model probabilities and median-probability-model collapse to intercept-only when the model includes multi-level factors or interactions (works around `BAS::bas.glm()` returning all-zero `postprobs` under `method = "BAS"` and `force.heredity = TRUE` in BAS 2.1.0).
* Corrected the Logistic Regression assumptions in the help and info text (frequentist and Bayesian). Removed assumptions that do not apply to logistic regression (normality of residuals, homoscedasticity, a linear dependent-variable/predictor relationship) and now state the actual assumptions: binary outcome, independent observations, linearity of the logit in the continuous predictors, and no multicollinearity.
* Logistic Regression: with a factor entered before a covariate, the standardized coefficients (also the bootstrapped ones) were shown in the rows of other predictors. Each is now shown in the row of its own predictor ([Issue #4751](https://github.com/jasp-stats/jasp-issues/issues/4751)).
* Fixed residual export for weighted Bayesian linear regressions using the median-probability model and custom null-model terms.
* Updated Bayesian regression model-comparison headers to identify whether Bayes factors use the null or best model as their reference.
* Logistic Regression and Generalized Linear Model: the "df" column in the Model Summary showed the residual degrees of freedom, not the degrees of freedom of the Χ² test next to it. It is now labelled "Residual df" and shown next to Deviance, as in R's output; the test's df has its own column.
* Generalized Linear Model: for the Gaussian, Gamma, and Inverse Gaussian families, the Model Summary now shows the F statistic of the F-test that its p-value is based on, instead of the difference in deviance labelled Χ².
* Generalized Linear Model: the Gamma and Inverse Gaussian families now show a clear error message when the dependent variable is not positive.
* Linear Regression: with WLS weights, the Standardized coefficients now use weighted standard deviations, as the model does. In a model with one predictor and an intercept, this coefficient is now the weighted correlation, which equals R in size ([Issue #4727](https://github.com/jasp-stats/jasp-issues/issues/4727)).
* Bayesian Correlation: with Kendall's tau-b, the correlation matrix plot no longer ranks missing values as the highest values. The scatter plot of two variables now shows only the complete pairs, and the histograms on the diagonal rank only the observed values ([Issue #4722](https://github.com/jasp-stats/jasp-issues/issues/4722)).

---

# jaspModuleTemplate 0.2.0
## Added
* Added NEWS.md
* Added workflow to remind users to update their `NEWS.md`.
* Added workflow to auto-bump version when user does not do so.

---

# jaspModuleTemplate 0.1.0

## Added
* Initial examples to showcase JASP module development

## Changed
* Use best practices for checking input ([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)).
* The main results table now defaults to displaying 95% Confidence Intervals for effect sizes.

## Fixed
* Remove deprecated dependencies from qml files ([Issue #14](https://github.com/jasp-stats/jaspModuleTemplate/issues/14)).

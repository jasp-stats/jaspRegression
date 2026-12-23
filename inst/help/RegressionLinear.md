Linear Regression
==========================

Linear regression allows the user to model a linear relationship between one or more explanatory variable(s) (predictors) and a continuous dependent (response) variable.

### Assumptions
---
- Continuous response variable.
- Linearity and additivity: The response variable is linearly related to all predictors and the effects of the predictors are additive.
- Independence of residuals: The residuals are uncorrelated with each other.
- Homoscedasticity: The error variance of each predictor is constant across all values of that predictor.
- Normality of residuals: The residuals are normally distributed with mean zero.

### Input
---

#### Assignment Box
- Dependent: Dependent (response) variable.
- Method: Specify the method for entering predictors into the model. For the Enter method, predictors are added as specified in the Model tab. With Forward, Backward, or Stepwise methods, predictors listed in Model 1 are treated as candidate variables that can be added to or removed from the model based on statistical criteria (found under Method Specification). Predictors listed in Model 0 are forced into the model and remain in all steps, regardless of their fit.
	- Enter: All predictors are entered into the models as specified in the Model tab.
	- Backward: All predictors are entered simultaneously, and then removed sequentially based on the criterion specified in "Stepping method criteria".
	- Forward: Predictors are entered sequentially based on the criterion specified in "Stepping method criteria".
	- Stepwise: Predictors are entered sequentially based on the criterion specified in "Stepping method criteria"; after each step, the least useful predictor is removed.
- Covariates: Continuous predictor variable(s). If ordinal variables are entered it is assumed that their levels are equidistant. Hence, ordinal variables are treated as continuous predictor variables.
- Factors: Categorical predictors variable(s). Ordinal variables here are treated as categorical predictor variables, thus, the ordinal information is ignored.
- WLS Weights: The weights used for weighted least square regression.

### Model
- Components and model terms: 
    - Components: All the independent variables that can be included in the model. 
    - Model terms: The independent variables in the model. By default, all the main effects of the specified independent variables are included in the model. To include interactions, click multiple variables (e.g., by holding the ctrl/cmd button on your keyboard while clicking) and drag those into the `Model Terms` box. 
    - Add to null model: The independent variables included in the model can be selected to add to the null model.
- Specify variables: shows a table that defines the terms of the models (term specification). Every variable has a term; it can be transformed (e.g., a logarithm, a power, a polynomial, a spline, bins) or, for a factor, coded (e.g., treatment with a reference level, sum, Helmert), and further terms of a variable can be added with +, also offsets (a variable or a number with the coefficient fixed at 1). The available list then offers these terms and `(Intercept)`, which go into the models like variables; each model has its own intercept. Only the Enter method is available, and the partial and marginal plots are not.
- Include intercept (without the term specification):
  - Include the intercept in the regression model.

### Statistics
- Regression coefficients:
	- Estimates: Unstandardized and standardized coefficient estimates, standard errors, t-values, and their corresponding p-values.
    - From `...` bootstraps: By selecting this option, bootstrapped estimation is applied. By default, the number of replications is set to 1000. This can be changed into the desired number. 
  - Confidence Intervals: By selecting this option, confidence intervals for the estimated mean difference will be included. By default the confidence level is set to 95%. This can be changed into the desired percentage. 
  - Tolerance and VIF: Display Tolerance and Variance Inflation Factor for each predictor in the model to assess multicollinearity.
  - Vovk-Sellke Maximum *p*-Ratio: The bound 1/(-e *p* log(*p*)) is derived from the shape of the *p*-value distribution. Under the null hypothesis (H<sub>0</sub>) it is uniform(0,1), and under the alternative (H<sub>1</sub>) it is decreasing in *p*, e.g., a beta(&#945;, 1) distribution, where 0 < &#945; < 1. The Vovk-Sellke MPR is obtained by choosing the shape &#945; of the distribution under H<sub>1</sub> such that the obtained *p*-value is *maximally diagnostic*. The value is then the ratio of the densities at point *p* under H<sub>0</sub> and H<sub>1</sub>.
For example, if the two-sided *p*-value equals .05, the Vovk-Sellke MPR equals 2.46, indicating that this *p*-value is at most 2.46 times more likely to occur under H<sub>1</sub> than under H<sub>0</sub>.

- Model Summary: 
  - R squared change: Change in R squared between the different steps in Backward, Forward, and Stepwise regression,  with corresponding significance test (i.e., df1, df2, p-value).
  - F change: Change in F between the different steps in Backward, Forward, and Stepwise regression,  with corresponding significance test (i.e., df1, df2, p-value).
  - AIC and BIC: Display Akaike Information Criterion and Bayesian Information Criterion. 
  - Durbin-Watson: Durbin-Watson statistic to test the autocorrelation of the residuals.

- Display:
  - Model fit: Separate ANOVA table for each model (i.e., each step in Backward, Forward, and Stepwise regression).
  - Descriptives: Samples size, sample mean, sample standard deviation, and standard error of the mean.
  - Part and partial correlations: Semipartial and partial correlations.
  - Coefficient covariance matrix: Display the covariance matrix of the predictor variables, per model.
  - Collinearity diagnostics: Collinearity statistics, eigenvalues, condition indices, and variance proportions.

- Residuals:
  - Statistics: Display descriptive statistics of the residuals and predicted values.
  - Casewise diagnostic: Casewise and summarized diagnostics for the residuals.
    - Standard residual > 3: Outliers outside x standard deviations: Display diagnostics for cases where the absolute value of the standardized residual is larger than x; default is x=3.
    - Cook's distance > 1 : Display diagnostics for cases where the value of Cook’s distance is larger than x; default is x = 1. 
    - All cases: Display diagnostics for all cases.
  - Cases are marked as influential in the table, according to the following thresholds:
    - DFBETAS: When the absolute value of DFBETAS is greater than 1.      
    - DFFITS: When the absolute value of DFFITS is greater than 3 * sqrt(k/(n-k)) where k refers to the number of parameters in the model and n refers to the sample size.
    - Covariance ratio: When the covariance ratio is greater than 3 * k/(n-k).
    - Cook's distance: When Cook's distance exceeds the 50th percentile of the F distribution with (k, n-k) degrees of freedom.
    - Leverages: When the leverages are greater than 3 * k/n.
  - Append residuals to data: Save the residuals of the most complex model as a new column in the data file.




### Method Specification
- Stepping Method Criteria:
  - Use p value: Use p-value as criterion for adding and removing predictors in Backward, Forward, and Stepwise regression.
    - Entry: Add predictor if p-value of regression coefficient < x; default is x=0.05.
    - Removal: Remove predictor if p-value of regression coefficient > x; default is x=0.1.
  - Use F value: Use F-value as criterion for adding and removing predictors.
    - Entry: Add predictor if F-value (t^2) of regression coefficient is > x; default is x=3.84.
    - Removal: Remove predictor if F-value (t^2) of regression coefficient is < x; default is x=2.71.

### Plots

- Residual plots: If the assumptions of the linear regression model are tenable, then these residuals should scatter randomly about a horizontal line. Any systematic pattern or clustering of the residuals suggests a model violation(s).
  - Residuals vs. dependent: Scatterplot of the values of the residuals against the dependent variable. 
  - Residuals vs. covariates:  Scatterplot of the values of the residuals against the predictor variables. 
  - Residuals vs. predicted:  Scatterplot of the values of the residuals against the predicted values. 
  - Residuals vs. histogram:  Histogram of the values of the residuals. 
    - Standardized residuals: Use standardized residuals instead.
  - Q-Q plot standardized residuals: Checks the validity of the distributional assumption of the data set. Specifically, the plot illustrates whether the residuals are normally distributed.
  - Partial plots: Partial plots show the partial correlation between the a independent variable $X$ and a dependent variable $Y$, after removing the effect of control variables $Z_1, Z_2, ..., Z_n$. Axes depict residuals from regressing $X$ and $Y$ on $Z_1, Z_2, ..., Z_n$, rather than the raw $X$ and $Y$ variables". If there are no other predictors to control for then variables $X$ and $Y$ are regressed against their intercepts, resulting in mean-centered variables on the axes.

### Output
---

#### Linear Regression

Model Summary:
- Model: Regression model (one for each step in Backward, Forward, and Stepwise regression).
- R: Multiple correlation coefficient R.
- R squared: R squared value, i.e., proportion of the total variance that is explained by the regression model.
- Adjusted R squared: Adjusted R squared value.
- RMSE:	Root-mean-square error.
- R squared change: Change in R squared value.
- F change: Change in F-value.
- df1: Numerator degrees of freedom of F change.
- df2: Denominator degrees of freedom of F change.
- p: p-value for F change.
- Durbin-Watson: Durbin-Watson statistic.

ANOVA:
- Model: Regression model (one for each step in Backward, Forward, and Stepwise regression).
- Sum of Squares: Sum of squares for the regression model (Regression) and the residual (Residual), and total sum of squares (Total).
- df: Degrees of freedom for the regression model (Regression) and the residual (Residual), and total degrees of freedom (Total).
- Mean Square: Mean squares for the regression model (Regression) and the residual (Residual).
- F: F-value.
- p: p-value.

Coefficients:
- Model: Regression model (one for each step in Backward, Forward, and Stepwise regression).
- Unstandardized: Unstandardized regression coefficients.
- Standard Error: Standard error of the regression coefficients.
- Standardized: Standardized regression coefficients.
- t-value: t-value for testing the null hypothesis that the population regression coefficient equals 0.
- p: p-value.
- % CI: The confidence interval for the unstandardized regression coefficient. By default this is set to 95%. 
  - Lower: The lower bound of the confidence interval. 
  - Upper: The upper bound of the confidence interval.
- Collinearity Statistics:
  - Tolerance: Inverse of the Variance Inflation Factor (VIF).
  - VIF: Variance Inflation Factor; large values indicate multicollinearity. Calculated as VIF = det(R<sub>11</sub>) * det(R<sub>22</sub>) / det(R), where R is the covariance matrix of the regression coefficients (excluding intercept), R<sub>11</sub> is a submatrix of R of the predictor for which VIF is calculated, and R<sub>22</sub> is a submatrix of R of the other predictors (Fox & Monette, 1992).
  
Bootstrapped Coefficients:
- Model: Regression model (one for each step in Backward, Forward, and Stepwise regression).
- Unstandardized: Unstandardized regression coefficients.
- Bias: Standardized regression coefficients.
- Standard Error: Standard error of the regression coefficients.
- % CI: The bootstrapped confidence interval for the unstandardized regression coefficient. By default this is set to 95%. 
  - Lower: The lower bound of the confidence interval. 
  - Upper: The upper bound of the confidence interval.

Descriptives:
- N: Sample size.
- Mean: Sample mean.
- SD: Sample standard deviation.
- SE: Standard error of the mean.

Part And Partial Correlations:
- Model: Regression model (one for each step in Backward, Forward, and Stepwise regression).
- Partial: Partial correlations between the predictor variables and dependent variable.
- Part:  Semipartial correlations between the predictor variables and dependent variable.


Coefficients:
- [lower]%: Lower bound of the user-defined x% confidence intervals for the regression coefficients.
- [upper]%: Upper bound of the user-defined x% confidence intervals for the regression coefficients.


Coefficients Covariance Matrix:
- Displays the covariance matrix of the coefficients of the predictors for each regression model considered (Model).

Collinearity Diagnostics:
- Displays for each regression model considered (Model) and for each element of the scaled uncentered cross-product matrix (Dimension):
  - Eigenvalue.
  - Condition Index.
  - Variance Proportions for each term in the regression equation.

Casewise Diagnostics:
 - For each flagged case (Case Number) displays:
    - Standardized (Std.) residual. Alternatively called also studentized residual.
    - The value on the dependent variable.
    - Predicted value.
    - Residual.
    - Cook's distance.

Residual Statistics:
- Displays the minimum (Minimum), maximum (Maximum), mean (Mean), standard deviation (SD), and the sample size (N) for:
 - Predicted Value.
 - Residual.
 - Standardized (Std.) predicted value.
 - Standardized (Std.) residual.

### References
-------
- Field, A.P., Miles, J., & Field, Z. (2012). *Discovering statistics using R*. London: Sage.
- Fox, J. & Monette, G. (1992). Generalized Collinearity Diagnostics. *Journal of the American Statistical Association, 87*(417), 178-183.
- Moore, D.S., McCabe, G.P., & Craig, B.A. (2012). *Introduction to the practice of statistics (7th ed.)*. New York, NY: W.H. Freeman and Company.
- Sellke, T., Bayarri, M. J., & Berger, J. O. (2001). Calibration of *p* values for testing precise null hypotheses. *The American Statistician, 55*(1), 62-71.
- Stevens, J.P. (2009). *Applied multivariate statistics for the social sciences (5th ed.)*. New York, NY: Routledge.

### R Packages
----
- boot
- car
- ggplot2
- lmtest
- matrixStats
- stats


# A Short Introduction to the blorr Package

# A Short Introduction to the blorr Package

Source:
[`vignettes/introduction.Rmd`](https://github.com/rsquaredacademy/blorr/blob/HEAD/vignettes/introduction.Rmd)

`introduction.Rmd`

## Introduction

The blorr package offers tools for building and validating binary
logistic regression models. It is most suitable for
beginner/intermediate R users and those who teach statistics using R.
The API is very simple and most of the functions take either a
`data.frame`/`tibble` or a `model` as input. **blorr** use consistent
prefix **blr\_** for easy tab completion.

### Installation

You can install **blorr** using:

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"blorr"``)`

The documentation of the package can be found at
<https://blorr.rsquaredacademy.com>. This vignette gives a quick tour of
the package.

### Libraries

The following libraries are used in the examples in the vignette:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`blorr`](https://blorr.rsquaredacademy.com/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`magrittr`](https://magrittr.tidyverse.org)`)`

## Data

To demonstrate the features of blorr, we will use the bank marketing
data set. The data is related with direct marketing campaigns of a
Portuguese banking institution. The marketing campaigns were based on
phone calls. Often, more than one contact to the same client was
required, in order to access if the product (bank term deposit) would be
(‘yes’) or not (‘no’) subscribed. It contains a random sample (~4k) of
the original data set which can be found at
<https://archive.ics.uci.edu/ml/datasets/bank+marketing>.

## Bivariate Analysis

Let us begin with careful bivariate analysis of each possible variable
and the outcome variable. We will use information value and likelihood
ratio chi square test for selecting the initial set of predictors for
our model. The bivariate analysis is currently available for categorical
predictors only.

\
[`blr_bivariate_analysis`](https://blorr.rsquaredacademy.com/dev/reference/blr_bivariate_analysis.md)`(``bank_marketing``, ``y``, ``job``, ``marital``, ``education``, ``default``, `\
`  ``housing``, ``loan``, ``contact``, ``poutcome``)`\
`#>                           Bivariate Analysis                            `\
`#> -----------------------------------------------------------------------`\
`#> Variable     Information Value     LR Chi Square    LR DF    LR p-value `\
`#> -----------------------------------------------------------------------`\
`#>    job              0.16              75.2690        11        0.0000   `\
`#>  marital            0.05              21.6821         2        0.0000   `\
`#> education           0.05              25.0466         3        0.0000   `\
`#>  default            0.02              6.0405          1        0.0140   `\
`#>  housing            0.16              72.2813         1        0.0000   `\
`#>   loan              0.06              26.6615         1        0.0000   `\
`#>  contact            0.31             124.3834         2        0.0000   `\
`#> poutcome            0.53             270.6450         3        0.0000   `\
`#> -----------------------------------------------------------------------`

### Weight of Evidence & Information Value

Weight of evidence (WoE) is used to assess the relative risk of
different attributes for a characteristic and as a means to transform
characteristics into variables. It is also a very useful tool for
binning. The WoE for any group with average odds is zero. A negative WoE
indicates that the proportion of defaults is higher for that attribute
than the overall proportion and indicates higher risk.

The information value is used to rank order variables in terms of their
predictive power. A high information value indicates a high ability to
discriminate. Values for the information value will always be positive
and may be above 3 when assessing highly predictive characteristics.
Characteristics with information values less than 0:10 are typically
viewed as weak, while values over 0.30 are sought after.

\
[`blr_woe_iv`](https://blorr.rsquaredacademy.com/dev/reference/blr_woe_iv.md)`(``bank_marketing``, ``job``, ``y``)`\
`#>                                Weight of Evidence                                `\
`#> --------------------------------------------------------------------------------`\
`#>    levels        count_0s    count_1s    dist_0s    dist_1s        woe      iv   `\
`#> --------------------------------------------------------------------------------`\
`#>  management        809         130          0.20       0.25      -0.22     0.01  `\
`#>  technician        682          79          0.17       0.15       0.11     0.00  `\
`#> entrepreneur       139          12          0.03       0.02       0.40     0.00  `\
`#>  blue-collar       937          73          0.23       0.14       0.51     0.05  `\
`#>    unknown          29          2           0.01       0.00       0.63     0.00  `\
`#>    retired         152          47          0.04       0.09      -0.87     0.05  `\
`#>    admin.          433          61          0.11       0.12      -0.09     0.00  `\
`#>   services         392          39          0.10       0.08       0.26     0.01  `\
`#> self-employed      132          22          0.03       0.04      -0.26     0.00  `\
`#>  unemployed        126          15          0.03       0.03       0.08     0.00  `\
`#>   housemaid        110          12          0.03       0.02       0.17     0.00  `\
`#>    student          63          25          0.02       0.05      -1.12     0.04  `\
`#> --------------------------------------------------------------------------------`\
`#> `\
`#>       Information Value       `\
`#> -----------------------------`\
`#> Variable    Information Value `\
`#> -----------------------------`\
`#>   job            0.1593       `\
`#> -----------------------------`

#### Plot

\
`k`` ``<-`` `[`blr_woe_iv`](https://blorr.rsquaredacademy.com/dev/reference/blr_woe_iv.md)`(``bank_marketing``, ``job``, ``y``)`\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``k``)`

![](introduction_files/figure-html/woeplot-1.png)

#### Multiple Variables

We can generate the weight of evidence and information value for
multiple variables using
[`blr_woe_iv_stats()`](https://blorr.rsquaredacademy.com/dev/reference/blr_woe_iv_stats.md).

\
[`blr_woe_iv_stats`](https://blorr.rsquaredacademy.com/dev/reference/blr_woe_iv_stats.md)`(``bank_marketing``, ``y``, ``job``, ``marital``, ``education``)`\
`#> Variable: job`\
`#> `\
`#>                                Weight of Evidence                                `\
`#> --------------------------------------------------------------------------------`\
`#>    levels        count_0s    count_1s    dist_0s    dist_1s        woe      iv   `\
`#> --------------------------------------------------------------------------------`\
`#>  management        809         130          0.20       0.25      -0.22     0.01  `\
`#>  technician        682          79          0.17       0.15       0.11     0.00  `\
`#> entrepreneur       139          12          0.03       0.02       0.40     0.00  `\
`#>  blue-collar       937          73          0.23       0.14       0.51     0.05  `\
`#>    unknown          29          2           0.01       0.00       0.63     0.00  `\
`#>    retired         152          47          0.04       0.09      -0.87     0.05  `\
`#>    admin.          433          61          0.11       0.12      -0.09     0.00  `\
`#>   services         392          39          0.10       0.08       0.26     0.01  `\
`#> self-employed      132          22          0.03       0.04      -0.26     0.00  `\
`#>  unemployed        126          15          0.03       0.03       0.08     0.00  `\
`#>   housemaid        110          12          0.03       0.02       0.17     0.00  `\
`#>    student          63          25          0.02       0.05      -1.12     0.04  `\
`#> --------------------------------------------------------------------------------`\
`#> `\
`#>       Information Value       `\
`#> -----------------------------`\
`#> Variable    Information Value `\
`#> -----------------------------`\
`#>   job            0.1593       `\
`#> -----------------------------`\
`#> `\
`#> `\
`#> Variable: marital`\
`#> `\
`#>                             Weight of Evidence                              `\
`#> ---------------------------------------------------------------------------`\
`#>  levels     count_0s    count_1s    dist_0s    dist_1s        woe      iv   `\
`#> ---------------------------------------------------------------------------`\
`#> married       2467        273          0.62       0.53       0.15     0.01  `\
`#>  single       1079        191          0.27       0.37      -0.32     0.03  `\
`#> divorced      458          53          0.11       0.10       0.11     0.00  `\
`#> ---------------------------------------------------------------------------`\
`#> `\
`#>       Information Value       `\
`#> -----------------------------`\
`#> Variable    Information Value `\
`#> -----------------------------`\
`#> marital          0.0464       `\
`#> -----------------------------`\
`#> `\
`#> `\
`#> Variable: education`\
`#> `\
`#>                              Weight of Evidence                              `\
`#> ----------------------------------------------------------------------------`\
`#>  levels      count_0s    count_1s    dist_0s    dist_1s        woe      iv   `\
`#> ----------------------------------------------------------------------------`\
`#> tertiary       1104        195          0.28       0.38      -0.31     0.03  `\
`#> secondary      2121        231          0.53       0.45       0.17     0.01  `\
`#>  unknown       154          25          0.04       0.05      -0.23     0.00  `\
`#>  primary       625          66          0.16       0.13       0.20     0.01  `\
`#> ----------------------------------------------------------------------------`\
`#> `\
`#>       Information Value        `\
`#> ------------------------------`\
`#> Variable     Information Value `\
`#> ------------------------------`\
`#> education         0.0539       `\
`#> ------------------------------`

[`blr_woe_iv()`](https://blorr.rsquaredacademy.com/dev/reference/blr_woe_iv.md)
and
[`blr_woe_iv_stats()`](https://blorr.rsquaredacademy.com/dev/reference/blr_woe_iv_stats.md)
are currently available for categorical predictors only.

## Stepwise Selection

For the first-cut model, we put every candidate predictor into the
model. The aim is to keep a limited set of five to fifteen predictors
that are all significant, without giving up too much model performance.
Too many predictors tend to overfit the model and make it unstable on a
validation sample. We reduce the set with stepwise selection, using
[`blr_step_aic_both()`](https://blorr.rsquaredacademy.com/dev/reference/blr_step_aic_both.md).

All candidates are measured before the marketing call. We exclude any
measurement that is known only after the call, because it would not be
available when the model scores a customer.

### Model

We fit the first-cut model on the full set of pre-contact predictors:

\
`model`` ``<-`` `[`glm`](https://rdrr.io/r/stats/glm.html)`(`\
`  ``y`` ``~`` ``age`` ``+`` ``job`` ``+`` ``marital`` ``+`` ``education`` ``+`` ``default`` ``+`` ``balance`` ``+`` ``housing`` ``+`\
`    ``loan`` ``+`` ``contact`` ``+`` ``campaign`` ``+`` ``pdays`` ``+`` ``previous`` ``+`` ``poutcome``,`\
`  data ``=`` ``bank_marketing``,`\
`  family ``=`` `[`binomial`](https://rdrr.io/r/stats/family.html)`(``link ``=`` ``"logit"``)`\
`)`

#### Selection Summary

We ask the stepwise procedure to add or remove one predictor at a time:

\
[`blr_step_aic_both`](https://blorr.rsquaredacademy.com/dev/reference/blr_step_aic_both.md)`(``model``)`\
`#> Stepwise Selection Method `\
`#> -------------------------`\
`#> `\
`#> Candidate Terms: `\
`#> `\
`#> 1 . age `\
`#> 2 . job `\
`#> 3 . marital `\
`#> 4 . education `\
`#> 5 . default `\
`#> 6 . balance `\
`#> 7 . housing `\
`#> 8 . loan `\
`#> 9 . contact `\
`#> 10 . campaign `\
`#> 11 . pdays `\
`#> 12 . previous `\
`#> 13 . poutcome `\
`#> `\
`#> `\
`#> Variables Entered/Removed: `\
`#> `\
`#> - poutcome added `\
`#> - contact added `\
`#> - housing added `\
`#> - campaign added `\
`#> - loan added `\
`#> - marital added `\
`#> - age added `\
`#> - balance added `\
`#> - default added `\
`#> `\
`#> No more variables to be added or removed.`\
`#> `\
`#> `\
`#>                      Stepwise Summary                     `\
`#> --------------------------------------------------------`\
`#> Variable     Method       AIC         BIC       Deviance `\
`#> --------------------------------------------------------`\
`#> poutcome    addition    2952.014    2977.680    2944.014 `\
`#> contact     addition    2878.493    2916.992    2866.493 `\
`#> housing     addition    2839.244    2884.160    2825.244 `\
`#> campaign    addition    2819.696    2871.027    2803.696 `\
`#> loan        addition    2801.584    2859.332    2783.584 `\
`#> marital     addition    2793.722    2864.303    2771.722 `\
`#> age         addition    2789.181    2866.179    2765.181 `\
`#> balance     addition    2785.676    2869.090    2759.676 `\
`#> default     addition    2784.738    2874.569    2756.738 `\
`#> --------------------------------------------------------`

The search keeps nine predictors: poutcome, contact, housing, campaign,
loan, marital, age, balance and default. It stops when no further
addition lowers AIC, ending at an AIC of 2784.74.

#### Plot

The plot shows how AIC falls as each predictor enters the model:

\
`model`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`blr_step_aic_both`](https://blorr.rsquaredacademy.com/dev/reference/blr_step_aic_both.md)`(``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``)`\
`#> Stepwise Selection Method `\
`#> -------------------------`\
`#> `\
`#> Candidate Terms: `\
`#> `\
`#> 1 . age `\
`#> 2 . job `\
`#> 3 . marital `\
`#> 4 . education `\
`#> 5 . default `\
`#> 6 . balance `\
`#> 7 . housing `\
`#> 8 . loan `\
`#> 9 . contact `\
`#> 10 . campaign `\
`#> 11 . pdays `\
`#> 12 . previous `\
`#> 13 . poutcome `\
`#> `\
`#> `\
`#> Variables Entered/Removed: `\
`#> `\
`#> - poutcome added `\
`#> - contact added `\
`#> - housing added `\
`#> - campaign added `\
`#> - loan added `\
`#> - marital added `\
`#> - age added `\
`#> - balance added `\
`#> - default added `\
`#> `\
`#> No more variables to be added or removed.`

![](introduction_files/figure-html/stepwise3-1.png)

The largest falls come from poutcome, contact and housing; the later
terms add smaller improvements.

## Regression Output

### Model

We can use bivariate analysis and stepwise selection to shortlist
predictors and build the model with
[`glm()`](https://rdrr.io/r/stats/glm.html). The predictors below are
for illustration and are not necessarily the ones shortlisted above.
They are all known before the call, so the model can rank customers
ahead of a campaign.

\
`model`` ``<-`` `[`glm`](https://rdrr.io/r/stats/glm.html)`(`\
`  ``y`` ``~`` ``age`` ``+`` ``balance`` ``+`` ``housing`` ``+`` ``loan`` ``+`` ``default`` ``+`` ``campaign`` ``+`` ``previous`` ``+`\
`    ``poutcome``,`\
`  data ``=`` ``bank_marketing``,`\
`  family ``=`` `[`binomial`](https://rdrr.io/r/stats/family.html)`(``link ``=`` ``"logit"``)`\
`)`

Use
[`blr_regress()`](https://blorr.rsquaredacademy.com/dev/reference/blr_regress.md)
to generate comprehensive regression output. It accepts either of the
following

- model built using [`glm()`](https://rdrr.io/r/stats/glm.html)
- model formula and data

#### Using Model

We pass the fitted model first:

\
[`blr_regress`](https://blorr.rsquaredacademy.com/dev/reference/blr_regress.md)`(``model``)`\
`#>                                 Model Overview                                 `\
`#> ------------------------------------------------------------------------------`\
`#>       Data Set    Resp Var    Obs.    Df. Model    Df. Residual    Convergence `\
`#> ------------------------------------------------------------------------------`\
`#> bank_marketing       y        4521       10            4510           TRUE     `\
`#> ------------------------------------------------------------------------------`\
`#> `\
`#>                     Response Summary                     `\
`#> --------------------------------------------------------`\
`#> Outcome        Frequency        Outcome        Frequency `\
`#> --------------------------------------------------------`\
`#>    0             4004              1              517    `\
`#> --------------------------------------------------------`\
`#> `\
`#>                      Maximum Likelihood Estimates                      `\
`#> ----------------------------------------------------------------------`\
`#>    Parameter       DF    Estimate    Std. Error    z value     Pr(>|z|) `\
`#> ----------------------------------------------------------------------`\
`#>   (Intercept)      1     -2.9987        0.2510    -11.9487      0.0000 `\
`#>       age          1      -6e-04        0.0046     -0.1199      0.9046 `\
`#>     balance        1      0.0000        0.0000      2.4541      0.0141 `\
`#>    housingno       1      0.7818        0.1040      7.5167      0.0000 `\
`#>     loanno         1      0.6106        0.1676      3.6427       3e-04 `\
`#>   defaultyes       1     -0.8803        0.5946     -1.4806      0.1387 `\
`#>    campaign        1     -0.1010        0.0259     -3.8933       1e-04 `\
`#>    previous        1     -0.0276        0.0359     -0.7679      0.4425 `\
`#> poutcomefailure    1      0.3441        0.1801      1.9112      0.0560 `\
`#>  poutcomeother     1      0.8666        0.2443      3.5477       4e-04 `\
`#> poutcomesuccess    1      2.9369        0.2247     13.0698      0.0000 `\
`#> ----------------------------------------------------------------------`\
`#> `\
`#>  Association of Predicted Probabilities and Observed Responses   `\
`#> ----------------------------------------------------------------`\
`#> % Concordant         70.9411          Somers' D         0.4188   `\
`#> % Discordant         29.0582          Gamma             0.4188   `\
`#> % Tied                8e-04           Tau-a             0.0849   `\
`#> Pairs                2070068          c                 0.7094   `\
`#> ----------------------------------------------------------------`

Housing, loan, campaign, balance, poutcome other and poutcome success
are significant at the 5% level; age, default, previous and poutcome
failure are not. Balance is on its original scale, so its coefficient
per unit is close to zero even though the effect is significant. The
model uses 4,521 observations and ten parameters.

If you want to examine the odds ratio estimates, set `odd_conf_limit` to
`TRUE`. The odds ratio estimates are not explicitly computed as we
observed considerable increase in computation time when dealing with
large data sets.

#### Using Formula

We can pass the same formula and data instead of a fitted model:

\
[`blr_regress`](https://blorr.rsquaredacademy.com/dev/reference/blr_regress.md)`(``y`` ``~`` ``age`` ``+`` ``balance`` ``+`` ``housing`` ``+`` ``loan`` ``+`` ``default`` ``+`` ``campaign`` ``+`\
`              ``previous`` ``+`` ``poutcome``, data ``=`` ``bank_marketing``)`\
`#>                              Model Overview                              `\
`#> ------------------------------------------------------------------------`\
`#> Data Set    Resp Var    Obs.    Df. Model    Df. Residual    Convergence `\
`#> ------------------------------------------------------------------------`\
`#>   data         y        4521       10            4510           TRUE     `\
`#> ------------------------------------------------------------------------`\
`#> `\
`#>                     Response Summary                     `\
`#> --------------------------------------------------------`\
`#> Outcome        Frequency        Outcome        Frequency `\
`#> --------------------------------------------------------`\
`#>    0             4004              1              517    `\
`#> --------------------------------------------------------`\
`#> `\
`#>                      Maximum Likelihood Estimates                      `\
`#> ----------------------------------------------------------------------`\
`#>    Parameter       DF    Estimate    Std. Error    z value     Pr(>|z|) `\
`#> ----------------------------------------------------------------------`\
`#>   (Intercept)      1     -2.9987        0.2510    -11.9487      0.0000 `\
`#>       age          1      -6e-04        0.0046     -0.1199      0.9046 `\
`#>     balance        1      0.0000        0.0000      2.4541      0.0141 `\
`#>    housingno       1      0.7818        0.1040      7.5167      0.0000 `\
`#>     loanno         1      0.6106        0.1676      3.6427       3e-04 `\
`#>   defaultyes       1     -0.8803        0.5946     -1.4806      0.1387 `\
`#>    campaign        1     -0.1010        0.0259     -3.8933       1e-04 `\
`#>    previous        1     -0.0276        0.0359     -0.7679      0.4425 `\
`#> poutcomefailure    1      0.3441        0.1801      1.9112      0.0560 `\
`#>  poutcomeother     1      0.8666        0.2443      3.5477       4e-04 `\
`#> poutcomesuccess    1      2.9369        0.2247     13.0698      0.0000 `\
`#> ----------------------------------------------------------------------`\
`#> `\
`#>  Association of Predicted Probabilities and Observed Responses   `\
`#> ----------------------------------------------------------------`\
`#> % Concordant         70.9411          Somers' D         0.4188   `\
`#> % Discordant         29.0582          Gamma             0.4188   `\
`#> % Tied                8e-04           Tau-a             0.0849   `\
`#> Pairs                2070068          c                 0.7094   `\
`#> ----------------------------------------------------------------`

The estimates match the fitted model above; only the data set label
changes from `bank_marketing` to `data`.

## Model Fit Statistics

Model fit statistics are available to assess how well the model fits the
data and to compare two different models. The output includes likelihood
ratio test, AIC, BIC and a host of pseudo r-squared measures. You can
read more about pseudo r-squared
[here](https://stats.oarc.ucla.edu/other/mult-pkg/faq/general/faq-what-are-pseudo-r-squareds/).

#### Single Model

[`blr_model_fit_stats()`](https://blorr.rsquaredacademy.com/dev/reference/blr_model_fit_stats.md)
summarises the fit of one model:

\
[`blr_model_fit_stats`](https://blorr.rsquaredacademy.com/dev/reference/blr_model_fit_stats.md)`(``model``)`\
`#>                                Model Fit Statistics                                `\
`#> ----------------------------------------------------------------------------------`\
`#> Log-Lik Intercept Only:     -1607.330    Log-Lik Full Model:             -1417.294 `\
`#> Deviance(4510):              2834.587    LR(10):                           380.072 `\
`#>                                          Prob > LR:                          0.000 `\
`#> MCFadden's R2                   0.118    McFadden's Adj R2:                  0.111 `\
`#> ML (Cox-Snell) R2:              0.081    Cragg-Uhler(Nagelkerke) R2:         0.158 `\
`#> McKelvey & Zavoina's R2:        0.166    Efron's R2:                         0.129 `\
`#> Count R2:                       0.897    Adj Count R2:                       0.103 `\
`#> BIC:                         2927.169    AIC:                             2856.587 `\
`#> ----------------------------------------------------------------------------------`

The likelihood ratio statistic is 380.07 on 10 degrees of freedom, and
McFadden’s R2 is 0.118. AIC is 2856.59 and BIC is 2927.17. These
measures describe the pre-contact model; a model that also uses
information from the call will fit better, but it cannot score a
customer before the call.

## Model Validation

### Confusion Matrix

In the event of deciding a cut-off point on the probability scores of a
logistic regression model, a confusion matrix is created corresponding
to a particular cut-off. The observations with probability scores above
the cut-off score are predicted to be events and those below the cut-off
score, as non-events. The confusion matrix, a 2 x 2 table, then
calculates the number of correctly classified and misclassified
observations.

At the standard 0.5 cut-off, the matrix classifies each customer as a
likely subscriber or not:

\
[`blr_confusion_matrix`](https://blorr.rsquaredacademy.com/dev/reference/blr_confusion_matrix.md)`(``model``, cutoff ``=`` ``0.5``)`\
`#> Confusion Matrix and Statistics `\
`#> `\
`#>           Reference`\
`#> Prediction    0    1`\
`#>          0 3964  424`\
`#>          1   40   93`\
`#> `\
`#> `\
`#>                 Accuracy : 0.8974 `\
`#>      No Information Rate : 0.8856 `\
`#> `\
`#>                    Kappa : 0.2511 `\
`#> `\
`#> McNemars's Test P-Value  : 0.0000 `\
`#> `\
`#>              Sensitivity : 0.1799 `\
`#>              Specificity : 0.9900 `\
`#>           Pos Pred Value : 0.6992 `\
`#>           Neg Pred Value : 0.9034 `\
`#>               Prevalence : 0.1144 `\
`#>           Detection Rate : 0.0206 `\
`#>     Detection Prevalence : 0.0294 `\
`#>        Balanced Accuracy : 0.5849 `\
`#>                Precision : 0.6992 `\
`#>                   Recall : 0.1799 `\
`#> `\
`#>         'Positive' Class : 1`

The model correctly classifies 89.74% of customers, but sensitivity is
only 17.99%: it finds 93 of the 517 subscribers. Specificity is 99.00%,
so it rarely flags a non-subscriber as a subscriber.

The validity of a cut-off is measured using sensitivity, specificity and
accuracy.

- **Sensitivity**: The % of correctly classified events out of all
  events = TP / (TP + FN)

- **Specificity**: The % of correctly classified non-events out of all
  non-events = TN / (TN + FP)

- **Accuracy**: The % of correctly classified observation over all
  observations = (TP + TN) / (TP + FP + TN + FN)

- *True Positive (TP)* : Events correctly classified as events.

- *True Negative (TN)* : Non-Events correctly classified as non-events.

- *False Positive (FP)*: Non-events misclassified as events.

- *False Negative (FN)*: Events misclassified as non-events.

For a standard logistic model, the higher is the cut-off, the lower will
be the sensitivity and the higher would be the specificity. As the
cut-off is decreased, sensitivity will go up, as then more events would
be captured. Also, specificity will go down, as more non-events would be
misclassified as events. Hence a trade-off is done based on the
requirements. For example, if we are looking to capture as many events
as possible, and we can afford to have misclassified non-events, then a
low cut-off is taken.

### Hosmer Lemeshow Test

Hosmer and Lemeshow developed a goodness-of-fit test for logistic
regression models with binary responses. The test involves dividing the
data into approximately ten groups of roughly equal size based on the
percentiles of the estimated probabilities. The observations are sorted
in increasing order of their estimated probability of having an even
outcome. The discrepancies between the observed and expected number of
observations in these groups are summarized by the Pearson chi-square
statistic, which is then compared to chi-square distribution with t
degrees of freedom, where t is the number of groups minus 2. Lower
values of Goodness-of-fit are preferred.

[`blr_test_hosmer_lemeshow()`](https://blorr.rsquaredacademy.com/dev/reference/blr_test_hosmer_lemeshow.md)
compares observed and expected events across ten risk groups:

\
[`blr_test_hosmer_lemeshow`](https://blorr.rsquaredacademy.com/dev/reference/blr_test_hosmer_lemeshow.md)`(``model``)`\
`#>            Partition for the Hosmer & Lemeshow Test            `\
`#> --------------------------------------------------------------`\
`#>                         def = 1                 def = 0        `\
`#> Group    Total    Observed    Expected    Observed    Expected `\
`#> --------------------------------------------------------------`\
`#>   1       453        24        14.50        429        438.50  `\
`#>   2       452        20        23.30        432        428.70  `\
`#>   3       452        36        29.91        416        422.09  `\
`#>   4       452        25        32.96        427        419.04  `\
`#>   5       452        34        34.99        418        417.01  `\
`#>   6       452        32        40.15        420        411.85  `\
`#>   7       452        54        51.77        398        400.23  `\
`#>   8       452        49        63.04        403        388.96  `\
`#>   9       452        76        69.13        376        382.87  `\
`#>  10       452       167        157.25       285        294.75  `\
`#> --------------------------------------------------------------`\
`#> `\
`#>      Goodness of Fit Test      `\
`#> ------------------------------`\
`#> Chi-Square    DF    Pr > ChiSq `\
`#> ------------------------------`\
`#>  17.6418      8       0.0241   `\
`#> ------------------------------`

The chi-square statistic is 17.64 on 8 degrees of freedom (p = 0.024),
so the test still rejects perfect calibration at the 5% level, though
the gap is much smaller than for a model that uses information from the
call.

### Gains Table & Lift Chart

A lift curve is a graphical representation of the % of cumulative events
captured at a specific cut-off. The cut-off can be a particular decile
or a percentile. Similar, to rank ordering procedure, the data is in
descending order of the scores and is then grouped into
deciles/percentiles. The cumulative number of observations and events
are then computed for each decile/percentile. The lift curve is the
created using the cumulative % population as the x-axis and the
cumulative percentage of events as the y-axis.

[`blr_gains_table()`](https://blorr.rsquaredacademy.com/dev/reference/blr_gains_table.md)
sorts customers by predicted probability and reports cumulative gains by
decile:

\
[`blr_gains_table`](https://blorr.rsquaredacademy.com/dev/reference/blr_gains_table.md)`(``model``)`\
`#>    decile total   1   0        ks  tp   tn   fp  fn sensitivity specificity`\
`#> 1       1   452 167 285 25.183859 167 3719  285 350    32.30174    92.88212`\
`#> 2       2   452  76 376 30.493443 243 3343  661 274    47.00193    83.49151`\
`#> 3       3   452  49 403 29.906264 292 2940 1064 225    56.47969    73.42657`\
`#> 4       4   452  54 398 30.411078 346 2542 1462 171    66.92456    63.48651`\
`#> 5       5   452  32 420 26.111123 378 2122 1882 139    73.11412    52.99700`\
`#> 6       6   452  34 418 22.247965 412 1704 2300 105    79.69052    42.55744`\
`#> 7       7   452  25 427 16.419219 437 1277 2727  80    84.52611    31.89311`\
`#> 8       8   452  36 416 12.992858 473  861 3143  44    91.48936    21.50350`\
`#> 9       9   452  20 432  6.072119 493  429 3575  24    95.35783    10.71429`\
`#> 10     10   453  24 429  0.000000 517    0 4004   0   100.00000     0.00000`\
`#>    accuracy`\
`#> 1  85.95443`\
`#> 2  79.31873`\
`#> 3  71.48861`\
`#> 4  63.87967`\
`#> 5  55.29750`\
`#> 6  46.80380`\
`#> 7  37.91197`\
`#> 8  29.50675`\
`#> 9  20.39372`\
`#> 10 11.43552`

The top decile contains 167 subscribers, 32.30% of all subscribers, at a
36.95% event rate against an 11.44% overall rate. That is a lift of
about 3.2.

#### Lift Chart

The lift chart plots the cumulative share of subscribers captured
against the cumulative share of customers:

\
`model`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`    `[`blr_gains_table`](https://blorr.rsquaredacademy.com/dev/reference/blr_gains_table.md)`(``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`    `[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``)`

![](introduction_files/figure-html/val7-1.png)

The curve rises steeply over the first three deciles and then flattens
as the remaining customers add few subscribers.

### ROC Curve

ROC curve is a graphical representation of the validity of cut-offs for
a logistic regression model. The ROC curve is plotted using the
sensitivity and specificity for all possible cut-offs, i.e., all the
probability scores. The graph is plotted using sensitivity on the y-axis
and 1-specificity on the x-axis. Any point on the ROC curve represents a
sensitivity X (1-specificity) measure corresponding to a cut-off. The
area under the ROC curve is used as a validation measure for the model –
the bigger the area the better is the model.

The ROC curve plots sensitivity against 1 - specificity for every
cut-off:

\
`model`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`    `[`blr_gains_table`](https://blorr.rsquaredacademy.com/dev/reference/blr_gains_table.md)`(``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`blr_roc_curve`](https://blorr.rsquaredacademy.com/dev/reference/blr_roc_curve.md)`(``)`

![](introduction_files/figure-html/val2-1.png)

The area under the curve is 0.709, so the model separates subscribers
from non-subscribers better than chance but well below a model that uses
information from the call. For campaign planning, that is enough to rank
customers, though not to treat each score as a precise probability.

### KS Chart

The KS Statistic is again a measure of model efficiency, and it is
created using the lift curve. The lift curve is created to plot %
events. If we also plot % non-events on the same scale, with %
population at x-axis, we would get another curve. The maximum distance
between the lift curve for events and that for non-events is termed as
KS. For a good model, KS should be big (\>=0.3) and should occur as
close to the event rate as possible.

The KS chart puts the event and non-event lift curves on the same axes:

\
`model`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`    `[`blr_gains_table`](https://blorr.rsquaredacademy.com/dev/reference/blr_gains_table.md)`(``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`blr_ks_chart`](https://blorr.rsquaredacademy.com/dev/reference/blr_ks_chart.md)`(``)`

![](introduction_files/figure-html/val3-1.png)

The maximum gap is 30.49 percentage points (0.305 on the 0-1 scale),
reached at the second decile, so the model just clears the 0.3 guide.

### Decile Lift Chart

The decile lift chart displays the lift over the global mean event rate
for each decile. For a model with good discriminatory power, the top
deciles should have an event/conversion rate greater than the global
mean.

The decile lift chart compares each decile’s event rate with the global
mean:

\
`model`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`blr_gains_table`](https://blorr.rsquaredacademy.com/dev/reference/blr_gains_table.md)`(``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`blr_decile_lift_chart`](https://blorr.rsquaredacademy.com/dev/reference/blr_decile_lift_chart.md)`(``)`

![](introduction_files/figure-html/val9-1.png)

Lift falls steadily from about 3.2 in the top decile to about 0.5 in the
bottom decile, so the ranking carries real information for the campaign.

### Capture Rate by Decile

If the model has good discriminatory power, the top deciles should have
a higher event/conversion rate compared to the bottom deciles.

The capture rate chart shows how much of the subscriber base each decile
contains:

\
`model`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`blr_gains_table`](https://blorr.rsquaredacademy.com/dev/reference/blr_gains_table.md)`(``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`blr_decile_capture_rate`](https://blorr.rsquaredacademy.com/dev/reference/blr_decile_capture_rate.md)`(``)`

![](introduction_files/figure-html/val8-1.png)

The top decile captures 32.30% of subscribers and the top three deciles
capture 56.48%, so a campaign can reach most subscribers with a third of
the list.

### Lorenz Curve

The Lorenz curve is a simple graphic device which illustrates the degree
of inequality in the distribution of the variable concerned. It is a
visual representation of inequality used to measure the discriminatory
power of the predictive model.

The Lorenz curve compares the model’s cumulative gains with a random
ranking:

\
[`blr_lorenz_curve`](https://blorr.rsquaredacademy.com/dev/reference/blr_lorenz_curve.md)`(``model``)`

![](introduction_files/figure-html/val4-1.png)

The curve bows away from the diagonal, and the size of the bow matches
the ranking power seen in the lift and ROC charts.

## Residual & Influence Diagnostics

**blorr** can generate 22 plots for residual, influence and leverage
diagnostics.

#### Influence Diagnostics

The influence plot flags observations that pull the fitted model towards
them:

\
[`blr_plot_diag_influence`](https://blorr.rsquaredacademy.com/dev/reference/blr_plot_diag_influence.md)`(``model``)`

![](introduction_files/figure-html/infl-1.png)

Points outside the guide lines deserve a check before the model is used.

#### Leverage Diagnostics

The leverage plot shows how much room each observation has to move the
fitted line:

\
[`blr_plot_diag_leverage`](https://blorr.rsquaredacademy.com/dev/reference/blr_plot_diag_leverage.md)`(``model``)`

![](introduction_files/figure-html/lev-1.png)

A few high-leverage points are expected in a sample of this size.

#### Fitted Values Diagnostics

The fitted values plot compares predicted probabilities with the
observed outcomes:

\
[`blr_plot_diag_fit`](https://blorr.rsquaredacademy.com/dev/reference/blr_plot_diag_fit.md)`(``model``)`

![](introduction_files/figure-html/fit-1.png)

Most customers sit at low predicted probabilities, which is consistent
with the 11.44% event rate.

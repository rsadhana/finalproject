# Physical Activity and Diabetes

## How does the number of days an individual have physical activity relate to diabetes?

This analysis explores the relationship between the number of days an
individual engages in physical activity per week and the prevalence of
diabetes. Age, gender, race, and BMI are also considered as potential
covariates in the analysis.

### Data Provenance

The data were obtained from the NHANES R package, which contains data
derived from the National Health and Nutrition Examination Survey
(NHANES), conducted by the National Center for Health Statistics (NCHS).
NHANES collects demographic, socioeconomic, dietary, and health-related
information to assess the health and nutritional status of the U.S.
population.

### Initial Data Cleaning

The first step was to select the variables relevant to the research
question: participant ID, number of physically active days, diabetes
status, age, gender, race, and BMI. Missingness was assessed for each
variable before determining the appropriate analytical sample.

``` r

library(NHANES)
library(dplyr)
library(tidyr)
library(ggplot2)
library(broom)
library(knitr)
library(scales)

data("NHANES", package = "NHANES")
```

``` r

dat <- NHANES |>
  dplyr::select(
    ID, PhysActiveDays, PhysActive, Diabetes,
    Age, Gender, Race1, BMI
  )

missing_summary <- data.frame(
  Variable = names(dat),
  Missing = colSums(is.na(dat)),
  Percent_Missing = colMeans(is.na(dat)) * 100
)

knitr::kable(
  missing_summary,
  digits = 2,
  row.names = FALSE
)
```

| Variable       | Missing | Percent_Missing |
|:---------------|--------:|----------------:|
| ID             |       0 |            0.00 |
| PhysActiveDays |    5337 |           53.37 |
| PhysActive     |    1674 |           16.74 |
| Diabetes       |     142 |            1.42 |
| Age            |       0 |            0.00 |
| Gender         |       0 |            0.00 |
| Race1          |       0 |            0.00 |
| BMI            |     366 |            3.66 |

The initial assessment revealed substantial missingness in the primary
exposure variable, `PhysActiveDays`, with 53.37% of observations
missing. Excluding all observations with missing physical activity days
would considerably reduce the analytical sample and could introduce
selection bias.

The dataset also contains a binary physical activity variable,
`PhysActive`. Therefore, the relationship between these two variables
was explored to better understand the missingness in `PhysActiveDays`
and determine whether the binary variable could provide additional
information about participants’ physical activity.

``` r

table(
  dat$PhysActive,
  is.na(dat$PhysActiveDays),
  useNA = "always"
)
```

           FALSE TRUE <NA>
      No     844 2833    0
      Yes   3397 1252    0
      <NA>   422 1252    0

``` r

dat |>
  mutate(
    Days_Status = if_else(
      is.na(PhysActiveDays),
      "Missing",
      "Observed"
    )
  ) |>
  ggplot(aes(x = PhysActive, fill = Days_Status)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c(
      "Missing" = "#D95F02",
      "Observed" = "#1B9E77"
    )
  ) +
  labs(
    title = "Missingness in Physical Activity Days",
    subtitle = "Stratified by reported physical activity status",
    x = "Physically active",
    y = "Percentage of observations",
    fill = "Physical activity days"
  ) +
  theme_minimal()
```

![](physical_activity_files/figure-html/unnamed-chunk-4-1.png)

The relationship between `PhysActive` and missingness in
`PhysActiveDays` was examined to determine whether the binary physical
activity variable could provide additional information about the missing
observations. Among participants reporting no physical activity, 77.05%
had missing physical activity days, compared with 26.93% of participants
reporting physical activity.

Interestingly, 844 participants reporting no physical activity still had
recorded physical activity days. This suggests that the two variables
may capture different aspects of physical activity. Therefore, missing
physical activity days were not automatically recoded as zero. The
observed differences in missingness also suggest that restricting the
analysis to complete cases may introduce selection bias.

``` r

tab <- table(
  dat$PhysActive,
  dat$PhysActiveDays,
  useNA = "ifany"
)

knitr::kable(
  tab,
  caption = "Distribution of physical activity days by physical activity status"
)
```

|     |   1 |   2 |   3 |   4 |   5 |   6 |   7 |   NA |
|:----|----:|----:|----:|----:|----:|----:|----:|-----:|
| No  |  77 | 152 | 199 | 126 | 142 |  44 | 104 | 2833 |
| Yes | 400 | 568 | 814 | 422 | 595 | 176 | 422 | 1252 |
| NA  |  50 |  61 |  96 |  56 |  75 |  26 |  58 | 1252 |

Distribution of physical activity days by physical activity status
{.table .caption-top}

After examining the relationship between `PhysActive` and
`PhysActiveDays` and reviewing their variable definitions, it was
determined that the two variables measure different aspects of physical
activity. Therefore, the binary physical activity variable was not used
to replace missing values in the primary exposure variable. The
subsequent exploratory data analysis was restricted to observations with
available physical activity days. Although 53.37% of observations were
missing for this variable, retaining the original exposure allows us to
directly address the research question. However, the substantial
missingness may introduce selection bias and limit the generalizability
of the findings.

### Data Exploration

``` r

eda_dat <- dat |>
  filter(
    !is.na(PhysActiveDays),
    !is.na(Diabetes)
  )

nrow(eda_dat)
```

    [1] 4627

``` r

eda_dat |>
  summarise(
    N = n(),
    Mean = mean(PhysActiveDays),
    SD = sd(PhysActiveDays),
    Median = median(PhysActiveDays),
    IQR = IQR(PhysActiveDays),
    Minimum = min(PhysActiveDays),
    Maximum = max(PhysActiveDays)
  ) |>
  knitr::kable(digits = 2)
```

|    N | Mean |   SD | Median | IQR | Minimum | Maximum |
|-----:|-----:|-----:|-------:|----:|--------:|--------:|
| 4627 | 3.74 | 1.84 |      3 |   3 |       1 |       7 |

The distribution of physical activity days was examined to understand
the frequency and variability of physical activity among participants in
the analytical sample. Since the exposure is a discrete variable ranging
from one to seven days per week, a bar chart was used to visualize the
distribution.

The most commonly reported physical activity frequency was 3 days per
week, while the least commonly reported frequency was 6 days per week.

``` r

ggplot(eda_dat, aes(x = factor(PhysActiveDays))) +
  geom_bar(fill = "#3182BD", width = 0.75) +
  labs(
    title = "Distribution of Physical Activity Frequency",
    x = "Physical activity days per week",
    y = "Number of observations"
  ) +
  theme_minimal()
```

![](physical_activity_files/figure-html/unnamed-chunk-8-1.png)

To explore the unadjusted relationship between physical activity
frequency and diabetes, the proportion of participants with diabetes was
calculated for each number of physical activity days per week. This
visualization provides an initial assessment of the direction,
magnitude, and potential nonlinearity of the association.

The highest observed diabetes prevalence occurred among participants
reporting 5 days of physical activity per week, while the lowest
prevalence occurred among those reporting 2 days. Overall, the
relationship appears to be mostly stable, without much variation.

However, these estimates do not account for potential confounding
variables such as age, gender, race, and BMI. Therefore, adjusted
regression models are necessary to further investigate this association.

``` r

diabetes_prev <- eda_dat |>
  group_by(PhysActiveDays) |>
  summarise(
    N = n(),
    Diabetes_Cases = sum(Diabetes == "Yes"),
    Prevalence = mean(Diabetes == "Yes"),
    .groups = "drop"
  )

ggplot(diabetes_prev,
       aes(x = PhysActiveDays, y = Prevalence)) +
  geom_line(color = "#2171B5", linewidth = 1) +
  geom_point(color = "#2171B5", size = 3) +
  scale_x_continuous(breaks = 1:7) +
  scale_y_continuous(
    labels = scales::percent,
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title = "Diabetes Prevalence by Physical Activity Frequency",
    x = "Physical activity days per week",
    y = "Observed diabetes prevalence"
  ) +
  theme_minimal()
```

![](physical_activity_files/figure-html/unnamed-chunk-9-1.png)

Age was explored as a potential confounding variable because it may be
associated with both physical activity frequency and diabetes
prevalence. Boxplots were used to compare the distribution of age across
different levels of physical activity.

The age distributions across physical activity groups appear to be
pretty similar across the board.

Differences in age distributions across exposure groups could partially
explain the observed relationship between physical activity and
diabetes.

``` r

ggplot(eda_dat,
       aes(x = factor(PhysActiveDays), y = Age)) +
  geom_boxplot(fill = "#9ECAE1") +
  labs(
    title = "Age Distribution by Physical Activity Frequency",
    x = "Physical activity days per week",
    y = "Age (years)"
  ) +
  theme_minimal()
```

![](physical_activity_files/figure-html/unnamed-chunk-10-1.png)

These descriptive statistics provide an initial assessment of
differences in demographic characteristics, BMI, and physical activity
between participants with and without diabetes, helping contextualize
the subsequent regression analysis.

``` r

library(gtsummary)

dat |>
  select(-ID) |>
  tbl_summary(
    by = Diabetes,
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    type = list(
      PhysActiveDays ~ "continuous"
    ),
    label = list(
      Age ~ "Age (years)",
      Gender ~ "Sex",
      Race1 ~ "Race/Ethnicity",
      BMI ~ "BMI (kg/m²)",
      PhysActiveDays ~ "Physical activity days per week"
    ),
    missing = "no"
  ) |>
  add_overall() |>
  bold_labels() |>
  modify_caption("**Table 1. Participant characteristics by diabetes status**")
```

[TABLE]

**Table 1. Participant characteristics by diabetes status** {.table
.gt_table .caption-top quarto-bootstrap="false"}

Given the substantial missingness in the primary exposure variable,
demographic and health characteristics were compared between
participants with and without recorded physical activity days. This
comparison was conducted to investigate potential systematic differences
between participants included in and excluded from the analysis.

Differences in missing and observed did not seem notable.

These differences may indicate that the analytical sample is not
representative of the original dataset and that restricting the analysis
to complete cases may introduce selection bias.

``` r

dat |>
  mutate(
    Exposure_Status = if_else(
      is.na(PhysActiveDays),
      "Missing",
      "Observed"
    )
  ) |>
  group_by(Exposure_Status) |>
  summarise(
    N = n(),
    Mean_Age = mean(Age, na.rm = TRUE),
    Mean_BMI = mean(BMI, na.rm = TRUE),
    Percent_Female = mean(Gender == "female",
                          na.rm = TRUE) * 100,
    Diabetes_Prevalence = mean(Diabetes == "Yes",
                               na.rm = TRUE) * 100,
    .groups = "drop"
  ) |>
  knitr::kable(digits = 2)
```

| Exposure_Status |    N | Mean_Age | Mean_BMI | Percent_Female | Diabetes_Prevalence |
|:----------------|-----:|---------:|---------:|---------------:|--------------------:|
| Missing         | 5337 |    35.82 |    26.61 |          51.62 |                8.37 |
| Observed        | 4663 |    37.79 |    26.71 |          48.57 |                6.96 |

## **Statistical Methods**

Since diabetes status is a binary outcome, logistic regression will be
used to estimate the association between physical activity frequency and
the odds of prevalent diabetes.

Four models will be fitted to examine how the estimated association
changes after accounting for potential confounders and to assess whether
the relationship is nonlinear.

``` r

model_dat <- dat |>
  dplyr::select(
    ID, PhysActiveDays, Diabetes,
    Age, Gender, Race1, BMI
  ) |>
  tidyr::drop_na() |>
  mutate(
    Diabetes_binary = as.integer(Diabetes == "Yes"),
    Gender = factor(Gender),
    Race1 = factor(Race1)
  )

nrow(model_dat)
```

    [1] 4556

``` r

data.frame(
  Original_Sample = nrow(dat),
  EDA_Sample = nrow(eda_dat),
  Regression_Sample = nrow(model_dat),
  Percent_Retained = nrow(model_dat) / nrow(dat) * 100
) |>
  knitr::kable(digits = 2)
```

| Original_Sample | EDA_Sample | Regression_Sample | Percent_Retained |
|----------------:|-----------:|------------------:|-----------------:|
|           10000 |       4627 |              4556 |            45.56 |

Complete-case analysis was used for the regression models, excluding
participants with missing exposure, outcome, or covariate information.
The final analytical sample consisted of 4556 observations, representing
45.56% of the original dataset. The same analytical sample was used
across all four models to facilitate meaningful comparisons.

Model 1: Unadjusted logistic regression

``` r

m1 <- glm(
  Diabetes_binary ~ PhysActiveDays,
  family = binomial(link = "logit"),
  data = model_dat
)

summary(m1)
```

    Call:
    glm(formula = Diabetes_binary ~ PhysActiveDays, family = binomial(link = "logit"),
        data = model_dat)

    Coefficients:
                   Estimate Std. Error z value Pr(>|z|)
    (Intercept)    -2.76788    0.13511 -20.486   <2e-16 ***
    PhysActiveDays  0.04580    0.03141   1.458    0.145
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 2301.2  on 4555  degrees of freedom
    Residual deviance: 2299.1  on 4554  degrees of freedom
    AIC: 2303.1

    Number of Fisher Scoring iterations: 5

Model 2: This model accounts for potential confounding by demographic
characteristics.

``` r

m2 <- glm(
  Diabetes_binary ~ PhysActiveDays +
    Age + Gender + Race1,
  family = binomial(link = "logit"),
  data = model_dat
)

summary(m2)
```

    Call:
    glm(formula = Diabetes_binary ~ PhysActiveDays + Age + Gender +
        Race1, family = binomial(link = "logit"), data = model_dat)

    Coefficients:
                    Estimate Std. Error z value Pr(>|z|)
    (Intercept)    -5.447940   0.297131 -18.335  < 2e-16 ***
    PhysActiveDays  0.027442   0.033049   0.830    0.406
    Age             0.062317   0.003698  16.850  < 2e-16 ***
    Gendermale      0.499124   0.125614   3.973 7.08e-05 ***
    Race1Hispanic  -0.498163   0.345799  -1.441    0.150
    Race1Mexican   -0.350788   0.296948  -1.181    0.237
    Race1White     -0.726644   0.183296  -3.964 7.36e-05 ***
    Race1Other      0.024015   0.257015   0.093    0.926
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 2301.2  on 4555  degrees of freedom
    Residual deviance: 1914.3  on 4548  degrees of freedom
    AIC: 1930.3

    Number of Fisher Scoring iterations: 6

Model 3: This model investigates whether the association between
diabetes and physical activity frequency and diabetes exists after
accounting for BMI

``` r

m3 <- glm(
  Diabetes_binary ~ PhysActiveDays +
    Age + Gender + Race1 + BMI,
  family = binomial(link = "logit"),
  data = model_dat
)

summary(m3)
```

    Call:
    glm(formula = Diabetes_binary ~ PhysActiveDays + Age + Gender +
        Race1 + BMI, family = binomial(link = "logit"), data = model_dat)

    Coefficients:
                    Estimate Std. Error z value Pr(>|z|)
    (Intercept)    -8.990985   0.470479 -19.110  < 2e-16 ***
    PhysActiveDays  0.040181   0.034204   1.175  0.24010
    Age             0.065176   0.004084  15.960  < 2e-16 ***
    Gendermale      0.540223   0.129377   4.176 2.97e-05 ***
    Race1Hispanic  -0.324498   0.353007  -0.919  0.35797
    Race1Mexican   -0.223371   0.304065  -0.735  0.46257
    Race1White     -0.545149   0.189690  -2.874  0.00405 **
    Race1Other      0.411638   0.269422   1.528  0.12655
    BMI             0.106321   0.009260  11.482  < 2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 2301.2  on 4555  degrees of freedom
    Residual deviance: 1782.7  on 4547  degrees of freedom
    AIC: 1800.7

    Number of Fisher Scoring iterations: 7

``` r

library(broom)

model_results <- bind_rows(
  tidy(m1, exponentiate = TRUE, conf.int = TRUE) |>
    mutate(Model = "M1: Unadjusted"),
  
  tidy(m2, exponentiate = TRUE, conf.int = TRUE) |>
    mutate(Model = "M2: Demographically adjusted"),
  
  tidy(m3, exponentiate = TRUE, conf.int = TRUE) |>
    mutate(Model = "M3: BMI adjusted")
) |>
  filter(term == "PhysActiveDays") |>
  dplyr::select(
    Model,
    OR = estimate,
    Lower_CI = conf.low,
    Upper_CI = conf.high,
    P_Value = p.value
  )

model_results |>
  knitr::kable(
    digits = 4,
    row.names = FALSE,
    caption = "Association between physical activity frequency and diabetes"
  )
```

| Model                        |     OR | Lower_CI | Upper_CI | P_Value |
|:-----------------------------|-------:|---------:|---------:|--------:|
| M1: Unadjusted               | 1.0469 |   0.9841 |   1.1131 |  0.1448 |
| M2: Demographically adjusted | 1.0278 |   0.9631 |   1.0964 |  0.4063 |
| M3: BMI adjusted             | 1.0410 |   0.9733 |   1.1130 |  0.2401 |

Association between physical activity frequency and diabetes {.table
.caption-top}

``` r

ggplot(
  model_results,
  aes(x = OR, y = Model)
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_segment(
    aes(
      x = Lower_CI,
      xend = Upper_CI,
      yend = Model
    ),
    color = "#2171B5",
    linewidth = 1
  ) +
  geom_point(
    size = 3.5,
    color = "#2171B5"
  ) +
  scale_x_log10() +
  scale_y_discrete(limits = rev) +
  labs(
    title = "Association Between Physical Activity and Diabetes",
    subtitle = "Odds ratios per additional day of physical activity",
    x = "Odds ratio (95% CI)",
    y = NULL
  ) +
  theme_minimal(base_size = 13)
```

![](physical_activity_files/figure-html/unnamed-chunk-18-1.png)

The estimated association between physical activity frequency and
diabetes was compared across three progressively adjusted logistic
regression models. In the unadjusted model, each additional day of
physical activity was associated with an odds ratio of 1.047 (95% CI:
0.984–1.113).

After accounting for demographic characteristics, the estimated odds
ratio decreased to 1.028 (95% CI: 0.963–1.096). Further adjustment for
BMI resulted in an odds ratio of 1.041 (95% CI: 0.973–1.113).

The association was slightly attenuated following adjustment for
demographic characteristics but strengthened slightly after the
inclusion of BMI. However, all three confidence intervals included 1,
and none of the associations were statistically significant at the 0.05
significance level. Overall, there was insufficient evidence of an
association between physical activity frequency and the odds of
prevalent diabetes in the analytical sample.

### Limitations

Several limitations should be considered when interpreting these
findings. First, approximately 53.37% of observations were missing
physical activity frequency. Restricting the analysis to complete cases
may introduce selection bias and limit the generalizability of the
findings.

Second, the cross-sectional nature of the NHANES dataset prevents the
establishment of temporal ordering between physical activity and
diabetes. Reverse causation is possible, as individuals diagnosed with
diabetes may modify their physical activity habits following diagnosis.

Third, physical activity frequency was self-reported and may be subject
to recall bias and measurement error. Additionally, the number of
physically active days per week does not fully capture the duration or
intensity of physical activity.

Fourth, although the analysis accounted for age, gender, race, and BMI,
residual confounding may remain due to factors such as dietary habits,
socioeconomic status, and family history of diabetes. BMI may also act
as a mediator rather than a confounder, complicating the interpretation
of the BMI-adjusted model.

Finally, the analysis did not account for the complex NHANES survey
design, survey weights, or potential repeated participant identifiers.
Consequently, confidence intervals and p-values should be interpreted
cautiously, and the findings should not be generalized to the entire
U.S. population.

### Conclusion

This study examined the association between physical activity frequency
and prevalent diabetes using data from NHANES. Logistic regression
models were fitted to evaluate the unadjusted association and assess how
adjustment for demographic characteristics and BMI influenced the
estimated relationship.

Across all three progressively adjusted models, the estimated odds
ratios were close to one, and no statistically significant associations
were identified. Adjustment for demographic characteristics and BMI did
not substantially alter the estimated association.

Overall, the findings provide insufficient evidence of an association
between the number of physically active days per week and the odds of
prevalent diabetes in the analytical sample. However, these results
should not be interpreted as evidence that physical activity has no
relationship with diabetes, particularly given the substantial
missingness, limitations of exposure measurement, and cross-sectional
study design.

Future research incorporating more comprehensive measures of physical
activity, longitudinal data, and additional potential confounders may
provide a better understanding of the relationship between physical
activity and diabetes.

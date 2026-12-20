# Foodborne illness across season and regions of the US

## Introduction

Foodborne illness represents a significant public health concern in the
United States. Understanding seasonal and geographic variation in
reported outbreaks may help inform disease surveillance and prevention
strategies.

## Research Question

How do reported foodborne illness outbreak rates vary by season and
geographic region in the United States?

The unit of analysis is a state-month, and the outcome is the number of
reported foodborne illness outbreaks within each state-month. The
primary explanatory variables are season and geographic region. State
population size and calendar year are accounted for in the analysis.

## Data Source and Preparation

### Outbreak Data

Outbreak data were obtained from the `waterborne` dataset available in
the `finalproject` R package. The original dataset contained 66,713
outbreak records across six primary transmission modes. Of these, 24,729
(37.1%) were classified as foodborne outbreaks, spanning 1998–2023.

The analysis was restricted to foodborne outbreaks reported within the
50 U.S. states between 2010 and 2019 to align with the available
population estimates. Multistate outbreaks, territories, and the
District of Columbia were excluded. No duplicate outbreak identifiers
were identified.

### Population Data

Annual state population estimates were obtained from the U.S. Census
Bureau’s Population Estimates Program for 2010–2019. These estimates
were incorporated to account for differences in population size across
states and years, allowing for more meaningful comparisons of outbreak
rates.

### Data Cleaning

Of the 24,729 foodborne outbreaks in the original dataset, 8,276 met the
geographic and temporal inclusion criteria. The remaining 16,453 records
(66.5%) were excluded based on the study restrictions.

``` r

data("waterborne", package = "finalproject")

outbreaks <- bind_rows(waterborne)

foodborne <- outbreaks |>
  filter(primary_mode == "Food") |>
  mutate(
    year = as.integer(year),
    month = as.integer(month)
  )

foodborne_clean <- foodborne |>
  filter(
    state %in% state.name,
    year %in% 2010:2019,
    month %in% 1:12
  )

population <- read.csv("state_population.csv")
```

``` r

tibble(
  Stage = c(
    "All reported outbreaks",
    "Foodborne outbreaks",
    "Eligible foodborne outbreaks"
  ),
  Records = c(
    nrow(outbreaks),
    nrow(foodborne),
    nrow(foodborne_clean)
  )
) |>
  kable(caption = "Selection of eligible outbreak records")
```

| Stage                        | Records |
|:-----------------------------|--------:|
| All reported outbreaks       |   66713 |
| Foodborne outbreaks          |   24729 |
| Eligible foodborne outbreaks |    8276 |

Selection of eligible outbreak records {.table .caption-top}

### Construction of the State-Month Dataset

Individual outbreak records were aggregated by state, year, and month. A
complete dataset containing all possible state-month combinations was
constructed, including months with no reported outbreaks. These
observations were assigned an outbreak count of zero to avoid
restricting the analysis to months in which outbreaks occurred.

Months were classified into four seasons: winter (December–February),
spring (March–May), summer (June–August), and fall (September–November).
States were classified into four geographic regions: Northeast, Midwest,
South, and West.

Annual state population estimates were merged with the aggregated
outbreak data by state and year. The final analytical dataset consisted
of 6,000 state-month observations across 50 states and 10 years,
representing 8,276 reported foodborne outbreaks. All state-month
observations were successfully matched to population estimates.

``` r

monthly_counts <- foodborne_clean |>
  count(state, year, month, name = "Outbreak_Count")

state_month <- expand_grid(
  state = state.name,
  year = 2010:2019,
  month = 1:12
) |>
  left_join(
    monthly_counts,
    by = c("state", "year", "month")
  ) |>
  mutate(
    Outbreak_Count = replace_na(Outbreak_Count, 0),
    
    Season = case_when(
      month %in% c(12, 1, 2) ~ "Winter",
      month %in% 3:5 ~ "Spring",
      month %in% 6:8 ~ "Summer",
      month %in% 9:11 ~ "Fall"
    ),
    
    Season = factor(
      Season,
      levels = c("Winter", "Spring", "Summer", "Fall")
    ),
    
    Region = as.character(
      state.region[match(state, state.name)]
    ),
    
    Region = if_else(
      Region == "North Central", "Midwest", Region
    ),
    
    Region = factor(
      Region,
      levels = c("Midwest", "Northeast", "South", "West")
    ),
    
    Date = make_date(year, month, 1)
  ) |>
  left_join(population, by = c("state", "year")) |>
  mutate(
    Rate = Outbreak_Count / Population * 1000000
  )
```

``` r

stopifnot(
  nrow(state_month) == 6000,
  !anyNA(state_month$Population),
  all(state_month$Population > 0),
  sum(state_month$Outbreak_Count) == nrow(foodborne_clean)
)
```

## Exploratory Data Analysis

The mean number of reported outbreaks per state-month was 1.38 (SD =
2.08), with a median of one outbreak and a range of 0–21. Approximately
47% of state-month observations had no reported outbreaks. The variance
(4.34) substantially exceeded the mean (1.38), suggesting potential
overdispersion and motivating further assessment of the suitability of
Poisson regression.

``` r

state_month %>%
  summarise(
    State_Months = n(),
    Total_Outbreaks = sum(Outbreak_Count),
    Mean = mean(Outbreak_Count),
    SD = sd(Outbreak_Count),
    Median = median(Outbreak_Count),
    IQR = IQR(Outbreak_Count),
    Minimum = min(Outbreak_Count),
    Maximum = max(Outbreak_Count),
    Percent_Zero = mean(Outbreak_Count == 0) * 100,
    Variance = var(Outbreak_Count)
  ) %>%
  kable(digits = 2)
```

| State_Months | Total_Outbreaks | Mean | SD | Median | IQR | Minimum | Maximum | Percent_Zero | Variance |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 6000 | 8276 | 1.38 | 2.08 | 1 | 2 | 0 | 21 | 47.03 | 4.34 |

Substantial geographic variation was observed in population-adjusted
foodborne outbreak rates. The Midwest had the highest annual reported
outbreak rate (3.91 outbreaks per million person-years), followed by the
West (3.21), Northeast (2.03), and South (1.73).

The choropleth map further illustrates geographic heterogeneity at the
state level. Population adjustment allows for more meaningful
comparisons across states of different sizes. However, differences in
reported outbreak rates may reflect variation in both underlying
outbreak occurrence and surveillance or reporting practices.

``` r

state_month %>%
  group_by(Region) %>%
  summarise(
    States = n_distinct(state),
    State_Months = n(),
    Total_Outbreaks = sum(Outbreak_Count),
    Mean_Count = mean(Outbreak_Count),
    SD_Count = sd(Outbreak_Count),
    Median_Count = median(Outbreak_Count),
    Percent_Zero = mean(Outbreak_Count == 0) * 100,
    Annual_Rate = sum(Outbreak_Count) /
      (sum(Population) / 12) * 1000000,
    .groups = "drop"
  ) %>%
  kable(digits = 2)
```

| Region | States | State_Months | Total_Outbreaks | Mean_Count | SD_Count | Median_Count | Percent_Zero | Annual_Rate |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| Midwest | 12 | 1440 | 2647 | 1.84 | 2.23 | 1 | 38.54 | 3.91 |
| Northeast | 9 | 1080 | 1134 | 1.05 | 1.48 | 1 | 48.89 | 2.03 |
| South | 16 | 1920 | 2075 | 1.08 | 1.74 | 0 | 52.19 | 1.73 |
| West | 13 | 1560 | 2420 | 1.55 | 2.53 | 1 | 47.24 | 3.21 |

Reported foodborne outbreak rates varied across seasons. Spring had the
highest number of reported outbreaks (2,369) and the highest monthly
population-adjusted rate (0.25 outbreaks per million person-months).
Fall had the lowest number of outbreaks (1,728) and the lowest monthly
rate (0.18 per million person-months).

Seasonal patterns were additionally examined across geographic regions
to explore whether the relationship between season and outbreak
frequency differed geographically. These descriptive patterns motivated
the subsequent assessment of a season-by-region interaction in the
regression analysis.

``` r

state_month %>%
  group_by(Season) %>%
  summarise(
    Total_Outbreaks = sum(Outbreak_Count),
    Mean_Count = mean(Outbreak_Count),
    SD_Count = sd(Outbreak_Count),
    Median_Count = median(Outbreak_Count),
    Monthly_Rate = sum(Outbreak_Count) /
      sum(Population) * 1000000,
    .groups = "drop"
  ) %>%
  kable(digits = 2)
```

| Season | Total_Outbreaks | Mean_Count | SD_Count | Median_Count | Monthly_Rate |
|:-------|----------------:|-----------:|---------:|-------------:|-------------:|
| Winter |            2070 |       1.38 |     2.14 |            1 |         0.22 |
| Spring |            2369 |       1.58 |     2.32 |            1 |         0.25 |
| Summer |            2109 |       1.41 |     2.07 |            1 |         0.22 |
| Fall   |            1728 |       1.15 |     1.74 |            1 |         0.18 |

``` r

state_rates <- state_month %>%
  group_by(state) %>%
  summarise(
    Total_Outbreaks = sum(Outbreak_Count),
    Person_Years = sum(Population) / 12,
    Rate = Total_Outbreaks / Person_Years * 1000000,
    .groups = "drop"
  ) %>%
  mutate(
    Abbreviation = state.abb[match(state, state.name)]
  )
```

``` r

plot_ly(
  data = state_rates,
  type = "choropleth",
  locations = ~Abbreviation,
  locationmode = "USA-states",
  z = ~Rate,
  colorscale = "Blues",
  text = ~paste0(
    state,
    "<br>Total outbreaks: ", Total_Outbreaks,
    "<br>Annual rate per million: ", round(Rate, 2)
  ),
  hoverinfo = "text",
  colorbar = list(title = "Rate per million")
) %>%
  layout(
    title = "Population-Adjusted Foodborne Outbreak Rates",
    geo = list(
      scope = "usa",
      projection = list(type = "albers usa")
    )
  )
```

``` r

season_rates <- state_month %>%
  group_by(Region, Season) %>%
  summarise(
    Total_Outbreaks = sum(Outbreak_Count),
    Rate = sum(Outbreak_Count) /
      sum(Population) * 1000000,
    .groups = "drop"
  )

p1 <- ggplot(
  season_rates,
  aes(
    x = Season,
    y = Rate,
    color = Region,
    group = Region
  )
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_brewer(palette = "Dark2") +
  labs(
    title = "Seasonal Variation in Foodborne Outbreak Rates",
    subtitle = "Population-adjusted rates by geographic region",
    x = NULL,
    y = "Monthly outbreaks per million residents",
    color = "Region"
  ) +
  theme_minimal(base_size = 13)

ggplotly(p1)
```

A heatmap of monthly population-adjusted outbreak rates was constructed
to examine seasonal patterns at a finer temporal resolution. This
visualization allows for the identification of months with relatively
high or low reported outbreak rates within each geographic region and
provides additional insight into patterns that may be obscured when
months are aggregated into seasons.

``` r

month_rates <- state_month %>%
  group_by(Region, month) %>%
  summarise(
    Total_Outbreaks = sum(Outbreak_Count),
    Rate = sum(Outbreak_Count) /
      sum(Population) * 1000000,
    .groups = "drop"
  )

p2 <- ggplot(
  month_rates,
  aes(x = month, y = Region, fill = Rate)
) +
  geom_tile(color = "white", linewidth = 0.8) +
  scale_fill_gradient(
    low = "#FFF5EB",
    high = "#A63603"
  ) +
  scale_x_continuous(
    breaks = 1:12,
    labels = month.abb
  ) +
  labs(
    title = "Monthly and Geographic Variation in Outbreak Rates",
    x = NULL,
    y = NULL,
    fill = "Monthly rate\nper million"
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid = element_blank())

ggplotly(p2)
```

Annual population-adjusted outbreak rates were examined across
geographic regions from 2010 to 2019 to assess temporal variation in
reported outbreaks. Changes over time may reflect differences in
outbreak occurrence, surveillance capacity, or reporting practices.
Calendar year was therefore included as a categorical covariate in the
regression models to account for temporal variation.

``` r

annual_rates <- state_month %>%
  group_by(year, Region) %>%
  summarise(
    Total_Outbreaks = sum(Outbreak_Count),
    Person_Years = sum(Population) / 12,
    Rate = Total_Outbreaks / Person_Years * 1000000,
    .groups = "drop"
  )

p3 <- ggplot(
  annual_rates,
  aes(
    x = year,
    y = Rate,
    color = Region
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_brewer(palette = "Dark2") +
  scale_x_continuous(breaks = 2010:2019) +
  labs(
    title = "Temporal Trends in Foodborne Outbreak Rates",
    subtitle = "Annual population-adjusted rates by region",
    x = "Calendar year",
    y = "Annual outbreaks per million residents",
    color = "Region"
  ) +
  theme_minimal(base_size = 13)

ggplotly(p3)
```

## Statistical Methods

Poisson regression was initially used to evaluate the association
between season, geographic region, and reported foodborne outbreak
rates. Calendar year was included as a categorical covariate, and the
natural logarithm of state population was included as an offset to
account for differences in population size.

Overdispersion was assessed using the Pearson dispersion statistic. A
negative binomial regression model was subsequently fitted to
accommodate potential extra-Poisson variability. An additional negative
binomial model incorporating an interaction between season and
geographic region was fitted to assess potential effect modification.

Model fit was compared using the Akaike Information Criterion (AIC), and
a likelihood ratio test was used to evaluate the contribution of the
interaction terms. Associations were reported as incidence rate ratios
(IRRs) with 95% confidence intervals. Winter and the Midwest were
selected as the reference categories for season and geographic region,
respectively.

``` r

m1 <- glm(
  Outbreak_Count ~ Season + Region + factor(year) +
    offset(log(Population)),
  family = poisson(link = "log"),
  data = state_month
)

dispersion <- sum(
  residuals(m1, type = "pearson")^2
) / df.residual(m1)

m2 <- MASS::glm.nb(
  Outbreak_Count ~ Season + Region + factor(year) +
    offset(log(Population)),
  data = state_month
)

m3 <- MASS::glm.nb(
  Outbreak_Count ~ Season * Region + factor(year) +
    offset(log(Population)),
  data = state_month
)
```

``` r

model_comparison <- tibble(
  Model = c(
    "Poisson",
    "Negative binomial",
    "Negative binomial with interaction"
  ),
  AIC = c(AIC(m1), AIC(m2), AIC(m3))
) |>
  mutate(Delta_AIC = AIC - min(AIC))

kable(
  model_comparison,
  digits = 2,
  caption = "Comparison of candidate regression models"
)
```

| Model                              |      AIC | Delta_AIC |
|:-----------------------------------|---------:|----------:|
| Poisson                            | 16834.80 |    572.17 |
| Negative binomial                  | 16262.63 |      0.00 |
| Negative binomial with interaction | 16268.07 |      5.43 |

Comparison of candidate regression models {.table .caption-top}

``` r

anova(m2, m3, test = "Chisq")
```

    Likelihood ratio tests of Negative Binomial Models

    Response: Outbreak_Count
                                                         Model    theta Resid. df
    1 Season + Region + factor(year) + offset(log(Population)) 2.969449      5984
    2 Season * Region + factor(year) + offset(log(Population)) 2.996607      5975
         2 x log-lik.   Test    df LR stat.   Pr(Chi)
    1       -16228.63
    2       -16216.07 1 vs 2     9 12.56551 0.1832719

The Poisson regression model yielded a Pearson dispersion statistic of
1.563, indicating overdispersion. The negative binomial model was
therefore fitted and demonstrated substantially improved model fit, with
an AIC of 16,262.63 compared with 16,834.80 for the Poisson model.

The inclusion of a season-by-region interaction did not significantly
improve model fit (likelihood ratio test: χ² = 12.57, df = 9, p =
0.183). Furthermore, the interaction model had a higher AIC of
16,268.07.

Based on model fit and parsimony, the main-effects negative binomial
regression model was selected as the final model.

``` r

results <- data.frame(
  Variable = names(coef(m2)),
  IRR = exp(coef(m2)),
  Lower_CI = exp(
    coef(m2) - 1.96 * sqrt(diag(vcov(m2)))
  ),
  Upper_CI = exp(
    coef(m2) + 1.96 * sqrt(diag(vcov(m2)))
  ),
  P_Value = summary(m2)$coefficients[, 4]
)

results %>%
  filter(!grepl("factor", Variable)) %>%
  kable(digits = 4)
```

|                 | Variable        |    IRR | Lower_CI | Upper_CI | P_Value |
|:----------------|:----------------|-------:|---------:|---------:|--------:|
| (Intercept)     | (Intercept)     | 0.0000 |   0.0000 |   0.0000 |  0.0000 |
| SeasonSpring    | SeasonSpring    | 1.1506 |   1.0627 |   1.2458 |  0.0005 |
| SeasonSummer    | SeasonSummer    | 1.0499 |   0.9687 |   1.1380 |  0.2358 |
| SeasonFall      | SeasonFall      | 0.8472 |   0.7794 |   0.9209 |  0.0001 |
| RegionNortheast | RegionNortheast | 0.5476 |   0.5007 |   0.5988 |  0.0000 |
| RegionSouth     | RegionSouth     | 0.4389 |   0.4074 |   0.4729 |  0.0000 |
| RegionWest      | RegionWest      | 0.9255 |   0.8573 |   0.9991 |  0.0473 |

``` r

results %>%
  filter(grepl("^Season|^Region", Variable)) %>%
  mutate(
    P_Value = format.pval(
      P_Value,
      digits = 3,
      eps = 0.0001
    )
  ) %>%
  knitr::kable(
    digits = 3,
    row.names = FALSE,
    col.names = c(
      "Variable",
      "IRR",
      "Lower 95% CI",
      "Upper 95% CI",
      "P-value"
    ),
    caption = "Adjusted negative binomial regression results"
  )
```

| Variable        |   IRR | Lower 95% CI | Upper 95% CI | P-value  |
|:----------------|------:|-------------:|-------------:|:---------|
| SeasonSpring    | 1.151 |        1.063 |        1.246 | 0.000542 |
| SeasonSummer    | 1.050 |        0.969 |        1.138 | 0.235809 |
| SeasonFall      | 0.847 |        0.779 |        0.921 | \< 1e-04 |
| RegionNortheast | 0.548 |        0.501 |        0.599 | \< 1e-04 |
| RegionSouth     | 0.439 |        0.407 |        0.473 | \< 1e-04 |
| RegionWest      | 0.925 |        0.857 |        0.999 | 0.047276 |

Adjusted negative binomial regression results {.table .caption-top}

``` r

forest_data <- results %>%
  filter(grepl("^Season|^Region", Variable)) %>%
  mutate(
    Group = if_else(
      grepl("^Season", Variable),
      "Season (Reference: Winter)",
      "Region (Reference: Midwest)"
    ),
    Variable = gsub("^Season|^Region", "", Variable),
    Significant = P_Value < 0.05
  )

p4 <- ggplot(
  forest_data,
  aes(x = IRR, y = Variable, color = Significant)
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
      yend = Variable
    ),
    linewidth = 1
  ) +
  geom_point(size = 3.5) +
  facet_grid(
    Group ~ .,
    scales = "free_y",
    space = "free_y"
  ) +
  scale_color_manual(
    values = c("TRUE" = "#168579", "FALSE" = "gray60")
  ) +
  labs(
    title = "Factors Associated with Foodborne Outbreak Rates",
    subtitle = "Adjusted rate ratios with 95% confidence intervals",
    x = "Incidence Rate Ratio",
    y = NULL,
    color = "Statistically significant"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

ggplotly(p4)
```

### **Association between season and foodborne illness outbreaks**

After accounting for geographic region, calendar year, and state
population size, the rate of reported foodborne illness outbreaks was
significantly higher during spring compared with winter (IRR = 1.151,
95% CI: 1.063–1.246, p = 0.0005). Conversely, fall was associated with a
15.3% lower rate of reported outbreaks compared with winter (IRR =
0.847, 95% CI: 0.779–0.921, p = 0.0001). No statistically significant
difference was observed between summer and winter.

### **Association between geographic region and foodborne illness outbreaks**

After accounting for season, calendar year, and state population size,
all three geographic regions had significantly lower reported outbreak
rates compared with the Midwest. The largest difference was observed in
the South, which had a 56.1% lower reported outbreak rate (IRR = 0.439,
95% CI: 0.407–0.473). The Northeast and West had 45.2% and 7.5% lower
reported outbreak rates, respectively.

These geographic differences may reflect variation in actual outbreak
frequency, surveillance infrastructure, or reporting practices across
states.

## Limitations

Several limitations should be considered when interpreting these
findings. First, the analysis relies on reported foodborne outbreaks
rather than all occurring outbreaks. Differences in surveillance
capacity, outbreak detection, and reporting practices across states may
contribute to the observed geographic variation.

Second, the analysis was conducted at the state-month level.
Consequently, the observed associations cannot be used to draw
conclusions about individual-level risk of foodborne illness.

Third, although population size and calendar year were accounted for,
other potentially relevant factors, including temperature, food
consumption patterns, tourism, and food safety regulations, were not
included.

Fourth, multistate outbreaks were excluded because they could not be
attributed to a single state. This may result in an incomplete
representation of the overall burden of foodborne outbreaks.

Finally, repeated observations within states may be correlated, and
state-months with no recorded outbreaks were assumed to represent months
with no reported outbreaks. These assumptions may affect statistical
inference and interpretation.

## Conclusion

This study evaluated seasonal and geographic variation in reported
foodborne illness outbreaks across the United States between 2010 and
2019. Population-adjusted outbreak rates varied across seasons and
geographic regions, with the highest descriptive rates observed during
spring and in the Midwest.

Negative binomial regression identified higher reported outbreak rates
during spring and lower rates during fall relative to winter. Geographic
differences persisted after accounting for season, calendar year, and
population size. The interaction model did not provide sufficient
evidence that seasonal associations differed across geographic regions.

These findings highlight the importance of considering both seasonal and
geographic factors in foodborne illness surveillance. Future research
incorporating environmental conditions, pathogen-specific information,
and differences in surveillance practices may help explain the observed
variation and inform targeted prevention strategies.

# finalproject

# Exploring Public Health Through Statistical Modeling

BST 260: Introduction to Data Science — Fall 2026

## Welcome!

This project explores two public health research questions through
statistical modeling, exploratory data analysis, and data visualization.
Using publicly available health and surveillance data, these analyses
investigate patterns in chronic disease and foodborne illness to better
understand factors associated with population health outcomes.

The project demonstrates the application of reproducible data science
methods, including data cleaning, visualization, logistic regression,
and negative binomial regression, to real-world public health questions.

## Project 1: Physical Activity and Diabetes

Does the frequency of physical activity relate to the odds of diabetes?

Using data from the National Health and Nutrition Examination Survey
(NHANES), this analysis investigates the association between the number
of days an individual engages in physical activity per week and diabetes
status. Logistic regression models are used to examine this relationship
while accounting for demographic characteristics and body mass index
(BMI).

The analysis did not identify a statistically significant association
between physical activity frequency and diabetes status in the primary
models.

## Project 2: Seasonal and Geographic Patterns of Foodborne Illness

How does the frequency of reported foodborne illness outbreaks vary
across seasons and geographic regions in the United States?

Using foodborne illness surveillance data and U.S. Census population
estimates, this analysis examines seasonal and regional differences in
reported outbreaks. Negative binomial regression models are used to
account for overdispersion, population size, and temporal trends.

The analysis identified significant seasonal and regional differences in
reported outbreak rates, highlighting the importance of geographic and
temporal factors in foodborne illness surveillance.

## Data Sources

- [National Health and Nutrition Examination Survey
  (NHANES)](https://www.cdc.gov/nchs/nhanes/)
- [CDC National Outbreak Reporting System
  (NORS)](https://www.cdc.gov/nors/)
- [U.S. Census Bureau Population
  Estimates](https://www.census.gov/programs-surveys/popest.html)

## Reproducibility

All analyses were conducted in R, with source code, statistical methods,
visualizations, and interpretations provided within the individual
project articles. This website was developed using pkgdown and is hosted
through GitHub Pages.

## Acknowledgments

This project was completed as part of BST 260 at the Harvard T.H. Chan
School of Public Health under the instruction of Dr. Vincent Carey.

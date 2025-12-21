# Econometric-Analysis-of-Life-Expectancy-Determinants
Project Overview
This comprehensive econometric analysis investigates the key determinants of life expectancy across 129 countries in 2015. Using multiple linear regression with robust diagnostic validation, the study quantifies the impact of health indicators, economic factors, and demographic variables on national life expectancy.

Core Research Question
What statistical relationship exists between a country's life expectancy and its rates of infant mortality, hepatitis B immunization, adult BMI, under-five mortality, HIV prevalence, GDP per capita, and total population?

Methodology
Data Sources: WHO, UN, World Bank (2015 cross-sectional data)

Statistical Techniques: Multiple linear regression with logarithmic and quadratic transformations

Model Validation: Mallow's Cp selection, bootstrap confidence intervals, influence diagnostics

Robustness Checks: Multicollinearity tests (VIF < 2.05), normality assessments, outlier detection

Key Findings
Strongest Determinant: HIV prevalence shows the most substantial negative effect (β = -3.42, p < 2e-16)

Economic Impact: GDP per capita demonstrates significant positive relationship (β = 0.79, p = 0.0005)

Model Performance: Final model explains 82.01% of global life expectancy variation (Adj. R² = 0.8109)

Methodological Insight: Removal of 4 influential observations improved model reliability and eliminated false significance

Technical Implementation
Language: R (Statistical Computing)

Key Packages: stats, car, boot, ggplot2

Analysis Steps: Data cleaning → Transformation → Model specification → Diagnostics → Validation → Interpretation

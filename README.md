---
title: "BIO2105: Chapter 9 — Regression Analysis"
output:
  html_document:
    keep_md: true
---

# BIO2105: Chapter 9 — Regression Analysis
## Student Information
* **Students:** Avila, Kristhea Andrey R. | Cataggatan, Cedrick A. | Chang, Jolin Sophia L. | Foja, Kurt Rommel R. | Idio, Aliyah Chloe M.
* **Course:** BIO2105 - Biostatistics


## Assessment Title

* Chapter 9 — Regression Analysis


## Dataset Source

**Dataset 1: Black Cherry Trees**

Dataset: trees

Source: Built-in R Datasets package

Observations: 31 felled black cherry trees

Variables:

- Girth – Tree girth in inches (predictor variable)

- Height – Tree height in feet

- Volume – Timber volume in cubic feet (response variable)


**Dataset 2: American Women Height and Weight**

Dataset: women

Source: Built-in R Datasets package

Observations: 15 average height and weight measurements

Population described: American women aged 30–39

Variables:

- height – Height in inches (predictor variable)

- weight – Weight in pounds (response variable)


Both datasets are available directly in R and do not require separate external downloads.


## Research Questions

This assessment applies correlation analysis and simple linear regression to investigate relationships between variables in two datasets.

Specifically, it addresses the following questions:

1. **Black Cherry Trees – Correlation Analysis:** Is there a statistically significant linear relationship between tree girth and timber volume, as measured by Pearson's correlation coefficient?

2. **Black Cherry Trees – Simple Linear Regression:** To what extent can tree girth predict timber volume, and how much of the variation in timber volume is explained by the regression model?

3. **Black Cherry Trees – Regression Inference:** Is the regression slope statistically significant, and how do confidence intervals for the mean response differ from prediction intervals for individual trees?

4. **American Women – Simple Linear Regression:** Does height significantly predict average weight among American women aged 30–39, and how well does the fitted linear model explain variations in weight?

5. **American Women – ANOVA and Sum of Squares:** Does the regression model significantly explain variations in average weight, and can the total sum of squares be decomposed into regression and error components?

6. **American Women – Residual Diagnostics:** Does the fitted linear regression model satisfy the assumptions of linearity, constant variance, and normality of residuals?


## Software Used
* **RStudio**


## Brief Description of the Analysis
This project applies correlation analysis, simple linear regression, and residual diagnostics to two built-in R datasets.

For the `trees` dataset, Pearson's correlation coefficient is calculated using both the built-in cor() function and the manual standardized average product formula. A correlation significance test is performed using cor.test(). A simple linear regression model is then fitted using lm() to determine whether tree girth predicts timber volume. The analysis also examines the regression coefficients, coefficient of determination ($R^2$), slope significance, confidence intervals, and prediction intervals.

For the `women` dataset, a simple linear regression model is fitted to investigate the relationship between height and average weight. The analysis includes an ANOVA table, manual verification of the sum-of-squares decomposition, and verification of the relationship between the F-statistic and the squared t-statistic. Residual diagnostic plots are also examined to evaluate linearity, homoscedasticity, and normality.

The project demonstrates the application of statistical methods in examining relationships between variables and evaluating the suitability of linear regression models.


## Repository Guide

BIO2105-Regression-Analysis/

│

├── README.md

├── BIO2105_Regression_Analysis.R

├── BIO2105_Regression_Analysis.Rmd

└── BIO2105_Regression_Analysis.html


## Instructions to Reproduce the Analysis

1. Clone or download the repository.

2. Open BIO2105_Regression_Analysis.Rmd in RStudio.

3. Ensure that the required packages are installed: 

`install.packages(c("knitr", "rmarkdown"))`

4. Open the R Markdown file and click Knit.

The HTML report will be generated containing the analysis, statistical results, visualizations, and interpretations.

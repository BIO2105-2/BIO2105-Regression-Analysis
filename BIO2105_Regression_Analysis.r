#' ---
#' title: "FA 12: Formative Assessment 12"
#' subtitle: "Correlation, Simple Linear Regression, and Residual Diagnostics (30 Points)"
#' author: "Student Name: Avila, Kristhea Andrey R. | Cataggatan, Cedrick A. | Chang, Jolin Sophia L. | Foja, Kurt Rommel R. | Idio, Aliyah Chloe M. | Section: 5"
#' date: "`r Sys.Date()`"
#' output:
#'   html_document:
#'     toc: true
#'     toc_float: true
#'     theme: flatly
#'     highlight: tango
#' ---
#' 
#' <style>
#' body {
#'   text-align: justify;
#' }
#' </style>
#' 
#' 
## ----setup, include=FALSE------------------------------------------------------------------------------------------------------------------------------------------
knitr::opts_chunk$set(
  echo = TRUE,
  warning = FALSE,
  message = FALSE,
  fig.width = 7,
  fig.height = 5
)

#' 
#' ------------------------------------------------------------------------
#' 
#' # Part I: Black Cherry Trees Dataset (`trees`) — 18 Points
#' 
#' The built-in `trees` dataset contains measurements of diameter (`Girth`, in inches at 4 ft 6 in above ground), `Height` (in feet), and timber `Volume` (in cubic feet) for $n = 31$ felled black cherry trees. Here, we investigate whether tree girth ($x$) can predict timber volume ($y$).
#' 
#' ### Task 1: Variable Roles & Data Exploration (2 Points)
#' 
#' - **Goal:** Inspect the dataset structure and define the predictor ($x$) and response ($y$) variables.
#' 
## ----part1-task1---------------------------------------------------------------------------------------------------------------------------------------------------
# Load built-in dataset
data(trees)

# Inspect first few rows, structure, and summary statistics
head(trees)
str(trees)
summary(trees[, c("Girth", "Volume")])

#' 
#' **Interpretation (Task 1):**
#' 
#' - In the `trees` dataset, Girth (in inches) is the predictor ($x$) variable, while Volume (in cubic feet) is the response ($y$) variable.
#' 
#' - In correlation analysis, the roles of $x$ and $y$ are exchangeable (and by definition, symmetric) as this form of analysis checks whether there is association between the two variables. On the contrary, $x$ and $y$ variables in regression analysis not symmetric as this aims to predict what kind of response would be induced by the predictor variable, therefore each variable has a defined role.
#' 
#' ------------------------------------------------------------------------
#' 
#' ### Task 2: Scatter Plot with Fitted Regression Line (3 Points)
#' 
#' - **Goal:** Visualize the linear relationship between `Girth` ($x$) and `Volume` ($y$) and overlay the Ordinary Least Squares (OLS) regression line.
#' 
## ----part1-task2---------------------------------------------------------------------------------------------------------------------------------------------------
# Fit simple linear regression model
tree_model <- lm(Volume ~ Girth, data = trees)

# Create scatter plot with OLS regression line
plot(trees$Girth, trees$Volume,
     xlab = "Tree Girth (inches)",
     ylab = "Timber Volume (cubic feet)",
     main = "Black Cherry Trees: Girth vs. Timber Volume (n = 31)",
     pch = 19, col = "steelblue", cex = 1.2)

grid(col = "gray80")
abline(tree_model, col = "darkorange", lwd = 2)

legend("topleft",
       legend = c("Observed Trees", "OLS Regression Line"),
       pch = c(19, NA),
       lty = c(NA, 1),
       col = c("steelblue", "darkorange"),
       lwd = c(NA, 2))

#' 
#' **Interpretation (Task 2):**
#' 
#' - The relationship between Timber Volume (in cubic feet) and Tree Girth (inches) appeared to form an upward linear trendline, which implied that timber volume is directly proportional to the tree's girth. Upon inspection of where the data from Observed Trees fall into, it appeared that each observation were closely concentrated within the trendline, hence there is a strong linear relationship between the two variables.
#' 
#' ------------------------------------------------------------------------
#' 
#' ### Task 3: Pearson's Correlation Coefficient ($r$) — Built-in vs. Manual Formula (3 Points)
#' 
#' - **Goal:** Compute Pearson's $r$ using `cor()`, verify it manually using the standardized average product formula, and test for statistical significance using `cor.test()`.
#' 
#' $$r = \frac{1}{n-1}\sum_{i=1}^{n}\left(\frac{x_i - \bar{x}}{s_x}\right)\left(\frac{y_i - \bar{y}}{s_y}\right)$$
#' 
## ----part1-task3---------------------------------------------------------------------------------------------------------------------------------------------------
# Built-in Pearson correlation
r_builtin <- cor(trees$Girth, trees$Volume)
print(paste("Built-in correlation r =", round(r_builtin, 4)))

# Manual calculation using standardized units
n <- nrow(trees)
x_bar <- mean(trees$Girth)
y_bar <- mean(trees$Volume)
s_x <- sd(trees$Girth)
s_y <- sd(trees$Volume)

r_manual <- (1 / (n - 1)) * sum(((trees$Girth - x_bar) / s_x) * ((trees$Volume - y_bar) / s_y))
print(paste("Manual correlation r   =", round(r_manual, 4)))

# Significance test for correlation
cor.test(trees$Girth, trees$Volume)

#' 
#' **Interpretation (Task 3):**
#' 
#' - Based on the Pearson correlation analysis, it was found that the relationship between timber volume and tree girth incurred a $t(29)$ = 20.478, with a $p$-value < 0.001 and a Pearson correlation coefficient of 0.9671 based on both manual and built-in Pearson correlation calculations. Based on the presented values, there was a statistically significant positive correlation between timber volume and tree girth.
#' 
#' ------------------------------------------------------------------------
#' 
#' ### Task 4: Invariance Under Linear Transformation (2 Points)
#' 
#' - **Goal:** Verify the theorem $r(cx + d, ay + b) = r(x, y)$ for $c > 0, a > 0$ by converting `Girth` from inches to centimeters ($1\text{ in} = 2.54\text{ cm}$) and `Volume` from cubic feet to liters ($1\text{ ft}^3 = 28.3168\text{ L}$).
#' 
## ----part1-task4---------------------------------------------------------------------------------------------------------------------------------------------------
# Convert units (linear scaling with positive constants)
girth_cm <- 2.54 * trees$Girth
volume_L <- 28.3168 * trees$Volume

# Compare correlation before and after unit conversion
r_metric <- cor(girth_cm, volume_L)

print(paste("Original r (in, ft^3):", round(r_builtin, 4)))
print(paste("Metric r   (cm, L)   :", round(r_metric, 4)))
print(paste("Absolute difference  :", abs(r_builtin - r_metric)))

#' 
#' **Interpretation (Task 4):**
#' 
#' - Changing measurement units does not change the correlation coefficient \(r\) because \(r\) is computed from standardized \(z\)-scores, which cancels out all units and leaves a dimensionless measure of linear association. However, the regression slope \(b_{1}\) is not invariant under unit conversion. Because \(b_1 = r\left(\frac{s_y}{s_x}\right)\) carries the units of \(y\) per unit of \(x\), rescaling either variable changes its standard deviation and proportionally changes the value of the slope.
#' 
#' ------------------------------------------------------------------------
#' 
#' ### Task 5: Simple Linear Regression Estimation & Centroid Property (3 Points)
#' 
#' - **Goal:** Extract the OLS estimates $b_0$ and $b_1$, verify $b_1 = r \cdot (s_y / s_x)$, and confirm that the regression line passes through the centroid $(\bar{x}, \bar{y})$.
#' 
## ----part1-task5---------------------------------------------------------------------------------------------------------------------------------------------------
# Extract model coefficients
coeffs <- coef(tree_model)
b0 <- coeffs[1]
b1 <- coeffs[2]
print(coeffs)

# Verify slope relationship with r: b1 = r * (s_y / s_x)
b1_from_r <- r_builtin * (s_y / s_x)
print(paste("Slope from lm()        :", round(b1, 4)))
print(paste("Slope from r*(s_y/s_x) :", round(b1_from_r, 4)))

# Verify regression line passes through (x_bar, y_bar)
y_hat_at_xbar <- b0 + b1 * x_bar
print(paste("Sample mean y_bar      :", round(y_bar, 4)))
print(paste("Predicted y at x_bar   :", round(y_hat_at_xbar, 4)))

#' 
#' **Interpretation (Task 5):**
#' 
#' - The fitted regression equation $\hat{y} = -36.9435 + 5.0659x$.
#' 
#' - In the context of black cherry trees, a linear regression slope ($b_1$) of 5.0659 indicated that the tree grows 5.0659 cubic feet in timber volume for every inch of tree girth it grew. The intercept ($b_0$) indicates the response value $y$ if predictor value $x$ is zero, and since it is impossible for a tree to have a girth of 0 inches and the fact that there were no observation in the dataset that incurred said value, the $b_0$ of -36.9435 did not hold a physically meaningful interpretation in such context.
#' 
#' ------------------------------------------------------------------------
#' 
#' ### Task 6: Coefficient of Determination ($R^2$) (2 Points)
#' 
#' - **Goal:** Compute $R^2$ from the model summary and verify that $R^2 = r^2$ in simple linear regression.
#' 
## ----part1-task6---------------------------------------------------------------------------------------------------------------------------------------------------
r_squared <- summary(tree_model)$r.squared
print(paste("R-squared from summary():", round(r_squared, 4)))
print(paste("r^2 from correlation   :", round(r_builtin^2, 4)))

#' 
#' **Interpretation (Task 6):**
#' 
#' - The coefficient of determination is \(R^2 = 0.9353\) (or 93.53%), which confirms that \(R^{2}\) equals the squared Pearson correlation coefficient (\(r^2 = 0.93532\)) in simple linear regression. This value indicates that approximately 93.53% of the total variation in timber volume is explained by its linear relationship with tree girth. The remaining 6.47% of the variation is left unexplained and is attributable to other factors not accounted for in this simple model, such as tree height or natural biological variability.
#' 
#' 
#' ------------------------------------------------------------------------
#' 
#' ### Task 7: Inference for Slope & Confidence vs. Prediction Intervals (3 Points)
#' 
#' - **Goal:** Test $H_0: \beta_1 = 0$, compute the 95% confidence interval for $\beta_1$, and compare 95% confidence intervals (for mean response) against 95% prediction intervals (for individual trees) at `Girth = c(10, 14, 18)` inches.
#' 
## ----part1-task7---------------------------------------------------------------------------------------------------------------------------------------------------
# Full regression summary and 95% CI for parameters
summary(tree_model)
confint(tree_model, level = 0.95)

# New girth values for prediction
new_trees <- data.frame(Girth = c(10, 14, 18))

# 95% Confidence Interval for MEAN volume
ci_mean <- predict(tree_model, newdata = new_trees, interval = "confidence", level = 0.95)
print("95% Confidence Intervals (Mean Response):")
print(round(ci_mean, 3))

# 95% Prediction Interval for INDIVIDUAL tree volume
pi_indiv <- predict(tree_model, newdata = new_trees, interval = "prediction", level = 0.95)
print("95% Prediction Intervals (Individual Response):")
print(round(pi_indiv, 3))

#' 
#' **Interpretation (Task 7):**
#' 
#' - The Full Regression Summary for the slope $\beta_1$ presented a $t(29)$ = 20.48, and a $p$-value < 0.001, with a 95% confidence interval of \([4.560, 5.572]\) cubic feet per inch. Since $p$-value < 0.001 and the 95% confidence interval does not include a zero value, the null hypothesis was rejected. Therefore, there is a statistically significant evidence of a positive linear relationship between tree girth and timber volume.
#' 
#' - At a girth of \(14\) inches (where the fitted timber volume is \(33.979\) cubic feet), the 95% confidence interval for the mean response is \([32.371, 35.586]\) with a total width of \(3.215\) cubic feet, whereas the 95% prediction interval for an individual response is \([25.135, 42.822]\) with a total width of \(17.687\) cubic feet. The prediction interval is therefore \(14.472\) cubic feet wider (roughly \(5.5\) times wider) than the confidence interval. Mathematically, this occurs because a confidence interval only accounts for the uncertainty in estimating the population mean regression line, \(\text{SE}_{\text{CI}} = s_e \sqrt{\frac{1}{n} + \frac{(x_0 - \bar{x})^2}{\sum (x_i - \bar{x})^2}}\), while a prediction interval must also account for the irreducible random scatter (\(\varepsilon \)) of a single future observation around that line by adding an extra \(1\) under the radical: \(\text{SE}_{\text{PI}} = s_e \sqrt{1 + \frac{1}{n} + \frac{(x_0 - \bar{x})^2}{\sum (x_i - \bar{x})^2}}\). Adding this full residual variance (\(s_e^2 = 4.252^2\)) to the standard error substantially increases the margin of error and produces a much wider interval.
#' 
#' ------------------------------------------------------------------------
#' 
#' # Part II: American Women Height & Weight Dataset (`women`) — 12 Points
#' 
#' The built-in `women` dataset provides average weights (`weight`, in lbs) for American women aged 30–39 across $n = 15$ discrete heights (`height`, in inches, from 58 to 72 inches). We fit a simple linear regression predicting `weight` ($y$) from `height` ($x$) and evaluate model assumptions.
#' 
#' ### Task 8: Model Fitting & Scatter Plot (3 Points)
#' 
#' - **Goal:** Fit `lm(weight ~ height, data = women)`, inspect the model summary, and plot the data with the fitted line.
#' 
## ----part2-task8---------------------------------------------------------------------------------------------------------------------------------------------------
data(women)
head(women)

women_model <- lm(weight ~ height, data = women)
summary(women_model)

plot(women$height, women$weight,
     xlab = "Height (inches)",
     ylab = "Weight (lbs)",
     main = "American Women (Ages 30-39): Height vs. Weight (n = 15)",
     pch = 19, col = "steelblue", cex = 1.2)
grid(col = "gray80")
abline(women_model, col = "darkorange", lwd = 2)
legend("topleft",
       legend = c("Observed Data", "OLS Regression Line"),
       pch = c(19, NA), lty = c(NA, 1),
       col = c("steelblue", "darkorange"), lwd = c(NA, 2))

#' 
#' **Interpretation (Task 8):**
#' 
#' - The fitted regression equation is $\hat{y}$= -87.5167 + 3.4500x, and the coefficient of determination $R^2$ = 0.991, indicating that 99.1% of the variation in average weight across these height groups is explained by the linear relationship with height. The $p$-value for the slope is $1.0910^{-14}$ where $t(13)$ = 37.85, which is well below 0.05, showing a significant positive linear association ($b_1$ = 3.45 lbs/inch). Based only on $R^2$ and the scatter plot, the linear fit appears very strong because the data points closely follow the upward-sloping line and height accounts for 99.1% of the variation in average weight.
#' 
#' ------------------------------------------------------------------------
#' 
#' ### Task 9: ANOVA Table & Sum of Squares Decomposition (4 Points)
#' 
#' - **Goal:** Generate the ANOVA table via `anova()` and manually verify the sum-of-squares identity:
#' 
#' $$SS_{\text{Total}} = SS_{\text{Regression}} + SS_{\text{Error}}$$
#' 
## ----part2-task9---------------------------------------------------------------------------------------------------------------------------------------------------
# Built-in ANOVA table
anova(women_model)

# Manual sum of squares calculation using fitted() and residuals()
y_obs  <- women$weight
y_hat  <- fitted(women_model)
res    <- residuals(women_model)
y_mean <- mean(y_obs)

ss_total <- sum((y_obs - y_mean)^2)
ss_reg   <- sum((y_hat - y_mean)^2)
ss_error <- sum(res^2)

print(paste("SS_Total             :", round(ss_total, 4)))
print(paste("SS_Reg               :", round(ss_reg, 4)))
print(paste("SS_Error             :", round(ss_error, 4)))
print(paste("SS_Reg + SS_Error    :", round(ss_reg + ss_error, 4)))
print(paste("R^2 = SS_Reg/SS_Total:", round(ss_reg / ss_total, 6)))

#' 
#' **Interpretation (Task 9):**
#' 
#' - Based on the ANOVA table, it was reported that $SS_{\text{Reg}}$ = 3332.7, $SS_{\text{Error}}$ = 30.2333, $SS_{\text{Total}}$ = 3362.9333, and the $F$-statistic = 1433. The square of the slope t-statistic should be equal to the value of the ANOVA $F$-statistic in order to be verified. The value of t-statistic is 37.85, when squared is equal to 1433. Thus, the relationship $F = t^2$ is verified.
#' 
#' 
#' ------------------------------------------------------------------------
#' 
#' ### Task 10: Residual Diagnostics & Assumption Checking (5 Points)
#' 
#' - **Goal:** Inspect the **Residuals vs. Fitted** plot and the **Normal Q–Q** plot to check linearity, constant variance (homoscedasticity), and normality of residuals.
#' 
## ----part2-task10, fig.height=6------------------------------------------------------------------------------------------------------------------------------------
# 2x2 standard R diagnostic panel
par(mfrow = c(2, 2))
plot(women_model)
par(mfrow = c(1, 1))

# Dedicated Residuals vs. Fitted plot with zero reference line
plot(fitted(women_model), residuals(women_model),
     xlab = "Fitted Values (lbs)",
     ylab = "Residuals (lbs)",
     main = "Residuals vs. Fitted Values (women_model)",
     pch = 19, col = "steelblue", cex = 1.2)
grid(col = "gray80")
abline(h = 0, col = "red", lty = 2, lwd = 2)

#' 
#' **Interpretation (Task 10):**
#' 
#' - **Linearity & Constant Variance:** The visible patterns in the Residuals vs. Fitted plot forms a U-shaped curve rather than having a random scattered plot around the zero line, this may result into a violated Linearity assumption. Even though  $R^2$ >0.99, the systematic U-shaped pattern implies that it may not be a truly linear plot (nonlinearity), because $R^2$ does not entirely validate regression assumptions and the plot could also be a violation to constant variance assumption. 
#' 
#' - **Normality:** The plots on the Normal Q–Q plot shows that most of the residuals closely follow the diagonal reference line, indicating a normal distribution plot. Although, at the tail ends of the plot, slight stray points can be observed indicating potential outliers.
#' 
#' 
#' - **Conclusion:** A high $R^2$ only measures how much variance the line explains and not whether a straight line actually fits the underlying pattern of the data. Even a curved dataset can produce a high $R^2$ when fit with a straight line, leaving behind systematic errors, meaning it does not guarantee that all its assumptions are satisfied. It does not necessarily mean that the relationship between the two variables is truly linear or that the model’s residuals meet the assumptions of normality, independence, and constant variance. To better describe weight as a function of height, a quadratic or polynomial term may be used. This is because it can account for possible curvature in the data. By adding a squared height term, the model can capture a nonlinear pattern that a simple linear model might overlook. 
#' 
#' 
#' ------------------------------------------------------------------------

# BIO2105 FA 12: Correlation and Simple Linear Regression
# Run this complete script in RStudio.

# PART I: BLACK CHERRY TREES
data(trees)
head(trees)
str(trees)
summary(trees[, c("Girth", "Volume")])

tree_model <- lm(Volume ~ Girth, data = trees)
summary(tree_model)

# Scatter plot and OLS line
plot(trees$Girth, trees$Volume,
     xlab = "Tree Girth (inches)", ylab = "Timber Volume (cubic feet)",
     main = "Black Cherry Trees: Girth vs. Timber Volume (n = 31)",
     pch = 19, col = "steelblue")
grid(col = "gray80")
abline(tree_model, col = "darkorange", lwd = 2)
legend("topleft", c("Observed trees", "OLS regression line"),
       pch = c(19, NA), lty = c(NA, 1),
       col = c("steelblue", "darkorange"), lwd = c(NA, 2))

# Pearson correlation: built-in and manual
r_builtin <- cor(trees$Girth, trees$Volume)
n <- nrow(trees)
x_bar <- mean(trees$Girth)
y_bar <- mean(trees$Volume)
s_x <- sd(trees$Girth)
s_y <- sd(trees$Volume)
r_manual <- sum(((trees$Girth - x_bar) / s_x) *
                ((trees$Volume - y_bar) / s_y)) / (n - 1)
r_builtin
r_manual
cor.test(trees$Girth, trees$Volume)

# Unit conversion and correlation invariance
girth_cm <- 2.54 * trees$Girth
volume_L <- 28.3168 * trees$Volume
cor(girth_cm, volume_L)

# Regression coefficients, slope identity, centroid
coef(tree_model)
b0 <- coef(tree_model)[1]
b1 <- coef(tree_model)[2]
b1_from_r <- r_builtin * (s_y / s_x)
b1_from_r
c(mean_volume = y_bar, fitted_at_mean_girth = b0 + b1 * x_bar)

# R-squared
summary(tree_model)$r.squared
r_builtin^2

# Slope test and confidence interval
confint(tree_model, level = 0.95)
summary(tree_model)$coefficients

# Required prediction at Girth = 14
at_14 <- data.frame(Girth = 14)
predict(tree_model, newdata = at_14,
        interval = "confidence", level = 0.95)
predict(tree_model, newdata = at_14,
        interval = "prediction", level = 0.95)

# Additional predictions from starter template
new_trees <- data.frame(Girth = c(10, 14, 18))
predict(tree_model, newdata = new_trees,
        interval = "confidence", level = 0.95)
predict(tree_model, newdata = new_trees,
        interval = "prediction", level = 0.95)

# PART II: AMERICAN WOMEN HEIGHT AND WEIGHT
data(women)
head(women)
women_model <- lm(weight ~ height, data = women)
summary(women_model)

plot(women$height, women$weight,
     xlab = "Height (inches)", ylab = "Weight (pounds)",
     main = "American Women: Height vs. Weight (n = 15)",
     pch = 19, col = "steelblue")
grid(col = "gray80")
abline(women_model, col = "darkorange", lwd = 2)
legend("topleft", c("Observed data", "OLS regression line"),
       pch = c(19, NA), lty = c(NA, 1),
       col = c("steelblue", "darkorange"), lwd = c(NA, 2))

# ANOVA and sums of squares
women_anova <- anova(women_model)
women_anova
y_obs <- women$weight
y_hat <- fitted(women_model)
res <- residuals(women_model)
y_mean <- mean(y_obs)
ss_total <- sum((y_obs - y_mean)^2)
ss_reg <- sum((y_hat - y_mean)^2)
ss_error <- sum(res^2)
c(SS_Regression = ss_reg, SS_Error = ss_error,
  SS_Total = ss_total, SS_Reg_plus_Error = ss_reg + ss_error,
  R_squared_from_SS = ss_reg / ss_total)
f_anova <- women_anova$`F value`[1]
t_slope <- coef(summary(women_model))["height", "t value"]
c(F_statistic = f_anova, t_squared = t_slope^2)

# Residual diagnostic plots
par(mfrow = c(2, 2))
plot(women_model)
par(mfrow = c(1, 1))

plot(fitted(women_model), residuals(women_model),
     xlab = "Fitted Values (pounds)", ylab = "Residuals (pounds)",
     main = "Residuals vs. Fitted Values",
     pch = 19, col = "steelblue")
grid(col = "gray80")
abline(h = 0, col = "red", lty = 2, lwd = 2)

qqnorm(rstandard(women_model),
       main = "Normal Q-Q Plot of Standardized Residuals",
       pch = 19, col = "steelblue")
qqline(rstandard(women_model), col = "red", lwd = 2)

# Optional comparison model to explore curvature (not a replacement
# unless its fit and diagnostics are evaluated).
women_quadratic <- lm(weight ~ height + I(height^2), data = women)
summary(women_quadratic)
anova(women_model, women_quadratic)

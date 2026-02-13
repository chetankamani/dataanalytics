before <- c(
  56, 47, 49, 37, 38, 60, 50,
  43, 43, 59, 50, 56, 54, 58
)

after <- c(
  53, 21, 32, 49, 45, 38, 44, 33, 32, 43,
  53, 46, 36, 48, 39, 35, 37, 36, 39, 45
)

# -----------------------------
# Sample sizes
# -----------------------------
n <- length(before)
m <- length(after)

# -----------------------------
# Sample means
# -----------------------------
x_bar <- mean(before)
y_bar <- mean(after)

print(x_bar)
print(y_bar)
# -----------------------------
# Sample standard deviations (unbiased)
# -----------------------------
s_x <- sd(before)
s_y <- sd(after)

# -----------------------------
# Pooled standard deviation
# -----------------------------
s_p <- sqrt(
  ((n - 1) * s_x^2 + (m - 1) * s_y^2) / (n + m - 2)
)

# -----------------------------
# Confidence interval (95%)
# -----------------------------
alpha <- 0.05
df <- n + m - 2

t_crit <- qt(1 - alpha/2, df)

margin <- t_crit * s_p * sqrt(1/n + 1/m)

CI_lower <- (x_bar - y_bar) - margin
CI_upper <- (x_bar - y_bar) + margin

# -----------------------------
# Results
# -----------------------------
cat("Sample sizes:\n")
cat("n (Before) =", n, "\n")
cat("m (After)  =", m, "\n\n")

cat("Sample means:\n")
cat("Mean (Before) =", round(x_bar, 3), "\n")
cat("Mean (After)  =", round(y_bar, 3), "\n\n")

cat("Sample standard deviations:\n")
cat("SD (Before) =", round(s_x, 3), "\n")
cat("SD (After)  =", round(s_y, 3), "\n\n")

cat("Pooled standard deviation:\n")
cat("s_p =", round(s_p, 3), "\n\n")

cat("95% Confidence Interval for (Mean_Before − Mean_After):\n")
cat("(", round(CI_lower, 3), ",", round(CI_upper, 3), ")\n")




# (b)

# -----------------------------
# Standard Error (unequal variance)
# -----------------------------
SE <- sqrt(s_x^2 / n + s_y^2 / m)

# -----------------------------
# Welch degrees of freedom
# -----------------------------
df <- (s_x^2 / n + s_y^2 / m)^2 /
  ((s_x^2 / n)^2 / (n - 1) + (s_y^2 / m)^2 / (m - 1))

# -----------------------------
# 95% Confidence Interval
# -----------------------------
alpha <- 0.05
t_crit <- qt(1 - alpha/2, df)
t_crit

margin <- t_crit * SE

CI_lower <- (x_bar - y_bar) - margin
CI_upper <- (x_bar - y_bar) + margin

# -----------------------------
# Results
# -----------------------------
cat("Unequal Variance (Welch) CI\n")
cat("Degrees of freedom =", round(df, 2), "\n")
cat("95% CI for (Mean_Before − Mean_After):\n")
cat("(", round(CI_lower, 3), ",", round(CI_upper, 3), ")\n")



t_test<-((x_bar - y_bar)/SE)
t_test

p_value <- (1 - pt(abs(t_stat), df))
p_value

if (p_value < alpha) {
  print("Reject H0")
} else {
  print("Fail to reject H0")
}



# -----------------------------
# Compute t statistic (Welch)
# -----------------------------
t_stat <- (x_bar - y_bar) / SE

# -----------------------------
# t values for curve
# -----------------------------
t_vals <- seq(-5, 5, length.out = 1000)
dens <- dt(t_vals, df)

# -----------------------------
# Plot t distribution
# -----------------------------
plot(t_vals, dens,
     type = "l",
     lwd = 2,
     xlab = "t value",
     ylab = "Density",
     main = "Two-Tailed Welch t-Test")

# -----------------------------
# Critical values
# -----------------------------
t_crit <- qt(1 - alpha/2, df)

# -----------------------------
# Shade rejection regions
# -----------------------------
# Right tail
t_right <- seq(t_crit, max(t_vals), length.out = 300)
polygon(c(t_right, rev(t_right)),
        c(dt(t_right, df), rep(0, length(t_right))),
        col = rgb(1, 0, 0, 0.3),
        border = NA)

# Left tail
t_left <- seq(min(t_vals), -t_crit, length.out = 300)
polygon(c(t_left, rev(t_left)),
        c(dt(t_left, df), rep(0, length(t_left))),
        col = rgb(1, 0, 0, 0.3),
        border = NA)

# -----------------------------
# Vertical lines
# -----------------------------
# Critical values
abline(v = c(-t_crit, t_crit),
       col = "red",
       lwd = 2,
       lty = 2)

# Observed t statistic
abline(v = t_stat,
       col = "blue",
       lwd = 2,
       lty = 3)

# -----------------------------
# Legend
# -----------------------------
legend("topright",
       legend = c("t statistic", "Critical values", "Rejection regions"),
       col = c("blue", "red", rgb(1,0,0,0.3)),
       lty = c(3, 2, NA),
       lwd = c(2, 2, NA),
       pch = c(NA, NA, 15),
       pt.cex = 2)


# ======================================
# Problem 9.22: F-test for variances
# ======================================

# Given data
n1 <- 30
n2 <- 20
s1 <- 0.6
s2 <- 1.2
alpha <- 0.05

# Sample variances
v1 <- s1^2
v2 <- s2^2

# Test statistic
F_stat <- v1 / v2

# Degrees of freedom
df1 <- n1 - 1
df2 <- n2 - 1

# Critical values (two-sided)
F_lower <- qf(alpha / 2, df1, df2)
F_upper <- qf(1 - alpha / 2, df1, df2)

# p-value (two-sided)
p_value <- 2 * min(
  pf(F_stat, df1, df2),
  1 - pf(F_stat, df1, df2)
)

# ======================================
# CONFIDENCE INTERVAL (95%)
# ======================================
CI_lower <- F_stat / qf(1 - alpha / 2, df1, df2)
CI_upper <- F_stat / qf(alpha / 2, df1, df2)

# ======================================
# PRINT RESULTS
# ======================================
cat("F-test for equality of variances\n")
cat("--------------------------------\n")
cat("F statistic:", F_stat, "\n")
cat("df1 =", df1, ", df2 =", df2, "\n")
cat("Critical region: F <", F_lower,
    " or F >", F_upper, "\n")
cat("p-value:", p_value, "\n\n")

if (F_stat < F_lower || F_stat > F_upper) {
  cat("Decision: Reject H0\n")
  cat("Conclusion: Population variances are significantly different.\n\n")
} else {
  cat("Decision: Fail to reject H0\n")
  cat("Conclusion: No significant evidence that variances differ.\n\n")
}

cat("95% Confidence Interval for σ1² / σ2²:\n")
cat("[", CI_lower, ",", CI_upper, "]\n")

# ======================================
# PLOT F DISTRIBUTION
# ======================================

x <- seq(0, qf(0.999, df1, df2), length.out = 1000)
y <- df(x, df1, df2)

plot(x, y,
     type = "l",
     lwd = 2,
     xlab = "F value",
     ylab = "Density",
     main = expression(paste("F Distribution (df1=", df1, ", df2=", df2, ")")))

# Shade rejection regions
x_left <- seq(0, F_lower, length.out = 500)
polygon(c(x_left, rev(x_left)),
        c(df(x_left, df1, df2), rep(0, length(x_left))),
        col = "red", border = NA)

x_right <- seq(F_upper, max(x), length.out = 500)
polygon(c(x_right, rev(x_right)),
        c(df(x_right, df1, df2), rep(0, length(x_right))),
        col = "red", border = NA)

# Observed F statistic
abline(v = F_stat, col = "blue", lwd = 2)

legend("topright",
       legend = c("Rejection region", "Observed F"),
       col = c("red", "blue"),
       lwd = c(10, 2),
       bty = "n")

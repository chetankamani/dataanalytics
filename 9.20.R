# ==============================
# Chi-square test for variance
# with visualization
# ==============================

# Given data
n <- 40                  # sample size
s <- 6.2                 # sample standard deviation
sigma0 <- 5              # hypothesized std deviation
alpha <- 0.05            # significance level

# Test statistic
chi_sq <- (n - 1) * s^2 / sigma0^2

# Degrees of freedom
df <- n - 1

# Critical values (two-tailed)
chi_lower <- qchisq(alpha / 2, df)
chi_upper <- qchisq(1 - alpha / 2, df)

# p-value
p_value <- 2 * min(
  pchisq(chi_sq, df),
  1 - pchisq(chi_sq, df)
)

# ==============================
# PRINT RESULTS
# ==============================
cat("Chi-square test for standard deviation\n")
cat("--------------------------------------\n")
cat("Test statistic (Chi-square):", chi_sq, "\n")
cat("Degrees of freedom:", df, "\n")
cat("Critical region: Chi <", chi_lower,
    " or Chi >", chi_upper, "\n")
cat("p-value:", p_value, "\n\n")

if (chi_sq < chi_lower || chi_sq > chi_upper) {
  cat("Decision: Reject H0\n")
  cat("Conclusion: The standard deviation is significantly different from 5 minutes.\n")
} else {
  cat("Decision: Fail to reject H0\n")
  cat("Conclusion: No significant difference from 5 minutes.\n")
}

# ==============================
# PLOT CHI-SQUARE DISTRIBUTION
# ==============================

# Range for plotting
x <- seq(0, qchisq(0.999, df), length.out = 1000)
y <- dchisq(x, df)

plot(x, y,
     type = "l",
     lwd = 2,
     xlab = expression(chi^2),
     ylab = "Density",
     main = expression(paste("Chi-square Test (df = ", df, ")")))

# Shade rejection regions
x_left <- seq(0, chi_lower, length.out = 500)
polygon(c(x_left, rev(x_left)),
        c(dchisq(x_left, df), rep(0, length(x_left))),
        col = "red", border = NA)

x_right <- seq(chi_upper, max(x), length.out = 500)
polygon(c(x_right, rev(x_right)),
        c(dchisq(x_right, df), rep(0, length(x_right))),
        col = "red", border = NA)

# Add observed test statistic
abline(v = chi_sq, col = "blue", lwd = 2)

# Legend
legend("topright",
       legend = c("Rejection region", "Observed Chi-square"),
       col = c("red", "blue"),
       lwd = c(10, 2),
       bty = "n")

# ==========================================================
# EXERCISES 9.23 & 9.24
# Anthony vs Eric - Complete Statistical Analysis
# ==========================================================

# --------------------------
# Data
# --------------------------
anthony <- c(85, 92, 97, 65, 75, 96)
eric    <- c(81, 79, 76, 84, 83, 77)

alpha <- 0.05
cat("========================================\n")
cat("Exercise 9.23 and 9.24\n")
cat("========================================\n\n")

# ==========================================================
# EXERCISE 9.23(a): Anthony's claim (higher mean)
# ==========================================================

cat("9.23(a) Testing Anthony's claim (mean)\n")
cat("----------------------------------------\n")

# Test equality of variances
var_test <- var.test(anthony, eric)

print(var_test)

equal_var <- var_test$p.value > alpha

# Two-sample t-test
t_test_mean <- t.test(anthony, eric,
                      alternative = "greater",
                      var.equal = equal_var)

print(t_test_mean)

if (t_test_mean$p.value < alpha) {
  cat("Conclusion: Significant evidence that Anthony has higher average score.\n\n")
} else {
  cat("Conclusion: No significant evidence supporting Anthony's claim.\n\n")
}

# ==========================================================
# EXERCISE 9.23(b): Eric's claim (more stable = lower variance)
# ==========================================================

cat("9.23(b) Testing Eric's claim (variance)\n")
cat("----------------------------------------\n")

var_test_eric <- var.test(anthony, eric,
                          alternative = "greater")

print(var_test_eric)

if (var_test_eric$p.value < alpha) {
  cat("Conclusion: Eric's scores are significantly more stable.\n\n")
} else {
  cat("Conclusion: No significant evidence supporting Eric's claim.\n\n")
}

# ==========================================================
# PLOT: Score comparison
# ==========================================================

boxplot(anthony, eric,
        names = c("Anthony", "Eric"),
        col = c("skyblue", "lightgreen"),
        main = "Quiz Score Comparison",
        ylab = "Scores")

# ==========================================================
# EXERCISE 9.24(a): 90% CI for population means
# ==========================================================

cat("9.24(a) 90% Confidence Intervals for Means\n")
cat("------------------------------------------\n")

CI_mean_A <- t.test(anthony, conf.level = 0.90)$conf.int
CI_mean_E <- t.test(eric, conf.level = 0.90)$conf.int

cat("Anthony mean CI:", CI_mean_A, "\n")
cat("Eric mean CI:", CI_mean_E, "\n\n")

# ==========================================================
# EXERCISE 9.24(b): 90% CI for difference of means
# ==========================================================

cat("9.24(b) 90% CI for Difference of Means (A - E)\n")
cat("-----------------------------------------------\n")

CI_diff <- t.test(anthony, eric,
                  conf.level = 0.90,
                  var.equal = equal_var)$conf.int

cat("Difference of means CI:", CI_diff, "\n\n")

# ==========================================================
# EXERCISE 9.24(c): 90% CI for population variances
# ==========================================================

cat("9.24(c) 90% Confidence Intervals for Variances\n")
cat("-----------------------------------------------\n")

alpha_ci <- 0.10

# Anthony variance CI
nA <- length(anthony)
s2A <- var(anthony)

CI_var_A <- c(
  (nA - 1) * s2A / qchisq(1 - alpha_ci/2, nA - 1),
  (nA - 1) * s2A / qchisq(alpha_ci/2, nA - 1)
)

# Eric variance CI
nE <- length(eric)
s2E <- var(eric)

CI_var_E <- c(
  (nE - 1) * s2E / qchisq(1 - alpha_ci/2, nE - 1),
  (nE - 1) * s2E / qchisq(alpha_ci/2, nE - 1)
)

cat("Anthony variance CI:", CI_var_A, "\n")
cat("Eric variance CI:", CI_var_E, "\n\n")

# ==========================================================
# EXERCISE 9.24(d): 90% CI for ratio of variances
# ==========================================================

cat("9.24(d) 90% CI for Ratio of Variances\n")
cat("-------------------------------------\n")

F_stat <- s2A / s2E
df1 <- nA - 1
df2 <- nE - 1

CI_ratio <- c(
  F_stat / qf(1 - alpha_ci/2, df1, df2),
  F_stat / qf(alpha_ci/2, df1, df2)
)

cat("Variance ratio CI (σA² / σE²):", CI_ratio, "\n\n")

# ==========================================================
# PLOT: F distribution for variance ratio
# ==========================================================

x <- seq(0, qf(0.999, df1, df2), length.out = 1000)
y <- df(x, df1, df2)

plot(x, y,
     type = "l",
     lwd = 2,
     xlab = "F value",
     ylab = "Density",
     main = "F Distribution (Variance Ratio)")

abline(v = F_stat, col = "red", lwd = 2)

legend("topright",
       legend = c("Observed F"),
       col = "red",
       lwd = 2,
       bty = "n")

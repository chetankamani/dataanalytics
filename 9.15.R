# -----------------------------
# Given values
# 9.14
# -----------------------------
# (a)

#server A data
n<-30
mu1<-6.7
sd1<-0.6

#server B data
m<-20
mu2<-7.5
sd2<-1.2

alpha=0.05

df <- ((sd1^2 / n + sd2^2 / m)^2) /
  ( ((sd1^2 / n)^2 / (n - 1)) + ((sd2^2 / m)^2 / (m - 1)) )


# Difference of sample means
diff_mean <- mu1 - mu2

# Standard error
SE <- sqrt( (sd1^2 / n) + (sd2^2 / m) )

# Critical value for 95% CI (two-tailed)
t_crit_CI <- qt(1 - alpha/2, df)

# Margin of error
ME <- t_crit_CI * SE

# Confidence Interval
CI <- c(diff_mean - ME, diff_mean + ME)

CI


t_stat <- (mu1 - mu2) / sqrt( (sd1^2 / n) + (sd2^2 / m) )

if (CI[1] > 0 | CI[2] < 0) {
  print("Reject H0 (0 not in CI)")
} else {
  print("Fail to reject H0 (0 in CI)")
}


#(b)

# p-value

p_value <- 2 * (1 - pt(abs(t_stat), df))

if (p_value < alpha){
  print("There is sufficient evidence to reject H0")
} else {
  print("There is no sufficient evidence to reject H0")
}


# (c)
p_value <- pt(t_stat, df)
p_value
if (p_value < alpha) {
  print("Reject H0 (left-tailed test)")
} else {
  print("Fail to reject H0 (left-tailed test)")
}

# -----------------------------
# t-distribution values
# -----------------------------
t_vals <- seq(-4, 4, length.out = 1000)
dens <- dt(t_vals, df)

plot(t_vals, dens,
     type = "l",
     lwd = 2,
     xlab = "t value",
     ylab = "Density",
     main = "Left-Tailed t Test (Part C)")

# -----------------------------
# Left-tailed critical value
# -----------------------------
t_crit_left <- qt(alpha, df)

# -----------------------------
# Shade rejection region (left tail)
# -----------------------------
t_shade <- seq(-4, t_crit_left, length.out = 300)

polygon(c(t_shade, rev(t_shade)),
        c(dt(t_shade, df), rep(0, length(t_shade))),
        col = rgb(1, 0, 0, 0.3),
        border = NA)

# -----------------------------
# Vertical lines
# -----------------------------
# Critical value
abline(v = t_crit_left,
       col = "red",
       lwd = 2,
       lty = 2)

# Test statistic
abline(v = t_stat,
       col = "blue",
       lwd = 2,
       lty = 3)

# -----------------------------
# Legend
# -----------------------------
legend("topright",
       legend = c("t statistic", "Critical value", "Rejection region"),
       col = c("blue", "red", rgb(1,0,0,0.3)),
       lty = c(3, 2, NA),
       lwd = c(2, 2, NA),
       pch = c(NA, NA, 15),
       pt.cex = 2)

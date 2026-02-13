# -----------------------------
# Given values
# 9.13
# -----------------------------
n<-100
s_mean<-5200
p_mean<-5000
p_sd<-800
alpha<-0.05


# Z statistic
Z <- (s_mean - p_mean) / (p_sd / sqrt(n))
Z

# Right-tailed p-value
p_value <- 1 - pnorm(Z)
p_value

# Decision
if (p_value < alpha) {
  print("There is sufficient evidence to reject H0")
} else {
  print("There is no sufficient evidence to reject H0")
}


# -----------------------------
# Z values for Gaussian curve
# -----------------------------
z_vals <- seq(-4, 4, length.out = 1000)
dens <- dnorm(z_vals)

plot(z_vals, dens,
     type = "l",
     lwd = 2,
     xlab = "Z value",
     ylab = "Density",
     main = "Right-Tailed Z Test (Gaussian Distribution)")

# -----------------------------
# Highlight critical (rejection) region
# -----------------------------
z_shade <- seq(z_crit, 4, length.out = 300)

polygon(c(z_shade, rev(z_shade)),
        c(dnorm(z_shade), rep(0, length(z_shade))),
        col = rgb(1, 0, 0, 0.3),
        border = NA)

# -----------------------------
# Vertical lines
# -----------------------------
# Critical value
abline(v = z_crit,
       col = "red",
       lwd = 2,
       lty = 2)

# Test statistic
abline(v = Z,
       col = "blue",
       lwd = 2,
       lty = 3)

# -----------------------------
# Legend
# -----------------------------
legend("topright",
       legend = c("Z statistic", "Critical value", "Rejection region"),
       col = c("blue", "red", rgb(1,0,0,0.3)),
       lty = c(3, 2, NA),
       lwd = c(2, 2, NA),
       pch = c(NA, NA, 15),
       pt.cex = 2)
#9.15

p1_hat<-0.04
p2_hat<-0.06
alpha<-0.02
p_hat<-0.0509
n1<-250
n2<-300


# (a)

SE <- sqrt( (p1_hat * (1 - p1_hat)) / n1 +
              (p2_hat * (1 - p2_hat)) / n2 )
z_crit <- qnorm(1 - alpha/2)
CI <- c( (p1_hat - p2_hat) - z_crit * SE,
         (p1_hat - p2_hat) + z_crit * SE )
CI

# (b)
Z <- (p1_hat - p2_hat) /
  sqrt( p_hat * (1 - p_hat) * (1/n1 + 1/n2) )

Z

p_value <- 2 * (1 - pnorm(abs(Z)))
p_value
if (p_value < alpha) {
  print("Reject H0")
} else {
  print("Fail to reject H0")
}



# -----------------------------
# Z critical value (two-tailed)
# -----------------------------
z_crit <- qnorm(1 - alpha/2)

# -----------------------------
# Plot standard normal curve
# -----------------------------
z_vals <- seq(-4, 4, length.out = 1000)
dens <- dnorm(z_vals)

plot(z_vals, dens,
     type = "l",
     lwd = 2,
     xlab = "Z value",
     ylab = "Density",
     main = "Two-Tailed Z Test for Difference of Proportions (Q 9.15)")

# -----------------------------
# Shade rejection regions
# -----------------------------
# Left tail
z_left <- seq(-4, -z_crit, length.out = 300)
polygon(c(z_left, rev(z_left)),
        c(dnorm(z_left), rep(0, length(z_left))),
        col = rgb(1, 0, 0, 0.3),
        border = NA)

# Right tail
z_right <- seq(z_crit, 4, length.out = 300)
polygon(c(z_right, rev(z_right)),
        c(dnorm(z_right), rep(0, length(z_right))),
        col = rgb(1, 0, 0, 0.3),
        border = NA)

# -----------------------------
# Vertical lines
# -----------------------------
# Critical values
abline(v = c(-z_crit, z_crit),
       col = "red",
       lwd = 2,
       lty = 2)

# Z statistic
abline(v = Z,
       col = "blue",
       lwd = 2,
       lty = 3)

# -----------------------------
# Legend
# -----------------------------
legend("topright",
       legend = c("Z statistic", "Critical values", "Rejection regions"),
       col = c("blue", "red", rgb(1,0,0,0.3)),
       lty = c(3, 2, NA),
       lwd = c(2, 2, NA),
       pch = c(NA, NA, 15),
       pt.cex = 2)

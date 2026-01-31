library(grndata)

# Data
Z1 <- toy.data[, c("G9", "G0")]
x1 <- Z1$G0
y1 <- Z1$G9

# Fit smoothing spline with lambda = 0.01
fit <- smooth.spline(x1, y1, lambda = 0.01)

# Plot results
plot(x1, y1, main = "Smoothing Spline Fit", xlab = "G0", ylab = "G9", col = "blue", pch = 16)
lines(fit, col = "red", lwd = 2)

# If you need to restrict x1 to [0,5], subset the data before fitting
subset_idx <- x1 >= 0 & x1 <= 5
fit_restricted <- smooth.spline(x1[subset_idx], y1[subset_idx], lambda = 0.01)

# Plot restricted fit
plot(x1[subset_idx], y1[subset_idx], main = "Restricted Smoothing Spline Fit", 
     xlab = "G0", ylab = "G9", col = "blue", pch = 16)
lines(fit_restricted, col = "red", lwd = 2)

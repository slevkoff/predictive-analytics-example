# Week 1: the least-squares line that predicts units_sold from ad_time

# Read the advertising data: 234 weeks, columns units_sold and ad_time
url <- "https://raw.githubusercontent.com/slevkoff/CLASS_DATA/master/marketing_bivariate.txt"
ad <- read.table(url, header = TRUE)

# Fit the least-squares line
fit <- lm(units_sold ~ ad_time, data = ad)

# Sum of squared errors, mean squared error and its square root
sse <- sum(residuals(fit)^2)
mse <- sse / nrow(ad)
rmse <- sqrt(mse)

# Print the estimates and the three costs, each to three decimals
cat(sprintf("intercept: %.3f\n", coef(fit)[1]))
cat(sprintf("slope:     %.3f\n", coef(fit)[2]))
cat(sprintf("SSE:       %.3f\n", sse))
cat(sprintf("MSE:       %.3f\n", mse))
cat(sprintf("RMSE:      %.3f\n", rmse))

# Plot the data with the fitted line
plot(ad$ad_time, ad$units_sold, xlab = "ad_time (minutes)", ylab = "units_sold")
abline(fit)

# Verify: the number of rows that were read
cat(sprintf("rows:      %d\n", nrow(ad)))

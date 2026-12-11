
# Experiment 6: Linear Regression - Building, Evaluating and Choosing Models

# Create dataset
Hours <- c(2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 4, 6, 8, 10)
Attendance <- c(60, 65, 70, 62, 75, 80, 78, 85, 88, 90, 95, 85, 68, 72, 92)
Marks <- c(35, 41, 48, 47, 56, 63, 66, 72, 78, 83, 90, 55, 54, 65, 82)

d <- data.frame(Hours, Attendance, Marks)

# Train and test split
test_rows <- c(3, 8, 13)
train <- d[-test_rows, ]
test <- d[test_rows, ]

# Model 1: Simple Linear Regression
m1 <- lm(Marks ~ Hours, data = train)

# Model 2: Multiple Linear Regression
m2 <- lm(Marks ~ Hours + Attendance, data = train)

# Display coefficients
cat("Model 1: Marks ~ Hours\n")
print(round(coef(m1), 4))

cat("\nModel 2: Marks ~ Hours + Attendance\n")
print(round(coef(m2), 4))

# RMSE function
rmse <- function(a, p) sqrt(mean((a - p)^2))

# Model evaluation
cat("\nR-squared M1:", round(summary(m1)$r.squared, 4),
    "M2:", round(summary(m2)$r.squared, 4), "\n")

cat("Adjusted R-squared M1:", round(summary(m1)$adj.r.squared, 4),
    "M2:", round(summary(m2)$adj.r.squared, 4), "\n")

cat("Train RMSE M1:", round(rmse(train$Marks, fitted(m1)), 3),
    "M2:", round(rmse(train$Marks, fitted(m2)), 3), "\n")

cat("Test RMSE M1:", round(rmse(test$Marks, predict(m1, test)), 3),
    "M2:", round(rmse(test$Marks, predict(m2, test)), 3), "\n")

cat("AIC M1:", round(AIC(m1), 2),
    "M2:", round(AIC(m2), 2), "\n")

# Prediction
cat("\nPrediction for 9 hours and 80% attendance:\n")
print(round(predict(m2, data.frame(Hours = 9, Attendance = 80)), 2))

# Actual vs Predicted
cat("\nTest set actual vs predicted (Model 1):\n")
print(data.frame(
  Actual = test$Marks,
  Predicted = round(predict(m1, test), 2)
))

# Display graphs in RStudio
graphics.off()
par(mfrow = c(1, 2))

# Graph 1: Regression Line
plot(train$Hours, train$Marks,
     pch = 19, col = "blue",
     xlab = "Hours Studied",
     ylab = "Marks",
     main = "Regression Line")

abline(m1, col = "red", lwd = 2)

# Graph 2: Residual Plot
plot(fitted(m1), resid(m1),
     pch = 19, col = "darkgreen",
     xlab = "Fitted Values",
     ylab = "Residuals",
     main = "Residual Plot")

abline(h = 0, col = "red", lty = 2)

# Reset graph layout
par(mfrow = c(1, 1))

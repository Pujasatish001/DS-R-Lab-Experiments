# Create student dataset
df <- data.frame(
  Hours = c(2,4,3,5,6,7,8,4,9,5,6,3,7,8,10),
  Attendance = c(60,75,65,80,70,85,90,60,95,85,75,70,80,95,90),
  Marks = c(40,55,48,65,66,78,85,50,94,69,68,51,77,88,95)
)

cat("\n===== STUDENT DATASET =====\n")
print(df)

# Split dataset
train <- df[1:12, ]
test <- df[13:15, ]

cat("\n===== TRAINING DATA =====\n")
print(train)

cat("\n===== TESTING DATA =====\n")
print(test)

# Build regression models
m1 <- lm(Marks ~ Hours, data=train)
m2 <- lm(Marks ~ Hours + Attendance, data=train)

cat("\n===== SIMPLE LINEAR REGRESSION =====\n")
print(summary(m1))

cat("\n===== MULTIPLE LINEAR REGRESSION =====\n")
print(summary(m2))

# Display coefficients
cat("\n===== MODEL 1 COEFFICIENTS =====\n")
print(coef(m1))

cat("\n===== MODEL 2 COEFFICIENTS =====\n")
print(coef(m2))

# Performance evaluation
evaluate <- function(m) {
  c(
    R_Squared = summary(m)$r.squared,
    Adjusted_R2 = summary(m)$adj.r.squared,
    Train_RMSE = sqrt(mean(residuals(m)^2)),
    Test_RMSE = sqrt(mean((test$Marks-predict(m,test))^2)),
    AIC = AIC(m)
  )
}

result <- rbind(
  Simple = evaluate(m1),
  Multiple = evaluate(m2)
)

cat("\n===== MODEL PERFORMANCE COMPARISON =====\n")
print(round(result, 4))

# Select best model
i <- which.min(result[, "Test_RMSE"])
best <- list(m1, m2)[[i]]

cat("\n===== BEST MODEL =====\n")
cat("Selected Model:", rownames(result)[i], "\n")
cat("Lowest Test RMSE:", result[i, "Test_RMSE"], "\n")

# Predict new student marks
new <- data.frame(Hours=6, Attendance=85)

cat("\n===== NEW STUDENT DETAILS =====\n")
print(new)

cat("\nSimple Regression Prediction:\n")
print(predict(m1, new))

cat("\nMultiple Regression Prediction:\n")
print(predict(m2, new))

cat("\nBest Model Prediction:\n")
print(predict(best, new))

# Actual vs predicted marks
comparison <- data.frame(
  Actual = test$Marks,
  Simple = predict(m1, test),
  Multiple = predict(m2, test)
)

cat("\n===== ACTUAL VS PREDICTED MARKS =====\n")
print(round(comparison, 2))

# Reset graphics device
graphics.off()

# Open graphics window
windows(width=10, height=5)

par(mfrow=c(1,2))

# Regression line
plot(train$Hours, train$Marks,
     main="Linear Regression",
     xlab="Study Hours",
     ylab="Marks",
     col="blue", pch=19)

abline(m1, col="red", lwd=2)
grid()

# Residual plot
plot(fitted(best), residuals(best),
     main="Residual Plot",
     xlab="Fitted Values",
     ylab="Residuals",
     col="darkgreen", pch=19)

abline(h=0, col="red", lwd=2)
grid()
# Create student dataset
df <- data.frame(
  Hours = c(2,3,4,5,6,7,8,9,2,4,5,6,
            7,8,3,5,6,9,3,5,7,8,4,9),
  
  Attend = c(50,60,65,70,75,80,85,90,55,60,80,85,
             70,95,75,65,90,85,55,75,85,90,65,95),
  
  Pass = c(0,0,1,0,1,1,0,1,0,0,1,1,
           0,1,1,0,1,1,0,1,1,1,0,0)
)

cat("\n===== STUDENT DATASET =====\n")
print(df)

# Split training and testing data
train <- df[1:18, ]
test <- df[19:24, ]

cat("\n===== TRAINING DATA =====\n")
print(train)

cat("\n===== TESTING DATA =====\n")
print(test)

# Build logistic regression model
model <- glm(Pass ~ Hours + Attend,
             data=train, family=binomial)

cat("\n===== LOGISTIC REGRESSION SUMMARY =====\n")
print(summary(model))

# Coefficients and odds ratios
cat("\n===== COEFFICIENTS =====\n")
print(coef(model))

cat("\n===== ODDS RATIOS =====\n")
print(exp(coef(model)))

# Predict probabilities and classes
prob <- predict(model, test, type="response")
pred <- ifelse(prob >= 0.5, 1, 0)

cat("\n===== TEST SET PREDICTIONS =====\n")
print(data.frame(
  Hours=test$Hours,
  Attendance=test$Attend,
  Actual=test$Pass,
  Probability=round(prob, 4),
  Predicted=pred,
  Result=ifelse(pred==1, "Pass", "Fail")
))

# Confusion matrix
cm <- table(
  Actual=factor(test$Pass, levels=0:1),
  Predicted=factor(pred, levels=0:1)
)

cat("\n===== CONFUSION MATRIX =====\n")
print(cm)

# Performance metrics
TP <- cm[2,2]
TN <- cm[1,1]
FP <- cm[1,2]
FN <- cm[2,1]

accuracy <- (TP+TN)/sum(cm)
precision <- TP/(TP+FP)
recall <- TP/(TP+FN)

cat("\n===== CLASSIFICATION DETAILS =====\n")
cat("True Positive :", TP, "\n")
cat("True Negative :", TN, "\n")
cat("False Positive:", FP, "\n")
cat("False Negative:", FN, "\n")

cat("\n===== PERFORMANCE METRICS =====\n")
cat("Accuracy :", round(accuracy*100, 2), "%\n")
cat("Precision:", round(precision*100, 2), "%\n")
cat("Recall   :", round(recall*100, 2), "%\n")

# Calculate ROC curve and AUC
thresholds <- c(Inf, sort(unique(prob), decreasing=TRUE), -Inf)

TPR <- sapply(thresholds, function(t)
  sum(prob >= t & test$Pass == 1)/sum(test$Pass == 1))

FPR <- sapply(thresholds, function(t)
  sum(prob >= t & test$Pass == 0)/sum(test$Pass == 0))

auc <- sum(diff(FPR) *
             (head(TPR,-1)+tail(TPR,-1))/2)

cat("\n===== AUC SCORE =====\n")
cat("AUC:", round(auc, 4), "\n")

# Predict new student
new <- data.frame(Hours=6, Attend=85)
p <- predict(model, new, type="response")

cat("\n===== NEW STUDENT PREDICTION =====\n")
print(new)
cat("Pass Probability:", round(p*100, 2), "%\n")
cat("Predicted Result:",
    ifelse(p >= 0.5, "Pass", "Fail"), "\n")

# Display ROC curve
graphics.off()
windows(width=8, height=6)

plot(FPR, TPR, type="l",
     col="blue", lwd=3,
     xlim=c(0,1), ylim=c(0,1),
     main="ROC Curve - Logistic Regression",
     xlab="False Positive Rate",
     ylab="True Positive Rate")

points(FPR, TPR, col="blue", pch=19)
abline(0,1, col="red", lty=2, lwd=2)
grid()

legend("bottomright",
       legend=paste("AUC =", round(auc, 4)),
       col="blue", lwd=3)
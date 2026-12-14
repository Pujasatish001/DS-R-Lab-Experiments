library(cluster)

# Create customer dataset
df <- data.frame(
  Customer = 1:20,
  Income = c(15,18,20,22,25,28,30,35,40,45,
             50,55,60,65,70,75,80,85,90,95),
  Spending = c(20,25,22,28,30,25,35,40,45,50,
               55,60,65,70,75,80,85,88,90,95)
)

cat("\n===== CUSTOMER DATASET =====\n")
print(df)

# Scale the variables
x <- scale(df[, c("Income", "Spending")])

cat("\n===== SCALED DATA =====\n")
print(round(x, 3))

set.seed(123)

# Elbow method
wcss <- sapply(1:6, function(k)
  kmeans(x, centers=k, nstart=25)$tot.withinss)

cat("\n===== ELBOW METHOD =====\n")
print(data.frame(K=1:6, WCSS=round(wcss, 4)))

# Silhouette method
sil <- sapply(2:5, function(k) {
  km <- kmeans(x, centers=k, nstart=25)
  mean(silhouette(km$cluster, dist(x))[, 3])
})

cat("\n===== SILHOUETTE ANALYSIS =====\n")
print(data.frame(K=2:5, Silhouette=round(sil, 4)))

# Select optimal number of clusters
best_k <- (2:5)[which.max(sil)]

cat("\n===== OPTIMAL CLUSTERS =====\n")
cat("Best K:", best_k, "\n")
cat("Maximum Silhouette:", max(sil), "\n")

# Final K-Means model
model <- kmeans(x, centers=best_k, nstart=25)

cat("\n===== K-MEANS MODEL SUMMARY =====\n")
print(model)

# Cluster sizes
cat("\n===== CLUSTER SIZES =====\n")
print(model$size)

# Assign clusters
df$Cluster <- model$cluster

# Cluster centres in original units
centres <- aggregate(cbind(Income, Spending) ~ Cluster,
                     data=df, FUN=mean)

cat("\n===== CLUSTER CENTRES =====\n")
print(centres)

# Cluster evaluation
ratio <- model$betweenss / model$totss

cat("\n===== CLUSTER EVALUATION =====\n")
cat("Total SS:", model$totss, "\n")
cat("Within Cluster SS:", model$tot.withinss, "\n")
cat("Between Cluster SS:", model$betweenss, "\n")
cat("Between SS / Total SS:", round(ratio, 4), "\n")
cat("Explained Variation:", round(ratio*100, 2), "%\n")

cat("\n===== CUSTOMER CLUSTER ASSIGNMENT =====\n")
print(df)

# Display graphs
graphics.off()
windows(width=12, height=6)

par(mfrow=c(1,2))

# Elbow plot
plot(1:6, wcss, type="b", pch=19,
     col="blue", lwd=2,
     main="Elbow Method",
     xlab="Number of Clusters (K)",
     ylab="Within Cluster Sum of Squares")

abline(v=best_k, col="red", lty=2)
grid()

# Cluster scatter plot
plot(df$Income, df$Spending,
     col=df$Cluster+1, pch=19, cex=1.5,
     main="K-Means Customer Clustering",
     xlab="Annual Income",
     ylab="Spending Score")

# Display cluster centres
points(centres$Income, centres$Spending,
       pch=8, col="black", cex=3, lwd=2)

legend("topleft",
       legend=paste("Cluster", 1:best_k),
       col=(1:best_k)+1, pch=19)

grid()

grDevices::bringToTop()
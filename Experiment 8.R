
# Experiment 8: K-Means Clustering and Evaluation of Clustering Models

set.seed(123)

# Create dataset
Income <- c(15,16,17,18,20,19,21,45,48,50,52,47,49,51,85,88,90,92,87,95)

Spending <- c(80,75,85,78,82,76,79,50,45,52,48,55,47,50,15,20,12,18,22,10)

cust <- data.frame(Customer = 1:20, Income, Spending)

# Scale variables
X <- scale(cust[, c("Income", "Spending")])

# Elbow method
wss <- sapply(1:6, function(k)
  kmeans(X, centers = k, nstart = 25)$tot.withinss)

cat("Total within-cluster SS for k = 1 to 6:\n")
print(round(wss, 3))

# Silhouette evaluation
library(cluster)

cat("\nAverage silhouette width:\n")

for (k in 2:5) {
  km <- kmeans(X, centers = k, nstart = 25)
  s <- mean(silhouette(km$cluster, dist(X))[, 3])
  cat("k =", k, ":", round(s, 3), "\n")
}

# Final K-Means model
km <- kmeans(X, centers = 3, nstart = 25)

cust$Cluster <- km$cluster

# Cluster sizes
cat("\nCluster sizes:\n")
print(km$size)

# Cluster centres
cat("\nCluster centres (original units):\n")

centers <- aggregate(
  cbind(Income, Spending) ~ Cluster,
  data = cust, FUN = mean
)

print(centers)

# Between SS percentage
cat("\nBetween_SS / Total_SS:",
    round(km$betweenss / km$totss * 100, 2), "%\n")

# Cluster membership
cat("\nCluster membership:\n")
print(cust[order(cust$Cluster), c("Customer", "Cluster")])

# Display graphs in RStudio
graphics.off()
par(mfrow = c(1, 2))

# Graph 1: Elbow Method
plot(1:6, wss,
     type = "b", pch = 19, col = "blue",
     xlab = "Number of clusters k",
     ylab = "Total within-cluster SS",
     main = "Elbow Method")

# Graph 2: K-Means Clusters
plot(cust$Income, cust$Spending,
     col = cust$Cluster, pch = 19,
     xlab = "Annual Income",
     ylab = "Spending Score",
     main = "K-Means Clusters (k = 3)")

# Display cluster centres
points(centers$Income, centers$Spending,
       pch = 8, cex = 2, lwd = 2)

# Reset layout
par(mfrow = c(1, 1))

# Save graphs as PNG
png("exp8_kmeans.png", width = 1000, height = 450, res = 110)

par(mfrow = c(1, 2))

plot(1:6, wss,
     type = "b", pch = 19, col = "blue",
     xlab = "Number of clusters k",
     ylab = "Total within-cluster SS",
     main = "Elbow Method")

plot(cust$Income, cust$Spending,
     col = cust$Cluster, pch = 19,
     xlab = "Annual Income",
     ylab = "Spending Score",
     main = "K-Means Clusters (k = 3)")

points(centers$Income, centers$Spending,
       pch = 8, cex = 2, lwd = 2)

dev.off()

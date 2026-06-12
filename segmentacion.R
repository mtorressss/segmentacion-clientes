df <- read.csv("Mall_Customers.csv")
head(df)
colnames(df) <- c("ID", "Gender", "Age", "Income", "Spending")
df$Gender <- ifelse(df$Gender == "Male", 1, 0)
df$Income <- scale(df$Income)
df$Spending <- scale(df$Spending)
wss <- c()

for (i in 2:6) {
  km <- kmeans(df[,c("Income","Spending")], centers = i)
  wss[i] <- km$tot.withinss
}

plot(2:6, wss[2:6], type="b")

kmeans_model <- kmeans(df[,c("Income","Spending")], centers = 4)

df$cluster_kmeans <- kmeans_model$cluster
head(df)

dist_matrix <- dist(df[,c("Income","Spending")])

hclust_model <- hclust(dist_matrix, method = "ward.D")

plot(hclust_model)
df$cluster_hc <- cutree(hclust_model, k = 4)

library(cluster)

sil_kmeans <- silhouette(df$cluster_kmeans, dist_matrix)
mean(sil_kmeans[,3])

sil_hc <- silhouette(df$cluster_hc, dist_matrix)
mean(sil_hc[,3])


library(ggplot2)

ggplot(df, aes(x=Income, y=Spending, color=factor(cluster_kmeans))) +
  geom_point()
install.packages("ggplot2")

ggplot(df, aes(x=Income, y=Spending, color=factor(cluster_kmeans))) +
  geom_point()


# Evaluación de modelos
# K-Means presenta mejor resultado (silhouette más alto)

# Interpretación de clusters:
# Cluster 1: alto ingreso y alto gasto (premium)
# Cluster 2: alto ingreso y bajo gasto (oportunidad)
# Cluster 3: bajo ingreso y bajo gasto
# Cluster 4: jóvenes con alto gasto


install.packages(c("tidyverse","readxl","flexclust","dbscan",
                   "meanShiftR","e1071","cluster","fpc"))




library(tidyverse)
library(readxl)
library(flexclust)
library(dbscan)
library(meanShiftR)
library(e1071)
library(cluster)
library(fpc)




data <- read_excel("D:/UAS tableau/Dry Bean Dataset.xlsx")
str(data)
summary(data)




label <- data$Class

df <- data %>% select(-Class)

df_scaled <- scale(df)
head(df_scaled)




set.seed(123)

# KMeans
kmeans_res <- kmeans(df_scaled, centers = 7, nstart = 25)
df_eval <- df_scaled[sample(1:nrow(df_scaled), 500), ]
kmeans_eval <- kmeans(df_eval, centers = 7)

# KMedian
kmedian_eval <- flexclust::kcca(df_eval, k = 7, family = kccaFamily("kmedians"))

# DBSCAN
dbscan_eval <- dbscan(df_eval, eps = 0.8, MinPts = 5)

# MeanShift
meanshift_eval <- meanShift(as.matrix(df_eval))

# FCM
fcm_eval <- cmeans(df_eval, centers = 7)




evaluate_cluster <- function(data, cluster_result){
  sil <- silhouette(cluster_result, dist(data))
  sil_score <- mean(sil[,3])
  
  dunn <- cluster.stats(dist(data), cluster_result)$dunn
  
  return(c(silhouette = sil_score, dunn = dunn))
}




# KMeans
eval_kmeans <- evaluate_cluster(df_eval, kmeans_eval$cluster)

# KMedian
eval_kmedian <- evaluate_cluster(df_eval, clusters(kmedian_eval))

# DBSCAN
db_cluster <- dbscan_eval$cluster
db_cluster[db_cluster == 0] <- NA

eval_dbscan <- evaluate_cluster(
  df_eval[!is.na(db_cluster),],
  db_cluster[!is.na(db_cluster)]
)

# MeanShift
eval_meanshift <- evaluate_cluster(df_eval, meanshift_eval$assignment)

# FCM
eval_fcm <- evaluate_cluster(df_eval, fcm_eval$cluster)




results <- data.frame(
  Method = c("KMeans","KMedian","DBSCAN","MeanShift","FCM"),
  Silhouette = c(eval_kmeans[1],
                 eval_kmedian[1],
                 eval_dbscan[1],
                 eval_meanshift[1],
                 eval_fcm[1]),
  Dunn = c(eval_kmeans[2],
           eval_kmedian[2],
           eval_dbscan[2],
           eval_meanshift[2],
           eval_fcm[2])
)

print(results)




best_method <- results[which.max(results$Silhouette), ]
print(best_method)




data$Cluster <- kmeans_res$cluster

table(data$Cluster)

cluster_summary <- data %>%
  group_by(Cluster) %>%
  summarise_all(mean)

print(cluster_summary)




library(ggplot2)

pca <- prcomp(df_scaled)

pca_data <- data.frame(pca$x[,1:2])
pca_data$Cluster <- as.factor(data$Cluster)

ggplot(pca_data, aes(PC1, PC2, color = Cluster)) +
  geom_point() +
  ggtitle("Cluster KMeans")

ggplot(data, aes(x = as.factor(Cluster))) +
  geom_bar(fill = "skyblue") +
  ggtitle("Distribusi Cluster")

ggplot(data, aes(x = as.factor(Cluster), y = Area)) +
  geom_boxplot() +
  ggtitle("Area per Cluster")

ggplot(data, aes(x = as.factor(Cluster), y = Perimeter)) +
  geom_boxplot() +
  ggtitle("Perimeter per Cluster")
  

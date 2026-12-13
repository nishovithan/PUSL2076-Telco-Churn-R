library(tidyverse)
library(factoextra)

df <- readRDS("data/clean.rds")

num <- df |> select(tenure, monthly_charges, total_charges) |> scale()

p_elbow <- fviz_nbclust(num, kmeans, method = "wss")
ggsave("outputs/11_elbow.png", p_elbow, width = 7, height = 5)

p_sil <- fviz_nbclust(num, kmeans, method = "silhouette")
ggsave("outputs/12_silhouette.png", p_sil, width = 7, height = 5)

best_k <- as.integer(as.character(p_sil$data$clusters[which.max(p_sil$data$y)]))
print(best_k)

set.seed(123)
km <- kmeans(num, centers = best_k, nstart = 25)
df$cluster <- factor(km$cluster)

profile <- df |>
  group_by(cluster) |>
  summarise(customers   = n(),
            avg_tenure  = round(mean(tenure), 1),
            avg_monthly = round(mean(monthly_charges), 1),
            avg_total   = round(mean(total_charges), 1),
            churn_rate  = round(mean(churn == "Yes") * 100, 1))
print(profile)
write_csv(profile, "outputs/cluster_profile.csv")

p_clu <- fviz_cluster(km, data = num, geom = "point")
ggsave("outputs/13_clusters.png", p_clu, width = 7, height = 5)
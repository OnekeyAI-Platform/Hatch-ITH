library(ConsensusClusterPlus)
library(dplyr)
library(flexclust) 
feature_path <- ""
group_path   <- "" # should inclued ID, Group (train/test)
results_directory <- ""
if (!dir.exists(results_directory)) {
  dir.create(results_directory, recursive = TRUE)
}
my_data_raw <- read.csv(feature_path, row.names = 1, check.names = FALSE)
group_info  <- read.csv(group_path)
train_ids <- group_info$ID[group_info$Group == "train"]
test_ids  <- group_info$ID[group_info$Group == "test"]
train_raw <- as.matrix(my_data_raw[train_ids, ])
test_raw  <- as.matrix(my_data_raw[test_ids, ])
train_scaled_obj <- scale(train_raw)
train_mean <- attr(train_scaled_obj, "scaled:center")
train_sd   <- attr(train_scaled_obj, "scaled:scale")
test_scaled <- scale(test_raw, center = train_mean, scale = train_sd)
d_train_matrix <- t(as.matrix(train_scaled_obj))
print(paste("Training Data:", ncol(d_train_matrix), "Test Data:", nrow(test_scaled)))
print("------------------------------------------------")
print(paste("Start:", Sys.time()))
print("------------------------------------------------")
results <- ConsensusClusterPlus(
  d = d_train_matrix,
  maxK = 6,
  reps = 1000,
  pItem = 0.8,
  pFeature = 1.0,
  clusterAlg = "km",
  distance = "euclidean",
  title = results_directory,
  plot = "pdf",              
  seed = 123456,             
  verbose = TRUE           
)
best_k <- 2 
train_labels <- results[[best_k]][["consensusClass"]]
print(paste("K =", best_k, "Test cohort label..."))
centroids <- aggregate(as.data.frame(train_scaled_obj), 
                       by = list(Cluster = train_labels), 
                       FUN = mean)
rownames(centroids) <- centroids$Cluster
centroids$Cluster <- NULL
dist_matrix <- dist2(test_scaled, as.matrix(centroids))
test_true_labels <- apply(dist_matrix, 1, which.min)
icl <- calcICL(results, title = results_directory, plot = "pdf")
train_df <- data.frame(ID = names(train_labels), 
                       Label = train_labels, 
                       Group = "train")
test_df  <- data.frame(ID = names(test_true_labels), 
                       Label = test_true_labels, 
                       Group = "test")
final_output <- rbind(train_df, test_df)
write.csv(final_output, file.path(results_directory, "final_cluster_labels.csv"), row.names = FALSE)

print("------------------------------------------------")
print(paste("FINISH！"))
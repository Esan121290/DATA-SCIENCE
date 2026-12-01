
set.seed(123)


group_no <- "03"                 
data_file <- paste0("ids_final_dataset_sample_group_", group_no, ".csv")
output_dir <- "outputs"
if (!dir.exists(output_dir)) dir.create(output_dir)

cat("Running IDS final project for group", group_no, "\n")
cat("Reading dataset:", data_file, "\n")



if (!file.exists(data_file)) {
  stop(paste("Dataset file not found:", data_file,
             "\nKeep the CSV file in the same folder as this R script."))
}

articles <- read.csv(data_file, stringsAsFactors = FALSE)
required_cols <- c("article_id", "title", "abstract", "keywords")
missing_cols <- setdiff(required_cols, names(articles))
if (length(missing_cols) > 0) {
  stop(paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
}

articles$text <- paste(articles$title, articles$abstract, articles$keywords)
articles$text[is.na(articles$text)] <- ""
cat("Total documents:", nrow(articles), "\n")



stop_words <- c(
  "a","an","the","and","or","but","if","while","with","without","of","to","in","on","for","from",
  "by","at","as","is","are","was","were","be","been","being","this","that","these","those","it",
  "its","into","their","there","we","our","they","them","he","she","his","her","you","your","i",
  "using","use","used","study","paper","work","system","systems","model","models","tool","tools",
  "analysis","approach","method","methods","result","results","finding","findings"
)

simple_lemma <- function(tokens) {
  tokens <- gsub("ies$", "y", tokens)
  tokens <- gsub("ing$", "", tokens)
  tokens <- gsub("ed$", "", tokens)
  tokens <- gsub("s$", "", tokens)
  tokens
}

preprocess_text <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z\\s]", " ", x)
  x <- gsub("\\s+", " ", x)
  tokens <- unlist(strsplit(trimws(x), "\\s+"))
  tokens <- tokens[nchar(tokens) >= 3]
  tokens <- tokens[!(tokens %in% stop_words)]
  tokens <- simple_lemma(tokens)
  tokens <- tokens[nchar(tokens) >= 3]
  paste(tokens, collapse = " ")
}

articles$clean_text <- vapply(articles$text, preprocess_text, character(1))
token_list <- strsplit(articles$clean_text, "\\s+")
token_list <- lapply(token_list, function(x) x[x != ""])




vocab <- sort(unique(unlist(token_list)))
if (length(vocab) < 2) stop("Vocabulary is too small after preprocessing.")

raw_df <- sapply(vocab, function(term) sum(sapply(token_list, function(doc) term %in% doc)))
min_df <- 2
max_df <- floor(0.85 * nrow(articles))
vocab <- vocab[raw_df >= min_df & raw_df <= max_df]
cat("Vocabulary size after filtering:", length(vocab), "\n")

n_docs <- nrow(articles)
dtm <- matrix(0, nrow = n_docs, ncol = length(vocab))
colnames(dtm) <- vocab
rownames(dtm) <- articles$article_id

for (i in seq_len(n_docs)) {
  tokens <- token_list[[i]]
  tokens <- tokens[tokens %in% vocab]
  if (length(tokens) > 0) {
    counts <- table(tokens)
    dtm[i, names(counts)] <- as.numeric(counts)
  }
}

row_totals <- rowSums(dtm)
row_totals[row_totals == 0] <- 1
tf <- dtm / row_totals
doc_freq <- colSums(dtm > 0)
idf <- log((n_docs + 1) / (doc_freq + 1)) + 1
tfidf <- sweep(tf, 2, idf, "*")
tfidf[is.na(tfidf)] <- 0


write.csv(articles, file.path(output_dir, "preprocessed_articles.csv"), row.names = FALSE)
write.csv(as.data.frame(tfidf), file.path(output_dir, "tfidf_matrix.csv"), row.names = TRUE)




cosine_distance <- function(x) {
  x <- as.matrix(x)
  norms <- sqrt(rowSums(x^2))
  norms[norms == 0] <- 1
  sim <- (x %*% t(x)) / (norms %o% norms)
  sim[sim > 1] <- 1
  sim[sim < -1] <- -1
  as.dist(1 - sim)
}

davies_bouldin <- function(x, labels) {
  x <- as.matrix(x)
  clusters <- sort(unique(labels))
  centers <- list()
  scatter <- numeric(length(clusters))

  for (i in seq_along(clusters)) {
    cl <- clusters[i]
    members <- x[labels == cl, , drop = FALSE]
    centers[[i]] <- colMeans(members)
    if (nrow(members) == 1) {
      scatter[i] <- 0
    } else {
      diffs <- sweep(members, 2, centers[[i]], "-")
      scatter[i] <- mean(sqrt(rowSums(diffs^2)))
    }
  }

  db_values <- numeric(length(clusters))
  for (i in seq_along(clusters)) {
    ratios <- c()
    for (j in seq_along(clusters)) {
      if (i != j) {
        center_dist <- sqrt(sum((centers[[i]] - centers[[j]])^2))
        if (center_dist == 0) center_dist <- .Machine$double.eps
        ratios <- c(ratios, (scatter[i] + scatter[j]) / center_dist)
      }
    }
    db_values[i] <- max(ratios)
  }
  mean(db_values)
}

cos_dist <- cosine_distance(tfidf)




k_values <- 2:8
evaluation <- data.frame(method = character(), k = integer(),
                         silhouette_score = numeric(), davies_bouldin_index = numeric())

for (k in k_values) {
  km <- kmeans(tfidf, centers = k, nstart = 25, iter.max = 100)

  sil_value <- NA
  if (requireNamespace("cluster", quietly = TRUE)) {
    sil_value <- mean(cluster::silhouette(km$cluster, cos_dist)[, 3])
  }

  db_value <- davies_bouldin(tfidf, km$cluster)

  evaluation <- rbind(evaluation, data.frame(
    method = "K-Means",
    k = k,
    silhouette_score = round(sil_value, 4),
    davies_bouldin_index = round(db_value, 4)
  ))
}


if (all(is.na(evaluation$silhouette_score))) {
  best_k <- 6
} else {
  best_k <- evaluation$k[which.max(evaluation$silhouette_score)]
}
cat("Selected number of clusters:", best_k, "\n")

final_kmeans <- kmeans(tfidf, centers = best_k, nstart = 50, iter.max = 100)
articles$kmeans_cluster <- final_kmeans$cluster




hc <- hclust(cos_dist, method = "average")
articles$hierarchical_cluster <- cutree(hc, k = best_k)



if (requireNamespace("dbscan", quietly = TRUE)) {
  hdb <- dbscan::hdbscan(tfidf, minPts = 5)
  articles$hdbscan_cluster <- hdb$cluster
  cat("HDBSCAN completed. Cluster 0 means noise/outlier.\n")
} else {
  articles$hdbscan_cluster <- NA
  cat("Package 'dbscan' not found. HDBSCAN skipped. To run HDBSCAN, install.packages('dbscan').\n")
}




projection_method <- "UMAP"
if (requireNamespace("uwot", quietly = TRUE)) {
  n_neighbors <- min(10, nrow(tfidf) - 1)
  projection <- uwot::umap(tfidf, n_neighbors = n_neighbors, min_dist = 0.1,
                           metric = "cosine", n_components = 2, verbose = FALSE)
} else {
  projection_method <- "PCA fallback"
  cat("Package 'uwot' not found. PCA fallback used for 2D visualization.\n")
  pca_model <- prcomp(tfidf, center = TRUE, scale. = FALSE)
  projection <- pca_model$x[, 1:2]
}

plot_df <- data.frame(
  Dim1 = projection[, 1],
  Dim2 = projection[, 2],
  Cluster = as.factor(articles$kmeans_cluster),
  Title = articles$title
)



top_terms <- data.frame(cluster = integer(), rank = integer(), term = character(), mean_tfidf = numeric())
for (cl in sort(unique(articles$kmeans_cluster))) {
  cluster_matrix <- tfidf[articles$kmeans_cluster == cl, , drop = FALSE]
  scores <- colMeans(cluster_matrix)
  top_ids <- order(scores, decreasing = TRUE)[1:min(10, length(scores))]
  temp <- data.frame(
    cluster = cl,
    rank = seq_along(top_ids),
    term = names(scores)[top_ids],
    mean_tfidf = round(scores[top_ids], 5)
  )
  top_terms <- rbind(top_terms, temp)
}

cluster_summary <- aggregate(article_id ~ kmeans_cluster, data = articles, FUN = length)
names(cluster_summary) <- c("cluster", "article_count")




write.csv(evaluation, file.path(output_dir, "evaluation_metrics.csv"), row.names = FALSE)
write.csv(top_terms, file.path(output_dir, "cluster_top_terms.csv"), row.names = FALSE)
write.csv(cluster_summary, file.path(output_dir, "cluster_summary.csv"), row.names = FALSE)
write.csv(articles, file.path(output_dir, "clustered_articles.csv"), row.names = FALSE)


png(file.path(output_dir, "cluster_sizes.png"), width = 900, height = 650)
barplot(table(articles$kmeans_cluster),
        main = "Cluster Size Distribution",
        xlab = "K-Means Cluster",
        ylab = "Number of Articles")
dev.off()


if (requireNamespace("ggplot2", quietly = TRUE)) {
  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = Dim1, y = Dim2, color = Cluster)) +
    ggplot2::geom_point(size = 2.8, alpha = 0.85) +
    ggplot2::labs(title = paste(projection_method, "Visualization of Human-AI Research Clusters"),
                  x = "Dimension 1", y = "Dimension 2") +
    ggplot2::theme_minimal()
  ggplot2::ggsave(file.path(output_dir, "umap_clusters.png"), p, width = 8, height = 5, dpi = 300)
} else {
  png(file.path(output_dir, "umap_clusters.png"), width = 1000, height = 700)
  plot(plot_df$Dim1, plot_df$Dim2,
       col = as.numeric(plot_df$Cluster), pch = 19,
       xlab = "Dimension 1", ylab = "Dimension 2",
       main = paste(projection_method, "Visualization of Human-AI Research Clusters"))
  legend("topright", legend = levels(plot_df$Cluster),
         col = seq_along(levels(plot_df$Cluster)), pch = 19,
         title = "Cluster")
  dev.off()
}

cat("\nProject completed successfully.\n")
cat("Output files are saved in:", output_dir, "\n")
cat("Important outputs: evaluation_metrics.csv, cluster_top_terms.csv, clustered_articles.csv, umap_clusters.png\n")

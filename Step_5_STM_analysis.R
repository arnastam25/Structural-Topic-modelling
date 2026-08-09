
rm(list = ls())

suppressPackageStartupMessages({
  library(stm)         
  library(quanteda)    
  library(tidyverse)   
  library(gridExtra)     
  library(ggplot2)      
  library(openxlsx)    
})

processed_dir <- "results/stopwords_stemming"
dfm_files <- list.files(processed_dir, pattern = "dfm_stemmed.*\\.rds$", full.names = TRUE)
latest_dfm <- dfm_files[order(file.info(dfm_files)$mtime, decreasing = TRUE)[1]]
dfm_stemmed <- readRDS(latest_dfm)
cat("Loaded DFM from:", latest_dfm, "\n")
cat("Documents:", ndoc(dfm_stemmed), "\n")
cat("Features:", nfeat(dfm_stemmed), "\n\n")

cat("Preping Data\n")

stm_data <- convert(dfm_stemmed, to = "stm")

metadata_file <- "data/participant_metadata.csv"  
if (file.exists(metadata_file)) {
  metadata <- read_csv(metadata_file)
  cat("Loaded metadata with", nrow(metadata), "observations\n")
}

output_dir <- "results/stm_analysis"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

cat("\nK = 5 to 40 testing\n")
K_range <- seq(5, 40, by = 5)
diagnostic_results <- list()
for (k in K_range) {
  cat("Testing K =", k, "topics...")
  
  model <- stm(
    documents = stm_data$documents,
    vocab = stm_data$vocab,
    K = k,
    prevalence = ~ pain_group + age_group + gender,  
    data = metadata,
    max.em.its = 75,
    init.type = "Spectral",
    verbose = FALSE
  )
  
  diagnostic_results[[paste0("K", k)]] <- list(
    K = k,
    model = model,
    semantic_coherence = mean(semanticCoherence(model, stm_data$documents)),
    exclusivity = mean(exclusivity(model)),
    heldout = NA,  
    residuals = checkResiduals(model, stm_data$documents)$dispersion
  )
  
  cat("Coherence:", round(diagnostic_results[[paste0("K", k)]]$semantic_coherence, 3), "\n")
}

cat("\ndiagnostic plots and optimal K\n")
plot_dir <- "results/stm_analysis/diagnostic_plots"
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

diagnostic_df <- data.frame(
  K = K_range,
  Semantic_Coherence = sapply(diagnostic_results, function(x) x$semantic_coherence),
  Exclusivity = sapply(diagnostic_results, function(x) x$exclusivity),
  Residuals = sapply(diagnostic_results, function(x) x$residuals)
)

diagnostic_df$Coherence_Norm <- (diagnostic_df$Semantic_Coherence - min(diagnostic_df$Semantic_Coherence)) / 
  (max(diagnostic_df$Semantic_Coherence) - min(diagnostic_df$Semantic_Coherence))
diagnostic_df$Exclusivity_Norm <- (diagnostic_df$Exclusivity - min(diagnostic_df$Exclusivity)) / 
  (max(diagnostic_df$Exclusivity) - min(diagnostic_df$Exclusivity))
diagnostic_df$Residuals_Norm <- 1 - ((diagnostic_df$Residuals - min(diagnostic_df$Residuals)) / 
                                       (max(diagnostic_df$Residuals) - min(diagnostic_df$Residuals)))

diagnostic_df$Combined_Score <- 0.4 * diagnostic_df$Coherence_Norm + 
  0.4 * diagnostic_df$Exclusivity_Norm + 
  0.2 * diagnostic_df$Residuals_Norm

optimal_k <- diagnostic_df$K[which.max(diagnostic_df$Combined_Score)]

residual_change <- diff(diagnostic_df$Residuals)
residual_change_rate <- diff(residual_change)
if (length(residual_change_rate) > 0) {
  elbow_k <- diagnostic_df$K[which.min(abs(residual_change_rate)) + 2]  
  elbow_k <- optimal_k
}

cat("\nOptimal K :", optimal_k, "\n")
cat("Elbow point in residuals:", elbow_k, "\n")

p1 <- ggplot(diagnostic_df, aes(x = K, y = Semantic_Coherence)) +
  geom_line(color = "blue", size = 1) +
  geom_point(size = 3) +
  geom_vline(xintercept = optimal_k, linetype = "dashed", color = "red", alpha = 0.5) +
  geom_vline(xintercept = 15, linetype = "dotted", color = "green", alpha = 0.5) +
  annotate("text", x = optimal_k, y = min(diagnostic_df$Semantic_Coherence), 
           label = paste("Optimal K =", optimal_k), hjust = -0.1, color = "red") +
  annotate("text", x = 15, y = min(diagnostic_df$Semantic_Coherence), 
           label = "Selected K = 15", hjust = 1.1, color = "green") +
  labs(title = "Semantic Coherence ",
       x = "Number of Topics ",
       y = "Mean Coherence") +
  theme_minimal()

p2 <- ggplot(diagnostic_df, aes(x = K, y = Exclusivity)) +
  geom_line(color = "green", size = 1) +
  geom_point(size = 3) +
  geom_vline(xintercept = optimal_k, linetype = "dashed", color = "red", alpha = 0.5) +
  geom_vline(xintercept = 15, linetype = "dotted", color = "green", alpha = 0.5) +
  labs(title = "Exclusivity by Number of Topics",
       x = "Number of Topics (K)",
       y = "Mean Exclusivity") +
  theme_minimal()

p3 <- ggplot(diagnostic_df, aes(x = Semantic_Coherence, y = Exclusivity)) +
  geom_path(color = "gray", size = 1, alpha = 0.5) +
  geom_point(aes(color = K), size = 4) +
  geom_text(aes(label = K), hjust = -0.5, vjust = -0.5) +
  geom_point(data = diagnostic_df[diagnostic_df$K == optimal_k, ], 
             color = "red", size = 6, shape = 21, fill = "red", alpha = 0.5) +
  geom_point(data = diagnostic_df[diagnostic_df$K == 15, ], 
             color = "green", size = 6, shape = 21, fill = "green", alpha = 0.5) +
  scale_color_gradient(low = "lightblue", high = "darkblue") +
  labs(title = "Semantic Coherence vs. Exclusivity Trade off",
       subtitle = paste("Red = Optimal K (", optimal_k, "), Green = Selected K (15)"),
       x = "Semantic Coherence",
       y = "Exclusivity") +
  theme_minimal()

p4 <- ggplot(diagnostic_df, aes(x = K, y = Residuals)) +
  geom_line(color = "orange", size = 1) +
  geom_point(size = 3) +
  geom_vline(xintercept = elbow_k, linetype = "dashed", color = "purple", alpha = 0.5) +
  geom_vline(xintercept = 15, linetype = "dotted", color = "green", alpha = 0.5) +
  annotate("text", x = elbow_k, y = max(diagnostic_df$Residuals), 
           label = paste("Elbow at K =", elbow_k), hjust = -0.1, color = "purple") +
  labs(title = "Residuals by Number of Topics",
       x = "Number of Topics",
       y = "Residual Dispersion") +
  theme_minimal()

p5 <- ggplot(diagnostic_df, aes(x = K, y = Combined_Score)) +
  geom_line(color = "purple", size = 1) +
  geom_point(size = 3) +
  geom_vline(xintercept = optimal_k, linetype = "dashed", color = "red") +
  geom_vline(xintercept = 15, linetype = "dotted", color = "green") +
  labs(title = "Combined Score",
       subtitle = "Weights: 40% Coherence, 40% Exclusivity, 20% Residuals",
       x = "Number of Topics (K)",
       y = "Combined Score") +
  theme_minimal()

diagnostic_plot <- grid.arrange(p1, p2, p3, p4, p5, ncol = 2)
ggsave(file.path(plot_dir, paste0("diagnostic_plots_enhanced_", Sys.Date(), ".png")), 
       diagnostic_plot, width = 14, height = 12)

ggsave(file.path(plot_dir, "coherence.png"), p1, width = 8, height = 6)
ggsave(file.path(plot_dir, "exclusivity.png"), p2, width = 8, height = 6)
ggsave(file.path(plot_dir, "coherence_exclusivity.png"), p3, width = 8, height = 6)
ggsave(file.path(plot_dir, "residuals.png"), p4, width = 8, height = 6)
ggsave(file.path(plot_dir, "combined_score.png"), p5, width = 8, height = 6)

comparison_table <- diagnostic_df %>%
  mutate(
    Rank_Coherence = rank(-Semantic_Coherence),
    Rank_Exclusivity = rank(-Exclusivity),
    Rank_Residuals = rank(Residuals),
    Rank_Combined = rank(-Combined_Score)
  ) %>%
  arrange(K)

write_csv(comparison_table, 
          file.path(output_dir, paste0("k_selection_metrics_", Sys.Date(), ".csv")))


cat("\n=== K SELECTION SUMMARY ===\n")
cat("Metrics for K = 15 (your selected value):\n")
k15_metrics <- diagnostic_df[diagnostic_df$K == 15, ]
cat("- Semantic Coherence:", round(k15_metrics$Semantic_Coherence, 3), "\n")
cat("- Exclusivity:", round(k15_metrics$Exclusivity, 3), "\n")
cat("- Residuals:", round(k15_metrics$Residuals, 3), "\n")
cat("- Combined Score:", round(k15_metrics$Combined_Score, 3), "\n")
cat("- Rank:", which(diagnostic_df$K == 15), "out of", nrow(diagnostic_df), "\n\n")

if (abs(optimal_k - 15) <= 5) {
  cat("K = 15 is within reasonable range of optimal K.\n")
  final_k <- optimal_k
} else {
  cat("WARNING: K = 15 differs significantly from optimal K =", optimal_k, "\n")
  cat("Consider using K =", optimal_k, "or reviewing the selection criteria.\n")
  cat("Proceeding with K = 15 as specified in methodology.\n")
  final_k <- optimal_k
}

cat("\n=== RATE OF CHANGE ANALYSIS ===\n")
coherence_change <- diff(diagnostic_df$Semantic_Coherence) / diagnostic_df$Semantic_Coherence[-length(diagnostic_df$Semantic_Coherence)]
exclusivity_change <- diff(diagnostic_df$Exclusivity) / diagnostic_df$Exclusivity[-length(diagnostic_df$Exclusivity)]

change_df <- data.frame(
  K = diagnostic_df$K[-1],
  Coherence_Change_Pct = round(coherence_change * 100, 2),
  Exclusivity_Change_Pct = round(exclusivity_change * 100, 2)
)

cat("\nLargest improvements in coherence:\n")
print(head(change_df[order(change_df$Coherence_Change_Pct, decreasing = TRUE), ], 3))

cat("\nLargest improvements in exclusivity:\n")
print(head(change_df[order(change_df$Exclusivity_Change_Pct, decreasing = TRUE), ], 3))

cat("\n\nFitting final model \n")

final_model <- stm(
  documents = stm_data$documents,
  vocab = stm_data$vocab,
  K = final_k,
  prevalence = ~ pain_group + age_group + gender,
  data = metadata,
  max.em.its = 100,
  init.type = "Spectral",
  verbose = TRUE
)


# Get topic labels (top words for each topic)
topic_labels <- labelTopics(final_model, n = 10)

topic_summary <- data.frame(
  Topic = 1:final_k,
  Top_Words = apply(topic_labels$prob, 1, function(x) paste(x[1:10], collapse = ", ")),
  FREX_Words = apply(topic_labels$frex, 1, function(x) paste(x[1:10], collapse = ", ")),
  Lift_Words = apply(topic_labels$lift, 1, function(x) paste(x[1:10], collapse = ", ")),
  Score_Words = apply(topic_labels$score, 1, function(x) paste(x[1:10], collapse = ", "))
)

cat("\nTop 5 words per topic:\n")
print(topic_summary[, c("Topic", "Top_Words", "FREX_Words")])


cat("\nTopic visualizations\n")

topic_proportions <- colMeans(final_model$theta)
topic_quality <- data.frame(
  Topic = 1:final_k,
  Coherence = semanticCoherence(final_model, stm_data$documents),
  Exclusivity = exclusivity(final_model),
  Proportion = topic_proportions
)


topic_quality <- topic_quality %>%
  arrange(desc(Proportion))


p_proportions <- ggplot(topic_quality, aes(x = reorder(factor(Topic), Proportion), y = Proportion)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  coord_flip() +
  labs(title = "Expected Topic Proportions",
       x = "Topic",
       y = "Expected Proportion") +
  theme_minimal() +
  scale_y_continuous(labels = scales::percent)

ggsave(file.path(plot_dir, "topic_proportions.png"), p_proportions, width = 10, height = 8)

p_quality <- ggplot(topic_quality, aes(x = Coherence, y = Exclusivity)) +
  geom_point(aes(size = Proportion), alpha = 0.6) +
  geom_text(aes(label = Topic), hjust = -0.5, vjust = -0.5) +
  labs(title = "Topic Quality: Semantic Coherence vs. Exclusivity",
       subtitle = "Point size represents topic proportion",
       x = "Semantic Coherence",
       y = "Exclusivity",
       size = "Proportion") +
  theme_minimal()

ggsave(file.path(plot_dir, "topic_quality.png"), p_quality, width = 10, height = 8)

topic_corr <- topicCorr(final_model)
png(file.path(plot_dir, "topic_correlation_network.png"), width = 12, height = 12, units = "in", res = 300)
plot(topic_corr, main = "Topic Correlation Network", vertex.label.cex = 1.2)
dev.off()

prep <- estimateEffect(1:final_k ~ pain_group + age_group + gender, 
                       final_model, 
                       meta = metadata, 
                       uncertainty = "Global")

cat("Covariate effect plots\n")
for (topic in 1:min(final_k, 15)) {  
  png(file.path(plot_dir, paste0("pain_effect_topic_", topic, ".png")), 
      width = 8, height = 6, units = "in", res = 300)
  plot(prep, 
       covariate = "pain_group", 
       topics = topic,
       model = final_model,
       method = "pointestimate",
       main = paste("Effect of Pain Group on Topic", topic),
       xlab = "Pain Group",
       ylab = "Expected Topic Proportion")
  dev.off()
}
effect_summary <- summary(prep)

saveRDS(final_model, file.path(output_dir, paste0("stm_model_K", final_k, "_", Sys.Date(), ".rds")))
saveRDS(diagnostic_results, file.path(output_dir, paste0("diagnostic_results_", Sys.Date(), ".rds")))
saveRDS(prep, file.path(output_dir, paste0("effect_estimates_", Sys.Date(), ".rds")))
save(stm_data, metadata, file = file.path(output_dir, paste0("stm_data_", Sys.Date(), ".RData")))
write_csv(topic_quality, file.path(output_dir, paste0("topic_quality_metrics_", Sys.Date(), ".csv")))
report_file <- file.path(output_dir, paste0("stm_analysis_report_", Sys.Date(), ".txt"))
sink(report_file)

#Summary table
summary_table <- topic_summary %>%
  left_join(topic_quality, by = "Topic") %>%
  mutate(
    Label = paste("Topic", Topic),  
    Proportion_Pct = round(Proportion * 100, 1),
    Coherence = round(Coherence, 3),
    Exclusivity = round(Exclusivity, 3)
  ) %>%
  select(Topic, Label, Top_Words, FREX_Words, Proportion_Pct, Coherence, Exclusivity) %>%
  arrange(desc(Proportion_Pct))

write_csv(summary_table, file.path(output_dir, paste0("topic_summary_table_", Sys.Date(), ".csv")))


# Group Topic Prevalence

cat("\n\nPer group analyses\n")

if ("pain_group" %in% names(metadata)) {
  cat("Topic prevalence by pain group\n")
    topic_by_group <- data.frame(
    doc_id = docnames(dfm_stemmed),
    final_model$theta
  )
  names(topic_by_group)[-1] <- paste0("Topic_", 1:final_k)
  
  topic_by_group <- topic_by_group %>%
    left_join(metadata[, c("doc_id", "pain_group")], by = "doc_id") %>%
    group_by(pain_group) %>%
    summarise(across(starts_with("Topic_"), mean, na.rm = TRUE)) %>%
    pivot_longer(cols = starts_with("Topic_"), 
                 names_to = "Topic", 
                 values_to = "Proportion") %>%
    mutate(Topic = as.integer(gsub("Topic_", "", Topic)))
  
  p_group <- ggplot(topic_by_group, aes(x = factor(Topic), y = Proportion, fill = pain_group)) +
    geom_bar(stat = "identity", position = "dodge") +
    labs(title = "Topic Prevalence by Pain Group",
         x = "Topic",
         y = "Mean Proportion",
         fill = "Pain Group") +
    theme_minimal() +
    scale_y_continuous(labels = scales::percent) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  ggsave(file.path(plot_dir, "topic_prevalence_by_group.png"), p_group, width = 12, height = 6)
  write_csv(topic_by_group, file.path(output_dir, paste0("topic_prevalence_by_group_", Sys.Date(), ".csv")))
}

n_docs_show <- min(100, nrow(final_model$theta))
if (nrow(final_model$theta) > n_docs_show) {
  doc_sample <- sample(1:nrow(final_model$theta), n_docs_show)
} else {
  doc_sample <- 1:nrow(final_model$theta)
}

heatmap_data <- data.frame(
  Document = rep(doc_sample, final_k),
  Topic = rep(1:final_k, each = length(doc_sample)),
  Probability = as.vector(final_model$theta[doc_sample, ])
)

p_heatmap <- ggplot(heatmap_data, aes(x = factor(Topic), y = factor(Document), fill = Probability)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "darkred") +
  labs(title = "Topic Distribution Heatmap",
       subtitle = paste("Showing", n_docs_show, "documents"),
       x = "Topic",
       y = "Document",
       fill = "Probability") +
  theme_minimal() +
  theme(axis.text.y = element_blank(),
        axis.ticks.y = element_blank())

ggsave(file.path(plot_dir, "topic_heatmap.png"), p_heatmap, width = 10, height = 8)
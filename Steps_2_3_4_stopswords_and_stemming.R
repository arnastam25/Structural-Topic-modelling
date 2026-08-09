
# Clear workspace
rm(list = ls())

suppressPackageStartupMessages({
  library(quanteda)
  library(quanteda.textstats)
  library(SnowballC)  # For stemming
  library(tidyverse)
})

if (!require(textstem)) {
  install.packages("textstem")
  library(textstem)
}


cat("Tokenized data...\n")

token_dir <- "results/tokenized_data"
token_files <- list.files(token_dir, pattern = "tokens_basic.*\\.rds$", full.names = TRUE)

if (length(token_files) == 0) {
  stop("No tokenized data found. Please run tokenize_transcripts.R first.")
}

latest_tokens <- token_files[order(file.info(token_files)$mtime, decreasing = TRUE)[1]]
tokens_basic <- readRDS(latest_tokens)
cat("Loaded tokens from:", latest_tokens, "\n")
cat("Number of documents:", ndoc(tokens_basic), "\n")
cat("Total tokens before processing:", sum(ntoken(tokens_basic)), "\n\n")

dfm_files <- list.files(token_dir, pattern = "dfm_tokens.*\\.rds$", full.names = TRUE)
if (length(dfm_files) > 0) {
  latest_dfm <- dfm_files[order(file.info(dfm_files)$mtime, decreasing = TRUE)[1]]
  dfm_original <- readRDS(latest_dfm)
}


cat("Defining stop words\n")

standard_stopwords <- stopwords("en")
cat("Standard stop words:", length(standard_stopwords), "words\n")

custom_stopwords_add <- c(
  # Filler words
  "um", "uh", "ah", "eh", "oh", "hmm", "mm",
  "like", "just", "really", "actually", "basically", "literally",
  "kind", "sort", "quite", "rather", "pretty", "know",
  # Vague terms
  "thing", "things", "stuff", "something", "anything",
  "somebody", "someone", "anybody", "anyone",
  "lot", "lots", "bit", "little", "much", "many"
)

# Pain-related words to keep
pain_words_keep <- c(
  "pain", "painful", "pains", "pained",
  "hurt", "hurts", "hurting", "ache", "aches", "aching",
  "sore", "soreness", "tender", "tenderness",
  "feel", "feels", "feeling", "felt", "sensation", "sense",
  "numb", "numbness", "tingling", "burning", "stabbing",
  "sharp", "dull", "throbbing", "shooting", "electric",
  "severe", "mild", "moderate", "intense", "extreme",
  "constant", "chronic", "acute", "persistent",
  "always", "never", "sometimes", "often", "rarely",
  "body", "move", "movement", "moving", "walk", "walking",
  "sit", "sitting", "stand", "standing", "lie", "lying",
  "can", "cannot", "can't", "could", "couldn't",
  "able", "unable", "difficult", "difficulty", "hard",
  "help", "helps", "helped", "helping",
  "no", "not", "none", "nothing", "neither",
  "very", "too", "so", "more", "less", "most", "least",
  "bad", "worse", "worst", "good", "better", "best"
)

pain_stopwords <- unique(c(standard_stopwords, custom_stopwords_add))
pain_stopwords <- setdiff(pain_stopwords, pain_words_keep)

cat("\nFinal stop word list:", length(pain_stopwords), "words\n")
cat("Words removed from standard list:", length(pain_words_keep), "\n")
cat("Custom words added:", length(custom_stopwords_add), "\n\n")

cat("Remove stop words\n")

tokens_nostop <- tokens_select(
  tokens_basic,
  pattern = pain_stopwords,
  selection = "remove",
  padding = FALSE,  
  case_insensitive = TRUE
)

original_count <- sum(ntoken(tokens_basic))
nostop_count <- sum(ntoken(tokens_nostop))
reduction_percent <- (1 - nostop_count/original_count) * 100

cat("Tokens before stop word removal:", original_count, "\n")
cat("Tokens after stop word removal:", nostop_count, "\n")
cat("Reduction:", round(reduction_percent, 1), "%\n\n")

doc_stats_stopwords <- data.frame(
  doc_id = docnames(tokens_basic),
  tokens_original = ntoken(tokens_basic),
  tokens_nostop = ntoken(tokens_nostop),
  stopwords_removed = ntoken(tokens_basic) - ntoken(tokens_nostop),
  percent_removed = round((ntoken(tokens_basic) - ntoken(tokens_nostop)) / 
                            ntoken(tokens_basic) * 100, 1)
)

cat("Average stop words per document:", round(mean(doc_stats_stopwords$stopwords_removed)), "\n")
cat("Average % removed per document:", round(mean(doc_stats_stopwords$percent_removed), 1), "%\n\n")


cat("stemming\n")

tokens_stemmed_porter <- tokens_wordstem(
  tokens_nostop,
  language = "en" 
)

if (require(textstem, quietly = TRUE)) {
  cat("Creating lemmatized version...\n")
  
  tokens_char_list <- as.list(tokens_nostop)

  tokens_lemma_list <- lapply(tokens_char_list, function(doc_tokens) {
    if (length(doc_tokens) > 0) {
      lemmatize_words(doc_tokens)
    } else {
      character(0)
    }
  })

  tokens_lemmatized <- as.tokens(tokens_lemma_list)

  docnames(tokens_lemmatized) <- docnames(tokens_nostop)
}

nostop_types <- sum(ntype(tokens_nostop))
stemmed_types <- sum(ntype(tokens_stemmed_porter))
type_reduction <- (1 - stemmed_types/nostop_types) * 100

cat("\nStemming results:\n")
cat("before stemming:", nostop_types, "\n")
cat("after stemming:", stemmed_types, "\n")
cat("Dictionary size reduction:", round(type_reduction, 1), "%\n")

if (exists("tokens_lemmatized")) {
  lemma_types <- sum(ntype(tokens_lemmatized))
  lemma_reduction <- (1 - lemma_types/nostop_types) * 100
  cat("\nLemmatization results:\n")
  cat("after lemmatization:", lemma_types, "\n")
  cat("Dictionary reduction:", round(lemma_reduction, 1), "%\n")
}

cat("\n\nStemming correction\n")

dfm_nostop <- dfm(tokens_nostop)
dfm_stemmed <- dfm(tokens_stemmed_porter)

vocab_original <- featnames(dfm_nostop)
vocab_stemmed <- featnames(dfm_stemmed)

stem_examples <- data.frame()
set.seed(42)

cat("Testing stemming function...\n")
test_words <- c("running", "runs", "runner", "pain", "painful", "paining")
test_stems <- sapply(test_words, function(w) wordStem(w, language = "en"))
cat("Example stems:", paste(names(test_stems), "->", test_stems, collapse = ", "), "\n\n")


sample_stems <- sample(vocab_stemmed, min(100, length(vocab_stemmed)))

for (stem in sample_stems) {
  originals <- unique(vocab_original[sapply(vocab_original, function(w) {
      wordStem(w, language = "en") == stem
  })])
  
  if (length(originals) > 1) {  #
    stem_examples <- rbind(stem_examples, data.frame(
      stem = stem,
      original_words = paste(originals, collapse = ", "),
      n_variants = length(originals),
      stringsAsFactors = FALSE
    ))
  }
}

if (nrow(stem_examples) > 0) {
  stem_examples <- stem_examples[order(stem_examples$n_variants, decreasing = TRUE), ]
  cat("Examples of words that stem to the same root:\n")
}


cat("\n\nvisualizations\n")

library(ggplot2)
library(gridExtra)

plot_dir <- "results/stopwords_stemming/plots"
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

p1 <- ggplot(doc_stats_stopwords, aes(x = seq_along(doc_id), y = percent_removed)) +
  geom_bar(stat = "identity", fill = "coral", alpha = 0.7) +
  geom_hline(yintercept = mean(doc_stats_stopwords$percent_removed), 
             linetype = "dashed", color = "red", linewidth = 1) +
  labs(
    title = "Stop Word Removal by Document",
    x = "Document Index",
    y = "Percentage of Tokens Removed (%)",
    caption = paste("Average:", round(mean(doc_stats_stopwords$percent_removed), 1), "%")
  ) +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"))

ggsave(file.path(plot_dir, paste0("stopword_removal_by_doc_", Sys.Date(), ".png")), 
       p1, width = 10, height = 6)

processing_stages <- data.frame(
  Stage = c("Original", "Stop Words Removed", "Stemmed"),
  Total_Tokens = c(
    sum(ntoken(tokens_basic)),
    sum(ntoken(tokens_nostop)),
    sum(ntoken(tokens_stemmed_porter))
  ),
  Unique_Tokens = c(
    sum(ntype(tokens_basic)),
    sum(ntype(tokens_nostop)),
    sum(ntype(tokens_stemmed_porter))
  )
)

if (exists("tokens_lemmatized")) {
  processing_stages <- rbind(processing_stages, data.frame(
    Stage = "Lemmatized",
    Total_Tokens = sum(ntoken(tokens_lemmatized)),
    Unique_Tokens = sum(ntype(tokens_lemmatized))
  ))
}

processing_long <- processing_stages %>%
  pivot_longer(cols = c(Total_Tokens, Unique_Tokens),
               names_to = "Token_Type",
               values_to = "Count")

p2 <- ggplot(processing_long, aes(x = Stage, y = Count, fill = Token_Type)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Token Counts Across Processing Stages",
    x = "Processing Stage",
    y = "Number of Tokens",
    fill = "Token Type"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(size = 14, face = "bold"))

ggsave(file.path(plot_dir, paste0("token_counts_by_stage_", Sys.Date(), ".png")), 
       p2, width = 10, height = 6)

vocab_reduction <- data.frame(
  Stage = c("Original", "After Stop Words", "After Stemming"),
  Vocabulary_Size = c(
    sum(ntype(tokens_basic)),
    sum(ntype(tokens_nostop)),
    sum(ntype(tokens_stemmed_porter))
  )
)

vocab_reduction$Percentage <- round(
  vocab_reduction$Vocabulary_Size / vocab_reduction$Vocabulary_Size[1] * 100, 1
)

p3 <- ggplot(vocab_reduction, aes(x = Stage, y = Vocabulary_Size)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.7) +
  geom_text(aes(label = paste0(scales::comma(Vocabulary_Size), "\n(", Percentage, "%)")),
            vjust = -0.5, size = 4) +
  scale_y_continuous(labels = scales::comma, 
                     limits = c(0, max(vocab_reduction$Vocabulary_Size) * 1.1)) +
  labs(
    title = "Vocabulary Size Reduction Through Processing",
    x = "Processing Stage",
    y = "Number of Unique Tokens"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"))

ggsave(file.path(plot_dir, paste0("vocabulary_reduction_", Sys.Date(), ".png")), 
       p3, width = 8, height = 6)


cat("\nfrequencies after processing...\n")

top_n <- 30

freq_original <- featfreq(dfm(tokens_basic))
top_original <- head(sort(freq_original, decreasing = TRUE), top_n)

freq_nostop <- featfreq(dfm_nostop)
top_nostop <- head(sort(freq_nostop, decreasing = TRUE), top_n)

freq_stemmed <- featfreq(dfm_stemmed)
top_stemmed <- head(sort(freq_stemmed, decreasing = TRUE), top_n)

freq_comparison <- data.frame(
  Rank = 1:top_n,
  Original = paste0(names(top_original), " (", top_original, ")"),
  No_Stopwords = paste0(names(top_nostop), " (", top_nostop, ")"),
  Stemmed = paste0(names(top_stemmed), " (", top_stemmed, ")")
)

cat("\nTop 10 terms at each processing stage:\n")
print(head(freq_comparison, 10))


output_dir <- "results/stopwords_stemming"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

saveRDS(tokens_nostop, 
        file.path(output_dir, paste0("tokens_nostopwords_", Sys.Date(), ".rds")))
saveRDS(tokens_stemmed_porter, 
        file.path(output_dir, paste0("tokens_stemmed_porter_", Sys.Date(), ".rds")))

if (exists("tokens_lemmatized")) {
  saveRDS(tokens_lemmatized, 
          file.path(output_dir, paste0("tokens_lemmatized_", Sys.Date(), ".rds")))
}

saveRDS(dfm_nostop, 
        file.path(output_dir, paste0("dfm_nostopwords_", Sys.Date(), ".rds")))
saveRDS(dfm_stemmed, 
        file.path(output_dir, paste0("dfm_stemmed_", Sys.Date(), ".rds")))

write_csv(doc_stats_stopwords, 
          file.path(output_dir, paste0("stopword_removal_stats_", Sys.Date(), ".csv")))
write_csv(processing_stages, 
          file.path(output_dir, paste0("processing_stages_summary_", Sys.Date(), ".csv")))
write_csv(freq_comparison, 
          file.path(output_dir, paste0("top_terms_comparison_", Sys.Date(), ".csv")))

if (nrow(stem_examples) > 0) {
  write_csv(stem_examples, 
            file.path(output_dir, paste0("stemming_examples_", Sys.Date(), ".csv")))
}

writeLines(pain_stopwords, 
           file.path(output_dir, paste0("custom_stopwords_", Sys.Date(), ".txt")))

cat("\nfinal report\n")

report_file <- file.path(output_dir, paste0("stopwords_stemming_report_", Sys.Date(), ".txt"))
sink(report_file)

cat("Final Report\n")
cat("Original tokens:", sum(ntoken(tokens_basic)), "\n")
cat("After stop word removal:", sum(ntoken(tokens_nostop)), 
    sprintf("(%.1f%% reduction)", (1 - sum(ntoken(tokens_nostop))/sum(ntoken(tokens_basic))) * 100), "\n")
cat("After stemming:", sum(ntoken(tokens_stemmed_porter)), 
    sprintf("(%.1f%% from original)", (1 - sum(ntoken(tokens_stemmed_porter))/sum(ntoken(tokens_basic))) * 100), "\n")

if (exists("tokens_lemmatized")) {
  cat("After lemmatization:", sum(ntoken(tokens_lemmatized)), 
      sprintf("(%.1f%% from original)", (1 - sum(ntoken(tokens_lemmatized))/sum(ntoken(tokens_basic))) * 100), "\n")
}

cat("Original unique tokens:", sum(ntype(tokens_basic)), "\n")
cat("After stop word removal:", sum(ntype(tokens_nostop)), 
    sprintf("(%.1f%% reduction)", (1 - sum(ntype(tokens_nostop))/sum(ntype(tokens_basic))) * 100), "\n")
cat("After stemming:", sum(ntype(tokens_stemmed_porter)), 
    sprintf("(%.1f%% from original)", (1 - sum(ntype(tokens_stemmed_porter))/sum(ntype(tokens_basic))) * 100), "\n")

if (exists("tokens_lemmatized")) {
  cat("After lemmatization:", sum(ntype(tokens_lemmatized)), 
      sprintf("(%.1f%% from original)", (1 - sum(ntype(tokens_lemmatized))/sum(ntype(tokens_basic))) * 100), "\n")
}

cat("Total stop words defined:", length(pain_stopwords), "\n")
cat("Standard English stop words:", length(standard_stopwords), "\n")
cat("Custom stop words added:", length(custom_stopwords_add), "\n")
cat("Pain-related words preserved:", length(pain_words_keep), "\n")
cat("Average stop words per document:", round(mean(doc_stats_stopwords$stopwords_removed)), "\n")
cat("Average % tokens removed per document:", round(mean(doc_stats_stopwords$percent_removed), 1), "%\n")

if (nrow(stem_examples) > 0) {
  cat("Examples of multiple words stemming to same root:\n")
  examples_to_show <- head(stem_examples[stem_examples$n_variants > 1, ], 10)
  for (i in 1:nrow(examples_to_show)) {
    cat(sprintf("  '%s' <- %s\n", 
                examples_to_show$stem[i], 
                examples_to_show$original_words[i]))
  }
}

cat("1. tokens_nostopwords_*.rds - Tokens with stop words removed\n")
cat("2. tokens_stemmed_porter_*.rds - Stemmed tokens (Porter stemmer)\n")
if (exists("tokens_lemmatized")) {
  cat("3. tokens_lemmatized_*.rds - Lemmatized tokens\n")
}
cat("4. dfm_nostopwords_*.rds - Document-feature matrix without stop words\n")
cat("5. dfm_stemmed_*.rds - Document-feature matrix with stemmed tokens\n")
cat("6. Various CSV files with statistics and comparisons\n")
cat("7. Plots in /plots subfolder\n")

sink()  # Close report


cat("Summary:\n")
cat("- Removed", length(pain_stopwords), "stop words\n")
cat("- Reduced tokens by", round(reduction_percent, 1), "%\n")
cat("- Reduced vocabulary by", round(type_reduction, 1), "% through stemming\n\n")


metadata <- list(
  processing_date = Sys.Date(),
  n_documents = ndoc(tokens_basic),
  stopwords_removed = length(pain_stopwords),
  stemming_method = "Porter",
  original_tokens = sum(ntoken(tokens_basic)),
  final_tokens = sum(ntoken(tokens_stemmed_porter)),
  original_vocabulary = sum(ntype(tokens_basic)),
  final_vocabulary = sum(ntype(tokens_stemmed_porter)),
  files_created = list.files(output_dir, pattern = paste0("*", Sys.Date()))
)

saveRDS(metadata, file.path(output_dir, paste0("processing_metadata_", Sys.Date(), ".rds")))

rm(list = ls())

# required libraries
suppressPackageStartupMessages({
  library(quanteda)
  library(stm)
  library(tm)          
  library(SnowballC)   
  library(tidyverse)
  library(readtext)
})


# 1. Load transcripts

transcripts <- readtext("transcripts_cleaned/*.txt", encoding = "UTF-8")

transcript_df <- data.frame(
  doc_id = transcripts$doc_id,
  text = transcripts$text,
  file_number = gsub("\\.txt", "", basename(transcripts$doc_id)),
  stringsAsFactors = FALSE
)

cat("Loaded", nrow(transcript_df), "transcripts\n\n")

# 2. Clean 
cat("Cleaning text...\n")

clean_text_base <- function(text) {
  text <- tolower(text)
  text <- gsub("[[:punct:]]", " ", text)
  text <- gsub("[^[:alnum:][:space:]]", " ", text)
  text <- gsub("[[:digit:]]", " ", text)
  text <- gsub("\\s+", " ", text)
  text <- trimws(text)
  return(text)
}

transcript_df$text_cleaned_base <- sapply(transcript_df$text, clean_text_base)

# 3. Process with textProcessor
cat("Processing...\n")

# Prepare metadata
meta_data <- data.frame(
  file_number = transcript_df$file_number,
  doc_length_original = nchar(transcript_df$text),
  doc_length_cleaned = nchar(transcript_df$text_cleaned_base)
)

# Process documents
processed <- textProcessor(
  documents = transcript_df$text_cleaned_base,
  metadata = meta_data,
  lowercase = TRUE,
  removestopwords = TRUE,
  removenumbers = TRUE,
  removepunctuation = TRUE,
  stem = FALSE, 
  wordLengths = c(3, Inf),  
  sparselevel = .99,  
  language = "en",
  verbose = TRUE,  
  customstopwords = c("um", "uh", "like", "just", "really", "actually")
)

cat("\nInitial processing complete:\n")
cat("- Documents:", length(processed$documents), "\n")
cat("- Vocabulary size:", length(processed$vocab), "\n\n")

# 4. Prepare documents (remove sparse terms)
cat("Preparing documents (removing sparse terms)...\n")

out <- prepDocuments(
  processed$documents,
  processed$vocab,
  processed$meta,
  lower.thresh = 2,   
  upper.thresh = 70  
)

cat("\nDocument preparation complete:\n")
cat("- Documents retained:", length(out$documents), "\n")
cat("- Final vocabulary size:", length(out$vocab), "\n")

# Tokenize
toks <- tokens(corp,
               remove_punct = TRUE,
               remove_symbols = TRUE,
               remove_numbers = TRUE)

# Pain stopwords
pain_stopwords <- setdiff(
  c(stopwords("en"), "um", "uh", "like", "just", "really"),
  c("feel", "hurt", "can", "cannot", "no", "not", "very")
)

toks <- tokens_remove(toks, pain_stopwords)

# DFM
dfm_stm <- dfm(toks)
dfm_stm <- dfm_trim(dfm_stm, min_docfreq = 2)

cat("Quanteda processing complete:\n")
cat("- Documents:", ndoc(dfm_stm), "\n")
cat("- Features:", nfeat(dfm_stm), "\n\n")

# 6. Save data
cat("Saving processed data...\n")

dir.create("processed_data", showWarnings = FALSE)

saveRDS(out, "processed_data/stm_prepared_data.rds")
saveRDS(processed, "processed_data/stm_processed_raw.rds")

saveRDS(corp, "processed_data/corpus_quanteda.rds")
saveRDS(dfm_stm, "processed_data/dfm_quanteda.rds")

write.csv(
  data.frame(
    word = out$vocab,
    word_id = 1:length(out$vocab)
  ),
  "processed_data/vocabulary.csv",
  row.names = FALSE
)

write.csv(
  transcript_df[, c("file_number", "doc_id", "text_cleaned_base")],
  "processed_data/cleaned_transcripts.csv",
  row.names = FALSE
)

# 7. Create summary report
cat("\n", rep("=", 60), "\n", sep = "")
cat("PROCESSING COMPLETE - SUMMARY\n")
cat(rep("=", 60), "\n\n", sep = "")

# Top words
word_freq <- sort(table(unlist(processed$vocab)), decreasing = TRUE)
cat("Top 20 most frequent words in vocabulary:\n")
print(head(word_freq, 20))

cat("\n\nData saved in 'processed_data' folder\n")
cat("Ready for topic modeling with STM or quanteda!\n\n")

# Create a results directory
dir.create("results", showWarnings = FALSE)
dir.create("results/processed_data", showWarnings = FALSE)
dir.create("results/reports", showWarnings = FALSE)
dir.create("results/vocabulary", showWarnings = FALSE)

# Get current date for file name
today <- Sys.Date()


cat("\nSaving STM data...\n")
saveRDS(out, paste0("results/processed_data/stm_prepared_data_", today, ".rds"))
saveRDS(processed, paste0("results/processed_data/stm_processed_raw_", today, ".rds"))

cat("Saving quanteda objects...\n")
saveRDS(corp, paste0("results/processed_data/corpus_quanteda_", today, ".rds"))
saveRDS(dfm_stm, paste0("results/processed_data/dfm_quanteda_", today, ".rds"))
saveRDS(toks, paste0("results/processed_data/tokens_quanteda_", today, ".rds"))

cat("Saving cleaned transcripts...\n")
write.csv(
  transcript_df,
  paste0("results/processed_data/all_transcripts_cleaned_", today, ".csv"),
  row.names = FALSE
)

cat("Saving vocabulary...\n")

# STM vocabulary with word IDs
vocab_df <- data.frame(
  word_id = 1:length(out$vocab),
  word = out$vocab,
  stringsAsFactors = FALSE
)
write.csv(
  vocab_df,
  paste0("results/vocabulary/stm_vocabulary_", today, ".csv"),
  row.names = FALSE
)

# Word frequency from original processed data
word_counts <- table(unlist(lapply(processed$documents, function(x) processed$vocab[x[1,]])))
word_freq_df <- data.frame(
  word = names(word_counts),
  frequency = as.numeric(word_counts),
  stringsAsFactors = FALSE
) %>%
  arrange(desc(frequency))

write.csv(
  word_freq_df,
  paste0("results/vocabulary/word_frequencies_", today, ".csv"),
  row.names = FALSE
)

cat("Saving document metadata...\n")

doc_meta <- data.frame(
  file_number = out$meta$file_number,
  original_length = out$meta$doc_length_original,
  cleaned_length = out$meta$doc_length_cleaned,
  words_in_doc = sapply(out$documents, ncol),
  stringsAsFactors = FALSE
)

write.csv(
  doc_meta,
  paste0("results/processed_data/document_metadata_", today, ".csv"),
  row.names = FALSE
)

# 6. Summary Report
cat("Creating summary report...\n")

report_file <- paste0("results/reports/processing_summary_", today, ".txt")
sink(report_file)


cat("Date:", as.character(today), "\n")
cat("Time:", format(Sys.time(), "%H:%M:%S"), "\n\n")

cat("Total files:", nrow(transcript_df), "\n")
cat("Files successfully processed:", length(out$documents), "\n")
cat("Files removed (too short):", nrow(transcript_df) - length(out$documents), "\n\n")

cat("--------------------\n")
cat("Initial vocabulary size:", length(processed$vocab), "\n")
cat("Final vocabulary size:", length(out$vocab), "\n")
cat("Words removed:", length(processed$vocab) - length(out$vocab), "\n\n")

cat("------------------\n")
cat("Average document length (original):", round(mean(doc_meta$original_length)), "characters\n")
cat("Average document length (cleaned):", round(mean(doc_meta$cleaned_length)), "characters\n")
cat("Average words per document:", round(mean(doc_meta$words_in_doc)), "\n\n")

cat("Top 50 words\n")
cat("--------------------------\n")
for(i in 1:min(50, nrow(word_freq_df))) {
  cat(sprintf("%3d. %-20s %5d times\n", i, word_freq_df$word[i], word_freq_df$frequency[i]))
}


params <- list(
  date_processed = today,
  r_version = R.version.string,
  package_versions = list(
    quanteda = as.character(packageVersion("quanteda")),
    stm = as.character(packageVersion("stm")),
    tm = as.character(packageVersion("tm"))
  ),
  processing_params = list(
    lowercase = TRUE,
    remove_punctuation = TRUE,
    remove_numbers = TRUE,
    remove_stopwords = TRUE,
    stemming = FALSE,
    min_word_length = 3,
    lower_threshold = 2,
    upper_threshold = 70
  ),
  custom_stopwords = c("um", "uh", "like", "just", "really", "actually")
)

saveRDS(params, paste0("results/processed_data/processing_parameters_", today, ".rds"))
library(jsonlite)
write_json(
  params, 
  paste0("results/processed_data/processing_parameters_", today, ".json"),
  pretty = TRUE
)

# 8. Excel results file
cat("Creating Excel workbook...\n")

library(openxlsx)
wb <- createWorkbook()


addWorksheet(wb, "Transcripts")
writeData(wb, "Transcripts", transcript_df[, c("file_number", "text_cleaned_base")])

addWorksheet(wb, "Vocabulary")
writeData(wb, "Vocabulary", word_freq_df)

addWorksheet(wb, "Document_Metadata")
writeData(wb, "Document_Metadata", doc_meta)

summary_df <- data.frame(
  Metric = c("Total files", "Files processed", "Initial vocabulary", 
             "Final vocabulary", "Average doc length"),
  Value = c(nrow(transcript_df), length(out$documents), 
            length(processed$vocab), length(out$vocab),
            round(mean(doc_meta$cleaned_length)))
)
addWorksheet(wb, "Summary")
writeData(wb, "Summary", summary_df)

saveWorkbook(wb, paste0("results/reports/complete_results_", today, ".xlsx"), overwrite = TRUE)

# 9. Master Index File
cat("Creating master index...\n")

index_content <- paste0(
  "- STM prepared data: results/processed_data/stm_prepared_data_", today, ".rds\n",
  "- Quanteda corpus: results/processed_data/corpus_quanteda_", today, ".rds\n",
  "- Cleaned transcripts: results/processed_data/all_transcripts_cleaned_", today, ".csv\n\n",
  "REPORTS:\n",
  "- Summary report: results/reports/processing_summary_", today, ".txt\n",
  "- Excel workbook: results/reports/complete_results_", today, ".xlsx\n\n",
  "VOCABULARY:\n",
  "- STM vocabulary: results/vocabulary/stm_vocabulary_", today, ".csv\n",
  "- Word frequencies: results/vocabulary/word_frequencies_", today, ".csv\n\n",
  "To load STM data in R:\n",
  "out <- readRDS('results/processed_data/stm_prepared_data_", today, ".rds')\n"
)

writeLines(index_content, "results/INDEX.txt")

# 10. Overview
cat("\n", rep("=", 60), "\n", sep = "")
cat("ALL FILES SAVED SUCCESSFULLY!\n")
cat(rep("=", 60), "\n\n", sep = "")

cat("Results saved in 'results' folder:\n")
cat("- Processed data files (.rds format)\n")
cat("- Cleaned transcripts (.csv format)\n")
cat("- Vocabulary files (.csv format)\n")
cat("- Summary report (.txt format)\n")
cat("- Complete results (.xlsx format)\n")
cat("- Processing parameters (.json format)\n")
cat("\nCheck 'results/INDEX.txt' for file locations\n")
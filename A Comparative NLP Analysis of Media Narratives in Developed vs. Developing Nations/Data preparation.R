# --- Steps 1 & 2 Combined: Data Preparation and Text Processing ---

# 1. ENVIRONMENT SETUP
# --------------------
# Load all packages required for both preparation and processing.
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("stringr")) install.packages("stringr")
if (!require("tidytext")) install.packages("tidytext")
if (!require("textstem")) install.packages("textstem")

library(tidyverse)
library(stringr)
library(tidytext)
library(textstem)

# ===================================================================
# --- PART I: DATA PREPARATION ---
# ===================================================================

# 2. LOAD AND STANDARDIZE DATA
# ----------------------------
# Define the direct Google Sheets export URLs.
cnn_url <- "https://docs.google.com/spreadsheets/d/1iYfyzqBs_IfXg2tAzAEBWd-ZNGOJVe9K1PcI_bzzYJA/export?format=csv&gid=1839893692"
bd_news_url <- "https://docs.google.com/spreadsheets/d/1Tt9NL7pxi7lgKIunwF6shUbX41HQUkxdhm72Y8Fd4rE/export?format=csv&gid=54673300"

# Load and standardize both datasets
cnn_articles <- read_csv(cnn_url) %>%
  select(headline = Headline, full_text = `Article text`) %>%
  mutate(outlet = "CNN", group = "Developed")

bd_news_articles <- read_csv(bd_news_url) %>%
  select(headline = title, full_text = text) %>%
  mutate(outlet = "BD_News", group = "Developing")

# Combine into a single dataframe
all_articles <- bind_rows(cnn_articles, bd_news_articles)


# 3. DATA CLEANING AND VALIDATION
# -------------------------------
cat("--- Starting Data Cleaning ---\n")
initial_rows <- nrow(all_articles)

cleaned_articles <- all_articles %>%
  drop_na(headline, full_text) %>%
  mutate(
    headline = str_trim(str_squish(headline)),
    full_text = str_trim(str_squish(full_text))
  ) %>%
  filter(nchar(full_text) > 100) %>%
  distinct(full_text, .keep_all = TRUE)

cat("Data cleaning complete. Proceeding to text processing...\n")

# ===================================================================
# --- PART II: TEXT PROCESSING ---
# ===================================================================

# 4. TEXT PREPROCESSING PIPELINE
# ------------------------------
# Define custom stopwords
custom_stop_words <- tibble(
  word = c("said", "reuters", "news", "cnn", "writes", "gmt", "afp", "also")
)
all_stop_words <- stop_words %>%
  bind_rows(custom_stop_words)

# The pipeline now starts directly with the 'cleaned_articles' dataframe
tidy_articles_unlemmatized <- cleaned_articles %>%
  mutate(article_id = row_number()) %>%
  unnest_tokens(word, full_text) %>%
  anti_join(all_stop_words, by = "word") %>%
  filter(!str_detect(word, "[0-9]"))

# Perform efficient lemmatization
unique_words <- tidy_articles_unlemmatized %>% distinct(word)
lemmatized_unique_words <- unique_words %>% mutate(lemma = lemmatize_words(word))

# Join the lemmas back to the main tidy dataframe
tidy_articles <- tidy_articles_unlemmatized %>%
  left_join(lemmatized_unique_words, by = "word")


# 5. FINAL INSPECTION AND SAVING
# ------------------------------
cat("\n--- First 10 rows of the final processed data ---\n")
print(head(tidy_articles, 10))

cat(paste0("\n--- Total words (tokens) after processing: ", nrow(tidy_articles), " ---\n"))

# Save the final processed data for the analysis steps
output_csv_path <- "processed_tidy_articles.csv"
write_csv(tidy_articles, output_csv_path)
cat("\n✅ Successfully prepared, processed, and saved data to:", output_csv_path, "\n")
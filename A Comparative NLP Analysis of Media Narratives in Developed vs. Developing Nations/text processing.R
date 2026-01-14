# --- Step 2: Text Preprocessing ---

# 1. ENVIRONMENT SETUP
# --------------------
# Install packages if they are not already installed, then load them.
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("tidytext")) install.packages("tidytext")
if (!require("textstem")) install.packages("textstem")

library(tidyverse)
library(tidytext)
library(textstem)


# 2. LOAD THE CLEANED DATA
# ------------------------
# Load the dataset you created and saved in the previous step.
input_csv_path <- "cleaned_combined_articles.csv"
articles_df <- read_csv(input_csv_path)


# 3. TEXT PREPROCESSING PIPELINE
# ------------------------------
# We will create a new 'tidy' data frame where each row is a single word.

# Define custom stopwords: words that are common in news but not very informative.
custom_stop_words <- tibble(
  word = c("said", "reuters", "news", "cnn", "article", "text", "also", "writes")
)

# Combine the standard stopwords from tidytext with our custom list
all_stop_words <- stop_words %>%
  bind_rows(custom_stop_words)

# Create a unique row identifier to keep track of individual articles
articles_df <- articles_df %>%
  mutate(article_id = row_number())

# --- Execute the full pipeline ---
tidy_articles <- articles_df %>%
  # a. Tokenization: Break the 'full_text' into individual words (tokens).
  #    This function also handles lowercasing and removes punctuation by default.
  unnest_tokens(word, full_text) %>%
  
  # b. Stopword Removal: Remove common words by joining against our stopword list.
  anti_join(all_stop_words, by = "word") %>%
  
  # c. Lemmatization: Reduce words to their root form (e.g., "running" -> "run").
  mutate(lemma = lemmatize_words(word))


# 4. FINAL INSPECTION AND SAVING
# ------------------------------
# View the first few rows of the new tidy data frame.
# Notice the new 'word' and 'lemma' columns, with one token per row.
cat("--- First 10 rows of the tidy preprocessed data ---\n")
print(head(tidy_articles, 10))

# Check the dimensions of the new data frame to see the total token count
cat(paste0("\n--- Total words (tokens) after preprocessing: ", nrow(tidy_articles), " ---\n"))

# Save the processed data for the next phase (optional but recommended for efficiency)
output_csv_path <- "processed_tidy_articles.csv"
write_csv(tidy_articles, output_csv_path)
cat("\nSuccessfully preprocessed the data and saved it to:", output_csv_path, "\n")

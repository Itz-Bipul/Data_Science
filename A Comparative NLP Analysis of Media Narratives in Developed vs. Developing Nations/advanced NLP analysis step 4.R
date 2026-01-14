# 1. ENVIRONMENT SETUP
# --------------------
# Load all packages required for the entire analysis pipeline.
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("tidytext")) install.packages("tidytext")
if (!require("textdata")) install.packages("textdata")
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("wordcloud")) install.packages("wordcloud")
if (!require("RColorBrewer")) install.packages("RColorBrewer")
if (!require("topicmodels")) install.packages("topicmodels")
if (!require("spacyr")) install.packages("spacyr")
if (!require("reshape2")) install.packages("reshape2") # <-- ADD THIS LINE

library(tidyverse)
library(tidytext)
library(textdata)
library(ggplot2)
library(wordcloud)
library(RColorBrewer)
library(topicmodels)
library(spacyr)

# Automatically download the NRC lexicon without a prompt
options(textdata.download.prompt = FALSE)


# 2. LOAD DATA
# ------------
# Load the two datasets needed for our analyses:
# - 'processed_tidy_articles.csv': For word-based analyses.
# - 'cleaned_combined_articles.csv': For NER, which requires full sentences.
tidy_articles <- read_csv("processed_tidy_articles.csv")
cleaned_articles <- read_csv("cleaned_combined_articles.csv") %>%
  mutate(doc_id = row_number()) # Add doc_id for NER


# 3. CENTRALIZED DATA FILTERING (REMOVE TYPOS)
# --------------------------------------------
# To improve quality, we remove very rare words (potential typos) from the
# dataset. This filtered version will be used for frequency, TF-IDF, and Topic Modeling.
min_frequency_threshold <- 3
words_to_keep <- tidy_articles %>%
  count(lemma, sort = TRUE) %>%
  filter(n >= min_frequency_threshold)
tidy_articles_filtered <- tidy_articles %>%
  semi_join(words_to_keep, by = "lemma")

cat(paste("Filtered out", nrow(tidy_articles) - nrow(tidy_articles_filtered), "rare word tokens.\n"))


# ===================================================================
# --- PART I: BASELINE ANALYSIS ---
# ===================================================================
cat("\n--- Running Part I: Baseline Analysis ---\n")

# 4. COMPARATIVE WORD FREQUENCY ANALYSIS
# --------------------------------------
top_words <- tidy_articles_filtered %>%
  count(group, lemma, sort = TRUE) %>%
  group_by(group) %>%
  slice_max(order_by = n, n = 15) %>%
  ungroup()

frequency_plot <- top_words %>%
  ggplot(aes(x = reorder_within(lemma, n, group), y = n, fill = group)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~group, scales = "free_y") +
  coord_flip() +
  scale_x_reordered() +
  labs(title = "Top 15 Most Frequent Words (Typos Removed)", x = NULL, y = "Frequency") +
  theme_minimal(base_size = 14)
print(frequency_plot)


# 5. TF-IDF ANALYSIS
# ------------------
article_tf_idf <- tidy_articles_filtered %>%
  count(group, article_id, lemma) %>%
  bind_tf_idf(term = lemma, document = article_id, n = n) %>%
  arrange(desc(tf_idf))

top_tf_idf_words <- article_tf_idf %>%
  group_by(group) %>%
  slice_max(tf_idf, n = 15) %>%
  ungroup()

tfidf_plot <- top_tf_idf_words %>%
  ggplot(aes(x = reorder_within(lemma, tf_idf, group), y = tf_idf, fill = group)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~group, scales = "free_y") +
  coord_flip() +
  scale_x_reordered() +
  labs(title = "Top 15 Most Important Words by TF-IDF (Typos Removed)", x = NULL, y = "TF-IDF Score") +
  theme_minimal(base_size = 14)
print(tfidf_plot)


# 6. WORD CLOUD VISUALIZATION
# ---------------------------
word_counts <- tidy_articles_filtered %>% count(group, lemma)
set.seed(123)
par(mfrow = c(1, 2))
word_counts %>% filter(group == "Developed") %>% with(wordcloud(words = lemma, freq = n, max.words = 100, random.order = FALSE, colors = brewer.pal(8, "Dark2")))
title("Developed (CNN)")
word_counts %>% filter(group == "Developing") %>% with(wordcloud(words = lemma, freq = n, max.words = 100, random.order = FALSE, colors = brewer.pal(8, "Paired")))
title("Developing (BD News)")
par(mfrow = c(1, 1))


# ===================================================================
# --- PART II: ADVANCED ANALYSIS ---
# ===================================================================
cat("\n--- Running Part II: Advanced Analysis ---\n")

# 7. SENTIMENT ANALYSIS
# ---------------------
# Note: We use the original 'tidy_articles' here to capture all sentiment-bearing words.
article_sentiments <- tidy_articles %>%
  inner_join(get_sentiments("nrc"), by = c("lemma" = "word")) %>%
  filter(sentiment %in% c("positive", "negative")) %>%
  count(article_id, group, sentiment) %>%
  pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>%
  mutate(net_sentiment = positive - negative)

sentiment_plot <- ggplot(article_sentiments, aes(x = net_sentiment, fill = group)) +
  geom_histogram(binwidth = 1, alpha = 0.7, position = "identity") +
  facet_wrap(~group, ncol = 1) +
  labs(title = "Distribution of Article Sentiment Scores", x = "Net Sentiment Score", y = "Number of Articles") +
  theme_minimal()
print(sentiment_plot)


# 8. TOPIC MODELING (LDA)
# -----------------------
article_dtm <- tidy_articles_filtered %>%
  count(article_id, lemma) %>%
  cast_dtm(document = article_id, term = lemma, value = n)

lda_model <- LDA(article_dtm, k = 6, control = list(seed = 123))

topic_terms <- tidy(lda_model, matrix = "beta")
top_terms_plot <- topic_terms %>%
  group_by(topic) %>%
  slice_max(beta, n = 10) %>%
  ungroup() %>%
  mutate(term = reorder_within(term, beta, topic)) %>%
  ggplot(aes(x = term, y = beta, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free") +
  coord_flip() +
  scale_x_reordered() +
  labs(title = "Top 10 Words in Each Topic (LDA)", x = "Term", y = "Probability (beta)")
print(top_terms_plot)


# 9. NAMED ENTITY RECOGNITION (NER)
# ---------------------------------
# --- ONE-TIME SETUP (run in console if needed) ---
# spacy_install()
# spacy_download_langmodel("en_core_web_sm")
# -------------------------------------------------
spacy_initialize(model = "en_core_web_sm")

# Process text and extract entities (using a sample for speed)
parsed_text <- spacy_parse(cleaned_articles$full_text[1:100], doc_id = cleaned_articles$doc_id[1:100])
entities <- entity_extract(parsed_text)
entities_with_group <- entities %>%
  mutate(doc_id = as.integer(doc_id)) %>%
  left_join(cleaned_articles %>% select(doc_id, group), by = "doc_id")

# Analyze and visualize top entities
top_entities_plot <- entities_with_group %>%
  filter(entity_type %in% c("PERSON", "ORG")) %>%
  count(group, entity, entity_type, sort = TRUE) %>%
  group_by(group, entity_type) %>%
  slice_max(n, n = 10) %>%
  ungroup() %>%
  ggplot(aes(x = reorder_within(entity, n, list(group, entity_type)), y = n, fill = group)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(group ~ entity_type, scales = "free") +
  coord_flip() +
  scale_x_reordered() +
  labs(title = "Top 10 Named Entities (People & Organizations)", x = "Entity", y = "Frequency")
print(top_entities_plot)

spacy_finalize()

cat("\n✅ Full analysis pipeline complete.\n")
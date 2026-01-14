# --- Step 3: Baseline Analysis & Exploration ---

# 1. ENVIRONMENT SETUP
# --------------------
# Install packages if they are not already installed, then load them.
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("tidytext")) install.packages("tidytext")
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("wordcloud")) install.packages("wordcloud")
if (!require("RColorBrewer")) install.packages("RColorBrewer")


library(tidyverse)
library(tidytext)
library(ggplot2)
library(wordcloud)
library(RColorBrewer)


# 2. LOAD THE PREPROCESSED DATA
# -----------------------------
# Load the tidy dataset you created in Step 2.
input_csv_path <- "processed_tidy_articles.csv"
tidy_articles <- read_csv(input_csv_path)


# 3. COMPARATIVE WORD FREQUENCY ANALYSIS
# --------------------------------------
# Calculate the frequency of each lemma within each group ('Developed' vs. 'Developing')

# Get the top 15 most frequent words for each group
top_words <- tidy_articles %>%
  group_by(group, lemma) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(group) %>%
  top_n(15, count) %>%
  ungroup()

# Visualize the top words with a bar chart
# Using reorder_within from tidytext allows for proper ordering in faceted plots
frequency_plot <- top_words %>%
  ggplot(aes(x = reorder_within(lemma, count, group), y = count, fill = group)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~group, scales = "free_y") +
  coord_flip() +
  scale_x_reordered() +
  labs(
    title = "Top 15 Most Frequent Words in Media by Group",
    subtitle = "Comparing CNN ('Developed') vs. BD News ('Developing')",
    x = "Lemma",
    y = "Frequency"
  ) +
  theme_minimal()

print(frequency_plot)


# 4. TF-IDF ANALYSIS (TERM FREQUENCY-INVERSE DOCUMENT FREQUENCY)
# -------------------------------------------------------------
# Find the words that are most uniquely important to each group of articles.

# First, count words per article_id
article_words <- tidy_articles %>%
  group_by(group, article_id, lemma) %>%
  summarise(count = n(), .groups = 'drop')

# Calculate TF-IDF
article_tf_idf <- article_words %>%
  bind_tf_idf(lemma, article_id, count) %>%
  arrange(desc(tf_idf))

# Get the top 15 TF-IDF words for each group
top_tf_idf_words <- article_tf_idf %>%
  group_by(group) %>%
  slice_max(tf_idf, n = 15) %>%
  ungroup()

# Visualize the top TF-IDF words
tfidf_plot <- top_tf_idf_words %>%
  ggplot(aes(x = reorder_within(lemma, tf_idf, group), y = tf_idf, fill = group)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~group, scales = "free_y") +
  coord_flip() +
  scale_x_reordered() +
  labs(
    title = "Top 15 Most Important Words (TF-IDF)",
    subtitle = "Words that are most unique to each media group",
    x = "Lemma",
    y = "TF-IDF Score"
  ) +
  theme_minimal()

print(tfidf_plot)


# 5. WORD CLOUD VISUALIZATION
# ---------------------------
# Create side-by-side word clouds for a quick visual comparison.

# Prepare data for word clouds by summarizing counts per group
word_counts <- tidy_articles %>%
  group_by(group, lemma) %>%
  summarise(count = n(), .groups = 'drop')

# Set up the plot area for two clouds next to each other
par(mfrow = c(1, 2))

# Create word cloud for 'Developed' group (CNN)
word_counts %>%
  filter(group == "Developed") %>%
  with(wordcloud(
    words = lemma,
    freq = count,
    max.words = 100,
    random.order = FALSE,
    colors = brewer.pal(8, "Dark2")
  ))
title("Developed (CNN)", line = -2)


# Create word cloud for 'Developing' group (BD News)
word_counts %>%
  filter(group == "Developing") %>%
  with(wordcloud(
    words = lemma,
    freq = count,
    max.words = 100,
    random.order = FALSE,
    colors = brewer.pal(8, "PuOr")
  ))
title("Developing (BD News)", line = -2)

# Reset plot area to default
par(mfrow = c(1, 1))

cat("\nStep 3 Complete: Frequency and TF-IDF plots generated, along with word clouds.\n")

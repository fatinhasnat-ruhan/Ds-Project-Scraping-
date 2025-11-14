library(readr)
library(dplyr)
library(tm)
library(topicmodels)
library(tidytext)
library(ggplot2)

df <- read_csv("E:/DS/ids_final_project_group_07_news_clean.csv")
df <- df %>% filter(!is.na(cleaned_text))
texts <- df$cleaned_text
corpus <- VCorpus(VectorSource(texts))
dtm <- DocumentTermMatrix(corpus, control = list(bounds = list(global = c(2, Inf))))
row_totals <- apply(dtm, 1, sum)
dtm <- dtm[row_totals > 0, ]
df <- df[row_totals > 0, ]  
inspect(dtm[1:5, 1:10]) 

num_topics <- 7
lda_model <- LDA(dtm, k = num_topics, control = list(seed = 1234))
terms(lda_model, 10)

doc_topics <- tidy(lda_model, matrix = "gamma")
head(doc_topics)

df$document <- as.character(1:nrow(df))
df_topics <- df %>%
  left_join(doc_topics, by = c("document"))

topic_category_map <- df_topics %>%
  group_by(topic, Category) %>%
  tally(sort = TRUE) %>%
  slice_max(n, n = 1) %>%
  ungroup()

print(topic_category_map)

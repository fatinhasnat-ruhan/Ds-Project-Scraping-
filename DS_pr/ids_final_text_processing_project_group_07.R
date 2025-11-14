install.packages("rvest")
install.packages("httr")
install.packages("dplyr")
install.packages("openxlsx")

library(rvest)
library(httr)
library(dplyr)
library(openxlsx)
base_url <- "https://edition.cnn.com"

category_map <- list(
  "Style" = c(
    "/style/arts", "/style/design", "/style/fashion", 
    "/style/architecture", "/style/luxury", "/style/beauty"
  ),
  "World" = c(
    "/world/africa", "/world/americas", "/world/asia", "/world/australia", 
    "/world/europe", "/world/middle-east"
  ),
  "Sports" = c(
    "/sport/football", "/sport/tennis", "/sport/golf", "/sport/motorsport", 
    "/sport/paris-olympics-2024", "/sport/climbing"
  ),
  "Politics" = c(
    "/politics/president-donald-trump-47", "/politics/fact-check", 
    "/polling", "/election/2025"
  ),
  "Business" = c(
    "/markets", "/business/tech", "/business/media", "/business/financial-calculators"
  )
  
)
scrape_category <- function(category_paths, max_needed = 3, max_pages = 1) {
  links_collected <- character()
  
  for (path in category_paths) {
    for (page in 1:max_pages) {
      url <- paste0(base_url, path, "?page=", page)
      cat("Scraping page:", url, "\n")
      
      res <- tryCatch(read_html(url), error = function(e) {
        cat("Error loading page:", e$message, "\n")
        return(NULL)
      })
      
      if (is.null(res)) next
      
      links <- res %>%
        html_nodes("a") %>%
        html_attr("href") %>%
        na.omit()
      
      filtered <- links[grepl("^/\\d{4}/\\d{2}/\\d{2}/", links)]
      full_links <- paste0(base_url, filtered)
      
      links_collected <- unique(c(links_collected, full_links))
      
      if (length(links_collected) >= max_needed) break
      Sys.sleep(1)
    }
    if (length(links_collected) >= max_needed) break
  }
  return(head(links_collected, max_needed))
}


scrape_article_details <- function(url) {
  cat("Scraping article:", url, "\n")
  
  page <- tryCatch(read_html(url), error = function(e) {
    cat("Failed to load article:", e$message, "\n")
    return(NULL)
  })
  
  if (is.null(page)) return(NULL)
  
  title <- page %>%
    html_node("h1") %>%
    html_text(trim = TRUE)
  
  description <- page %>%
    html_nodes("article p") %>%
    html_text(trim = TRUE) %>%
    paste(collapse = " ")
  
  date <- page %>%
    html_node("meta[name='pubdate'], meta[property='article:published_time']") %>%
    html_attr("content")
  
  if (is.na(date)) {
    date <- page %>%
      html_node("time") %>%
      html_attr("datetime")
  }
  
  return(data.frame(
    Title = title,
    Description = description,
    Date = date,
    URL = url,
    Source = "CNN",
    stringsAsFactors = FALSE
  ))
}

all_articles <- list()

for (main_cat in names(category_map)) {
  sub_paths <- category_map[[main_cat]]
  urls <- scrape_category(sub_paths, max_needed = 3, max_pages = 1)
  details <- lapply(urls, scrape_article_details)
  df <- bind_rows(details)
  df$Main_Category <- main_cat
  all_articles[[main_cat]] <- df
}

final_df <- bind_rows(all_articles)

write.xlsx(final_df, "D:/final_ds_project/news.xlsx", rowNames = FALSE)

install.packages(c( "tidyverse", "textstem", "SnowballC", "stopwords", "readxl", "hunspell"))
library(tidyverse)
library(textstem)
library(SnowballC)
library(stopwords)
library(hunspell)
library(readxl)

df <- read_excel("E:/DS/ids_final_project_group_07_news_raw.csv")

target_col <- "Description"

# Define contractions
contractions <- c(
  "can't" = "cannot", "won't" = "will not", "i'm" = "i am",
  "he's" = "he is", "she's" = "she is", "it's" = "it is",
  "they're" = "they are", "we're" = "we are",
  "didn't" = "did not", "doesn't" = "does not",
  "don't" = "do not", "isn't" = "is not"
)

clean_text_verbose <- function(text) {
  if (is.na(text) || text == "") return("")
  
  cat("Original:\n", text, "\n\n")
  
  text1 <- str_replace_all(text, "http\\S+|www\\S+", " ")
  cat("After URL removal:\n", text1, "\n\n")

  text2 <- str_replace_all(text1, "[[:punct:]]", " ")
  cat("After punctuation removal:\n", text2, "\n\n")
  
  text3 <- str_replace_all(text2, "[0-9]", " ")
  cat("After number removal:\n", text3, "\n\n")
  
  text4 <- str_replace_all(text3, "\\s+", " ") %>% str_trim()
  cat("After whitespace cleanup:\n", text4, "\n\n")
  
  # Remove non-ASCII
  text5 <- str_replace_all(text4, "[^\x01-\x7F]", "")
  cat("After non-ASCII removal:\n", text5, "\n\n")
  
  for (c in names(contractions)) {
    text5 <- str_replace_all(text5, fixed(c), contractions[[c]])
  }
  cat("After expanding contractions:\n", text5, "\n\n")
  
  words <- str_split(text5, "\\s+", simplify = TRUE) %>% as.vector()
  words <- tolower(words)
  cat("After tokenization and lowercasing:\n", words, "\n\n")
  
  words <- words[!(words %in% stopwords("en"))]
  cat("After stopword removal:\n", words, "\n\n")
  
  words <- lemmatize_words(words)
  cat("After lemmatization:\n", words, "\n\n")
  
  words <- wordStem(words, language = "en")
  cat("After stemming:\n", words, "\n\n")
  
  cleaned <- str_c(words, collapse = " ")
  cat("Final cleaned text:\n", cleaned, "\n\n")
  
  return(cleaned)
}

safe_clean_verbose <- safely(clean_text_verbose)


df <- df %>%
  mutate(
    cleaned_text = map_chr(
      .data[[target_col]],
      ~ {
        out <- safe_clean_verbose(.x)
        if (!is.null(out$result)) out$result else ""
      }
    )
  )

write_csv(df, "E:/DS/cleaned_final_project.csv")
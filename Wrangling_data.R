#load required libraries
library(tidyverse)
library(tidytext)
library(wordcloud)
library(reshape2)
library(tm)

#column names
colnames(twitter_data) <- c("id", "entity", "sentiment", "text")

# Create a corpus
corpus <- Corpus(VectorSource(twitter_data$text))

# Clean the text
corpus <- corpus %>%
  tm_map(content_transformer(tolower)) %>%
  tm_map(removePunctuation) %>%
  tm_map(removeNumbers) %>%
  tm_map(removeWords, stopwords("english")) %>%
  tm_map(stripWhitespace)

cleaned_text <- data.frame(text = sapply(corpus, as.character),
                           sentiment = twitter_data$sentiment,
                           stringsAsFactors = FALSE)


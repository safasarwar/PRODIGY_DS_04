#load required libraries
library(tidyverse)
library(tidytext)
library(wordcloud)
library(reshape2)
library(tm)


##Overall sentiment analysis and visualization

#Sentiment distribution
ggplot(cleaned_text, aes(x = sentiment, fill = sentiment)) +
  geom_bar(show.legend = FALSE) +
  geom_text(stat = 'count',aes(label = ..count..),
            position = position_dodge(0.9),vjust = -0.2)+
  labs(title = "Sentiment Distribution", x = "Sentiment", y = "Count") +
  theme_minimal()
ggsave("figs/Sentiment_distribution.png")

#Using wordcloud for positive and negative tweets
positive_words <- cleaned_text %>% filter(sentiment == "Positive")
negative_words <- cleaned_text %>% filter(sentiment == "Negative")

wordcloud(positive_words$text, max.words = 100, colors = brewer.pal(8, "Greens"))
ggsave("figs/Positive_words.png")
wordcloud(negative_words$text, max.words = 100, colors = brewer.pal(8, "Reds"))
ggsave("figs/Negative_words.png")

#Most common words by sentiment 
tokens <- cleaned_text %>%
  unnest_tokens(word, text) %>%
  count(sentiment, word, sort = TRUE) %>%
  group_by(sentiment) %>%
  slice_max(n, n = 10)

ggplot(tokens, aes(x = reorder_within(word, n, sentiment), y = n, fill = sentiment)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~sentiment, scales = "free_y") +
  coord_flip() +
  scale_x_reordered() +
  labs(title = "Top Words by Sentiment", x = "Words", y = "Frequency")
ggsave("figs/Top_words_by_sentiment.png")


##Attitude Toward Specific Entities

#Count sentiments by entity
entity_sentiment <- twitter_data %>%
  group_by(entity, sentiment) %>%
  summarise(count = n(), .groups = "drop")

head(entity_sentiment)

#Visualize sentiment toward each entity
ggplot(entity_sentiment, aes(x = entity, y = count, fill = sentiment)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Public Attitude Toward Each Brand/Topic",
       x = "Entity (Brand/Topic)",
       y = "Number of Tweets") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("figs/sentiment_toward_each_entity.png")

#which brand/topic has most positive or negative sentiment

# Most positive entities
top_positive <- entity_sentiment %>%
  filter(sentiment == "Positive") %>%
  arrange(desc(count)) %>%
  head(5)
top_positive

ggplot(top_positive, aes(x = reorder(entity, count), y = count, fill = entity)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  labs(title = "Top 5 Most Positively Talked-About Brands",
       x = "Entity", y = "Number of Positive Tweets")
ggsave("figs/Most_positive_entities.png")

# Most negative entities
top_negative <- entity_sentiment %>%
  filter(sentiment == "Negative") %>%
  arrange(desc(count)) %>%
  head(5)
top_negative

ggplot(top_negative, aes(x = reorder(entity, count), y = count, fill = entity)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  labs(title = "Top 5 Most Negatively Talked-About Brands",
       x = "Entity", y = "Number of Negative Tweets")
ggsave("figs/Most_negative_entities.png")


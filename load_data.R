#load required library
library(tidyverse)

#load dataset
twitter_data<-read.csv("data/twitter_training.csv",
                       header = TRUE,stringsAsFactors = FALSE)

#View first few rows
head(twitter_data)
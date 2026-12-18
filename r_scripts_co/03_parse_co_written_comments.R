# This script parses and cleans up the 2024 CODPHE written comments for the Cumulative Impacts rule-making process.


library(tidyverse)
library(quanteda)
library(rstudioapi)

setwd(getActiveProject())

co_written_comments_draft <- read_csv("./data_info/co_comments/co_comments_cleanedup.csv") %>%
  select(text) %>%
  group_by() %>%
  summarise(text = paste0(text, collapse = ". ")) %>%
  ungroup()

co_written_comments <- read_csv("./data_info/co_comments/co_comments_prop_rule_agg.csv") %>%
  select(letter_text) %>%
  group_by() %>%
  summarise(text = paste0(letter_text, collapse = ". ")) %>%
  ungroup() %>%
  paste(., co_written_comments_draft, collapse = ". ")

co_written_comments_corpus <- corpus(co_written_comments)


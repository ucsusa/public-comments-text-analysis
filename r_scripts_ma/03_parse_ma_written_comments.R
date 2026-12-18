# This script parses the Massachusetts written comment for the CI Law rule-making process.


library(tidyverse)
library(pdftools)
library(quanteda)
library(rstudioapi)

# Reset the working directory to the project root
setwd(getActiveProject())

source("./r_scripts_ma/01_separate_ma_comment_responses.R")

written_comments <- all_comments_responses_df %>%
  filter(which_one_fin == "Comment") %>%
  select(text_fin) %>%
  rename(text = text_fin) %>%
  group_by() %>%
  summarise(text = paste(text, collapse = ", ")) %>%
  ungroup() %>%
  unique()

written_comments_corpus <- corpus(written_comments)



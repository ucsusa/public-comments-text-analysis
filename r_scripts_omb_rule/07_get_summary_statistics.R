library(tidyverse)
library(quanteda)
library(rstudioapi)

setwd(getActiveProject())

### Q4: WHO were the commenters that discussed these revisions?

setwd("./data_info/omb_rule/processed_data")
comments_and_attachments_df <- read_csv("comments_and_attachments_df_CLEAN.csv")

get_individuals <- function(text){
  individuals <- text %>%
    corpus() %>%
    tokens() %>%
    kwic(phrase(c("as an", "as a", "i am a")), 2) %>%
    pull("post")
  
  return(individuals)
}

get_summary_statistics <- function(df){
  summary_statistics <- df %>%
    summarize(
      n_comments = n(), # total number of comments
      n_orgs = sum(!is.na(organization)), # number of comments from LISTED organizations
      n_individuals = n() - n_orgs, # number of comments from individuals, i.e. not LISTED organizations
      n_attachments = sum(!is.na(att_text)) # number of comments cont. attachments
    )
  print(summary_statistics)
  
  # names of LISTED organizations
  orgs <- table(df$organization)
  print(orgs)
  
  # words individuals choose to identify themselves w/
  com_individuals <- get_individuals(df$comment)
  att_text_individuals <- get_individuals(df$att_text)
  
  individuals <- c(com_individuals, att_text_individuals)
  print(individuals)
}
get_summary_statistics(comments_and_attachments_df)

for (rev in top_5_revs){
  print(rev)
  
  # get metadata on all comments that mention one the top 5 revisions
  comments_and_attachments_df_filtered <- comments_and_attachments_df %>%
    filter(grepl(rev, comment) | grepl(rev, att_text))
  
  get_summary_statistics(comments_and_attachments_df_filtered)
}

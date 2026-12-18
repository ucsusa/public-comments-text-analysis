##This script pulls in and parses the comments and responses into a table for the Massachusetts public written comments and the responses from the Mass DEP. 

library(openxlsx)
library(pdftools)
library(quanteda)
library(tidyverse)
library(qdapTools)

setwd(getActiveProject())



# Read in pdf as a text object
txt <- pdf_text("./data_info/ma_comments/ma_comment_responses.pdf")

# Split out the people and orgs who comments, the comments, and the summary
people_orgs <- txt[2]
comment_txt_char <- txt[2:44]

# This creates a data frame with the commentors name and their assigned ID number
people_orgs_df <- people_orgs %>%
  strsplit(., "\n\n") %>%
  unlist() %>%
  as.data.frame()

people_orgs_sep <- people_orgs_df %>%
  filter(row_number() == 4) %>%
  separate_longer_delim(., cols = 1, delim = "  ") %>%
  separate_wider_delim(., cols = 1, delim = ". ", names = c("number", "commenter"), too_few = "align_end", too_many = "merge") %>%
  filter(!is.na(number)) %>%
  mutate(number = str_squish(number),
         commenter = str_squish(commenter))


## The comments start on page 2, and are simply 'Comment: ' and 'Response: '. The comments are numbered, and the responses are not numbered but follow the responses.

comment_txt_char_df <- comment_txt_char %>%
  strsplit(., "\n\n") %>%
  unlist() %>%
  as.data.frame() %>%
  rename(all_text = 1) %>%
  filter(row_number() %in% c(7:329),
         grepl("[a-z]", all_text),
         !grepl("CIA Response to Comments", all_text)) %>%
  separate_wider_delim(cols = all_text, delim = ". ", names = c("number", "the_rest"), too_few = "align_end", too_many = "merge", cols_remove = FALSE) %>%
  separate_wider_delim(cols = all_text, delim = ": ", names = c("which_one", "the_rest_2"), too_few = "align_end", too_many = "merge", cols_remove = FALSE) %>%
  mutate(number_fin = ifelse(!grepl("[a-z]", number), number, NA) %>% str_squish(),
         text_fin = ifelse(!grepl("[a-z]", number), the_rest, paste(number, the_rest)),
         which_one_fin = gsub("\\d\\. ", "", which_one) %>% str_squish(),
         text_fin = gsub("Comment:|Response:", "", text_fin) %>% str_squish()) %>%
  mutate(which_one_fin = ifelse(nchar(which_one_fin) > 20, NA, which_one_fin)) %>%
  fill(which_one_fin, .direction = "down") %>%
  fill(number_fin, .direction = "down") %>%
  select(number_fin, which_one_fin, text_fin) %>%
  mutate(which_one_fin = gsub("\\d", "", which_one_fin)) %>%
  group_by(number_fin, which_one_fin) %>%
  summarize(text_fin = paste(text_fin, collapse = ". ")) %>%
  ungroup() %>%
  mutate(commenter = sub("\\).*", "", sub(".*\\(", "", text_fin)),
         commenter = ifelse(which_one_fin == "Comment", commenter, NA)) %>%
  group_by(number_fin) %>%
  fill(commenter, .direction = "down")

see_also <- comment_txt_char_df %>%
  filter(grepl("See also", text_fin))

see_also_numbers <- see_also %>%
  separate(., text_fin, into = c("comment", "number"), sep = "See also Response to Comment #") %>%
  mutate(number = regmatches(number, gregexpr("[[:digit:]]+", number)))

see_also_number <- see_also_numbers$number %>% unlist() %>% as.numeric()
see_also_comment <- comment_txt_char_df %>%
  filter(number_fin == see_also_number,
         which_one_fin == "Response")
see_also_comment <- see_also_comment$text_fin
see_also_comment_number <- comment_txt_char_df %>%
  filter(grepl(see_also_number, text_fin))
see_also_comment_number <- see_also_comment_number$number_fin
  
comment_txt_char_df <- comment_txt_char_df %>%
  mutate(text_fin = ifelse(number_fin == see_also_comment_number & which_one_fin == "Response", paste(text_fin, see_also_comment), text_fin))

all_comments_responses_df <- comment_txt_char_df

write_csv(comment_txt_char_df, "./data_info/ma_comments/comments_response_ma.csv")


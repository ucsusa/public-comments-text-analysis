##This script reads in and compiles the public comments on the proposed rule from this website, https://drive.google.com/drive/u/0/folders/1cY4F4Rc4pCTNGJ70EfaeLhXRI3Vi8SFP. It reads in the pdfs and includes all text.


library(pdftools)
library(tidyverse)
library(rstudioapi)

setwd(getActiveProject())

pdf_files <- list.files("./data_info/co_comments")
pdf_files <- pdf_files[grepl(".pdf", pdf_files)]

setwd("./data_info/co_comments")
all_letters <- data.frame()
for(i in pdf_files){
  letter_ind <- pdf_text(i)
  author <- gsub(".pdf", "", i)
  letter_ind <- data.frame(author = author, letter_text = letter_ind)
  all_letters <- bind_rows(all_letters, letter_ind)
}

all_letters <- all_letters %>%
  group_by(author) %>%
  summarise(letter_text = paste(letter_text, collapse = ". ")) %>%
  ungroup()

write_csv(all_letters, "./co_comments/co_comments_prop_rule_agg.csv")

##This script pulls in and parses the public comments in NJ from the virtual hearing.

library(tidyverse)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())

virtual_comments <- read_docx("./data_info/nj_comment hearings/nj_hearing_virtual_07282022.docx")

virtual_comments <- paste(virtual_comments, collapse = ' ') %>%
  str_extract(., "(?<=to limit your comments to three minutes ).*")

virtual_comments_corpus <- corpus(virtual_comments)

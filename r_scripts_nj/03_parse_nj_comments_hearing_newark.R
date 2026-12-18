##This script reads in the public comments received at the hearing in Newark NJ and parses them into a corpus.

library(tidyverse)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())


newark_comments <- read_docx("./data_info/nj_comment hearings/nj_hearing_newark_07272022.docx")

newark_comments <- paste(newark_comments, collapse = ' ') %>%
  str_extract(., "(?<=to limit your comments to three minutes ).*")

newark_comments_corpus <- corpus(newark_comments)

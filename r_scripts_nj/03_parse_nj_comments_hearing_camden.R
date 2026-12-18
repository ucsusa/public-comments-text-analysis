##This script reads in the public comments received on the NJ EJ rule at the public hearings in Camden, NJ and parses them into a corpus.  

library(tidyverse)
library(pdftools)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())

camden_comments <- read_docx("./data_info/nj_comment hearings/nj_hearing_camden_07132022.docx")

camden_comments <- paste(camden_comments, collapse = ' ') %>%
  str_extract(., "(?<=limit your comments to three minutes).*")

camden_comments_corpus <- corpus(camden_comments)

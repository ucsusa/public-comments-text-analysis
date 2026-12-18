# This script parses the 2021 NJDEP comment hearings for the EJ Law rule-making process. These hearings were held at 6pm and mainly attended by community members and parses them into a corpus.
# Tried a Spanish language engine, was not necessary.

library(tidyverse)
library(pdftools)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())

# remove 1:9 in the second transcript
# It does not work to use pdf_convert only. It only returns the name of each page. So, I am deleting this line.
#nj_ej_law_transcript_1 <- pdf_convert("../data_info/nj_comment hearings/rule-hearing-20220711-6pm-transcript.pdf") %>% as_tibble()

nj_ej_law_transcript_2 <- ocr("./data_info/nj_comment hearings/rule-hearing-trenton-20220711-6pm-transcript.pdf") %>% as.data.frame()  %>% filter(row_number() > 9, row_number() <29)

#writeLines(nj_ej_law_transcript_2, "../data_info/nj_comment hearings/rule-hearing-trenton-20220711-6pm-transcript.txt")

# Tried a Spanish language engine, was not necessary.
colnames(nj_ej_law_transcript_2) <- "text"

nj_ej_law_transcript_6pm_corpus <- corpus(nj_ej_law_transcript_2)


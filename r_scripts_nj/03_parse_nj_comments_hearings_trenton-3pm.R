# This script parses the 2021 NJDEP comment hearings for the EJ Law rule-making process. These hearings were held at 3pm and mainly attended by consultants and industry representatives and parses them into a corpus.
# Tried a Spanish language engine, was not necessary.

library(tidyverse)
library(pdftools)
library(quanteda)
library(tesseract)
library(qdapTools)

setwd(getActiveProject())

# take out 1:8 for the first transcript
#pdf_convert doesn't work and only returns the name of each page.
#nj_ej_law_transcript_1 <- pdf_convert("../data_info/nj_comment hearings/rule-hearing-20220711-3pm-transcript.pdf") %>% as_tibble()

nj_ej_law_transcript_2 <- ocr("./data_info/nj_comment hearings/rule-hearing-trenton-20220711-3pm-transcript.pdf") %>% as_tibble() %>% filter(row_number() > 9, row_number() < 22)

colnames(nj_ej_law_transcript_2) <- "text"

nj_ej_law_transcript_3pm_corpus <- corpus(nj_ej_law_transcript_2)


##This script pulls in the comments received during the March 7th 10am public hearing on the Massachusetts cumulative impacts rule.

library(tidyverse)
library(quanteda)
library(qdapTools)
library(officer)


setwd(getActiveProject())



ma_mar7_10_comments <- officer::read_docx("./data_info/ma_comments/ma_hearing_virtual_Mar72023_10am.docx")

content <- docx_summary(ma_mar7_10_comments)

# Get just the plain text paragraphs
ma_mar7_10_comments <- content$text

ma_mar7_10_comments_corpus <- corpus(ma_mar7_10_comments)

##This script pulls in the comments received during the question and answer sessions on the Massachusetts cumulative impacts rule.

library(tidyverse)
library(quanteda)
library(qdapTools)
library(rstudioapi)

# Reset the working directory to the project root
setwd(getActiveProject())

ma_qand_files <- list.files("./data_info/ma_comments/")

ma_qand_files <- ma_qand_files[grepl("ma_qanda", ma_qand_files)]

setwd("./data_info/ma_comments")

loop_count = 1

for(i in ma_qand_files){
  
  temp <- read_docx(i)
  
  source_name <- gsub(".docx|Cumulative Impact Assessment|Meeting|Stakeholder| ", "", i)
  
  content <- docx_summary(temp)
  
  # Get just the plain text paragraphs
  temp <- content$text
  
  temp_corpus <- corpus(temp)
  
  docvars(temp_corpus, "corpus_name") <- source_name
  docnames(temp_corpus) <- source_name
  
  if(loop_count == 1){
    ma_qa_corpuses <- temp_corpus
  }
  if(loop_count > 1){
    ma_qa_corpuses <- c(temp_corpus, ma_qa_corpuses)
  }
  loop_count = loop_count + 1
}


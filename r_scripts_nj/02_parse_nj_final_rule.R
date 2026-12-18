# This script reads in the NJ final rule pdf and parses them into a corpus.

# Load in packages
library(pdftools)
library(tidyverse)
library(tidytext)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())

# Read in pdf of the final rule language
final_rule <- pdf_text("./data_info/nj_rule/nj_final_rule.pdf")

#writeLines(final_rule, "../data_info/nj_comment hearings/final_rule.txt")

# take out the note on the top of each page
# extract all words after; "General Provisions" on page 10.
final_rule_language <- gsub("NOTE: THIS IS A COURTESY COPY OF THIS RULE. ALL OF THE DEPARTMENT’S RULES ARE COMPILED IN TITLE
7 OF THE NEW JERSEY ADMINISTRATIVE CODE.", "", final_rule)

final_rule_language <- final_rule_language %>%
  paste(., collapse = " ") %>%
  tolower()

nchar(final_rule_language)

# Create corpus
final_rule_language_corpus <- corpus(final_rule_language)


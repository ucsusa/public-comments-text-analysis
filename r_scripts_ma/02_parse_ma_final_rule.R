# This script reads in the MA final rule pdf.
# The script makes a corpus from the pdf.
# The script checks for success at each step.


# Load in packages
library(pdftools)
library(tidyverse)
library(tidytext)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())


# Read in pdf of the final rule language
final_rule <- pdf_text("./data_info/ma_rule/ma_final_rule.pdf")

final_rule_language <- final_rule %>%
  paste(., collapse = " ") %>%
  tolower()

nchar(final_rule_language)

# Create corpus
final_rule_language_corpus <- corpus(final_rule_language)


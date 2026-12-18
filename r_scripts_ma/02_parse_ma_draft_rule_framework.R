# This script reads in the MA draft framework rule pdf.
# The script makes a corpus from the pdf.
# The script checks for success at each step.


# Load in packages
library(pdftools)
library(tidyverse)
library(tidytext)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())


# Read in pdf of the draft rule language
draft_rule <- pdf_text("./data_info/ma_rule/ma_cia-draft-framework.pdf")


draft_rule_language <- draft_rule %>%
  paste(., collapse = " ") %>%
  tolower()

nchar(draft_rule_language)

##Checked if the language in the tables was being pulled in, these are the stressors.
grepl("infarction", draft_rule_language)

# Create corpus
draft_rule_language_corpus <- corpus(draft_rule_language)


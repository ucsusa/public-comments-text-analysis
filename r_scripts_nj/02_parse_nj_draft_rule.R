# This script reads in the NJ draft rule pdf  and parses them into a corpus.

# Load in packages
library(pdftools)
library(tidyverse)
library(tidytext)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())

# Read in pdf of the draft rule language
draft_rule <- pdf_text("./data_info/nj_rule/nj_proposed_rule.pdf")


#writeLines(draft_rule, "../data_info/nj_comment hearings/draft_rule.txt")

# take out the note on the top of each page
# extract all words after; "General Provisions" on page 10.
draft_rule_language <- gsub("NOTE: THIS IS A COURTESY COPY OF THIS RULE PROPOSAL. THE OFFICIAL
VERSION WILL BE PUBLISHED IN THE JUNE 6, 2022 NEW JERSEY REGISTER.
SHOULD THERE BE ANY DISCREPANCIES BETWEEN THIS TEXT AND THE
OFFICIAL VERSION OF THE PROPOSAL, THE OFFICIAL VERSION WILL GOVERN.", "", draft_rule)

draft_rule_language <- draft_rule_language %>%
  paste(., collapse = " ") %>%
  str_extract(., "(?<=General Provisions\\n)[^*]+") %>%
  tolower()

nchar(draft_rule_language)

# Create corpus
draft_rule_language_corpus <- corpus(draft_rule_language)


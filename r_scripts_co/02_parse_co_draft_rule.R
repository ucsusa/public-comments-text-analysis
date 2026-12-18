##This script pulls the draft rule fro CO from here https://docs.google.com/document/d/1D_SUWn6csWsgl0p0mgE4QwuomNRqyLQS/edit and makes the rule into a corpus for text analysis.

library(tidyverse)
library(officer)
library(quanteda)
library(rstudioapi)

setwd(getActiveProject())

co_draft_rule <- read_docx("./data_info/co_rule/2024_06_14 June - Draft CI-ESP Rules.docx") %>% docx_summary()

co_draft_rule_corpus <- corpus(co_draft_rule)

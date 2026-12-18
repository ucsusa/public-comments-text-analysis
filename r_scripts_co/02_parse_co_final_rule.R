##This script reads in the final CO rule from this website https://docs.google.com/document/d/18BffabLhfS3Br2I7Vw4ifUc-UKCAq24c/edit. This script reads in the pdf and formats the text into a corpus.

library(tidyverse)
library(pdftools)
library(quanteda)
library(rstudioapi)

setwd(getActiveProject())


co_final_rule <- pdf_text("./data_info/co_rule/Final CI-ESP Rule.pdf")

co_final_rule_corpus <- corpus(co_final_rule)

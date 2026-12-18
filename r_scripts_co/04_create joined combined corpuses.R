# This script runs all of the scripts that create the corpuses in the r_scripts_co folder of this project.

library(tidyverse)
library(tidytext)
library(quanteda)
library(officer)
library(pdftools)
library(rstudioapi)

setwd(getActiveProject())

corpus_files <- list.files("./r_scripts_co/", pattern = "parse")

for(i in corpus_files){
setwd("./r_scripts_co/")
source(i)
}

all_env_objects <- objects()
all_env_objects <- all_env_objects[grepl("corpus", all_env_objects)]
all_env_objects <- all_env_objects[!grepl("files", all_env_objects)]
loop_count = 1

for(i in all_env_objects){
  source_name <- gsub(".R", "", i)
  
  my_corpus <- mget(i, envir = globalenv())
  
  docvars(my_corpus[[1]], "corpus_name") <- source_name
  docnames(my_corpus[[1]]) <- source_name
  
  if(loop_count == 1){
    all_corpuses <- my_corpus
  }
  if(loop_count > 1){
    all_corpuses <- c(all_corpuses, my_corpus)
  }
  loop_count = loop_count + 1
}

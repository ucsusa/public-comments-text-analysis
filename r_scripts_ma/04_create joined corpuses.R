# This script runs all of the scripts that create the corpuses in the r_scripts folder of this project.

# The script applies the file name to each corpus. It pulls out single word frequency from each corpus, and then creates a graphic for comparison and saves it into the output folder.
# Used this website for transcript of YouTube videos


library(tidyverse)
library(tidytext)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())

corpus_files <- list.files("./r_scripts_ma/", pattern = "parse")

corpus_files <- corpus_files[!grepl("qanda|combined", corpus_files)]

for(i in corpus_files){
setwd("./r_scripts_ma/")
source(i)
}

all_env_objects <- objects()
all_env_objects <- all_env_objects[grepl("corpus", all_env_objects)]
all_env_objects <- all_env_objects[!grepl("files|combined", all_env_objects)]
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

## Delete the image files created by ocr()
delfiles <- dir(pattern = "*.png")
file.remove(file.path(delfiles))


##This script creates a function to remove stopwords.

library(tidyverse)
library(purrr)


remove_stop_words <- function(x){
  x <- tokens_remove(x, all_stop_words,
                     min_nchar = 1) %>%
       gsub("\\\n", "", .) %>%
       gsub("0|1|2|3|4|5|6|7|8|9|-|?|#|%|,|=|_|&|:|â|€|™", "", .) %>%
       gsub("/", "", .) %>%
       gsub("\\.", "", .) %>%
       gsub("\\|", "", .) %>%
       gsub(paste(months, collapse="|"), "", .) %>%
       gsub(paste(days, collapse="|"), "", .) %>%
       gsub("facility’s", "facility", .) %>%
       gsub("facilities", "facility", .) %>%
       gsub("community’s", "community", .) %>%
       gsub("communities", "community", .) %>%
       gsub("njsa", "", .) %>%
       str_remove_all(., "[0-9]")
       #keep(., ~ nchar(.x) > 1)
       }

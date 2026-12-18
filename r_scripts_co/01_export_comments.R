#This script pulls in the comments on the CO rule from this website https://ecmc.state.co.us/RuleMaking/?&cat=Impacts. It extracts all dates, city/town, and formats the comments into a table and saves them.

library(tidyverse)
library(officer)

all_co_comments <- read_docx("./data_info/co_comments/colorado_comments.docx") %>% docx_summary()

all_co_comments <- all_co_comments %>%
  mutate(date = str_extract(text, "\\d{2}\\/\\d{2}\\/\\d{4}"),
         state = "CO",
         city_town = str_extract(text, "(?<=\\d{2}\\/\\d{2}\\/\\d{4})(.*?)(?=\\,)")) %>%
  select(text, date, state, city_town)


all_co_comments <- all_co_comments %>%
  mutate(text = str_remove_all(text, "Submit|Date|Location|Comment"),
         text = str_remove(text, "(?<=\\d{2}\\/\\d{2}\\/\\d{4})(.*?)(?=\\,)"),
         text = str_remove(text, "\\d{2}\\/\\d{2}\\/\\d{4}"),
         text = str_remove(text, ", CO")) %>%
  mutate(text = str_trim(text))

write_csv(all_co_comments, "./data_info/co_comments/co_comments_cleanedup.csv")

# This script compares word frequencies across each comment group and the final rule to investigate correlations.

## Pull in useful packages
library(tidyverse)
library(SnowballC)


## Pull in most frequent single words from each comment type and period.

single_words <- read_csv("./output_ma/05_single_word_frequencies_ma.csv")

## Check into what words are the shared across comments and how many times each is said.

single_words <- single_words %>%
  filter(!grepl("combined|all", timing),
         !grepl("draft|combined", corp)) %>%
  group_by(feature) %>%
  mutate(count = n()) %>%
  ungroup() %>%
  select(corp, feature)

corpuses <- unique(single_words$corp)
length_corpuses <- length(corpuses)

compare_1 <- corpuses[1:length_corpuses]
compare_2 <- corpuses[1:length_corpuses]

all_combos <- data.frame(stringsAsFactors = FALSE)

for(i in compare_1){
  for(j in compare_2){
    if(i != j){
    temp <- single_words %>%
      filter(corp %in% c(i, j)) %>%
      group_by(feature) %>%
      mutate(count = n(),
             combo = paste0(i, "_and_", j)) %>%
      select(count, combo) %>%
      unique()
    
    all_combos <- bind_rows(temp, all_combos)
      }
}}


total_same_words <- all_combos %>%
  group_by(combo) %>%
  summarise(total_count = sum(count)) %>%
  ungroup() %>%
  filter(!grepl("all_corpuses", combo)) %>%
  separate(., combo, sep = "_and_", into = c("compare_1", "compare_2")) %>%
  mutate(compare_1 = gsub("ma_|_comments_corpus|_language_corpus", "", compare_1),
         compare_2 = gsub("ma_|_comments_corpus|_language_corpus", "", compare_2))

ggplot(data = total_same_words, aes(x=compare_1, y=compare_2, fill=total_count)) + 
  geom_tile() +
  scale_fill_distiller(palette = "Blues", direction = 1) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), axis.title.x = element_blank(), axis.title.y = element_blank())
  

ggsave("./images_plots_ma/05_single_word_correlations_ma.jpg", width = 5, height = 4, units = "in")




## Compare same words in rules, daytime, evening and written comments
single_words <- read_csv("./output_ma/05_single_word_frequencies_ma.csv")

single_words <- single_words %>%
  mutate(time_format = ifelse(grepl("_6_", corp), "evening_hearing",
                       ifelse(grepl("_1_|_10_", corp), "daytime_hearing", corp)),
         time_format = gsub("_corpus", "", time_format)) %>%
  filter(!grepl("draft", corp)) %>%
  group_by(feature) %>%
  mutate(count = n()) %>%
  ungroup() %>%
  select(time_format, feature)

corpuses <- unique(single_words$time_format)
length_corpuses <- length(corpuses)

compare_1 <- corpuses[1:length_corpuses]
compare_2 <- corpuses[1:length_corpuses]

all_combos <- data.frame(stringsAsFactors = FALSE)

for(i in compare_1){
  for(j in compare_2){
    if(i != j){
      temp <- single_words %>%
        filter(time_format %in% c(i, j)) %>%
        group_by(feature) %>%
        mutate(count = n(),
               combo = paste0(i, "_and_", j)) %>%
        select(count, combo) %>%
        unique()
      
      all_combos <- bind_rows(temp, all_combos)
    }
  }}


total_same_words <- all_combos %>%
  group_by(combo) %>%
  summarise(total_count = sum(count)) %>%
  ungroup() %>%
  separate(., combo, sep = "_and_", into = c("compare_1", "compare_2")) %>%
  mutate(compare_1 = gsub("ma_|_comments_corpus|combined_|_language|_corpus", "", compare_1),
         compare_2 = gsub("ma_|_comments_corpus|combined_|_language|_corpus", "", compare_2))

ggplot(data = total_same_words, aes(x=compare_1, y=compare_2, fill=total_count)) + 
  geom_tile() +
  scale_fill_distiller(palette = "Blues", direction = 1) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), axis.title.x = element_blank(), axis.title.y = element_blank())


ggsave("./images_plots_ma/05_single_word_correlations_combined_ma.jpg", width = 5, height = 4, units = "in")


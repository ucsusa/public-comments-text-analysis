# This script pulls the single word frequencies and compares the spread of word frequency in each document. 

## Pull in useful packages
library(tidyverse)
library(SnowballC)


## Pull in most frequent single words from each comment type and period.

single_words <- read_csv("./output_nj/05_single_word_frequencies_nj.csv")

## Check into what words are the shared across comments and how many times each is said.

single_words <- single_words %>%
  filter(!grepl("draft|all", corp)) %>%
  group_by(feature) %>%
  mutate(count = n()) %>%
  ungroup() %>%
  select(corp, feature)

corpuses <- unique(single_words$corp)

compare_1 <- corpuses[1:length(corpuses)]
compare_2 <- corpuses[1:length(corpuses)]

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
  separate(., combo, sep = "_and_", into = c("compare_1", "compare_2")) %>%
  mutate(compare_1 = gsub("nj_|_corpus", "", compare_1),
         compare_2 = gsub("nj_|_corpus", "", compare_2),
         compare_1 = gsub("ej_law_transcript_", "Trenton Hearing ", compare_1),
         compare_2 = gsub("ej_law_transcript_", "Trenton Hearing ", compare_2))

ggplot(data = total_same_words, aes(x=compare_1, y=compare_2, fill = total_count)) + 
  geom_tile() +
  scale_fill_distiller(palette = "Blues", direction = 1) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())


ggsave("./images_plots_nj/05_single_word_correlations_nj.jpg", width = 5, height = 4, units = "in")


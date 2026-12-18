# This script runs all of the scripts that create the corpuses in the r_scripts_co, r_scripts_ma, and the r_scripts_nj folders of this project. Then extracts only the comments corpuses, combines them by state for comparisons.

library(tidyverse)
library(tidytext)
library(quanteda)
library(rstudioapi)
library(officer)
library(quanteda.textstats)
library(qdapTools)
library(scales)

# Reset the working directory to the project root
setwd(getActiveProject())

##Run stopword scripts
source("./r_scripts_general/999_stop_words.R")

source("./r_scripts_general/999_remove_stop_words.R")


co_corpus_files <- list.files("./r_scripts_co/", pattern = "parse")
co_corpus_files <- co_corpus_files[!grepl("rule", co_corpus_files)]

for(i in co_corpus_files){
  setwd("./r_scripts_co/")
  source(i)
}

docnames(co_written_comments_corpus) <- "co docs"


# Reset the working directory to the project root
setwd(getActiveProject())

ma_corpus_files <- list.files("./r_scripts_ma/", pattern = "parse")
ma_corpus_files <- ma_corpus_files[!grepl("rule|qanda", ma_corpus_files)]

for(i in ma_corpus_files){
  setwd("./r_scripts_ma/")
  source(i)
}

all_env_objects <- objects()
all_env_objects <- all_env_objects[grepl("corpus", all_env_objects)]
all_env_objects <- all_env_objects[!grepl("files", all_env_objects)]
all_env_objects <- all_env_objects[grepl("ma_|written_comments", all_env_objects)]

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

ma_corpora <- do.call(c, all_corpuses)
ma_corpora <- corpus(corpus_group(ma_corpora, groups = rep("ma docs", ndoc(ma_corpora))))


# Reset the working directory to the project root
setwd(getActiveProject())

nj_corpus_files <- list.files("./r_scripts_nj/", pattern = "parse")
nj_corpus_files <- nj_corpus_files[!grepl("rule", nj_corpus_files)]

for(i in nj_corpus_files){
  setwd("./r_scripts_nj/")
  source(i)
}


all_env_objects <- objects()
all_env_objects <- all_env_objects[grepl("corpus", all_env_objects)]
all_env_objects <- all_env_objects[!grepl("files", all_env_objects)]
all_env_objects <- all_env_objects[grepl("nj_|camden|newark|virtual|written_comments_corpus", all_env_objects)]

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

nj_corpora <- do.call(c, all_corpuses)
nj_corpora <- corpus(corpus_group(nj_corpora, groups = rep("nj docs", ndoc(nj_corpora))))


##Combine the corpora and convert into a combined dfm

nj_tok <- tokens(nj_corpora,
                     remove_punct = TRUE, 
                     remove_symbols = TRUE, 
                     remove_numbers = TRUE,
                     padding = TRUE) %>%
  tokens_wordstem() %>%
  remove_stop_words()
  
nj_tok <- nj_tok[nj_tok != ""]
nj_dfm <- dfm(tokens(nj_tok))
#docnames(nj_dfm) <- "nj_rule"

ma_tok <- tokens(ma_corpora,
                 remove_punct = TRUE, 
                 remove_symbols = TRUE, 
                 remove_numbers = TRUE,
                 padding = TRUE) %>%
  tokens_wordstem() %>%
  remove_stop_words()

ma_tok <- ma_tok[ma_tok != ""]
ma_dfm <- dfm(tokens(ma_tok))
#docnames(ma_dfm) <- "ma_rule"

co_tok <- tokens(co_written_comments_corpus,
                 remove_punct = TRUE, 
                 remove_symbols = TRUE, 
                 remove_numbers = TRUE,
                 padding = TRUE) %>%
  tokens_wordstem() %>%
  remove_stop_words()

co_tok <- co_tok[co_tok != ""]
co_dfm <- dfm(tokens(co_tok))
#docnames(co_dfm) <- "co_rule"

co_tok_df <- data.frame(word = co_tok, rule = "Colorado")
nj_tok_df <- data.frame(word = nj_tok, rule = "New Jersey")
ma_tok_df <- data.frame(word = ma_tok, rule = "Massachusetts")

all_df <- bind_rows(co_tok_df, nj_tok_df, ma_tok_df) %>%
  mutate(word = tolower(word)) %>%
  group_by(rule) %>%
  mutate(word_count = n()) %>%
  ungroup() %>%
  group_by(rule, word, word_count) %>%
  summarise(count = n()) %>%
  ungroup() %>%
  group_by(word) %>%
  mutate(rule_count = n()) %>%
  ungroup() %>%
  mutate(prop_word = count/word_count) %>%
  select(rule, word, prop_word) %>%
  pivot_wider(., names_from = rule, values_from = prop_word)
    
cor_nj_m <- cor(all_df$`New Jersey`, all_df$Massachusetts, method = "pearson", use = "complete.obs") %>% round(., digits = 2) %>% as.character()

cor_m_co <- cor(all_df$Colorado, all_df$Massachusetts, method = "pearson", use = "complete.obs") %>% round(., digits = 2) %>% as.character()

cor_nj_co <- cor(all_df$`New Jersey`, all_df$Colorado, method = "pearson", use = "complete.obs") %>% round(., digits = 2) %>% as.character()

c_nj <- ggplot(all_df, aes(x = Colorado, y = `New Jersey`, fill = "lightgrey")) +
  geom_abline(color = "darkgrey", lty = 2) +
  geom_jitter(alpha = 0.05, size = 2.5, width = 0.3, height = 0.3) +
  geom_text(aes(label = word), check_overlap = TRUE, vjust = 1.5) +
  scale_x_log10(labels = percent_format()) +
  scale_y_log10(labels = percent_format()) +
  theme(legend.position="none") +
  annotate("text", x = 2E-4, y = 0.017, label = paste0("correlation = ", cor_nj_co)) +
  labs(y = "New Jersey", x = "Colorado")

m_nj <- ggplot(all_df, aes(x = Massachusetts, y = `New Jersey`, fill = "lightgrey")) +
  geom_abline(color = "darkgrey", lty = 2) +
  geom_jitter(alpha = 0.05, size = 2.5, width = 0.3, height = 0.3) +
  geom_text(aes(label = word), check_overlap = TRUE, vjust = 1.5) +
  scale_x_log10(labels = percent_format()) +
  scale_y_log10(labels = percent_format()) +
  theme(legend.position="none") +
  annotate("text", x = 7E-5, y = 0.017, label = paste0("correlation = ", cor_nj_m)) +
  labs(y = "New Jersey", x = "Massachusetts")

m_c <- ggplot(all_df, aes(x = Massachusetts, y = Colorado, fill = "lightgrey")) +
  geom_abline(color = "darkgrey", lty = 2) +
  geom_jitter(alpha = 0.05, size = 2.5, width = 0.3, height = 0.3) +
  geom_text(aes(label = word), check_overlap = TRUE, vjust = 1.5) +
  scale_x_log10(labels = percent_format()) +
  scale_y_log10(labels = percent_format()) +
  theme(legend.position="none")  +
  annotate("text", x = 7E-5, y = 0.017, label = paste0("correlation = ", cor_m_co)) +
  labs(y = "Colorado", x = "Massachusetts")

library(patchwork)

combined_plot <- (m_c + m_nj + c_nj + plot_layout(nrow = 1)) +   plot_annotation(
    caption = "Figure 3: Correlation of word occurrence frequency in three state environmental justice and cumulative impacts regulations",
    theme = theme(
      plot.caption = element_text(hjust = 0, size = 10, color = "black") # Optional styling
    )
  )

ggsave("./images_all/correlation_comparison.jpg", plot = combined_plot, height = 4, width = 12, dpi = 600)

top_20_nj <- all_df %>%
  slice_max(., order_by = `New Jersey`, n = 20) %>%
  select(word) %>%
  arrange(word)
top_20_nj

top_20_ma <- all_df %>%
  slice_max(., order_by = Massachusetts, n = 20) %>%
  select(word) %>%
  arrange(word)
top_20_ma

top_20_co  <- all_df %>%
  slice_max(., order_by = Colorado, n = 20) %>%
  select(word) %>%
  arrange(word)
top_20_co

top_words <- data.frame(NJ = top_20_nj, CO = top_20_co, MA = top_20_ma)
colnames(top_words) <- c("NJ", "CO", "MA")

write_csv("./output_general/top_comment_words.csv")


##Make word correlation plots
## Pull in most frequent single words from each comment type and period.

single_words <- read_csv("./output_nj/05_single_word_frequencies_nj.csv")

## Check into what words are the shared across comments and how many times each is said.

single_words <- single_words %>%
  filter(!grepl("draft|all", corp)) %>%
  group_by(feature) %>%
  mutate(count = n()) %>%
  ungroup() %>%
  select(corp, feature) %>%
  mutate(corp = case_when(
            corp == "written_comments_corpus" ~ "Written",
            corp == "virtual_comments_corpus" ~ "Virtual",
            corp == "nj_ej_law_transcript_6pm_corpus" ~ "Trenton 6pm",
            corp == "nj_ej_law_transcript_3pm_corpus" ~ "Trenton 3pm", 
            corp == "newark_comments_corpus" ~ "Newark",
            corp == "final_rule_language_corpus" ~ "Final Rule",
            corp == "camden_comments_corpus" ~ "Camden"))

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

nj <- ggplot(data = total_same_words, aes(x=compare_1, y=compare_2, fill = total_count)) + 
  geom_tile() +
  scale_fill_distiller(palette = "Greys", direction = 1) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

## Pull in most frequent single words from each comment type and period.

single_words <- read_csv("./output_ma/05_single_word_frequencies_ma.csv")

## Check into what words are the shared across comments and how many times each is said.

single_words <- single_words %>%
  filter(!grepl("combined|all", timing),
         !grepl("draft|combined", corp)) %>%
  mutate(corp = case_when(
    corp == "written_comments_corpus"  ~ "Written",
    corp == "ma_mar9_6_comments_corpus" ~ "Evening",
    corp == "ma_mar9_1_comments_corpus" ~ "Daytime",
    corp == "ma_mar7_6_comments_corpus" ~ "Evening",
    corp == "ma_mar7_10_comments_corpus" ~ "Daytime",
    corp == "final_rule_language_corpus" ~ "Final Rule")) %>%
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

ma <- ggplot(data = total_same_words, aes(x=compare_1, y=compare_2, fill=total_count)) + 
  geom_tile() +
  scale_fill_distiller(palette = "Greys", direction = 1) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), axis.title.x = element_blank(), axis.title.y = element_blank())

long_caption <- "Figure 4: Correlation of word occurrence frequency in public comments and draft and final rules for two state environmental justice and cumulative impacts regulations. New Jersey (left) and Massachusetts (right)"

combined_plot <- (nj + ma + plot_layout(nrow = 1)) +   plot_annotation(
  caption = str_wrap(long_caption, width = 200),
  theme = theme(
    plot.caption = element_text(hjust = 0, size = 10, color = "black") # Optional styling
  )
)

ggsave("./images_all/state_word_correlation_comparison.jpg", plot = combined_plot, height = 4, width = 12, dpi = 600)

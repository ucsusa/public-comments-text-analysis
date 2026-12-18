# Q2: what did commenters SAY about the most-discussed revisions?

setwd("./data_info/omb_rule/raw_data")
omb_text <- read_csv("OMB_text.csv") %>%
  mutate(text = clean_text(text))

remove_quotes <- function(context, rev){
  context_5grams <- context %>%
    tokens_ngrams(n = 5) %>%
    unlist() %>%
    unname()
  
  omb_5grams <- omb_text %>%
    filter(revision == rev) %>%
    
    pull(text) %>%
    corpus() %>%
    tokens() %>%
    
    tokens_ngrams(n = 5) %>%
    unlist() %>%
    unname()
  
  shared_5grams <- intersect(context_5grams, omb_5grams) %>%
    str_replace_all("_", " ")
  
  context <- tokens_remove(context, shared_5grams)
  return(context)
}

## 1. get the first 100 tokens (incl. stopwords, ~ 1 paragraph) following each mention of one of the top 5 most-discussed revisions
context_w_stopwords <- tibble()
for (rev in top_5_revs){
  rev_context <- tokens_v1 %>%
    
    # sometimes, people will speak about revisions in succession. exclude these section signs and numbers
    tokens_remove(pattern = "§") %>% 
    tokens_remove(pattern = paste0("^(?!", rev, "$)\\d+$"), valuetype = "regex") %>%
    
    # sometimes, people will include direct quotes from the OMB to provide context
    # to prevent these quotes from skewing our results, we will use a 5-word "rule of thumb" to detect and remove them
    # https://writing.stackexchange.com/questions/7546/what-exactly-is-the-five-consecutive-word-plagiarism-rule
    remove_quotes(rev) %>%
    
    # get KWICs
    kwic(rev, window = 100) %>%
    tibble() %>%
    select(c("docname", "post", "pattern"))
  
  # append these KWICs to the 'context_w_stopwords' dataframe,
  context_w_stopwords <- bind_rows(context_w_stopwords, rev_context)
}

## 2. save a sample of 100 comments to a CSV file so that a human can read them
setwd("./dat_info/omb_rule/processed_data")

context_w_stopwords_sample <- slice_sample(context_w_stopwords, n = 100)
write_csv(context_w_stopwords_sample, "context_w_stopwords_sample_01.csv")
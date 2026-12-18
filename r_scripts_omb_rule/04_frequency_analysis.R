library(tidyverse)
library(quanteda)
library(quanteda.textstats)

### Q1: what were the 3-5 most-discussed revisions?
# "Revisions to OMB’s policies in 2 CFR part 200 are now warranted... to improve transparency, accountability, and efficiency... of Federal financial assistance programs."

##  1. calculate the frequency of each token beginning w/ "200"
dfm <- tokens_v2 %>%
  tokens_select("200*", selection = "keep", padding = "FALSE") %>%
  dfm()
tstat_freq <- textstat_frequency(dfm)

## 2. store and visualize results
top_5_revs <- tstat_freq[1:5, ]$feature

labels = paste0(substr(top_5_revs, 1, 3), ".", substr(top_5_revs, 4, 6))
frequency_barplot <- function(df){
  
  figure_1_caption = "Figure 1: Frequency of mentions of specific sections in the public comment record on proposed Regulation for Federal Financial Assistance" 
  
  ggplot(df, aes(x = reorder(feature, frequency), y = frequency, fill = frequency)) +
    geom_bar(stat = "identity") +
    coord_flip() +
    labs(
      title = paste0("Most-Discussed Revisions in OMB Proposed Rule Comments"),
      x = "Revision", y = "Frequency",
      fill = "Frequency") + 
    theme_minimal() + 
    scale_x_discrete(labels = labels) +
    scale_fill_gradient(low = "grey", high = "#001B3D") +
    labs(caption = str_wrap(figure_1_caption)) +
    theme(plot.caption = element_text(size = 12, margin = margin(t = 10), hjust = 0, plot.caption.position = "panel"))
}

frequency_barplot(tstat_freq[1:5,])

setwd(getActiveProject())
setwd("./images_plots_omb_rule")
ggsave("most_discussed_revisions.png", dpi = 700)

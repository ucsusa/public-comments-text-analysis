library(tidyverse)
library(data.table)
library(pdftools)
library(readtext)
library(striprtf)
library(tesseract)
library(rstudioapi)

setwd(getActiveProject())

setwd("./data_info/omb_rule/raw_data")

## 1. import CSV data
slctd_fields <- c(
  "firstName",
  "lastName",
  "organization",
  "title",
  "comment",
  "modifyDate",
  "postedDate"
)

comments_df_01 <- read_csv("comments_df_01.csv")
comments_df_02 <- read_csv("comments_df_02.csv")
comments_df_03 <- read_csv("comments_df_03.csv")
comments_df_04 <- read_csv("comments_df_04.csv")
comments_df <- bind_rows(comments_df_01, comments_df_02, comments_df_03, comments_df_04) %>%
  select(all_of(slctd_fields)) 

comments_df <- comments_df %>%
  distinct() %>%
  mutate(index = sprintf("%05d", row_number()), .before = 1) # allows us to match CSV data w/ attachment data

nrow(comments_df) # captured 78395/78976 (99.2%) comments, missing took too long to retrieve

## 2. import attachment data
setwd("attachments")

get_attachments <- function(pattern){
  attachments <- list.files(pattern = pattern)
  attachments_df <- tibble(
    index = substr(attachments, 12, 16),
    att_filename = attachments
  )
  
  return(attachments_df)
}

# read PDFs, collapsing all pages into one string
pdf_attachments_df <- get_attachments("pdf$") %>%
  mutate(att_text = lapply(att_filename, pdf_text)) %>%
  mutate(att_text = sapply(att_text, paste, collapse=",")) %>%
  mutate(att_text = iconv(att_text, to = "UTF-8", sub = "")) # convert to UTF-8

# read Word documents
docx_attachments_df <- get_attachments("docx$") %>%
  mutate(att_text = readtext(att_filename)$text) %>%
  mutate(att_text = iconv(att_text, to = "UTF-8", sub = ""))

# read text files
txt_attachments_df <- get_attachments("txt$") %>%
  mutate(att_text = lapply(att_filename, read_file)) %>%
  mutate(att_text = iconv(paste(att_text, " "), to = "UTF-8", sub = ""))

# read RTF files
rtf_attachments_df <- get_attachments("rtf$") %>%
  mutate(att_text = lapply(att_filename, read_rtf)) %>%
  mutate(att_text = iconv(paste(att_text, " "), to = "UTF-8", sub = ""))

# read image files
eng <- tesseract("eng")
image_attachments_df <-  get_attachments(c("png$", "jpg$")) %>%
  mutate(att_text = ocr(att_filename, engine = eng)) %>%
  mutate(att_text = iconv(att_text, to = "UTF-8", sub = "")) %>%
  slice(-c(3, 16)) # drop screenshots

attachments_df <- bind_rows(pdf_attachments_df, docx_attachments_df, txt_attachments_df, rtf_attachments_df, image_attachments_df) %>%
  arrange(index)

## 3. merge all data into one tibble, and save it to a CSV file
setwd(getActiveProject())
setwd("./data_info/omb_rule/processed_data")

comments_and_attachments_df <- left_join(comments_df, attachments_df, by = 'index')
write_csv(comments_and_attachments_df, "comments_and_attachments_df.csv")

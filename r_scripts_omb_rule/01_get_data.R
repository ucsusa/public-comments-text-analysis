library(httr2)
library(tidyverse)
library(tools)

setwd("./data_info/omb_rule/raw_data")

## 1. get all comments for document ID OMB-2026-0034-0001
## https://www.regulations.gov/document/OMB-2026-0034-0001
api_key <- "A1sihzODt8SlYAvpkBjaWUr37EEf00p4abhxGfYs"
doc_id <- "OMB-2026-0034-0001"


# 1a. get objectId for OMB-2026-0034-0001
req_01 <- request(paste0("https://api.regulations.gov/v4/documents/", doc_id)) %>%
  req_headers("X-Api-Key" = api_key) %>%
  req_perform() %>%
  resp_body_json()
obj_id <- pluck(req_01, "data", "attributes", "objectId")

comments <- list()

# we will "bypass" the regulations.gov 20-page pagination limit using the following method: 
# https://open.gsa.gov/api/regulationsgov/?#:~:text=example.-,Retrieve%20all%20comments%20for,retrieve%20all%2088%2C061%20comments.,-Detailed

# 1b. get first 5000 comments
for(i in 1:20){
  req_02 <- request("https://api.regulations.gov/v4/comments") %>%
    req_headers("X-Api-Key" = api_key) %>%
    req_url_query(
      "filter[commentOnId]" = obj_id,
      "page[size]" = 250,
      "page[number]" = i,
      "sort" = "lastModifiedDate"
    ) %>%
    req_perform() %>%
    resp_body_json()
  Sys.sleep(4)
  
  comments <- append(comments, pluck(req_02, "data"))
}
last_mod_date <- pluck(req_02, "data", 250, "attributes", "lastModifiedDate") 
last_mod_date <- substr(as_datetime(last_mod_date, tz="EST"), 1, 19)

View(comments)

# 1c. get remaining comments
n_comments <- pluck(req_02, "meta", "totalElements")
n_pages <- n_comments / 250
n_batches <- ceiling(n_pages / 20) # number of 20-page "batches"

for(batch in 2:n_batches) {
  tryCatch({
    for(i in 1:20){
      req_03 <- request("https://api.regulations.gov/v4/comments") %>%
        req_headers("X-Api-Key" = api_key) %>%
        req_url_query(
          "filter[commentOnId]" = obj_id,
          "filter[lastModifiedDate][ge]" = last_mod_date,
          "page[size]" = 250,
          "page[number]" = i,
          "sort" = "lastModifiedDate, documentId"
        ) %>%
        req_perform() %>%
        resp_body_json()
      Sys.sleep(4)
      
      comments <- append(comments, pluck(req_03, "data"))
      print(pluck(req_03, "data"))
    }
    last_index <- length(pluck(req_03, "data"))
    last_mod_date <- pluck(req_03, "data", last_index, "attributes", "lastModifiedDate")
    last_mod_date <- substr(as_datetime(last_mod_date, tz="EST"), 1, 19) # update formatting so that lastModifiedDate filter works
    
  }, error = function(e){
    print(e)
  })
}

# 1d. drop duplicates
comments <- unique(comments)

## 2. get full text and metadata for each comment
comments_df <- tibble()

ticker = 1

# vector memory limit of 16 Gb reached
# workaround, delete this later

# last_objId <- "09000064b939b0ec"
# last_index <- Position(function(comment) comment$attributes$objectId == last_objId, comments)
# print(last_index)

for (com in comments) {
  com_id <- com %>% pluck("id")
  
  req_04 <- tryCatch({
    request(paste0("https://api.regulations.gov/v4/comments/", com_id)) %>%
    req_retry(3, is_transient = ~ resp_status(.x) %in% c(502, 503, 504)) %>% # handle 502, 503, and 504 errors
    req_headers("X-Api-Key" = api_key) %>%
    req_url_query(include = "attachments") %>%
    req_perform() %>%
    resp_body_json()
    }, error = function(e){NULL})
  Sys.sleep(4)
  
  # if a request returns >3 errors, skip it and move onto the next
  if (is.null(req_04)) {
    ticker <- ticker + 1
    next
  }
  
  attributes <- req_04 %>% 
    pluck("data", "attributes") %>%
    lapply(function(x) if (is.null(x)) NA else x)
  
  comments_df <- comments_df %>%
    bind_rows(as_tibble(attributes))
  print(ticker)
  
  # get attachment, if comment includes one
  try({
    attachment_link <- req_04 %>%
      pluck("included", 1, "links", "self")
    
    print(attachment_link)
    
    attachment_file <- request(attachment_link) %>%
      req_headers("X-Api-Key" = api_key) %>%
      req_perform() %>%
      resp_body_json() %>%
      pluck("data", "attributes", "fileFormats", 1, "fileUrl")
    Sys.sleep(4)
    
    print(attachment_file)
    
    # save file
    attachment_file_ext <- file_ext(attachment_file)
    request(attachment_file) %>%
      req_user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/138.0.0.0 Safari/537.36") %>%
      req_perform(path = paste0("attachments/attachment_", sprintf("%05d", ticker), ".", attachment_file_ext))
    Sys.sleep(4)
    
  }, silent = FALSE)
  
  if(ticker %% 100 == 0){
    write_csv(comments_df, "comments_df_04.csv")
  }
  
  ticker = ticker + 1
}

## 3. save data to a CSV file
write_csv(comments_df, "comments_df.csv")

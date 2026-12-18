##This script reads in the comments from the public on the NJ EJ rule and the responses from the NJDEP and parses them into a dataframe.

# Read in packages
library(openxlsx)
library(pdftools)
library(tidyverse)
library(qdapTools)

setwd(getActiveProject())

# Read in the NJ written comments and NJDEP responses
# Read in pdf as a text object
txt <- pdf_text("./data_info/nj_comment_response/adopt-20230417a.pdf")

# Split out the people and orgs who comments, the comments, and the summary
people_orgs <- txt[3:27]
comment_txt_char <- txt[27:388]
changes_txt <- txt[388:398]

# Get the people and orgs and their numeric IDs into a table
people_orgs_char <- gsub("NOTE: THIS IS A COURTESY COPY OF THIS RULE ADOPTION. THE OFFICIAL
VERSION WILL BE PUBLISHED IN THE APRIL 17, 2023 NEW JERSEY
REGISTER. SHOULD THERE BE ANY DISCREPANCIES BETWEEN THIS TEXT AND
THE OFFICIAL VERSION OF THE ADOPTION, THE OFFICIAL VERSION WILL
GOVERN.", "", people_orgs) %>%
  paste(., collapse = " ") %>%
  strsplit(., ":") %>%
  unlist()

# This creates a data frame with the commentors name and their assigned ID number
people_orgs_df <- people_orgs_char[4] %>%
  strsplit(., "\n\n") %>%
  unlist() %>%
  as.data.frame() %>%
  filter(!grepl("Page \\d", .)) %>%
  separate_wider_delim(., cols = 1, delim = ". ", names = c("name_ID", "commenter_name"), too_few = "align_end", too_many = "merge") %>%
  mutate(commenter_name = ifelse(!grepl("\\d", name_ID), paste0(name_ID, commenter_name), commenter_name),
         name_ID = ifelse(!grepl("\\d", name_ID), NA, name_ID)) %>%
  fill(name_ID, .direction = "down") %>%
  slice(2:503) %>%
  mutate(commenter_name = str_remove(commenter_name, "NA  ")) %>%
  group_by(name_ID) %>%
  summarise(commenter_name = paste0(commenter_name, collapse = ", ")) %>%
  ungroup() %>%
  mutate(name_ID = str_squish(name_ID),
         commenter_name = str_squish(commenter_name))

# Each theme is one line of text, and all bold formatting. Get the themes based on bolded text. 
comment_data_char <- pdf_data("./data_info/nj_comment_response/adopt-20230417a.pdf", font_info = TRUE)

# The pdf data are saved in individual tibbles for each character with the character and the formatting. This is how to pull out the all bold lines of text. The following pulls the length of a tibble
find_matrix_length <- function(x){
  dim_1 <- dim(comment_data_char[[x]])
  length_1 <- dim_1[[1]]
}

all_themes <- data.frame(stringsAsFactors = FALSE)

# This loop goes through and pulls each line in the document that is all bolded.
for(i in 1:398){
  
comment_font <- comment_data_char[[i]][1:find_matrix_length(i), 7]

comment_text <- comment_data_char[[i]][1:find_matrix_length(i), 6]

comment_df <- data.frame(font = comment_font, text = comment_text, stringsAsFactors = FALSE)

comment_df <- filter(comment_df, grepl("Bold", font_name))

if(nrow(comment_df) > 0){
  text_in_column <- comment_df$text
  text_in_row <- paste(text_in_column, collapse = " ") %>% unlist()
  themes_from_text <- data.frame(theme = text_in_row, page = i, stringsAsFactors = FALSE)
  
}
  all_themes <- bind_rows(themes_from_text, all_themes)
}

## Remove rows that are only numbers. Page numbers were also bold, so pulled them out based on the fact that they were numeric.

all_themes_fil <- all_themes %>%
  filter(grepl("[A-Za-z]", theme)) %>%
  filter(!grepl("\\*", theme)) %>%
  mutate(theme = str_remove_all(theme, "[0-9]"),
         theme = str_squish(theme),
         page = as.numeric(page)) %>%
  filter(theme != "Summary") %>%
  arrange(., page)

## Create a character string of the themes that is "|" delimited.
#all_themes_char <- all_themes_fil %>%
 # summarise(theme = paste(theme, collapse = "|"))
all_themes_char <- all_themes_fil$theme[1:(length(all_themes_fil$theme)-1)]
all_themes_char_lag <- c(all_themes_fil$theme[2:length(all_themes_fil$theme)])


#Read in text in pdf and collapse into one character object.
df <- comment_txt_char %>%
  paste(., collapse = " ")

# Remove the courtesy copy information on each page
df <- gsub("NOTE: THIS IS A COURTESY COPY OF THIS RULE ADOPTION. THE OFFICIAL
VERSION WILL BE PUBLISHED IN THE APRIL 17, 2023 NEW JERSEY
REGISTER. SHOULD THERE BE ANY DISCREPANCIES BETWEEN THIS TEXT AND
THE OFFICIAL VERSION OF THE ADOPTION, THE OFFICIAL VERSION WILL
GOVERN.", "",df)

# Split the character by themes, call strsplit multiple times
new_df <- data.frame(stringsAsFactors = FALSE)
loop_number <- 0
length_1 <- length(all_themes_char)

# This loop goes through and pulls the text between a first theme and a second theme and then saves a column that identifies the appropriate theme (the first one)
for(i in 1:length_1){
  df_split <-  unlist(gsub(paste0(".*", all_themes_char[i], "\n\n", "(.+)", all_themes_char_lag[i], "\n\n", ".*"), "\\1", df))
  loop_number <- 1 + loop_number
  df_themes <- data.frame(theme = all_themes_char[i], theme_2 = all_themes_char_lag[i], text = df_split, loop_count = loop_number)
  new_df <- bind_rows(df_themes, new_df)
}

# The final comments and responses in the document had to be extracted by splitting the character object by the last theme and selecting the second element in the character object.
df_last <- unlist(strsplit(df, all_themes_fil$theme[40]))
df_last <- data.frame(theme = all_themes_fil$theme[40], theme_2 = all_themes_fil$theme[40], text = df_last[2], loop_count = 40)

new_df <- bind_rows(new_df, df_last) %>%
  mutate(text = str_squish(text))

# Can't save as a csv, does not parse properly.
# Truncates all text at 32767 characters.
# This is working so far!
#write.xlsx(new_df, "C:/Users/kellickson/OneDrive - Union of Concerned Scientists/Procedural justice analyses/pub_comm_txt/data_info/nj_comment_response/nj_comm_res_fix_loop.xlsx")

#write.xlsx(all_comments_responses_df, "C:/Users/kellickson/OneDrive - Union of Concerned Scientists/Procedural justice analyses/pub_comm_txt/data_info/nj_comment_response/nj_comm_res_fix_comm_resp.xlsx")


#Pivot longer by comment and response to comments sections
# I had to add text to identify which character objects, in rows, were comments and which were rows and identify comment-response pairs within each theme.
all_comments_responses_df <- new_df %>%
  mutate(text = gsub("\\n", "", text),
         text = gsub("RESPONSE TO COMMENTS", "RESPONSE: FROM THE AGENCY", text, ignore.case = FALSE),
         text = gsub("RESPONSE:", "RESPONSE: FROM THE AGENCY", text, ignore.case = FALSE),
         text = gsub("COMMENT:", "COMMENT: FROM THE PEOPLE", text, ignore.case = FALSE)) %>%
  separate_longer_delim(text, "RESPONSE: ") %>%
  group_by(theme, loop_count) %>%
  mutate(response_numbers = 1:n()) %>%
  ungroup() %>%
  separate_longer_delim(text, "COMMENT: ") %>%
  mutate(comment_response = ifelse(grepl("FROM THE PEOPLE", text, ignore.case = FALSE), "Comment",
                            ifelse(grepl("FROM THE AGENCY", text, ignore.case = FALSE), "Response", NA))) %>%
  fill(comment_response, .direction = "down") %>%
  mutate(numbers = str_extract(text, "\\(.*?\\)")) %>%
  mutate(numbers = ifelse(grepl("[0-9]", numbers), numbers, NA)) %>%
  mutate(numbers = gsub("and ", ",", numbers)) %>%
  mutate(numbers = gsub("\\(|\\)", "", numbers)) %>%
  separate_longer_delim(numbers, delim = ",") %>%
  mutate(numbers = str_squish(numbers))
  
# This joins the commentor IDs, names and their respective comments.
comm_resp <- left_join(all_comments_responses_df, people_orgs_df, by = c("numbers" = "name_ID"))

comm_resp <- comm_resp %>%
  mutate(text = str_squish(text)) %>%
  filter(nchar(text) > 4) %>%
  select(-c(theme_2, loop_count)) %>%
  unique()

write.xlsx(comm_resp, "./data_info/nj_comment_response/nj_comment_response.xlsx")


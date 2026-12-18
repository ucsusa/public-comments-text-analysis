A Text Analysis of Public Comments for Two Types of Rules
================

**[Our analysis
repository](https://github.com/ucsusa/public-comment-text-analysis)**

> *The Center for Science and Democracy at the Union of Concerned
> Scientists work on Fair Access in Decisionmaking. This means that the
> people most impacted by government policies and programs can have
> standing and access and influence those processes. [Fair Access in
> Decisionmaking](https://www.ucs.org/resources/fair-access)*

Public comments are a part of Fair Access and are a rich repository of
data around how the public understands and what they would require from
their government.

We think this work may be particularly useful for community-based
organizations who need accessible methods to test the outcomes of their
work; and many are under resourced and would require a free and open
source methodology. This analysis sets up transparent and reproducible
methods that any organization can pick up to get a better idea of the
themes and similarities between comments and relevant rules.\*

## We analyzed two types of public comments

- A federal rule proposing changes in funding for research and
  programming. [Regulation for Federal Financial Assistance, 91 Fed.
  Reg.
  32198](https://www.federalregister.gov/documents/2026/05/29/2026-10817/regulation-for-federal-financial-assistance)
- Three enacted state rules that require varying types of [cumulative
  impact
  assessments](https://www.ucs.org/resources/community-guide-cumulative-impacts)
  in environmental permitting.
  [Massachusetts](https://www.mass.gov/info-details/cumulative-impact-analysis-in-air-quality-permitting),
  [New Jersey](https://dep.nj.gov/ej/law/), and
  [Colorado](https://www.law.cornell.edu/regulations/colorado/2-CCR-404-1-315).

## Data Pipeline Diagram

<figure>
<img src="diagram.png" style="width:80.0%"
alt="Basic steps from public comments and attachments to the analysis results" />
<figcaption aria-hidden="true">Basic steps from public comments and
attachments to the analysis results</figcaption>
</figure>

## Highlights of the Analysis

- Stop words should change based on the context of the text
- Text analysis can support testing advocacy outcomes
- More work on testing for influence is needed

## Script overview

We built the code to be as simple as possible, sometimes using longer
scripts without shortcuts so that folks new to this type of work could
follow the steps as best as possible. We are open to any suggestions for
better clarity!

> *Call outs to particular parts of the code*

We used the bold font in the text to parse comment text from other parts
of the comment-response documents.

``` r
# Each theme is one line of text, and all bold formatting. Get the themes based on bolded text. 

comment_data_char <- pdf_data("./data_info/nj_comment_response/adopt-20230417a.pdf", font_info = TRUE)
```

We used repeating words and document formatting to parse comment text
from other parts of the comment-response documents

``` r
#In 01_separate_ma_comment_responses.R
# Split out the people and orgs who comments, the comments, and the summary
people_orgs <- txt[2]
comment_txt_char <- txt[2:44]

# This creates a data frame with the commentors name and their assigned ID number
people_orgs_df <- people_orgs %>%
  strsplit(., "\n\n") %>%
  unlist() %>%
  as.data.frame()

people_orgs_sep <- people_orgs_df %>%
  filter(row_number() == 4) %>%
  separate_longer_delim(., cols = 1, delim = "  ") %>%
  separate_wider_delim(., cols = 1, delim = ". ", names = c("number", "commenter"), too_few = "align_end", too_many = "merge") %>%
  filter(!is.na(number)) %>%
  mutate(number = str_squish(number),
         commenter = str_squish(commenter))
```

We had to bypass the 20 page limit for download on the federal register
api

``` r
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
```

We replaced some negative phrases with their affirmative counterparts.

``` r
corpus <- corpus(c(comments_and_attachments_df_cleaned$comment, comments_and_attachments_df_cleaned$att_text))
tokens_v1 <- tokens(corpus) 

# correct negated terms, identified via document-length-weighted term frequency
# negated_term_frequency <- tokens_v1 %>%
  # tokens_ngrams(2) %>%
  # tokens_select(c("not_*", "dont_*", "no_*", "nor_*", "never_*", "rarely_*", "hardly_*", "barely_*")) %>%
  # dfm() %>%
  # dfm_weight("prop") %>%
  # textstat_frequency() %>%
  # as_tibble()

tokens_v2 <- tokens_v1 %>%
  tokens_replace(phrase(c("not allow", "not support", "not pass", "not want", "not align", "not let", "not perfect", "dont want", "not believe", "not agree", "not qualified", "not go", "not approve")),
                 c("prohibit", "oppose", "fail", "refuse", "misalign", "prohibit", "imperfect", "refuse", "doubt", "disagree", "unqualified", "stop", "disapprove")) %>%
  
  # remove common stopwords & wordstem
  tokens_remove(stopwords("en")) %>%
  tokens_wordstem()
```

### Authors

We are [Kristie Ellickson](https://github.com/ucsusa), [Noha
Yousif](https://github.com/nohayousif), and [Darya
Minovi](https://www.ucs.org/about/people/darya-minovi). We would like to
connect with you to investigate other public comment data sets and
support your work.

> *If you found this analysis interesting and potentially useful to your
> group, please contact us through [Kristie
> Ellickson](https://www.ucs.org/about/people/kristie-ellickson)!*

### Further resources

- future link to the journal article
- <https://www.ucs.org/resources/fair-access>
- [A fully qualitative method for public comment
  analysis](https://www.ucs.org/resources/unfinished-business)

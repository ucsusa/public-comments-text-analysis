# This script makes a list of stop words, including common words, and Colorado and rule specific.

library(tidyverse)
library(stopwords)
library(tidytext)
library(quanteda)

#posspronouns <- stopwords::data_stopwords_marimo$en$pronoun$possessive
# Decided to remove possesive pronouns.

common_stop_words <- stopwords::stopwords("en", source = "snowball")

## To exclude from stop word list
common_exclude <- c("against", "grandfather", "no", "not", "before", "under", "over", "further", "more", "again", "during", "few", "will", "must", "may", "very", "own", "above", "below", "because", "already", "shall")
# https://smltar.com/stopwords


common_stop_words <- common_stop_words[!common_stop_words %in% common_exclude]

## To include, or add to, stop word list
addon_include <- c("will", "very", "your", "make", "our", "im", "my", "cindy", "J.H, BUEERER & ASSOCIATES|BUEHRER & ASSOCIATES", "HEARING OFFICER MORIARTY", "MORIARTY", "ENVIRONMENTAL PROTECTION", "BUEHRER", "OFFICE OF THE COMMISSIONER", "Environmental Justice Rules", "j.h", "N.J.S.A.", "N.J.A.C.", "N.J.A.C", "Department of Environmental Protection", "New Jersey", "ejrulehearings@dep.nj.gov", "Table of Contents", "NJDEP", "nj", "dep", "1c", "pppppppp", "c", "d", "ejis", "jersey", "tandazo", "chris", "um", "uh", "njsa", "NJSA", "us", "their", "thank", "okay", "isri’s", "isri", "iii", "david", "sir", "mark", "davis", "glassboro", "bia", "maria", "feliz", "zadie", "adams", "jv", "valladolid", "mr", "molly", "ray", "roy", "ma'am", "yale", "asada", "rashidi", "assad", "rashidi", "dave", "bloor's", "gaddy", "greg", "hodges", "kim", "gaddy", "mariah", "hodges", "mayor", "baraka", "misha", "woods", "mio", "zadie", "adams", "melissa", "miles", "alex", "ambrose", "amy", "greg", "greg", "samora", "lombok", "sabah", "emr’s", "camden", "ladies", "cherry", "gentlemen", "trenton", "newark", "emir", "emr", "hill", "kafka", "zoom", "walker", "rosemary", "video", "leslie", "mike", "weasel", "wessel", "berkshire", "hey", "everybody", "hello", "who've", "remarks
", "mary", "holyoke", "salem", "email", "somerville", "marblehead", "kelly", "mike", "goodbye", "meba", "mass", "however", "ies", "eir", "ord", "baker", "slides", "folks", "email", "rishi", "eea", "her", "erg", "kirby", "holly", "eirs", "videos", "mailbox", "baird", "maggie", "jimmy", "eoea", "kobe", "kem", "edrs", "orally", "aals", "fore", "mara", "diego", "svi", "dis", "eda", "sbi", "reese", "ges", "eberg", "eds", "joe", "iso", "morris", "sowers", "ega", "mailboxes", "emails", "kimmel", "refi", "dory", "ribeiro", "rishi's", "seaburg", "walker", "haverhill", "eva", "ia", "mb", "lisa", "biozoom", "slide", "testimony", "chat", "massdep", "comment", "comments", "testify", "hearing", "department", "next", "cmr", "colby", "richardson", "yeah", "slide", "mute", "muted", "hearing", "logistics", "features", "evo", "phswe", "cogcc", "cdphe", "denver", "etc", "dmnfr", "pud", "per", "watkins", "erin", "martinez", "garfield", "april", "boulder", "greeley", "cdp", "aqcc", "bwfd", "sua", "ursa", "shaina", "oliver", "isaiah", "flores", "tiberius", "polis", "gillman", "antero", "lumo", "jolena", "pang", "elizabeth", "wean", "joey", "robbins", "collins", "nick", "beutz", "lakewood", "rodger", "steen", "routt", "john", "hopkins", "moreno", "cdps", "alexa", "montoya", "matt", "sura", "htz", "elise", "jones", "mike", "lee", "kerry", "weimer", "@mikeleefw", "email", "beebe", "iii", "mail", "gaddy", "greg", "hodges", "kim", "gaddy", "mariah", "hodges", "mayor", "baraka", "misha", "woods", "mio", "zadie", "adams", "melissa", "miles", "alex", "ambrose", "amy", "greg", "greg", "samora", "lombok", "sabah", "emr’s", "camden", "ladies", "cherry", "gentlemen", "trenton", "newark", "emir", "emr", "hill", "jerseyâ€™s", "rmw", "lawâ€™s", "iâ€™m", "aea", "essex", "smeâ€™s", "smes", "sme", "fairleigh", "emailed", "woodbridge", "familyâ€™s", "foolâ€™s", "amboy", "worldâ€™s", "zoom", "ies", "hello", "raj", "saba", "hazel", "ejis", "holly", "fred", "doris", "kelly", "oral", "howell", "video", "jay", "fairleigh", "remo", "digg", "dollski", "glassboro", "maria", "bia", "shereyl", "ramos", "rivera", "sibley", "ismail", "ikeda", "sam", "ramirez", "ribeiro", "moyardi", "isabel", "haramir", "hera", "mir", "jerry", "jeffrey", "alvarado", "irma", "reyes", "hays", "lizzy", "hessier", "aida", "ahmed", "bloomfield", "jamar", "ega", "rea", "ell", "lee", "kwame", "joy", "moore", "sherry", "shari", "lodi", "vii", "fax", "fhwa", "jerseyâ€™s", "york", "lai", "fhwaâ€™s", "hqs", "bloodâ€™s", "rosi", "ohl", "bmj", "modelâ€™s", "lori", "emr's", "oberg", "riley", "raleigh", "vmware", "barfield", "o'malley", "chat", "comment", "comments", "testify", "hearing", "department", "next", "cmr", "colby", "richardson", "yeah", "slide", "mute", "muted", "hearing", "logistics", "features", "fhwa", "fhwas", "deishi", "raj", "bubehrer", "riley")
  
rule_include <- c("et seq", "et", "seq", "docket", "docket number", "pursuant", "ibid", "https", "subchapter", "its")

# Get days of the week and months of the year for filtering

months <- format(ISOdate(2004,1:12,1),"%B")
months <- c(months, tolower(months))

days <- weekdays(Sys.Date()+0:6)
days <- c(days, tolower(days))

all_stop_words <- c(common_stop_words, addon_include, rule_include)

all_stop_words <- tolower(all_stop_words)

##Resources
#https://raw.githubusercontent.com/igorbrigadir/stopwords/master/en/onix.txt
# https://smltar.com/stopwords

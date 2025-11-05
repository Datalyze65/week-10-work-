library(vest)
library(tidyverse)
library(rvest)

url <- "https://www.nytimes.com/section/us/elections"

html <- read_html(url)

block <- read_html("https://www.nytimes.com/section/us/elections")

blocks <- html |> 
  html_elements("article")   # big boxes = article cards

articles <- blocks |> 
  html_element("h3") |> 
  html_text2()

articles


authors <- block 
html_element("div.css-1ffy5kx") |>
  html_text2()
authors


authors <- blocks |> 
  html_element("div.css-1ffy5kx") |> 
  html_text2()
authors




authors <- block |> 
  html_element("div.authors") |>
  html_text2() 
authors

authors <- gsub("^by\\s+", "", authors) 
authors

citation <- block |> 
  html_element("div.color-grey-dark") |>
  html_text2()
citation

citation <- gsub(";.*", "", citation)
citation

doilink <- block |> 
  html_element("div.color-grey-dark") |>
  html_element("a") |> 
  html_attr("href") 
doilink

adminscience<- tibble(
  article, 
  authors,
  citation,
  doilink
)

write_csv(adminscience, "adminscience_issue.csv")
























# --------------------------------------------
# NYT Elections “Latest” Section
# --------------------------------------------
library(tidyverse)
library(rvest)

url <- "https://www.nytimes.com/topic/subject/elections"
html <- read_html(url)

# Grab the "Latest" section
latest <- html |> 
  html_element(xpath = "//section[.//h2[normalize-space()='Latest']]")

# Each article is inside an <article>
block <- latest |> 
  html_elements("article")
block

# Article name (headline)
articlename <- block |> 
  html_element("h3") |> 
  html_text2()
articlename

# Article description (short text after the title, usually <p>)
articledescription <- block |> 
  html_elements("p") |> 
  html_text2()

# Keep only the first non-"By ..." line
articledescription <- block |> map_chr(~ {
  ps <- .x |> html_elements("p") |> html_text2()
  desc <- ps[!str_starts(ps, regex("^by\\s", ignore_case = TRUE))][1]
  ifelse(length(desc) == 0, NA, desc)
})
articledescription

# Author name (look for <p> starting with "By ")
authorname <- block |> 
  map_chr(~ {
    ps <- .x |> html_elements("p") |> html_text2()
    auth <- ps[str_starts(ps, regex("^by\\s", ignore_case = TRUE))][1]
    auth <- gsub("^by\\s+", "", auth, ignore.case = TRUE)
    ifelse(length(auth) == 0, NA, auth)
  })
authorname

# Put into a tibble
elections_latest <- tibble(
  articlename,
  articledescription,
  authorname
) |> 
  drop_na(articlename, articledescription) |> 
  slice_head(n = 10)  # make sure at least 10 rows

elections_latest
##### good one i think 


library(tidyverse)
library(rvest)

url <- "https://www.nytimes.com/topic/subject/elections"
html <- read_html(url)

# Scope to "Latest" section
latest <- html |> 
  html_element(xpath = "//section[.//h2[normalize-space()='Latest']]")

block <- latest |> 
  html_elements("article")
block

# Article name
articlename <- block |> 
  html_element("h3") |> 
  html_text2()
articlename

# Article description (the short text under title)
articledescription <- block |> 
  html_element("p") |> 
  html_text2()
articledescription

# Author name
authorname <- block |> 
  html_element("p:contains('By')") |>   # simple: pick <p> that has 'By'
  html_text2()
authorname <- gsub("^By\\s+", "", authorname)  # remove the "By "
authorname

# Combine into tibble
elections_latest <- tibble(
  articlename,
  articledescription,
  authorname
)

elections_latest


###### MAYBE 
library(rvest)
library(tidyverse)

url  <- "https://www.nytimes.com/topic/subject/elections"
html <- read_html(url)

# 1) Find the "Latest" section
latest_section <- html |> 
  html_element(xpath = "//section[h2[text()='Latest']]")

# 2) Get all article blocks inside that section
blocks <- latest_section |> 
  html_elements("article")

length(blocks)   # should be >= 10

# 3) Extract fields from each block
titles <- blocks |> 
  html_element("h3") |> 
  html_text2()

descriptions <- blocks |> 
  html_element("p") |> 
  html_text2()

authors <- blocks |> 
  html_element("span") |>   # NYT often puts authors in <span>
  html_text2()

# 4) Build table
nyt_latest <- tibble(
  Article_Name = titles,
  Description  = descriptions,
  Author       = authors
)

# Show the first 10 rows
head(nyt_latest, 10)






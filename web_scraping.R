library(rvest)
library(tidyverse)
library(xml2)
library(tidyselect)
library(purrr)
library(readr)
library(openxlsx)

# lab demonstration
link <- "http://books.toscrape.com/"
page <- read_html(link)
titles <- page %>%
  html_elements("h3")

titles <- page %>%
  html_elements("h3") %>%
  html_text2()

titles <- page %>%
  html_elements("h3") %>% # Select all the headings tagged h3
  html_elements("a") %>% # Select all the links within those h3 tags
  html_attr("title") # Select the title attribute within the link tags

book_price <- page %>%
  html_elements(".price_color") %>%
  html_text2()

book_df <- tibble(
  title = titles,
  price = parse_number(book_price)
)

# the website to parse
link <- "https://www.trustpilot.com/review/ubereats.com"
page <- read_html(link)

# function to extract ratings
extract_rating <- function(rating_text) {
  as.integer(sub(".*?(\\d) out of 5.*", "\\1", rating_text))
}

# extract date and time for review
review_dates <- page %>%
  html_nodes("time") %>%  #select node time
  html_attr("datetime") %>%  #select attribute date time
  as_datetime()

# extract ratings 
review_ratings <- page %>%
  html_nodes("img") %>% # select nodes
  html_attr("alt") %>% # attribute
  .[grepl("Rated", .)] %>%
  extract_rating()

# create a table of review date and ratings
reviews_df <- tibble(
  date = review_dates,
  rating = review_ratings
)

reviews_df

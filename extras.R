# Function to scrape a single page
scrape_reviews <- function(page_num) {
  link <- paste0("https://www.trustpilot.com/review/ubereats.com?page=", page_num)
  page <- read_html(link)
  
  # Extract review dates
  review_dates <- page %>%
    html_nodes("time") %>%
    html_attr("datetime") %>%
    as_datetime()
  
  # Extract review ratings
  extract_rating <- function(rating_text) {
    as.integer(sub(".*?(\\d) out of 5.*", "\\1", rating_text))
  }
  review_ratings <- page %>%
    html_nodes("img") %>%
    html_attr("alt") %>%
    .[grepl("Rated", .)] %>%
    extract_rating()
  
  # Combine into tibble
  tibble(
    date = review_dates,
    rating = review_ratings
  )
}
# Vectorize across first 5 pages
pages <- 1:5
reviews_list <- lapply(pages, scrape_reviews)

# Combine all pages into one data frame
all_reviews_df <- bind_rows(reviews_list)

all_reviews_df
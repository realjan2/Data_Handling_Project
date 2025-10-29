directory <- "/Users/jandietrich/code/r_course/Group Project"

setwd(directory)
getwd()


library(httr2)
library(jsonlite)
library(dplyr)
library(tidyr)

get_wb_data <- function(indicator, start_year, end_year) {
  
  req <- request(paste0(
    "https://api.worldbank.org/v2/country/all/indicator/",
    indicator
  )) |>
    req_url_query(
      date      = paste0(start_year, ":", end_year),
      format    = "json",
      per_page  = 20000
    ) |>
    req_timeout(30) |>
    req_retry(max_tries = 3, backoff = ~ 1 + .x^2) |>
    req_error(is_error = ~ resp_status(.x) >= 400)
  
  # Perform request and parse JSON
  # if request is not successful
  if (resp_status(resp) != 200){
    message("The request was not successful")
  }
  else{
    json_data <- req |>
      req_perform() |>
      resp_body_json(simplifyVector = TRUE)
    }

  
  # Extract the data part (always [[2]])
  df <- json_data[[2]] %>%
    as_tibble() %>%
    # If nested, unnest the 'country' column
    unnest_wider(country, names_sep = ".") %>%
    transmute(
      iso3c = country.id,
      country = country.value,
      year = as.integer(date),
      value = as.numeric(value)
    ) %>%
    arrange(country, year)
  
  return(df)
  
}

# --- Retrieve both indicators ---
health_usd <- get_wb_data("SH.XPD.CHEX.PC.CD", 2000, 2022)
health_gdp <- get_wb_data("SH.XPD.CHEX.GD.ZS", 2000, 2023)

# --- Inspect the data ---
head(health_usd)
head(health_gdp)










Woorksheet Joel


  ```{r setup, echo = FALSE, eval = TRUE}
knitr::opts_chunk$set(message = FALSE, warning = FALSE, echo = TRUE, eval = TRUE)
```

# R Setup
```{r}
# Load necessary libraries
library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(purrr)
library(readr)
```


# Homework Part 1 (due November 6th, 2025)

The relationship between health expenditures and health outcomes has long been a central topic in health economics. Empirical studies show a positive but non-linear relationship between health spending and outcomes such as life expectancy, particularly in low- and middle-income countries. 

In high-income settings, however, diminishing returns are evident. For example, the United States spends more per capita on health than any other nation, yet its health outcomes often lag behind those of countries with lower spending.

In this group project, we want to investigate the relationship between health expenditures and health outcomes.

<br>
  ---
  <br>
  
  ## 1.1 Importing data on healthcare expenditures per capita
  
  <br>
  
  ### 1.1.1 Current health expenditure per capita and current health expenditure (% of GDP)
  
  -   SH.XPD.CHEX.PC.CD: Current health expenditure per capita (in current US dollars)
-   SH.XPD.CHEX.GD.ZS: Current health expenditure as a % of GDP

We decided to use the “classic” World Bank API (https://api.worldbank.org/v2/...) instead of manually downloading Excel files. <br> The API approach has three advantages:
  
  -   We can pull data for all countries and all years in one call, which is faster than downloading and cleaning separate files.

-   The response comes back in structured JSON, which we can parse directly into an R data frame using httr and jsonlite. This makes it easier to automate and to reproduce.

-   We can program the same logic once (as a helper function) and then reuse it for both indicators, which is cleaner for the group project.

Concretely, we define a function get_wb_indicator() that:
  
  Builds the correct URL for the World Bank API given an indicator code

-   Sends an HTTP GET request
-   Checks that the request succeeded (status_code == 200)
-   Parses the JSON into a data frame
-   Keeps the relevant columns (country name, ISO code, year, value, indicator label)
-   Filters to years 2000 and later, as required by the assignment

Finally, we call this function twice. Once for per-capita health expenditure (USD) and once for health expenditure as % of GDP and save the results as wb_pc and wb_gdp. These data frames will be used in the later steps of the project.
<br>
  
```{r}
get_wb_indicator <- function(ind_code, start_year = 2000) {
  
  # 1. Build URL for World Bank "classic" API
  base_url <- "https://api.worldbank.org/v2/country/all/indicator/"
  full_url <- paste0(
    base_url,
    ind_code,
    "?format=json&per_page=20000"
  )
  
  # 2. Send request
  resp <- httr::GET(full_url)
  
  # 3. Check status code
  if (httr::status_code(resp) != 200) {
    stop("Request failed for indicator: ", ind_code)
  }
  
  # 4. Parse JSON to R object
  json_txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  parsed   <- jsonlite::fromJSON(json_txt)
  
  # Safety check: make sure parsed[[2]] exists
  if (length(parsed) < 2 || is.null(parsed[[2]])) {
    stop("No data returned for indicator: ", ind_code)
  }
  
  raw_df <- parsed[[2]]
  
  # 5. Flatten the nested columns (indicator and country)
  cleaned <- raw_df %>%
    dplyr::mutate(
      country_name   = country$value,
      iso3c          = countryiso3code,
      indicator_code = indicator$id,
      indicator_name = indicator$value,
      year           = date,
      value          = value
    ) %>%
    dplyr::select(
      country_name,
      iso3c,
      indicator_code,
      indicator_name,
      year,
      value
    ) %>%
    # 6. Keep only years >= start_year and drop missing values
    dplyr::filter(
      suppressWarnings(as.numeric(year)) >= start_year,
      !is.na(value)
    )
  
  return(cleaned)
}

# Correct indicator codes for the legacy World Bank API
indicator_pc  <- "SH.XPD.CHEX.PC.CD"   # per capita (USD)
indicator_gdp <- "SH.XPD.CHEX.GD.ZS"   # % of GDP

# Get data
wb_pc  <- get_wb_indicator(indicator_pc)
wb_gdp <- get_wb_indicator(indicator_gdp)

# Check results
head(wb_pc)
head(wb_gdp)
```
  

### 1.1.2 What are the healthcare expenditures for Albania in 2005 in % of GDP?

<br>
  
Using the cleaned data retrieved from the World Bank API, we filtered the wb_gdp dataset for Albania in the year 2005. According to the World Bank, Albania’s current health expenditure in 2005 was approximately **5.73%** of GDP (indicator SH.XPD.CHEX.GD.ZS).

```{r}
# Extract healthcare expenditure (% of GDP) for Albania in 2005
albania_2005 <- wb_gdp %>%
  dplyr::filter(country_name == "Albania", year == "2005") %>%
  dplyr::select(country_name, year, value)

albania_2005
```
  
### 1.1.3 Plausibility checks
  
  <br>
  -   **Why is it important to compare the same indicators from different sources?**

It is important to compare indicators from different data sources because organizations like the World Bank and WHO may use **different methodologies, definitions, or estimation techniques**.\
By comparing across sources, we can: - Verify the consistency and reliability of the reported values.\
- Detect possible discrepancies caused by differences in coverage, timing, or data collection methods.\
- Ensure that our analysis is based on credible and cross-validated information.

<br>

-   **Use the WHO Data Explorer to find health expenditures in Albania in 2005. Are the results similar to your findings?**

According to the **WHO Data Explorer**, Albania’s *current health expenditure (% of GDP)* in **2005** was approximately **5.73%**.\
Our World Bank dataset indicated a value of around **5.73%** for the same year.

The values are therefore identical, suggesting that both datasets are **consistent and plausible**.

<br>

  
  ## 1.2 Importing data on life expectancy and perceived health status for OECD countries
  
  <br>
  
  ### 1.2.1 Life expectancy at birth indicator
  
  <br>
  
  We use the World Bank API v2 because it is stable, freely accessible, and can be used without a key.
  The response comes in JSON format and can be easily converted into data frames using jsonlite.
  We obtain the indicator SP.DYN.LE00.IN (life expectancy at birth, total, years) and then filter
  for OECD countries and the relevant time period.
  This method is transparent, reproducible, and can be reused for other indicators.

  # --- Load Required Packages ---
  library(httr)
  library(jsonlite)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  install.packages("wbstats")
  
  # ---- Solid World Bank helper (normalises columns before transforming) ----
  get_wb_indicator <- function(ind_code, start_year = 2000, per_page = 20000) {
    base_url <- "https://api.worldbank.org/v2/country/all/indicator/"
    url      <- paste0(base_url, ind_code, "?format=json&per_page=", per_page)
    
    resp <- httr::GET(url)
    stopifnot(httr::status_code(resp) == 200)
    
    parsed <- jsonlite::fromJSON(
      httr::content(resp, as = "text", encoding = "UTF-8"),
      flatten = TRUE
    )
    stopifnot(length(parsed) >= 2)
    
    # Work on the data frame part
    df <- parsed[[2]]
    
    # --- Normalise possible schema variants ---
    # If 'country.value' is missing but 'country' exists, create it
    if (!"country.value" %in% names(df) && "country" %in% names(df)) {
      df[["country.value"]] <- df[["country"]]
    }
    # If 'indicator.id' is missing but 'indicator' exists, create it
    if (!"indicator.id" %in% names(df) && "indicator" %in% names(df)) {
      df[["indicator.id"]] <- df[["indicator"]]
    }
    # Ensure 'indicator.value' exists (some endpoints don’t provide it)
    if (!"indicator.value" %in% names(df)) {
      df[["indicator.value"]] <- NA_character_
    }
    
    # Now safely transform
    dplyr::transmute(
      df,
      iso3c          = countryiso3code,
      country_name   = country.value,
      year           = as.integer(date),
      indicator      = indicator.id,
      indicator_name = indicator.value,
      value          = as.numeric(value)
    ) |>
      dplyr::filter(!is.na(year), year >= start_year)
  }
  
  # --- Define OECD ISO3 codes (same as before) ---
  oecd_iso3 <- c(
    "AUS","AUT","BEL","CAN","CHL","COL","CZE","DNK","EST","FIN","FRA","DEU","GRC",
    "HUN","ISL","IRL","ISR","ITA","JPN","KOR","LVA","LTU","LUX","MEX","NLD","NZL",
    "NOR","POL","PRT","SVK","SVN","ESP","SWE","CHE","TUR","GBR","USA"
  )
  
  # Step 1: Retrieve Life Expectancy Data
  wb_le <- get_wb_indicator("SP.DYN.LE00.IN", start_year = 2000)
  
  # Step 2: Filter for OECD countries
  wb_le_oecd <- wb_le |> dplyr::filter(iso3c %in% oecd_iso3)
  
  # Step 3: Quick preview
  wb_le_oecd |> dplyr::arrange(country_name, year) |> head(10)
  
  
  ### 1.2.2 Perceived Health Status
 
  # install.packages("OECD") 
  library(OECD)
  library(dplyr)
  library(stringr)
  library(tidyr)
  library(readr)

  # --- Packages ---
  library(jsonlite)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(readr)
  
  # --- OECD SDMX-JSON helper: download one query and turn into a tidy tibble ---
  oecd_get <- function(dataset, key, params = list()) {
    base <- "https://stats.oecd.org/SDMX-JSON/data"
    # Build query URL
    q <- if (length(params)) paste0("&", paste0(names(params), "=", params, collapse = "&")) else ""
    url <- sprintf("%s/%s/%s.json?contentType=csv%s", base, dataset, key, q)
    
    # Download + parse JSON
    raw <- fromJSON(url, simplifyVector = FALSE)
    if (is.null(raw$dataSets)) stop("No data returned. Check dataset/key.")
    
    # Decode dimension codes to labels using the 'structure'
    dims <- raw$structure$dimensions$observation
    id_map <- map_chr(dims, "id")                       # e.g. c("LOCATION","SUBJECT","MEASURE","FREQUENCY","TIME_PERIOD")
    code_maps <- map(dims, ~ set_names(map_chr(.x$values, "name"),
                                       map_chr(.x$values, "id")))
    
    # Observations: "dataSets[[1]]$observations" is a named list keyed by "0:1:2:...:t"
    obs <- raw$dataSets[[1]]$observations
    if (length(obs) == 0) return(tibble())
    
    # Split the composite keys into columns
    keys <- str_split(names(obs), ":", simplify = TRUE)
    df <- as_tibble(keys, .name_repair = ~ id_map)
    df$value <- map_dbl(obs, 1)
    
    # Decode each coded column
    for (col in id_map) {
      df[[col]] <- code_maps[[col]][ df[[col]] ]
    }
    # Rename common SDMX names to friendly ones
    df <- df %>%
      rename(
        country   = LOCATION,
        indicator = SUBJECT,
        measure   = MEASURE,
        freq      = FREQUENCY,
        year      = TIME_PERIOD
      ) %>%
      mutate(
        year  = as.integer(year),
        value = as.numeric(value)
      )
    
    return(df)
  }
  
  # --- OECD members (ISO2 used by OECD SDMX) ---
  oecd_iso2 <- c(
    "AU","AT","BE","CA","CL","CO","CZ","DK","EE","FI","FR","DE","GR",
    "HU","IS","IE","IL","IT","JP","KR","LV","LT","LU","MX","NL","NZ",
    "NO","PL","PT","SK","SI","ES","SE","CH","TR","GB","US"
  )
  
  # --- 1) Pull perceived health (self-reported) for OECD countries, annual data 2000-2023 ---
  # Dataset: HEALTH_STAT
  # SUBJECT (= indicator): SRH  -> Self-reported health (good/very good)
  # MEASURE: PC -> percentage of population
  # SEX: T -> total
  # AGE: TOT -> total
  # FREQ: A -> annual
  
  # SDMX key pattern: LOCATION.SUBJECT.MEASURE.SEX.AGE.FREQUENCY
  key <- paste0(paste(oecd_iso2, collapse = "+"), ".",
                "SRH", ".", "PC", ".", "T", ".", "TOT", ".", "A")
  
  srh_raw <- oecd_get(
    dataset = "HEALTH_STAT",
    key     = key,
    params  = list(startTime = 2000, endTime = 2023)
  )
  
  # Tidy selection
  srh_oecd <- srh_raw %>%
    select(country, year, value) %>%
    arrange(country, year)
  
  # Peek
  head(srh_oecd, 12)
  
  # (Optional) Save a CSV into your project 'data/' folder
  # write_csv(srh_oecd, "data/oecd_perceived_health_oecd.csv")
  
  # Example check for Albania is not applicable (Albania is not an OECD member).
  # For a few OECD countries:
  srh_oecd %>% filter(country %in% c("US","DE","CH")) %>% head(10)
  
  ## 1.3 First data exploration
  
  ### 1.3.1 Content of your data
  
  <br>
  
  ### 1.3.2 Data dimensions and structure
  
  <br>
  
  ## 1.4 Save your data
  
  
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
  
Using the cleaned data retrieved from the World Bank API, we filtered the wb_gdp dataset for Albania in the year 2005. According to the World Bank, Albania’s current health expenditure in 2005 was approximately 5.73% of GDP (indicator SH.XPD.CHEX.GD.ZS).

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
  
  ### 1.2.2 Perceived Health Status
  
  <br>
  
  ## 1.3 First data exploration
  
  ### 1.3.1 Content of your data
  
  <br>
  
  ### 1.3.2 Data dimensions and structure
  
  <br>
  
  ## 1.4 Save your data
  
  
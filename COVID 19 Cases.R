install.packages("bigrquery")
install.packages("dplyr")
install.packages("ggplot2")

library(bigrquery)
library(dplyr)
library(ggplot2)

# My Google Cloud project ID
project_id <- "covid-19-467521"

# SQL query pulling up COVID-19 data for Chicago, Portland, and Boise Metro areas
sql <- "
SELECT
  date AS Date,
  county AS County,
  state_name AS `State Name`,
  confirmed_cases AS `Confirmed Case Count`,
  deaths AS `Death Count`,
  county_fips_code AS `County FIPS Code`,

  -- Case Rate Change %
  IFNULL(
    SAFE_DIVIDE(
      confirmed_cases - LAG(confirmed_cases) OVER (PARTITION BY state_name, county ORDER BY date),
      LAG(confirmed_cases) OVER (PARTITION BY state_name, county ORDER BY date)
    ), 0
  ) * 100 AS `Confirmed Case Rate of Change`,

  -- Death Rate Change %
  IFNULL(
    SAFE_DIVIDE(
      deaths - LAG(deaths) OVER (PARTITION BY state_name, county ORDER BY date),
      LAG(deaths) OVER (PARTITION BY state_name, county ORDER BY date)
    ), 0
  ) * 100 AS `Death Rate of Change`

FROM `covid-19-467521.the_new_york_times_us_coronavirus_database.us_counties`

WHERE
      (state_name = 'Illinois'  AND county IN ('DuPage','Cook','Grundy','McHenry','DeKalb','Kane','Kendall','Lake','Will'))
  OR  (state_name = 'Indiana'   AND county IN ('Lake','Porter','Jasper','Newton'))
  OR  (state_name = 'Wisconsin' AND county IN ('Kenosha'))

  OR  (state_name = 'Idaho'     AND county IN ('Ada','Canyon','Boise','Elmore','Gem','Owyhee','Payette'))
  OR  (state_name = 'Oregon'    AND county IN ('Malheur'))

  OR  (state_name = 'Oregon'    AND county IN ('Clackamas','Multnomah','Washington','Yamhill','Columbia'))
  OR  (state_name = 'Washington' AND county IN ('Clark','Skamania'))

ORDER BY county, state_name, date;
"

# Runs the query
query_job <- bq_project_query(project_id, sql)

# Downloads the results into R
covid_19_data <- bq_table_download(query_job)

# Ensure date format
covid_19_data$Date <- as.Date(covid_19_data$Date)

# Add Metro Area column
covid_19_data <- covid_19_data %>%
  mutate(Metro_Area = case_when(
    # Chicago Metro
    (`State Name` == "Illinois"  & County %in% c("DuPage","Cook","Grundy","McHenry",
                                                 "DeKalb","Kane","Kendall","Lake","Will")) |
      (`State Name` == "Indiana"   & County %in% c("Lake","Porter","Jasper","Newton")) |
      (`State Name` == "Wisconsin" & County == "Kenosha") ~ "Chicago Metro",
    
    # Boise Metro (Treasure Valley) including Malheur Co, Oregon
    (`State Name` == "Idaho" & County %in% c("Ada","Canyon","Boise","Elmore","Gem","Owyhee","Payette")) |
      (`State Name` == "Oregon" & County == "Malheur") ~ "Boise Metro",
    
    # Portland Metro (excluding Malheur)
    (`State Name` == "Oregon" & County %in% c("Clackamas","Multnomah","Washington","Yamhill","Columbia")) |
      (`State Name` == "Washington" & County %in% c("Clark","Skamania")) ~ "Portland Metro",
    
    TRUE ~ "Other"
  ))

# ==== INDIVIDUAL METRO PLOTS ==================================================

# Chicago Metro
chicago_cases <- covid_19_data %>% filter(Metro_Area == "Chicago Metro")

ggplot(chicago_cases, aes(x = Date, y = `Confirmed Case Count`, color = County)) +
  geom_line(size = 1) +
  labs(title = "Chicago Metro COVID-19 Confirmed Cases Over Time",
       x = "Date", y = "Confirmed Cases", caption = "Source: The New York Times") +
  theme_minimal()

# Portland Metro
portland_cases <- covid_19_data %>% filter(Metro_Area == "Portland Metro")

ggplot(portland_cases, aes(x = Date, y = `Confirmed Case Count`, color = County)) +
  geom_line(size = 1) +
  labs(title = "Portland Metro COVID-19 Confirmed Cases Over Time",
       x = "Date", y = "Confirmed Cases", caption = "Source: The New York Times") +
  theme_minimal()

# Boise Metro
boise_cases <- covid_19_data %>% filter(Metro_Area == "Boise Metro")

ggplot(boise_cases, aes(x = Date, y = `Confirmed Case Count`, color = County)) +
  geom_line(size = 1) +
  labs(title = "Boise Metro COVID-19 Confirmed Cases Over Time",
       x = "Date", y = "Confirmed Cases", caption = "Source: The New York Times") +
  theme_minimal()

# ======= META TOTAL PLOT =======================================================
metro_totals <- covid_19_data %>%
  group_by(Metro_Area, Date) %>%
  summarise(Total_Confirmed_Cases = sum(`Confirmed Case Count`, na.rm = TRUE)) %>%
  ungroup()

ggplot(metro_totals, aes(x = Date, y = Total_Confirmed_Cases, color = Metro_Area)) +
  geom_line(size = 1.2) +
  labs(
    title = "COVID-19 Confirmed Case Totals by Metro Area Over Time",
    x = "Date",
    y = "Total Confirmed Cases",
    color = "Metro Area",
    caption = "Source: The New York Times"
  ) +
  theme_minimal()

# ======= EACH METRO RATE OF CHANGES ============================================

# Chicago Metro's Rate of Change
ggplot(chicago_cases, aes(x = Date)) +
  geom_line(aes(y = `Confirmed Case Rate of Change`, color = "Cases"), size = 1) +
  geom_line(aes(y = `Death Rate of Change`, color = "Deaths"), size = 1) +
  labs(
    title = "Chicago Metro – Rate of Change (%) in COVID-19 Cases and Deaths",
    x = "Date",
    y = "Rate of Change (%)",
    color = "Metric",
    caption = "Source: The New York Times"
  ) +
  theme_minimal()

# Portland Metro's Rate of Change
ggplot(portland_cases, aes(x = Date)) +
  geom_line(aes(y = `Confirmed Case Rate of Change`, color = "Cases"), size = 1) +
  geom_line(aes(y = `Death Rate of Change`, color = "Deaths"), size = 1) +
  labs(
    title = "Portland Metro – Rate of Change (%) in COVID-19 Cases and Deaths",
    x = "Date",
    y = "Rate of Change (%)",
    color = "Metric",
    caption = "Source: The New York Times"
  ) +
  theme_minimal()

# Boise Metro's Rate of change
ggplot(boise_cases, aes(x = Date)) +
  geom_line(aes(y = `Confirmed Case Rate of Change`, color = "Cases"), size = 1) +
  geom_line(aes(y = `Death Rate of Change`, color = "Deaths"), size = 1) +
  labs(
    title = "Boise Metro – Rate of Change (%) in COVID-19 Cases and Deaths",
    x = "Date",
    y = "Rate of Change (%)",
    color = "Metric",
    caption = "Source: The New York Times"
  ) +
  theme_minimal()

#-----------------------------------------------------------------------------
# Housing Affordability Mapping and Ranking Script
#
# This script performs the following actions:
# 1. Loads county and CBSA-level housing affordability data.
# 2. Cleans and processes the data to calculate annual averages.
# 3. Fetches U.S. county population data to calculate weighted state averages.
# 4. Generates national maps (heatmaps) for:
#    - County-level affordability
#    - State-level weighted affordability
#    - CBSA-level affordability
# 5. Creates and saves rankings for each geographical level.
#
# Author: Gemini
# Date: 2024-08-13
#-----------------------------------------------------------------------------

# 1. SETUP: INSTALL AND LOAD NECESSARY LIBRARIES
#-----------------------------------------------------------------------------
# List of required packages
packages <- c(
  "tidyverse",
  "sf",
  "tigris",
  "lubridate",
  "readr",
  "viridis",
  "readxl",
  "tidycensus"
)

# Function to install packages if they are not already installed
install_if_missing <- function(pkg) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# Apply the function to all packages
sapply(packages, install_if_missing)

# Optional: To get population data, you need a Census API key.
# Get a key here: https://api.census.gov/data/key_signup.html
# Then run the following line with your key:
# census_api_key("YOUR_API_KEY_HERE", install = TRUE)
# The key is saved for future R sessions, so you only need to do this once.

# 2. CONFIGURATION
#-----------------------------------------------------------------------------

# Download files from Atlanta Fed HOAM data repository and save them in a "data" folder in your working directory.

# File paths for your data
COUNTY_DATA_PATH <- "data/HOAM_County_Data.xlsx"
CBSA_DATA_PATH <- "data/HOAM_CBSA_Data.xlsx"

# county data
download.file(
  "https://www.atlantafed.org/-/media/Project/Atlanta/FRBA/Documents/research-and-data/data/hoam/HOAM_County_Data.xlsx",
  destfile = COUNTY_DATA_PATH,
  mode = "wb"
)

# CBSA data
download.file(
  "https://www.atlantafed.org/-/media/Project/Atlanta/FRBA/Documents/research-and-data/data/hoam/HOAM_CBSA_Data.xlsx",
  destfile = CBSA_DATA_PATH,
  mode = "wb"
)


# 3. DATA LOADING AND PREPARATION
#-----------------------------------------------------------------------------
# Load County Data
county_data <- read_xlsx(COUNTY_DATA_PATH) %>%
  select(
    county_name = County,
    fips = `County FIP`,
    affordability = `Affordability Metric`,
    perc_income = county_perc_mo,
    date = Month
  ) %>%
  # Ensure FIPS code is a 5-digit string with leading zeros
  mutate(
    fips = str_pad(as.character(fips), 5, pad = "0"),
    date = as.Date(paste0(date, "-01"))
  )

# Load CBSA Data
cbsa_data <- read_xlsx(CBSA_DATA_PATH) %>%
  select(
    cbsa_name = CBSA_Name,
    cbsa_code = CBSA_Code,
    affordability = Affordability,
    perc_income = `Housing_Cost%_of_Med_HHIncome`,
    date = Month
  ) %>%
  mutate(
    cbsa_code = as.character(cbsa_code),
    date = as.Date(paste0(date, "-01"))
  )


# 4. ANNUAL AVERAGE CALCULATION
#-----------------------------------------------------------------------------
# Calculate annual averages for County data
county_annual <- county_data %>%
  mutate(year = year(date)) %>%
  summarise(
    avg_affordability = mean(affordability, na.rm = TRUE),
    avg_perc_income = mean(perc_income, na.rm = TRUE),
    total_months = n(),
    .by = c(year, fips, county_name)
  )

# Calculate annual averages for CBSA data
cbsa_annual <- cbsa_data %>%
  mutate(year = year(date)) %>%
  summarise(
    avg_affordability = mean(affordability, na.rm = TRUE),
    avg_perc_income = mean(perc_income, na.rm = TRUE),
    total_months = n(),
    .by = c(year, cbsa_code, cbsa_name)
  )

analysis_year <- county_annual |>
  filter(total_months == 12) |>
  pull(year) |>
  max()


# 5. STATE-LEVEL WEIGHTED ANALYSIS (using County Data)
#-----------------------------------------------------------------------------
# Get county population data from the Census Bureau using tigris
# This will download data for the specified year.
# Note: This requires a Census API key to be set up.
cat("Fetching county population data...\n")
county_populations <- get_estimates(
  geography = "county",
  product = "population",
  time_series = TRUE,
  geometry = FALSE,
  vintage = 2025,
  year = 2025
) |>
  pivot_wider(
    names_from = variable,
    values_from = value
  )

# Get the CBSA population data
cbsa_populations <- get_estimates(
  geography = "cbsa",
  product = "population",
  time_series = TRUE,
  geometry = TRUE,
  vintage = 2024,
  year = 2024
)

# Get State population data
state_populations <- get_estimates(
  geography = "state",
  product = "population",
  time_series = TRUE,
  geometry = TRUE,
  vintage = 2025,
  year = 2025
)

# Join population data with our annual county affordability data
county_annual_with_pop <- county_annual %>%
  inner_join(
    county_populations |>
      filter(year == max(year)) |>
      select("fips" = "GEOID", pop = POPESTIMATE)
  ) %>%
  # Extract state FIPS code from the county FIPS code
  mutate(state_fips = substr(fips, 1, 2))

write_csv(
  county_annual_with_pop,
  paste0("county_annual_with_population_", analysis_year, ".csv")
)

# Calculate weighted state averages
state_weighted_avg <- county_annual_with_pop %>%
  summarise(
    # Weighted average = sum(metric * population) / sum(population)
    weighted_affordability = sum(avg_affordability * pop, na.rm = TRUE) /
      sum(pop, na.rm = TRUE),
    weighted_perc_income = sum(avg_perc_income * pop, na.rm = TRUE) /
      sum(pop, na.rm = TRUE),
    total_pop = sum(pop, na.rm = TRUE),
    .by = c(year, state_fips)
  )

cat("State-level weighted averages calculated.\n")


# 6. GENERATE RANKINGS
#-----------------------------------------------------------------------------
# Create rankings. Lower affordability metric = more affordable.
# Lower percent of income = more affordable.

# County Rankings
county_rankings <- county_annual %>%
  mutate(
    affordability_rank = rank(avg_affordability, ties.method = "min"),
    perc_income_rank = rank(desc(avg_perc_income), ties.method = "max"),
    .by = year
  ) %>%
  arrange(year, affordability_rank)

# State Rankings (based on weighted averages)
state_rankings <- state_weighted_avg %>%
  mutate(
    affordability_rank = rank(weighted_affordability, ties.method = "min"),
    perc_income_rank = rank(desc(weighted_perc_income), ties.method = "max"),
    .by = year
  ) %>%
  arrange(year, affordability_rank)

# CBSA Rankings
cbsa_rankings <- cbsa_annual %>%
  mutate(
    affordability_rank = rank(avg_affordability, ties.method = "min"),
    perc_income_rank = rank(desc(avg_perc_income), ties.method = "min"),
    .by = year
  ) %>%
  arrange(year, affordability_rank)

# Save rankings to CSV files
write_csv(
  county_rankings,
  paste0("county_affordability_rankings.csv")
)
write_csv(
  state_rankings,
  paste0("state_weighted_affordability_rankings.csv")
)
write_csv(
  cbsa_rankings,
  paste0("cbsa_affordability_rankings.csv")
)

cat("Rankings have been generated and saved to CSV files.\n")


# 7. MAP GENERATION
#-----------------------------------------------------------------------------
# Download geographic boundaries using tigris
# We will focus on the continental US for clearer visualization

cat("Downloading geographic boundaries for mapping...\n")
states_geo <- states(cb = TRUE, resolution = "5m") %>%
  filter(!STUSPS %in% c("AK", "HI", "PR", "VI", "GU", "AS", "MP"))

counties_geo <- counties(cb = TRUE, resolution = "5m") %>%
  filter(STATEFP %in% states_geo$STATEFP)

cbsa_geo <- core_based_statistical_areas(cb = TRUE, resolution = "5m") %>%
  filter(substr(GEOID, 1, 2) %in% states_geo$STATEFP) # Filter CBSAs roughly in continental US

# --- Generic Mapping Function ---
create_map <- function(
  geo_data,
  plot_data,
  join_by,
  metric_col,
  rank_col,
  title,
  legend_title,
  map_year = analysis_year,
  include_labels = FALSE
) {
  plot_data <- plot_data %>%
    filter(year == map_year)

  map_data <- geo_data %>%
    left_join(plot_data, by = join_by)

  output_map <- ggplot(data = map_data) +
    geom_sf(aes(fill = .data[[metric_col]]), color = NA) +
    geom_sf(data = states_geo, fill = NA, color = "white", size = 0.2) + # Add state borders
    scale_fill_viridis_c(
      option = "plasma",
      na.value = "grey80",
      labels = scales::comma
    ) +
    labs(
      title = title,
      subtitle = paste("Data for", map_year),
      fill = legend_title
    ) +
    theme_void() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      legend.position = "bottom",
      legend.ticks = element_blank(),
      legend.key.width = unit(1.5, "cm")
    )

  if (include_labels) {
    output_map <- output_map +
      # add labels on each state with the name and its ranking
      geom_sf_text(
        data = geo_data %>%
          left_join(plot_data, by = join_by),
        aes(label = paste0(NAME, "\nRank: ", .data[[rank_col]])),
        size = 3,
        color = "black"
      )
  } else {
    output_map <- output_map
  }
  return(output_map)
}

# --- Generate and Save County Maps ---
cat("Generating County maps...\n")
county_map_affordability <- create_map(
  geo_data = counties_geo,
  plot_data = county_rankings,
  join_by = c("GEOID" = "fips"),
  metric_col = "avg_affordability",
  rank_col = "affordability_rank",
  title = "County Housing Affordability Metric",
  legend_title = "Affordability Metric\n(Lower is Better)",
  include_labels = FALSE
)
ggsave(
  paste0("county_map_affordability_", analysis_year, ".png"),
  county_map_affordability,
  width = 12,
  height = 8
)

county_map_income <- create_map(
  geo_data = counties_geo,
  plot_data = county_rankings,
  join_by = c("GEOID" = "fips"),
  metric_col = "avg_perc_income",
  rank_col = "perc_income_rank",
  title = "County Housing Cost as % of Median Income",
  legend_title = "% of Median Income"
)
ggsave(
  paste0("county_map_perc_income_", analysis_year, ".png"),
  county_map_income,
  width = 12,
  height = 8
)


# --- Generate and Save State Maps ---
cat("Generating State maps...\n")
state_map_affordability <- create_map(
  geo_data = states_geo,
  plot_data = state_rankings,
  join_by = c("STATEFP" = "state_fips"),
  metric_col = "weighted_affordability",
  rank_col = "affordability_rank",
  title = "State Weighted Housing Affordability Metric",
  legend_title = "Weighted Affordability\n(Lower is Better)",
  include_labels = TRUE
)
ggsave(
  paste0("state_map_affordability_", analysis_year, ".png"),
  state_map_affordability,
  width = 12,
  height = 8
)

state_map_income <- create_map(
  geo_data = states_geo,
  plot_data = state_rankings,
  join_by = c("STATEFP" = "state_fips"),
  metric_col = "weighted_perc_income",
  rank_col = "perc_income_rank",
  title = "State Weighted Housing Cost as % of Median Income",
  legend_title = "Weighted % of Income",
  include_labels = TRUE
)
ggsave(
  paste0("state_map_perc_income_", analysis_year, ".png"),
  state_map_income,
  width = 12,
  height = 8
)


# --- Generate and Save CBSA Maps ---
cat("Generating CBSA maps...\n")
cbsa_map_affordability <- create_map(
  geo_data = cbsa_geo,
  plot_data = cbsa_annual,
  join_by = c("GEOID" = "cbsa_code"),
  metric_col = "avg_affordability",
  title = "CBSA Housing Affordability Metric",
  legend_title = "Affordability Metric\n(Lower is Better)"
)
ggsave(
  paste0("cbsa_map_affordability_", analysis_year, ".png"),
  cbsa_map_affordability,
  width = 12,
  height = 8
)

cbsa_map_income <- create_map(
  geo_data = cbsa_geo,
  plot_data = cbsa_annual,
  join_by = c("GEOID" = "cbsa_code"),
  metric_col = "avg_perc_income",
  title = "CBSA Housing Cost as % of Median Income",
  legend_title = "% of Median Income"
)
ggsave(
  paste0("cbsa_map_perc_income_", analysis_year, ".png"),
  cbsa_map_income,
  width = 12,
  height = 8
)

cat(
  "Script finished. All maps and rankings have been saved to your working directory.\n"
)

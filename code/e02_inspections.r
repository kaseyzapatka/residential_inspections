# ==========================================================================
# e02_inspections.r

# Summary: Exploratory analysis of inspections
# ==========================================================================


# ==========================================================================
# PACKAGES & OPTIONS
# ==========================================================================

#
# Load libraries
# --------------------------------------------------------------------------
# Loading required packages and setting defaults
librarian::shelf(
  qs,
  tidyverse,
  tidycensus,
  sf,
  skimr,
  here,
  janitor,
  lubridate,
  gt
)

#
# set environment options
# --------------------------------------------------------------------------

# clear all
remove(list = ls())

# source project utilities
source(here("code/_f01_utils.r"))

#
# file paths for data and functions
# --------------------------------------------------------------------------
# check working directory
here()


# ==========================================================================
# LOAD DATA
# ==========================================================================


#
# fire inspections -  416,644 rows
# --------------------------------------------------------------------------
inspections <- st_read(
  here("data/temp/inspections.gpkg")) |> 
  glimpse()
  clean_names() |> 
  mutate(neighborhood_district = neighborho) |> 
  mutate(incident_date = date_inspe) |> 
  mutate(station_area = station) |> 
  glimpse()

# skim
inspections |> skim()
inspections |> glimpse()

# ==========================================================================
# CLEANING
# ==========================================================================
# ONLY FOCUSED ON RESIDENTIAL FIRES

# !!! NEED TO INCORPORATE THESE IN LATER !!!

#
# fires by property
# --------------------------------------------------------------------------
inspections |> 

  
  ....


  count(property_use) |> 
  arrange(desc(n)) |> 
  #filter(property_use == "100 - Assembly, other") |> 
  print(n = 100)
  glimpse()


# ==========================================================================
# EXPLORATORY ANALYSIS
# ==========================================================================



#
# fires by neighborhood
# --------------------------------------------------------------------------

# fires by year and station area
# ---------
inspections %>%
  mutate(year  = year(incident_date)) |> 
  count(neighborhood_district, year) |> 
  #count(supervisor_district, year) |> 
  #drop_na(supervisor_district) |> 
  drop_na(neighborhood_district) |> 
  filter(year != 2025) |> 
# Plot with multiple lines (one per station area)
ggplot(aes(x = year, y = n)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Fires by Incident Date and Station Area",
    x = "Incident Date",
    y = "Number of Fires",
    color = "Station Area"
  ) +
  #facet_grid(rows = vars(supervisor_district)) +
  facet_wrap(~ neighborhood_district, ncol = 10) + 
  theme_minimal()


# neighborhoods with above average fires 
# ---------
# Count fires by neighborhood and year
inspections_summary <- inspections %>%
  mutate(year = year(incident_date)) %>%
  drop_na(neighborhood_district) %>%
  filter(year != 2025) %>%
  count(neighborhood_district, year)

# Calculate overall average per year
average_inspections <- inspections_summary %>%
  group_by(year) %>%
  summarise(n = mean(n, na.rm = TRUE)) %>%
  mutate(neighborhood_district = "Average")

# Filter neighborhoods with total fires above overall average
total_per_neighborhood <- inspections_summary %>%
  group_by(neighborhood_district) %>%
  summarise(total_inspections = sum(n)) %>%
  filter(total_inspections > mean(total_inspections))  # above average

inspections_summary_filtered <- inspections_summary %>%
  filter(neighborhood_district %in% total_per_neighborhood$neighborhood_district)

# Combine average with filtered data
inspections_plot_data <- bind_rows(inspections_summary_filtered, average_inspections)

# Plot
neighborhood_by_year <- 
  inspections_plot_data |> 
  ggplot(aes(x = year, y = n, group = neighborhood_district)) +
  geom_line(data = inspections_summary_filtered, color = "black", linewidth = 1) +
  geom_line(data = average_inspections, color = "red", linewidth = 1) +
  labs(
    title = "Inspections by Incident Date and High-Fire Neighborhoods",
    x = "Incident Date",
    y = "Number of inspections"
  ) +
  facet_wrap(~ neighborhood_district, ncol = 5) + 
  theme_minimal() +
  theme(legend.position = "none")

neighborhood_by_year

# save
#ggsave(here("output/figures/neighborhoods_by_year.png"), plot = neighborhood_by_year, width = 8, height = 6, dpi = 300)


#
# fires by station area
# --------------------------------------------------------------------------

# neighborhoods with above average fires 
# ---------
# remove non-fire stations based on this: https://sf-fire.org/fire-station-locations
remove_stations <- c("H1", "OT", "53", "99", "A1","A2","A3","A4", "47", "94")


inspections |> glimpse()

stations_by_year <- 
  inspections |> glimpse()
  fires %>% 
      filter(str_detect(property_use, 
                    regex(
                      "^(962|400|439|459)( -)?\\s*(Residential|Boarding/rooming|Residential board and care|Residential, other)", 
                      ignore_case = TRUE
                    ))) |> 
  # process
  filter(!station_area %in% remove_stations ) |> 
  drop_na(station_area) |> 
  mutate(station_area = as.numeric(station_area)) |> 
  mutate(year = year(incident_date)) %>%
  count(year, station_area) |> 
  arrange(station_area) |> 
  # plot
  ggplot(aes(x = year, y = n)) +
    geom_line(color = "firebrick", linewidth = 1) +
    labs(
      title = "Fires by year",
      x = "year",
      y = "Number of Fires"
    ) +
    facet_wrap(~ station_area, ncol = 10) + 
    theme_minimal()

stations_by_year

# save
ggsave(here("output/figures/stations_by_year.png"), plot = stations_by_year, width = 8, height = 6, dpi = 300)






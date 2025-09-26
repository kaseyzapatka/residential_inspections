# ==========================================================================
# o01_sffd.r

# Summary: Output for fire risk analysis 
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
  lubridate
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

# parcels
parcels <- st_read(here("data/temp/parcels.gpkg")) 

# tax 
tax <- qread(here("data/temp/tax.qs"))

# collapse tax dataset and take last year 
  tax_clean <- 
    tax |> 
    # take most recent tax year parcel
    group_by(bl) %>%
      # take most recent tax year file 
      filter(tax_year == max(tax_year, na.rm = TRUE)) %>%
    ungroup() |> 
    glimpse()

# fire data
fires <- st_read(here("data/temp/fires.gpkg"))
violations <- st_read(here("data/temp/violations.gpkg"))
inspections <- st_read(here("data/temp/inspections.gpkg"))


# risk scores
fire_risk <- qread(here("data/processed/fire_risk_scores.qs")) |> st_as_sf()

# ==========================================================================
# JOINS
# ==========================================================================

#
# join tax to parcel data
# --------------------------------------------------------------------------
parcels_with_tax <-
  parcels |> 
  left_join(tax_clean, by = "bl") |>
  glimpse()


  # summary
  parcels_with_tax |> summary()

# save - if not already saved
 st_write(parcels_with_tax, here("data/processed/parcels_with_tax.gpkg"))



# ==========================================================================
# SPATIAL JOINS
# ==========================================================================

parcels_with_tax |> dim()

41462/43

#
# inspections
# --------------------------------------------------------------------------

# set to local SF crs
# --------
inspections <- st_transform(inspections, sf_crs) 
violations <- st_transform(violations, sf_crs) 
parcels_with_tax <- st_transform(parcels_with_tax, sf_crs) 


# spatial join
inspections_with_parcel <- st_join(
  inspections,   # points (kept)
  parcels_with_tax,          # polygons (attributes joined)
  join = st_within, # only points inside a parcel get a match
  left = TRUE       # keep all fire points, even if no match
) |> 
  #filter(zoning == "R2") |> # use this filter to keep all possible types of R2 zoning 
  filter(str_detect(parcel_zoning, regex("rh-2", ignore_case = TRUE))) |> # use this filter to keep all possible types of R2 zoning 
  glimpse()


#
# violations
# --------------------------------------------------------------------------

# spatial join
violations_with_parcel <- st_join(
  violations,   # points (kept)
  parcels_with_tax,          # polygons (attributes joined)
  join = st_within, # only points inside a parcel get a match
  left = TRUE       # keep all fire points, even if no match
) |> 
  #filter(zoning == "R2") |> # use this filter to keep all possible types of R2 zoning 
  #filter(str_detect(parcel_zoning, regex("rh-2", ignore_case = TRUE))) |> # use this filter to keep all possible types of R2 zoning 
  glimpse()

station_locations <- 
  violations_with_parcel |> 
  distinct(violation_station) |> 
  glimpse()

parcels_with_tax |> glimpse()
violations_with_parcel |> glimpse()

# ==========================================================================
# ANALYSIS
# ==========================================================================

# --------------------------------------------
# Fire Risk Map showing only High-High clusters
# --------------------------------------------

library(sf)
library(dplyr)
library(ggplot2)
library(spdep)

# --- 1. Ensure risk is sf with geometry ---
# risk should have columns: fire_risk, geometry

# --- 2. Compute spatial weights ---
nb <- poly2nb(risk, queen = TRUE)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

# --- 3. Local Moran's I (LISA) ---
local_moran <- localmoran(risk$fire_risk, lw, zero.policy = TRUE)

# Determine column names for p-value (safe)
p_col <- tail(colnames(local_moran), 1)

risk <- risk %>%
  mutate(
    lisa_i = local_moran[, "Ii"],
    lisa_p = local_moran[, p_col],
    cluster = case_when(
      lisa_i > 0 & lisa_p < 0.05 ~ "High-High",
      TRUE ~ "Other"
    )
  )

# --- 4. Plot map using cluster as fill ---
ggplot(risk) +
  geom_sf(aes(fill = cluster), color = NA) +   # transparent borders
  scale_fill_manual(values = c("High-High" = "darkred", "Other" = "lightgrey")) +
  theme_minimal() +
  labs(
    title = "Fire Risk Hot Spots (High-High Clusters)",
    subtitle = "Only significant high-risk clusters are highlighted",
    fill = "Cluster"
  ) +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    legend.position = "right"
  )


#
# inspections
# --------------------------------------------------------------------------
inspections |> glimpse()

inspections_with_parcel |> 
  st_drop_geometry() |>
  distinct(bl) |> 
  glimpse()
  mutate(year = year(inspection_date)) |> 
  #distinct(bl) |> 
  group_by(year) |> 
  group_by(inspection_supervisor, year) |> 
    count() |> 
  glimpse()

inspections_with_parcel |> glimpse()
  st_drop_geometry() |> 
  mutate(year = year(inspection_date)) |> 
  group_by(inspection_supervisor, year) |> 
  count(name = "inspection_count") |> 
  ungroup() |> 
  ggplot(aes(x = year, y = inspection_count, color = inspection_supervisor)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  labs(
    title = "Number of Inspections by Year and Inspector Supervisor",
    x = "Year",
    y = "Inspection Count",
    color = "Inspector Supervisor"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

#
# violations
# --------------------------------------------------------------------------



# line charts
violations_with_parcel |> 
  # process
  st_drop_geometry() |> 
  mutate(year = year(violation_date)) |> 
  filter(!violation_station %in% c("00", "60","AP")) |> 
  drop_na(violation_station) |> 
  group_by(violation_station, year) |> 
  count(name = "violation_count") |> 
  ungroup() |> 
  # plot
  ggplot(aes(x = year, y = violation_count)) +
  geom_line(linewidth = 1, color = "steelblue") +
  geom_point(size = 1, color = "steelblue") +
  facet_wrap(~ violation_station, scales = "free_y", ncol = 5) +  # specify columns for a cleaner grid
  labs(
    title = "Violations by Station Over Time",
    x = "Year",
    y = "Violation Count"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# save
ggsave(here("output/figures/line_chart_stations.png"), width = 10, height = 8, dpi = 300)


# heat map
violations_with_parcel |> 
  st_drop_geometry() |> 
  mutate(year = year(violation_date)) |> 
  group_by(violation_station, year) |> 
  count(name = "violation_count") |> 
  ungroup() |> 
  ggplot(aes(x = year, y = violation_station, fill = violation_count)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "red") +
  labs(
    title = "Heatmap of Violations by Station and Year",
    x = "Year",
    y = "Station",
    fill = "Violation Count"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

#
# fire station map
# --------------------------------------------------------------------------

inspections2024 <- 
  inspections_with_parcel |> 
  mutate(year = year(inspection_date)) |> 
  filter(year == 2024) |> 
  glimpse()

# San Francisco Fire Stations
stations <- tibble(
  station = c(1,2,3,4,5,6,7,8,9,10,
              11,12,13,14,15,16,17,18,19,20,
              21,22,23,24,25,26,28,29,31,32,
              33,34,35,36,37,38,39,40,41,42,
              43,44,48,49,51),
  lat = c(
    37.782363,37.798484,37.785066,37.771195,37.783367,37.761496,
    37.767301,37.781160,37.739874,37.781010,37.752808,37.770248,
    37.797630,37.778842,37.727125,37.799568,37.734585,37.752639,
    37.737226,37.725947,37.775493,37.765792,37.773582,37.758270,
    37.749843,37.712054,37.796295,37.775683,37.776223,37.732038,
    37.722053,37.771912,37.792170,37.790172,37.751555,37.779028,
    37.731445,37.759916,37.796292,37.740622,37.734297,37.719655,
    37.824546,37.728447,37.798056
  ),
  lon = c(
    -122.401024,-122.409915,-122.420486,-122.389376,-122.431280,-122.433046,
    -122.406996,-122.399440,-122.392934,-122.450325,-122.428599,-122.453508,
    -122.402275,-122.483588,-122.463334,-122.438977,-122.400203,-122.493973,
    -122.409174,-122.437037,-122.435962,-122.469931,-122.494466,-122.442917,
    -122.389498,-122.447042,-122.408190,-122.410653,-122.472084,-122.413355,
    -122.426938,-122.495891,-122.391270,-122.419807,-122.407332,-122.431854,
    -122.445964,-122.470443,-122.419959,-122.407816,-122.414857,-122.406451,
    -122.368281,-122.386058,-122.465856
  )
)

# Convert to sf object
stations_sf <- st_as_sf(stations, coords = c("lon","lat"), crs = 4326)


# Cleaned up, prettier map
ggplot() +
  # Parcels (darker grey, subtle)
  geom_sf(data = parcels_with_tax, fill = "grey20", color = NA, alpha = 0.4) +
  # Inspections layer (blue, semi-transparent)
  geom_sf(data = inspections2024, color = "dodgerblue", alpha = 0.5, size = 0.5) +
  # Fire stations (red points)
  geom_sf(data = stations_sf, color = "#C22B08", size = 3) +
  # Station labels (white text)
  geom_sf_text(data = stations_sf, aes(label = station), nudge_y = 0.001, size = 2, color = "white") +
  
  labs(title = "San Francisco Fire Stations and 2024 Inspections",
       subtitle = "Blue = Inspections | Red = Fire Stations") +
  
  theme_void() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12)
  )

# save
ggsave(here("output/maps/sf_fire_stations_map.png"), width = 10, height = 8, dpi = 300)


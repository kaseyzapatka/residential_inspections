# ==========================================================================
# d02_build_fire.r

# Summary: Join fire data for analyses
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
parcels_all <- st_read(here("data/temp/parcels_all.gpkg"))
parcels <- st_read(here("data/temp/parcels.gpkg")) 

# fire datsets
fires <- st_read(here("data/temp/fires.gpkg"))
violations <- st_read(here("data/temp/violations.gpkg"))
inspections <- st_read(here("data/temp/inspections.gpkg"))

# tax datasets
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

# save
st_write(parcels_with_tax, here("data/processed/parcels_with_tax.gpkg"), delete_dsn = TRUE)


# ==========================================================================
# SPATIAL JOINS
# ==========================================================================

#
# join parcels to fire data
# --------------------------------------------------------------------------

# set to local SF crs
# --------
fires <- st_transform(fires, sf_crs) 
parcels <- st_transform(parcels, sf_crs) 
parcels_with_tax <- st_transform(parcels_with_tax, sf_crs) 


# spatial join
# --------
fires_with_parcel <- st_join(
  fires,             # fires
  parcels_with_tax, # parcels
  join = st_within, # join points inside parcels
  left = TRUE       # keep all fire points, even if no match
) |> 
  filter(str_detect(parcel_zoning, regex("rh-2", ignore_case = TRUE))) |> # use this filter to keep all possible types of R2 zoning 
  glimpse()

# create panel
# --------
fire_panel <-
  fires_with_parcel |>  
  st_drop_geometry() |> 
  mutate(fire_year = year(fire_date)) |> 
  group_by(bl, fire_year) |> 
  summarize(
    fire_score = sum(fire_score, na.rm = TRUE),
    fire_factor_score = sum(fire_factor_score, na.rm = TRUE),
    fire_cause_score = sum(fire_cause_score, na.rm = TRUE),
    fire_count = n(),  # count 
    .groups = "drop"
  ) |> 
  ungroup() |> 
  # scale everything ending in "_score"
  mutate(across(ends_with("_score"), ~ scales::rescale(.x, to = c(0, 1)),
                .names = "{.col}_scaled")) |> 
  glimpse()

# create count
# --------
fire_count <-
  fire_panel |>  
  st_drop_geometry() |> 
    mutate(fire_years = 2025-fire_year) |> 
    group_by(bl) |> 
    summarise(
      fire_score = sum(fire_score, na.rm = TRUE),
      fire_factor_score = sum(fire_factor_score, na.rm = TRUE),
      fire_cause_score = sum(fire_cause_score, na.rm = TRUE),
      fire_count = sum(fire_count, na.rm = TRUE),
      fire_score_scaled = mean(fire_score_scaled, na.rm = TRUE),
      fire_factor_score_scaled = mean(fire_factor_score_scaled, na.rm = TRUE),
      fire_cause_score_scaled = mean(fire_cause_score_scaled, na.rm = TRUE),
      fire_years = min(fire_years),
      .groups = "drop"
    ) |> 
  glimpse()


# save
# --------
qsave(fire_panel, here("data/processed/fire_panel.qs"))
qsave(fire_count, here("data/processed/fire_count.qs"))


#
# join violations to parcels
# --------------------------------------------------------------------------

# set to local SF crs
violations <- st_transform(violations, sf_crs) 


# spatial join
violations_with_parcel <- st_join(
  violations,   # points (kept)
  parcels_with_tax,          # polygons (attributes joined)
  join = st_within, # only points inside a parcel get a match
  left = TRUE       # keep all fire points, even if no match
) |> 
  #filter(zoning == "R2") |> # use this filter to keep all possible types of R2 zoning 
  filter(str_detect(parcel_zoning, regex("rh-2", ignore_case = TRUE))) |> # use this filter to keep all possible types of R2 zoning 
  glimpse()

# view 
ggplot() +
  geom_sf(data = parcels_all, color = "grey", alpha = 0.6) +
  geom_sf(data = violations_with_parcel, color = "red", size = 0.1, alpha = 0.1) +
  scale_fill_viridis_c(option = "magma", na.value = "grey90") +
  theme_void()

# create panel
violations_panel <-
  violations_with_parcel |>  
    mutate(violation_year = year(violation_date)) |> 
    group_by(bl, violation_year) |> 
    summarize(
      violation_score = sum(violation_score, na.rm = TRUE),
      violation_status_score = sum(violation_status_score, na.rm = TRUE),
      violation_count = n(),  # count 
      violation_open_count = sum(violation_status == "open", na.rm = TRUE),  # counts only
      .groups = "drop"
    ) |> 
    ungroup() |>
    
  # scale everything ending in "_score"
  mutate(across(ends_with("_score"), ~ scales::rescale(.x, to = c(0, 1)),
                .names = "{.col}_scaled")) |> 
  glimpse()

# create count
violations_count <- 
  violations_panel %>%
  st_drop_geometry() |> 
  #filter(violation_year > 2014) |>  #violations in the last 10 years
  mutate(violation_years = 2025-violation_year) |> 
  group_by(bl) %>%
  summarise(
    violation_score = sum(violation_score, na.rm = TRUE),
    violation_status_score = sum(violation_status_score, na.rm = TRUE),
    violation_count = sum(violation_count, na.rm = TRUE),
    violation_score_scaled = mean(violation_score_scaled, na.rm = TRUE),
    violation_status_score_scaled = mean(violation_status_score_scaled, na.rm = TRUE),
    violation_years = min(violation_years),
    violation_open_count = sum(violation_open_count),
    .groups = "drop"
  ) |> 
  glimpse()

# save
qsave(violations_panel, here("data/processed/violations_panel.qs"))
qsave(violations_count, here("data/processed/violations_count.qs"))

#
# join inspections to parcels
# --------------------------------------------------------------------------

# set to local SF crs
inspections <- st_transform(inspections, sf_crs) 

# spatial join
inspections_with_parcel <- st_join(
  inspections,      # points (kept)
  parcels_with_tax, # polygons (attributes joined)
  join = st_within, # only points inside a parcel get a match
  left = TRUE       # keep all fire points, even if no match
) |> 
  #filter(zoning == "R2") |> # use this filter to keep all possible types of R2 zoning 
  filter(str_detect(parcel_zoning, regex("rh-2", ignore_case = TRUE))) |> # use this filter to keep all possible types of R2 zoning 
  glimpse()


# create panel
inspections_panel <-
  inspections_with_parcel |> 
  st_drop_geometry() |> 
    mutate(inspection_year = year(inspection_date)) |> 
    group_by(bl, inspection_year) |> 
    summarize(
      inspection_score = sum(inspection_score, na.rm = TRUE),
      inspection_days_open = sum(inspection_days_open, na.rm = TRUE),
      inspection_followup_count = sum(inspection_category == "Follow-Up/Reinspection", na.rm = TRUE),  # counts only 
      inspection_count = n(),  # count
      .groups = "drop"
    ) |> 
    ungroup() |>
  # scale everything ending in "_score"
  mutate(across(ends_with("_score"), ~ scales::rescale(.x, to = c(0, 1)),
                .names = "{.col}_scaled")) |> 
  glimpse()

inspections_count <- 
  inspections_panel %>%
  mutate(inspection_years = 2025-inspection_year) |> 
  group_by(bl) %>%
  summarise(
    inspection_score = sum(inspection_score, na.rm = TRUE),
    inspection_count = sum(inspection_count, na.rm = TRUE),
    inspection_followup_count = sum(inspection_followup_count == "Follow-Up/Reinspection", na.rm = TRUE),  # counts only 
    inspection_days_open = sum(inspection_days_open, na.rm = TRUE),
    inspection_score_scaled = mean(inspection_score_scaled, na.rm = TRUE),
    inspection_years = min(inspection_years),
    .groups = "drop"
  ) |> 
  glimpse()

# save 
qsave(inspections_panel, here("data/processed/inspections_panel.qs"))
qsave(inspections_count, here("data/processed/inspections_count.qs"))



# ==========================================================================
# JOIN ALL FIRE DATA TO PARCELS
# ==========================================================================

#
# build fire data
# --------------------------------------------------------------------------
# join all counts back into parcels
parcels_fire <- 
  # start with parcels data
  parcels_with_tax  |> 
  # join fire data 
  left_join(fire_count, by = "bl", relationship == "one-to-one") |> 
    mutate(across(starts_with("fire_"), ~ replace_na(.x, 0))) |> 
  # join violations data
  left_join(violations_count, by = "bl", relationship == "one-to-one") |> 
    mutate(across(starts_with("violation_"), ~ replace_na(.x, 0))) |> 
    mutate(
    violation_rate = case_when(
      violation_count > 0 & tax_units > 0 ~ violation_count / tax_units,
      TRUE ~ 0)) |> 
  # join inspection data
  left_join(inspections_count, by = "bl", relationship == "one-to-one") |> 
  mutate(across(starts_with("inspection_"), ~ replace_na(.x, 0))) |>  # some inspection days were closed that same day
  st_as_sf() |> 
  glimpse()

# save
st_write(parcels_fire, here("data/processed/parcels_fire.gpkg"), delete_dsn = TRUE)

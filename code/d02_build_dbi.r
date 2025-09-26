# ==========================================================================
# d03_build_dbi.r

# Summary: Join dbi data for analyses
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

# dbi building datasets
dbi_inspect <- qread(here("data/temp/dbi_inspect_count.qs"))
dbi_violations <- qread(here("data/temp/dbi_violations_count.qs"))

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


# join parcels to inspect data
# --------------------------------------------------------------------------

# join
# --------
parcels_dbi <- 
  # start with parcels data
  parcels_with_tax  |> 
  
  # join inspection data 
  left_join(dbi_inspect, by = "bl", relationship == "one-to-one") |> 
    mutate(across(starts_with("dbi_inspect_"), ~ replace_na(.x, 0))) |> 
  # join violation data
  left_join(dbi_violations, by = "bl", relationship == "one-to-one") |> 
    mutate(across(starts_with("dbi_violations_"), ~ replace_na(.x, 0))) |> 
  st_as_sf() |> 
  glimpse()
  
# save
st_write(parcels_dbi, here("data/processed/parcels_dbi.gpkg"), delete_dsn = TRUE)

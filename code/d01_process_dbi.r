# ==========================================================================
# d01_process_dbi.r

# Summary: Processes dbi data 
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
# PARCEL AND TAX DATA
# ==========================================================================
# created in fire script 

# ==========================================================================
# BUILDING DATA
# ==========================================================================
# Building data on inspections and violations will paint a picture of
# high risk buildings that are governed by the HIS services department.


#
# department of building complaints -  318,948 rows
# --------------------------------------------------------------------------
# data dictionary: https://data.sfgov.org/Housing-and-Buildings/Department-of-Building-Inspection-Complaints-All-D/gm2e-bten/about_data
dbi_inspect <- st_read(
  here("data/raw/Department of Building Inspection Complaints (All Divisions)/geo_export_e76bed6d-366f-4370-85fa-2e7e0d10047c.shp")) |> 
  clean_names() |> 
  st_drop_geometry() |> 
  glimpse()


# create panel (since already have bl)
# ---------
dbi_inspect_panel <-
  dbi_inspect |> 
  select(bl = parcel_num, 
    dbi_complaint_number = complaint, 
    dbi_inspect_date_filed = date_date, 
    dbi_inspect_date_closed = date_close, 
    dbi_inspect_date_nov1 = date_dat_2, 
    dbi_inspect_date_nov2 = date_dat_3, 
    dbi_inspect_date_nov3 = date_dat_4, 
    dbi_inspect_date_city_attorney = date_dat_5, 
    dbi_inspect_date_hearing = date_dat_6, 
    dbi_inspect_nov_type = nov_type, 
    dbi_inspect_complaint_description = complain_2, 
    dbi_inspect_status = status, 
    dbi_inspect_receiving_division = receiving,
    dbi_inspect_assigned_division = assigned_d,
    dbi_inspect_supervisor = supervisor
  ) |> 
  # create new variables 
  mutate(dbi_inspect_day_open = as.numeric(dbi_inspect_date_closed-dbi_inspect_date_filed), 
         dbi_inspect_day_open = replace_na(dbi_inspect_day_open, 0)) |>
  mutate(dbi_inspect_nov_letter_count = rowSums(!is.na(across(c(dbi_inspect_date_nov1, dbi_inspect_date_nov2, dbi_inspect_date_nov3))))) |> 
  mutate(dbi_inspect_reffered_to_attorney = case_when(!is.na(dbi_inspect_date_city_attorney) ~ 1, TRUE ~ 0)) |> 
  mutate(dbi_inspect_had_hearing = case_when(!is.na(dbi_inspect_date_hearing) ~ 1, TRUE ~ 0)) |> 
  mutate(dbi_inspect_nov_score = case_when(
    dbi_inspect_nov_type == "Complaint" ~ 3,
    dbi_inspect_nov_type %in% c("Ca task force", "Hotel room-room insp") ~ 2,
    dbi_inspect_nov_type %in% c("Routine", "Annual routine") ~ 1,
    TRUE ~ 0  # Other or NA
  )) |> 

  glimpse()


# create counts
# ---------
dbi_inspect_count <- 
  dbi_inspect_panel |>  
  mutate(dbi_inspect_year = year(dbi_inspect_date_filed)) |> 
  mutate(dbi_inspect_years = 2025-dbi_inspect_year) |> 
  mutate(dbi_inspect_active = case_when(dbi_inspect_status == "Active" ~ 1, TRUE ~ 0)) |> 
  group_by(bl) |>

  # collapse
  summarise(
     dbi_inspect_nov_score = sum(dbi_inspect_nov_score, na.rm = TRUE),
     dbi_inspect_nov_letter_count = sum(dbi_inspect_nov_letter_count, na.rm = TRUE),
     dbi_inspect_had_hearing = sum(dbi_inspect_had_hearing, na.rm = TRUE),
     dbi_inspect_reffered_to_attorney = sum(dbi_inspect_reffered_to_attorney, na.rm = TRUE),
     dbi_inspect_day_open = sum(dbi_inspect_day_open, na.rm = TRUE),
     dbi_inspect_count = n(),  # count
     dbi_inspect_years = min(dbi_inspect_years),
     dbi_inspect_active = sum(dbi_inspect_active),
     dbi_inspect_supervisor = first(dbi_inspect_supervisor),
     
  ) |> 
  ungroup() |> 
  glimpse()

# save
# ---------
qsave(dbi_inspect_panel, here("data/temp/dbi_inspect_panel.qs"))
qsave(dbi_inspect_count, here("data/temp/dbi_inspect_count.qs"))

#
# department of building violations -  502,869 rows
# --------------------------------------------------------------------------
# data dictionary: https://data.sfgov.org/Housing-and-Buildings/Notices-of-Violation-issued-by-the-Department-of-B/nbtm-fbw5/about_data
dbi_violations <- st_read(
  here("data/raw/Notices_of_Violation_issued_by_the_Department_of_Building_Inspection_20250923.geojson")) |> 
  clean_names() |> 
  st_drop_geometry() |> 
  glimpse()

# create panel (since already have bl)
# ---------
dbi_violations_panel <-
  dbi_violations |>  
  select(
    dbi_violations_number = complaint_number, 
    dbi_violations_item_seq = item_sequence_number, 
    dbi_violations_primary_key = primary_key, 
    dbi_violations_block = block, 
    dbi_violations_lot = lot, 
    dbi_violations_date_filed = date_filed, 
    dbi_violations_violations_status = status,
    dbi_violations_nov_desc = nov_category_description, 
    dbi_violations_nov_item = item, 
    dbi_violations_nov_item_desc = nov_item_description, 
    dbi_violations_expired_permit = expired_permit, 
    dbi_violations_cancelled_permit = cancelled_permit, 
    dbi_violations_unsafe_building = unsafe_building, 
    dbi_violations_code_violation_desc = code_violation_desc, 
    dbi_violations_receiving_division = receiving_division,
    dbi_violations_assigned_division = assigned_division,
    dbi_violations_neighborhood = neighborhoods_analysis_boundaries,
  ) |> 
  mutate(bl = str_c(dbi_violations_block, dbi_violations_lot)) |> 
  relocate(bl) |> 

  # create categorical rankings
  # ---------
  mutate(dbi_violations_score = case_when(
    dbi_violations_nov_desc == "fire section" ~ 5,
    dbi_violations_nov_desc == "smoke detection section" ~ 5,
    dbi_violations_nov_desc == "plumbing and electrical section" ~ 4,
    dbi_violations_nov_desc == "lead section" ~ 4,
    dbi_violations_nov_desc == "interior surfaces section" ~ 3,
    dbi_violations_nov_desc == "building section" ~ 3,
    dbi_violations_nov_desc == "sanitation section" ~ 2,
    dbi_violations_nov_desc == "security requirements section" ~ 2,
    dbi_violations_nov_desc == "hco" ~ 1,
    TRUE ~ 1  # NA or other sections default to lowest risk
  )) |> 

  # create binary flags
  mutate(across(
    c(dbi_violations_unsafe_building, 
      dbi_violations_expired_permit, 
      dbi_violations_cancelled_permit),
    ~ case_when(
        is.na(.) ~ 0,
        TRUE ~ 1
      )
  )) |> 
  glimpse()


# create counts
# ---------
dbi_violations_count <- 
  dbi_violations_panel |> 
  mutate(dbi_violations_year = year(dbi_violations_date_filed)) |> 
  mutate(dbi_violations_years = 2025-dbi_violations_year) |> 
  mutate(dbi_violations_active = case_when(dbi_violations_violations_status == "active" ~ 1, TRUE ~ 0)) |> 
  group_by(bl) |>

  # collapse
  summarise(
     dbi_violations_score = sum(dbi_violations_score, na.rm = TRUE),
     dbi_violations_expired_permit = sum(dbi_violations_expired_permit, na.rm = TRUE),
     dbi_violations_cancelled_permit = sum(dbi_violations_cancelled_permit, na.rm = TRUE),
     dbi_violations_unsafe_building = sum(dbi_violations_unsafe_building, na.rm = TRUE),
     dbi_violations_count = n(),  # count
     dbi_violations_years = min(dbi_violations_years),
     dbi_violations_active = sum(dbi_violations_active),
     
  ) |> 
  ungroup() |> 
  glimpse()

# save
# ---------
qsave(dbi_violations_panel, here("data/temp/dbi_violations_panel.qs"))
qsave(dbi_violations_count, here("data/temp/dbi_violations_count.qs"))

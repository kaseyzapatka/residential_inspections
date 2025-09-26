# ==========================================================================
# d01_process_fire.r

# Summary: Processes fire data 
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
# These files are key for spatial linking fire and building data to planning and 
# tax parcels. I want to use the parcel data so I have condolot numbers and tax
# so that I have more data on the parcels than is available in the parcel data. 

#
# parcels - 236,789 rows
# --------------------------------------------------------------------------
# data dictionary: https://data.sfgov.org/Geographic-Locations-and-Boundaries/Parcels-Active-and-Retired/acdm-wktn/about_data
parcels <- st_read(
  #here("data/raw/Parcels   Active and Retired/geo_export_f01a4941-3d5a-4108-851a-60d6406df37a.shp")) |> 
  here("data/raw/Parcels_–_Active_and_Retired_20250923.geojson")) |> 
  clean_names() |> 
  glimpse()

# clean
# ---------
parcels_clean <-
  parcels |> 
  select(condobl = mapblklot, 
    bl =  blklot, 
    #parcel_active = in_asr_secured_roll, # use active, unsure of implications of being in current assessor secured role
    parcel_active = active, 
    parcel_zoning = zoning_code, 
    parcel_zoning_district = zoning_district,
    parcel_supervisor = supname,
    parcel_planning_district = planning_district,
    parcel_neighborhood = analysis_neighborhood,
  ) |> 
  # remove inactive/retired parcels
  filter(parcel_active == TRUE) |> 
  glimpse()


# subset only R2 (residential data) since this my analysis universe
# ---------
parcels_r2 <- 
  parcels_clean |> 
  filter(str_detect(parcel_zoning, regex("rh-2", ignore_case = TRUE))) |>
  glimpse() #  41,462 rows

# save 
# ---------
st_write(parcels_clean, here("data/temp/parcels_all.gpkg"), delete_dsn = TRUE) 
st_write(parcels_r2, here("data/temp/parcels.gpkg"), delete_dsn = TRUE) 


#
# tax roll -  3,510,267 rows
# --------------------------------------------------------------------------
# data dictionary: https://data.sfgov.org/Housing-and-Buildings/Assessor-Historical-Secured-Property-Tax-Rolls/wv5m-vpq2/about_data
tax <- 
  #st_read(here("data/raw/Assessor Historical Secured Property Tax Rolls/geo_export_c814eac3-9734-44dc-9943-37a8aab0cd6d.shp")) |> 
  read_csv(here("data/raw/Assessor_Historical_Secured_Property_Tax_Rolls_20250922.csv")) |> 
  clean_names() |> 
  glimpse()

  tax |> problems() # 385 problems
  tax |> glimpse() # 385 problems

# clean
# ---------
tax_clean <-
  tax |> 
  select(tax_year = closed_roll_year, 
    bl = parcel_number, 
    tax_year_blt = year_property_built, 
    tax_bath = number_of_bathrooms, 
    tax_bedrooms = number_of_bedrooms, 
    tax_rooms = number_of_rooms, 
    tax_stories = number_of_stories, 
    tax_units = number_of_units, 
    tax_zoning_code = zoning_code, 
    tax_construction_type = construction_type, 
    tax_property_area = property_area, 
    tax_basement_area = basement_area, 
    tax_lot_area = lot_code, 
    tax_sale_date = current_sales_date, 
    tax_assessed_landvalue = assessed_land_value, 
    tax_supervisor_district = supervisor_district
  ) |> 
  glimpse()

# save
# ---------
qsave(tax_clean, here("data/temp/tax.qs"))


# not sure if theses codes are helpful for tax data
#codes <- read_csv(here("data/raw/Reference__Assessor-Recorder_Property_Class_Codes_20250923.csv")) |> 
#  clean_names() |> 
#  print(n = 200)


# ==========================================================================
# FIRE DATA
# ==========================================================================
# I am including data on fires, inspections, and violations to paint a picture of
# high risk buildings that are addressed by the fire department.

#
# fire incidents -  717,374 rows
# --------------------------------------------------------------------------
fires <- 
  st_read("data/raw/Fire_Incidents_20250921.geojson") %>%
  clean_names() %>%       # makes column names snake_case
  glimpse()               # quick look at structure

# clean 
# ---------
fires_clean <-
  fires |>  
  # select key variable
  select(incident_number = id, 
    fire_date = incident_date, 
    fire_alarm = alarm_dttm, 
    fire_number_of_alarms = number_of_alarms, 
    fire_arrival = arrival_dttm, 
    fire_situation = primary_situation, 
    fire_cause = ignition_cause, 
    fire_factor = ignition_factor_primary, 
    fire_heat_source = heat_source, 
    fire_structure_type = structure_type, 
    fire_item_first_ignited = item_first_ignited) |> 
  # convert characters to numeric
  mutate(fire_number_of_alarms =  as.numeric(fire_number_of_alarms)) |> 
 
  # create categorical rankings
  # ---------
  mutate(
    # Classify fire situation incidents as categories
    fire_situation_rank = case_when(
      str_detect(fire_situation, regex("building fire|chimney|cooking|trash fire|vehicle fire|outside fire|mobile home|portable building|fuel burner|compactor|camp|forest|wildland|vegetation|prescribed|PG&E equipment", ignore_case = TRUE)) ~ "Fire",
      str_detect(fire_situation, regex("EMS|medical assist|rescue|extrication|person in distress|high-angle rescue|swift water rescue|ice rescue|trapped|confined space|search", ignore_case = TRUE)) ~ "Rescue/EMS",
      str_detect(fire_situation, regex("hazardous|chemical|toxic|carbon monoxide|flammable|gas leak|arcing|electrical|radiation|explosion|overpressure|steam|boiler|overheated|combustible", ignore_case = TRUE)) ~ "Hazardous Condition",
      str_detect(fire_situation, regex("alarm|malicious false|detector|sprinkler|system malfunction|unintentional alarm|central station|municipal alarm|local alarm|false call", ignore_case = TRUE)) ~ "False Alarm/Alarm Activation",
      str_detect(fire_situation, regex("water problem|water evacuation|flood assessment|ice|surf|swimming|recreational water|animal problem", ignore_case = TRUE)) ~ "Service/Other Assistance",
      str_detect(fire_situation, regex("severe weather|earthquake|wind storm|tornado|hurricane|natural disaster", ignore_case = TRUE)) ~ "Natural Disaster/Assessment",
      str_detect(fire_situation, regex("public service|assist PD|assist governmental|welfare check|ring or jewelry removal|cover assignment", ignore_case = TRUE)) ~ "Public Service/Other",
      is.na(fire_situation) ~ "Unknown",
      TRUE ~ "Other"
    ),
    
    # Assign numeric score for analysis (higher = more urgent/serious)
    fire_score = case_when(
      fire_situation_rank == "Fire" ~ 10,
      fire_situation_rank == "Rescue/EMS" ~ 8,
      fire_situation_rank == "Hazardous Condition" ~ 9,
      fire_situation_rank == "False Alarm/Alarm Activation" ~ 3,
      fire_situation_rank == "Service/Other Assistance" ~ 2,
      fire_situation_rank == "Natural Disaster/Assessment" ~ 7,
      fire_situation_rank == "Public Service/Other" ~ 1,
      fire_situation_rank %in% c("Other", "Unknown") ~ 0 )) |> 
  
  mutate(
    # Classify fire factor as categories
    fire_factor_rank = case_when(
      # HIGH HAZARD: ignition, flammable, electrical, explosion risks
      str_detect(fire_factor, regex("flammable|gas spilled|gas leak|combust|fuel|backfire|lithium|overloaded|electrical failure|short.?circuit|arc|spark|defect|worn insulat|equipment malfunction|mechanical failure|leak|rupture|explosion|kindle fire|high wind|storm|volcanic|natural condition", ignore_case = TRUE)) ~ "High Hazard",
      # MEDIUM HAZARD: operational / human error / design issues
      str_detect(fire_factor, regex("equipment unattended|equipment not operated|improper storage|improper fueling|improper startup|manual control failure|automatic control failure|misuse of material|accidentally turned on|installation deficiency|construction deficiency|manufacturing deficiency|operational deficiency|design deficiency|not used for purpose|cutting|welding",ignore_case = TRUE)) ~ "Medium Hazard",
      # LOW HAZARD: outdoor burns, rekindle, external exposure, animal, none
      str_detect(fire_factor, regex("outside/open fire|warming|cooking|exposure fire|agriculture|land management|rekindle|animal|none|other",ignore_case = TRUE)) ~ "Low Hazard",
      is.na(fire_factor) | fire_factor == "" ~ "Unknown",
      TRUE ~ "Other"),

    # Assign numeric score for analysis (higher = more urgent/serious)
    fire_factor_score = case_when(
      fire_factor_rank == "High Hazard" ~ 10,
      fire_factor_rank == "Medium Hazard" ~ 6,
      fire_factor_rank == "Low Hazard" ~ 3,
      fire_factor_rank %in% c("Other", "Unknown") ~ 0)) |> 
    
  mutate(
    # Classify fire cause as categories
    fire_cause_rank = case_when(
      # High Hazard: intentional fires (arson risk, human-caused deliberately)
      str_detect(fire_cause, regex("^1|intentional", ignore_case = TRUE)) ~ "High Hazard",
      # Medium Hazard: equipment/heat failure (not deliberate, but dangerous)
      str_detect(fire_cause, regex("^3|failure of equipment|heat source", ignore_case = TRUE)) ~ "Medium Hazard",
      # Low Hazard: unintentional or natural causes
      str_detect(fire_cause, regex("^2|unintentional|^4|act of nature", ignore_case = TRUE)) ~ "Low Hazard",
      # Unknown: still being investigated, undetermined, or other catch-all
      str_detect(fire_cause, regex("^5|under investigation|undetermined|^0|cause, other", ignore_case = TRUE)) ~ "Unknown",
      is.na(fire_cause) | fire_cause == "" ~ "Unknown",
      TRUE ~ "Other"
    ),

    # Assign numeric score for analysis (higher = more urgent/serious)
    fire_cause_score = case_when(
      fire_cause_rank == "High Hazard" ~ 10,
      fire_cause_rank == "Medium Hazard" ~ 6,
      fire_cause_rank == "Low Hazard" ~ 3,
      fire_cause_rank %in% c("Other", "Unknown") ~ 0
    )) |> 

  glimpse()

# save
# ---------
st_write(fires_clean, here("data/temp/fires.gpkg"), delete_dsn = TRUE)

#
# fire inspections -  416,644 rows
# --------------------------------------------------------------------------
inspections <- st_read(
  here("data/raw/Fire Inspections/geo_export_50fe280a-a81c-4b7c-ae52-e4c128ec13e2.shp")) |> 
  clean_names() |> 
  glimpse()


# clean
# ---------
inspections_clean <-
  inspections |> 
  select(inspection, 
    inspection_type = inspecti_2, 
    inspection_date = date_inspe, 
    inspection_closed = date_ins_2, 
    inspection_description = inspecti_3, 
    inspection_status = inspecti_4, 
    inspection_complaint = complaint, 
    inspection_violation = violation, 
    inspection_referral = referral_a, 
    inspection_referral_number = referral_n, 
    inspection_fee = fee, 
    inspection_fee_paid = date_paid, 
    inspection_supervisor = supervisor, 
  ) |> 
  # calculate number of days inspection was open
  mutate(inspection_days_open = as.numeric(inspection_closed - inspection_date))|> 
  # create categorical rankings
  # ---------
  mutate(
    # Classify inspections as categories
    inspection_category = case_when(
      str_detect(inspection_description, regex("follow up|reinspection", ignore_case = TRUE)) ~ "Follow-Up/Reinspection",
      str_detect(inspection_description, regex("violation|citation", ignore_case = TRUE)) ~ "Violation",
      str_detect(inspection_description, regex("complaint|complaint inspection|referral|ref\\.", ignore_case = TRUE)) ~ "Complaint/Referral",
      str_detect(inspection_description, regex("investigation", ignore_case = TRUE)) ~ "Investigation",
      str_detect(inspection_description, regex("annual", ignore_case = TRUE)) ~ "Annual Inspection",
      str_detect(inspection_description, regex("alarm|sprinkler|water flow|fire pump|NFPA", ignore_case = TRUE)) ~ "Fire Protection System",
      str_detect(inspection_description, regex("inspection", ignore_case = TRUE)) ~ "Inspections",
      str_detect(inspection_description, regex("permit|license", ignore_case = TRUE)) ~ "Permit",
      str_detect(inspection_description, regex("lockbox|knox|maintenance|upgrade|installation|testing", ignore_case = TRUE)) ~ "Maintenance",
      str_detect(inspection_description, regex("plan|review|consult", ignore_case = TRUE)) ~ "Plan Review/Consultation",
      is.na(inspection_description) ~ "Unknown",
      TRUE ~ "Other"
    )) |> 

  mutate(
    # Assign numeric score for analysis (higher = more urgent/serious)
    inspection_score = case_when(
      inspection_category %in% c("Follow-Up/Reinspection") ~ 10,  # highest priority
      inspection_category %in% c("Investigation") ~ 9,
      inspection_category == "Violation" ~ 8,
      inspection_category == "Complaint/Referral" ~ 7,
      inspection_category == "Fire Protection System" ~ 6,
      inspection_category == "Annual Inspection" ~ 5,
      inspection_category == "Inspections" ~ 5,
      inspection_category == "Plan Review/Consultation" ~ 4,
      inspection_category == "Maintenance" ~ 3,
      inspection_category %in% c("Permit", "Other") ~ 2,
      inspection_category == "Unknown" ~ 0
    )
  ) |> 
  st_as_sf() |> 
  glimpse() 

# save
# ---------
st_write(inspections_clean, here("data/temp/inspections.gpkg"), delete_dsn = TRUE)


#
# fire violations - 50,459 rows
# --------------------------------------------------------------------------
violations <- st_read(
  here("data/raw/Fire Violations/geo_export_d6a9e397-54ab-4b1e-b066-96083af9b83a.shp")) |> 
  clean_names() |> 
  glimpse()

# clean
# ---------
violations_clean <-
  violations |> 
  select(inspection,
    violation_station = station, 
    violation_number = violation, 
    violation_date = date_viola, 
    violation_closed = date_close, 
    violation_description = violatio_2, 
    violation_action = corrective, 
    violation_status = status, 
  ) |> 
  
  # create categorical rankings
  # ---------
  mutate(
    # Classify violations descriptions as categories
    violation_rank = case_when(
      str_detect(violation_description, regex("storage|permit|records|plan review|inspection|signs|maintenance|housekeeping|general unsafe|administrative", ignore_case = TRUE)) ~ "Low Hazard",
      str_detect(violation_description, regex("extinguisher|alarm system|smoke detector|emergency lighting|fire pump|fire door|exit sign|fire command center|fire drills|fire safety|doors / blocked open|exit|fire escape", ignore_case = TRUE)) ~ "Medium Hazard",
      str_detect(violation_description, regex("hazard|flammable|combustible|combust|gas cylinders|gas & electric|fire alarm|sprinkler|standpipe|fire protection|electrical / hazards|smoke alarm", ignore_case = TRUE)) ~ "High Hazard",
      is.na(violation_description) ~ "Unknown",
      TRUE ~ "Other"
    ),
    
    # Assign numeric score for analysis (higher = more urgent/serious)
    violation_score = case_when(
      violation_rank == "High Hazard" ~ 10,
      violation_rank == "Medium Hazard" ~ 7,
      violation_rank == "Low Hazard" ~ 3,
      violation_rank %in% c("Other", "Unknown") ~ 0
    )) |> 

  mutate(
    # Classify violations status as categories
    violation_status_category = case_when(
      str_detect(violation_status, regex("abated|closed", ignore_case = TRUE)) ~ "Resolved",
      str_detect(violation_status, regex("rescinded", ignore_case = TRUE)) ~ "Rescinded",
      str_detect(violation_status, regex("open|referral|order to abate|referred", ignore_case = TRUE)) ~ "Active/Serious",
      is.na(violation_status) ~ "Unknown",
      TRUE ~ "Other"
    ),

     # Assign numeric score for analysis (higher = more urgent/serious)
    violation_status_score = case_when(
      violation_status_category == "Active/Serious" ~ 5,   # most serious
      violation_status_category == "Resolved" ~ 1,         # less serious
      violation_status_category == "Rescinded" ~ 0.5,      # lowest
      violation_status_category %in% c("Other", "Unknown") ~ 0
    )) %>%
  
  glimpse()

# save
# ---------
st_write(violations_clean, here("data/temp/violations.gpkg"), delete_dsn = TRUE)

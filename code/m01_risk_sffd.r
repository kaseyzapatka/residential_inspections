# ==========================================================================
# m01_risk_sffd.r

# Summary: composite score analysis for fire department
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

# save
df <- 
  st_read(here("data/processed/parcels_fire.gpkg")) |> 
  glimpse()

# ==========================================================================
# PCA
# ==========================================================================

#
# helper function to calculate PCA scores 
# --------------------------------------------------------------------------
get_pc1 <- function(df, vars){
  df_sub <- df %>%
    select(all_of(vars)) %>%
    mutate(across(everything(), as.numeric))  
  df_sub[is.na(df_sub)] <- 0

  # If a row is all zeros, return 0 for that row
  row_sums <- rowSums(df_sub)
  ifelse(row_sums == 0, 0, prcomp(df_sub, center = TRUE, scale. = TRUE)$x[,1])
}


#
# calculate risk scores 
# --------------------------------------------------------------------------
risk <- 
  df %>%
  # Drop geometry for faster run, add back in later
  st_drop_geometry() |> 
  #select(starts_with("fire")) |> 
  #glimpse()
  
  # 1. create intensity variables to deal with sparse data
  # ---------
    
    # Fire component
    mutate(
      fire_occurrence = ifelse(!is.na(fire_count) & fire_count > 0, 1, 0),
      fire_count_intensity = log1p(ifelse(is.na(fire_count), 0, fire_count)),
      fire_score_intensity = log1p(ifelse(is.na(fire_score), 0, fire_score)),
      fire_factor_score_intensity = log1p(ifelse(is.na(fire_factor_score), 0, fire_factor_score)),
      fire_cause_score_intensity = log1p(ifelse(is.na(fire_cause_score), 0, fire_cause_score))
    ) %>%
    
    # Violation component
    mutate(
      violation_occurrence = ifelse(!is.na(violation_count) & violation_count > 0, 1, 0),
      violation_count_intensity = log1p(ifelse(is.na(violation_count), 0, violation_count)),
      violation_status_score_intensity = log1p(ifelse(is.na(violation_status_score), 0, violation_status_score)),
      violation_years_intensity = log1p(ifelse(is.na(violation_years), 0, violation_years)),
      violation_rate_intensity = log1p(ifelse(is.na(violation_rate), 0, violation_rate)),
      violation_open_count_intensity = log1p(ifelse(is.na(violation_open_count), 0, violation_open_count))
    ) %>%
    
    # Inspection component
    mutate(
      inspection_occurrence = ifelse(!is.na(inspection_score) & inspection_score > 0, 1, 0),
      inspection_score_intensity = log1p(ifelse(is.na(inspection_score), 0, inspection_score)),
      inspection_years_intensity = log1p(ifelse(is.na(inspection_years), 0, inspection_years))
    ) %>%
    
    # Building component
    mutate(
      building_units_intensity = log1p(ifelse(is.na(tax_units), 0, tax_units)),
      building_year_blt_intensity = log1p(ifelse(is.na(tax_year_blt), 0, tax_year_blt)),
      building_rooms_intensity = log1p(ifelse(is.na(tax_rooms), 0, tax_rooms)),
      building_stories_intensity = log1p(ifelse(is.na(tax_stories), 0, tax_stories)),
      building_area_intensity = log1p(ifelse(is.na(tax_property_area), 0, tax_property_area))
    ) %>%
    
  # 2. run PCA on intensity variables to create components
  # ---------
  mutate(
    fire_component = get_pc1(., c("fire_count_intensity", "fire_score_intensity", "fire_factor_score_intensity", "fire_cause_score_intensity")),
    violation_component = get_pc1(., c("violation_count_intensity", "violation_status_score_intensity", 
                                       "violation_years_intensity", "violation_rate_intensity", 
                                       "violation_open_count_intensity")),
    inspection_component = get_pc1(., c("inspection_score_intensity", "inspection_years_intensity")),
    building_component = get_pc1(., c("building_units_intensity", "building_year_blt_intensity", 
                                     "building_rooms_intensity", "building_area_intensity", "building_stories_intensity"))
  ) %>%
  
  # 3. scale each component from 0–1 
  # ---------  
  mutate(
    fire_component = scales::rescale(fire_component, to = c(0, 1)),
    violation_component = scales::rescale(violation_component, to = c(0, 1)),
    inspection_component = scales::rescale(inspection_component, to = c(0, 1)),
    building_component = scales::rescale(building_component, to = c(0, 1))
  ) %>%
  
  # 4. Combine occurrences and PCA components and weight 
  # ---------
  mutate(
    fire_risk = 0.7 * fire_component + 0.3 * fire_occurrence,
    violation_risk = 0.7 * violation_component + 0.3 * violation_occurrence,
    inspection_risk = 0.7 * inspection_component + 0.3 * inspection_occurrence,
    building_risk = building_component   # building is continuous
  ) %>%
  
  # 5. weight composite risk score so that fire risk is highest 
  # ---------
  mutate(
    risk_score = 0.3 * fire_risk +
                 0.25 * violation_risk +
                 0.2 * inspection_risk +
                 0.15 * building_risk
  ) %>%
  
  # 6. shrink dataset for each of analysis 
  # ---------
  select(bl, 
    starts_with("fire_"),
     starts_with("violation_"),
     starts_with("inspection_"), 
     starts_with("building_"),
     risk_score) %>%
  
  # 7. prep for maps and RShiny
  # ---------
  # add back in parcel neighborhood and geometry for mapping and RShinyApp
  left_join(df |> select(bl, neighborhood = parcel_neighborhood, geom)) |> 
  # round all numeric data
  mutate(across(where(is.numeric), ~ round(.x, 2))) |> 
  glimpse()



# save
# ---------
qsave(risk, here("data/processed/fire_risk_scores.qs"))
qsave(risk, here("code/dbi_risk_dashboard/fire_risk_scores.qs")) # for shiny apps


# ==========================================================================
# ANALYSES
# ==========================================================================


#
# quick summary
# --------------------------------------------------------------------------

# table 
# ----------
risk %>%
  mutate(priority_tier = ntile(risk_score, 5)) |> # 1 = lowest risk, 5 = highest risk
  arrange(desc(risk_score)) |> 
  #filter(priority_tier == 5) |> 
  select(ends_with("risk"), risk_score) |> 
  summary()


# histogram
# ----------
ggplot(risk, aes(x = risk_score)) +
  geom_histogram(binwidth = 0.05, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of Composite Risk Scores",
    x = "Risk Score",
    y = "Number of Parcels"
  ) +
  theme_minimal()

#
# worked examples for presentation
# --------------------------------------------------------------------------

# parcels
bl_values <- c(
  "6320008E", # high building risk
  "2770038",  # high inspection risk
  "2753023B", # high violation risk
  "6423041",  # high fire risk 
  "4093088",  # high risk across the board
  "4715013"   # highest risk building in dataset
)

# filter parcels
risk_table_of_parcels <- risk |> 
  filter(bl %in% bl_values) |> 
  select(bl, ends_with("_risk"), risk_score) |> 
  arrange(desc(risk_score))

# rename columns for table
colnames(risk_table_of_parcels) <- c(
  "Parcel ID",
  "Building Risk",
  "Fire Risk",
  "Inspection Risk",
  "Violation Risk",
  "Risk Score"
)

# create gt table
risk_table <- risk_table_of_parcels |> 
  gt(rowname_col = "Parcel ID") |> 
  tab_header(
    title = "Risk score comparison for selected buildings ",
    subtitle = "Building, Fire, Inspection, and Violation Risk"
  ) |> 
  fmt_number(
    columns = everything(),
    decimals = 2
  ) |> 
  tab_options(
    table.font.size = px(12),
    table.border.top.width = px(2),
    table.border.bottom.width = px(2),
    data_row.padding = px(4)
  )

# highlight only the largest value per row (excluding risk score)
for(i in 1:nrow(risk_table_of_parcels)) {
  row_values <- risk_table_of_parcels[i, c("Fire Risk", "Inspection Risk", "Violation Risk", "Building Risk" )]
  max_col <- names(row_values)[which.max(unlist(row_values))]
  
  risk_table <- risk_table |> 
    tab_style(
      style = list(
        cell_fill(color = "red"),
        cell_text(weight = "bold", color = "white")
      ),
      locations = cells_body(
        columns = max_col,
        rows = i
      )
    )
}

risk_table

# save
gtsave(risk_table, here("output/tables/risk_score_comparison.png"))

#
# percentile ranks
# --------------------------------------------------------------------------
risk_rank <- 
  risk %>%
  mutate(priority_tier = ntile(risk_score, 5)) |> # 1 = lowest risk, 5 = highest risk
  arrange(desc(risk_score)) |> 
  slice_head(n = 100) |> 
  print()


#
# map 
# --------------------------------------------------------------------------
risk |> 
  left_join(df |> select(bl)) |> 
  st_as_sf() |> 
  ggplot() +
  geom_sf(aes(fill = risk_score), color = "grey90", size = 0.1) +  # very light boundaries
  scale_fill_gradient(low = "mistyrose", high = "darkred", na.value = "grey90") + # reds, darker = more fires
  theme_void() +
  labs(fill = "risk score")



# leaflet interactive
# -------- 
library(leaflet)

risk_map <- 
  risk |> 
  left_join(df |> select(bl)) |> 
  st_as_sf() |> 
  st_transform(crs = 4326)   # transform to WGS84 (lat/long)

leaflet(risk_map) %>%
  addProviderTiles("CartoDB.Positron") %>%
  addPolygons(
    fillColor = ~colorNumeric(
      palette = "Reds", 
      domain = risk_map$risk_score, 
      na.color = "grey90"
    )(risk_score),
    weight = 0.3,
    color = "grey90",
    fillOpacity = 0.7,
    popup = ~paste0(
      "<strong>BL: </strong>", bl,
      "<br><strong>Risk Score: </strong>", round(risk_score, 2)
    )
  ) %>%
  addLegend(
    pal = colorNumeric("Reds", domain = risk_map$risk_score, na.color = "grey90"),
    values = ~risk_score,
    title = "Risk Score",
    opacity = 0.7
  )


#
# scatter plots comparing
# --------------------------------------------------------------------------

risk |> 
  #left_join(df |> select(bl)) |> 
  st_drop_geometry() |> 
ggplot(aes(x = inspection_risk, y = risk_score)) +
  geom_point(alpha = 0.3) +
  labs(
    title = "Relationship Between Property Size and Risk Score",
    x = "Property Area (sq ft)",
    y = "Risk Score"
  ) +
  theme_minimal()

risk |> 
  select(ends_with("component")) |> 
  glimpse()


# Simple linear regression
model <- lm(risk_score ~ inspection_component + violation_component + fire_component + building_component, data = risk)

# View regression summary
summary(model)


# ==========================================================================
# RSHINY APP
# ==========================================================================

#
# 1. test rshinny app first
# --------------------------------------------------------------------------
shiny::runApp("code/fire_risk_dashboard/app.r")

#
# 2. deploy rshinny app on shinnyapps.io
# --------------------------------------------------------------------------
#install.packages('rsconnect')

library(rsconnect)
rsconnect::deployApp("code/fire_risk_dashboard")


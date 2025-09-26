# ==========================================================================
# m01_risk_dbi.r

# Summary: composite score analysis for dbi department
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
  st_read(here("data/processed/parcels_dbi.gpkg")) |> 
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
  st_drop_geometry() |> 
  mutate(dbi_inspect_day_open = case_when(dbi_inspect_day_open < 0 ~ 0, TRUE ~ dbi_inspect_day_open)) |> 
  
  # 1. Create intensity variables
  # ---------
  mutate(
    # Violation intensity
    violation_occurrence = ifelse(!is.na(dbi_violations_count) & dbi_violations_count > 0, 1, 0),
    violation_count_intensity = log1p(coalesce(dbi_violations_count, 0)),
    violation_open_count_intensity = log1p(coalesce(dbi_violations_active, 0)),
    violation_years_intensity = log1p(coalesce(dbi_violations_years, 0)),
    violation_unsafe_building_intensity = log1p(coalesce(dbi_violations_unsafe_building, 0)),
    violation_score_intensity = log1p(coalesce(dbi_violations_score, 0)),
    
    # Inspection intensity
    inspection_occurrence = ifelse(!is.na(dbi_inspect_count) & dbi_inspect_count > 0, 1, 0),
    inspection_count_intensity = log1p(coalesce(dbi_inspect_count, 0)),
    inspection_nov_score_intensity = log1p(coalesce(dbi_inspect_nov_score, 0)),
    inspection_nov_letter_count_intensity = log1p(coalesce(dbi_inspect_nov_letter_count, 0)),
    inspection_years_intensity = log1p(coalesce(dbi_inspect_years, 0)),
    inspection_active_intensity = log1p(coalesce(dbi_inspect_active, 0)),
  
    # Building condition intensity
    building_units_intensity = log1p(coalesce(tax_units, 0)),
    building_stories_intensity = log1p(coalesce(tax_stories, 0)),
    building_year_blt_intensity = log1p(coalesce(tax_year_blt, 0)),
    building_area_intensity = log1p(coalesce(tax_property_area, 0))
    
  ) %>%
  
  # 2. run PCA on intensity variables to create components
  # ---------
  mutate(
    violation_component = get_pc1(., c("violation_count_intensity",
                                      "violation_open_count_intensity",
                                      "violation_years_intensity",
                                      "violation_unsafe_building_intensity",
                                      "violation_score_intensity"
                                    )),
    inspection_component = get_pc1(., c("inspection_count_intensity",
                                      "inspection_nov_score_intensity",
                                      "inspection_nov_letter_count_intensity",
                                      "inspection_years_intensity",
                                      "inspection_active_intensity"
                                    )),
    building_component = get_pc1(., c("building_units_intensity",
                                     "building_year_blt_intensity",
                                     "building_area_intensity",
                                     "building_stories_intensity"
                                    ))
  ) %>%
  
  # 3. scale each component from 0–1 
  # ---------
  mutate(
    violation_component = scales::rescale(violation_component, to = c(0, 1)),
    inspection_component = scales::rescale(inspection_component, to = c(0, 1)),
    building_component = scales::rescale(building_component, to = c(0, 1))
  ) %>%
  
 ## 4. Combine occurrences and PCA components and weight 
 ## ---------
 mutate(
   violation_risk = 0.7 * violation_component + 0.3 * violation_occurrence,
   inspection_risk = 0.7 * inspection_component + 0.3 * inspection_occurrence,
   building_risk = building_component   # building is continuous
 ) %>%
  
  # 5. Combine occurrences and PCA components and weight 
  # ---------
  mutate(
    risk_score = 0.40 * violation_risk +
                 0.30 * inspection_risk +
                 0.30 * building_risk
  ) |> 
  
  # 6. shrink dataset for each of analysis 
  # ---------
  select(bl,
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
qsave(risk, here("data/processed/dbi_risk_scores.qs"))
qsave(risk, here("code/dbi_risk_dashboard/dbi_risk_scores.qs")) # for shiny apps



# ==========================================================================
# ANALYSES
# ==========================================================================


#
# summary
# --------------------------------------------------------------------------
risk %>%
  mutate(priority_tier = ntile(risk_score, 5)) |> # 1 = lowest risk, 5 = highest risk
  arrange(desc(risk_score)) |> 
  #filter(priority_tier == 5) |> 
  select(ends_with("risk"), risk_score) |> 
  summary()

#
# histogram
# --------------------------------------------------------------------------
ggplot(risk, aes(x = risk_score)) +
  geom_histogram(binwidth = 0.05, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of Composite Risk Scores",
    x = "Risk Score",
    y = "Number of Parcels"
  ) +
  theme_minimal()

#
# examples of specific buildings
# --------------------------------------------------------------------------
# example of high building risk
risk |> 
  filter(bl == "1751010")  |> 
  glimpse()

# example of high inspection risk
risk |> 
  filter(bl == "6320008E")  |> 
  glimpse()

# example of high violation risk
risk |> 
  #filter(violation_risk > .7) |> 
  filter(bl == "1615009")  |> 
  glimpse()

# example of high risk across the board
risk |> 
  #filter(risk_score > .7) |> 
  filter(bl == "5518003")  |> 
  glimpse()



# boxplot by percentiles 
# -------- 
risk %>%
  filter(risk_score > 0.4) |> 
  dim()



#
# percentile ranks
# --------------------------------------------------------------------------
risk_rank <- 
  risk %>%
  mutate(priority_tier = ntile(risk_score, 5)) |> # 1 = lowest risk, 5 = highest risk
  glimpse()
  #arrange(desc(risk_score)) |> 
  #slice_head(n = 100) |> 
  #print()

# boxplot by percentiles 
# -------- 
ggplot(risk_rank, aes(x = factor(priority_tier), y = risk_score)) +
  geom_boxplot() +
  #geom_jitter(width = 0.5, alpha = 0.1, size = 1) +  # jittered points
  labs(
    x = "Priority Tier (1 = Lowest Risk, 5 = Highest Risk)",
    y = "Risk Score",
    title = "Distribution of Risk Scores by Priority Tier"
  ) +
  theme_minimal()


#
# map - MAKE THIS INTERACTIVE   
# --------------------------------------------------------------------------
risk |> 
  left_join(df |> select(bl)) |> 
  st_as_sf() |> 
  ggplot() +
  geom_sf(aes(fill = risk_score), color = "grey90", size = 0.1) +  # very light boundaries
  scale_fill_gradient(low = "mistyrose", high = "darkred", na.value = "grey90") + # reds, darker = more fires
  theme_void() +
  labs(fill = "risk score")


# tmap interactive
# -------- 
library(tmap)

risk_map <- 
  risk |> 
  left_join(df |> select(bl)) |> 
  st_as_sf()

tmap_mode("view")  # switch to interactive mode

#tm_shape(risk_map) +
#  tm_polygons(
#    col = "risk_score",
#    palette = "-Reds",   # reversed Reds (dark = high)
#    title = "Risk Score",
#    id = "bl",           # shows BL on hover
#    popup.vars = c("Risk Score" = "risk_score")  # values in popup
#  ) +
#  tm_borders(col = "grey90", lwd = 0.3)


interactive_map <- tm_shape(risk_map) +
  tm_polygons(
    col = "risk_score",
    palette = "Reds",         # dark red = high risk
    title = "Risk Score",
    id = "bl",                 # show BL on hover
    popup.vars = c("Risk Score" = "risk_score"),
    border.col = "grey90",      # very light borders
    border.alpha = 0.3,        # make borders semi-transparent
    lwd = 0.4                  # thin lines
  )

# Save as HTML
tmap_save(interactive_map, here("output/maps/risk_map.html"))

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
# boxplot
# --------------------------------------------------------------------------

risk_long <- risk %>%
  select(bl, violation_component, inspection_component, building_component) %>%
  tidyr::pivot_longer(-bl, names_to = "component", values_to = "score")

ggplot(risk_long, aes(x = component, y = score, fill = component)) +
  geom_boxplot() +
  labs(
    title = "Distribution of Component Scores by Category",
    x = "Component",
    y = "Score"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


#
# scatter plots comparing
# --------------------------------------------------------------------------

risk |> 
  #left_join(df |> select(bl)) |> 
  st_drop_geometry() |> 
  select(ends_with("component"), ends_with("risk"), risk_score) |> 
  #filter(building_component != 0) |> 
ggplot(aes(x = building_component, y = risk_score)) +
  geom_point(alpha = 0.3) +
  #geom_smooth(method = "loess", color = "red") +
  labs(
    title = "Relationship Between Property Size and Risk Score",
    x = "Specific Risk Score",
    y = "Risk Score"
  ) +
  theme_minimal()

# ==========================================================================
# RSHINY APP
# ==========================================================================

#
# 1. test rshinny app first
# --------------------------------------------------------------------------
shiny::runApp("code/dbi_risk_dashboard/app.r")

#
# 2. deploy rshinny app on shinnyapps.io
# --------------------------------------------------------------------------
#install.packages('rsconnect')

library(rsconnect)
rsconnect::deployApp("code/dbi_risk_dashboard")


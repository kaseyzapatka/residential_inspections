# ==========================================================================
# o01_fire.r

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
# save 
# ---------
parcels <- st_read(here("data/temp/parcels_all.gpkg")) 
parcels_r2 <- st_read(here("data/temp/parcels.gpkg")) |> select(bl) |> st_drop_geometry()


parcels_flag <- 
  parcels |> 
  st_drop_geometry() |> 
  left_join(parcels_r2 |> mutate(flag = 1), by = "bl") |> 
  mutate(flag = ifelse(is.na(flag), 0, flag)) |>  # 0 for non-R2 parcels
  group_by(parcel_neighborhood) |> 
  summarise(
    total_parcels = n(),
    r2_parcels = sum(flag),
    r2_share = r2_parcels / total_parcels
  ) |> 
  #left_join(parcels) |> 
  #select(-starts_with("tax")) |> 
  glimpse()


# Clean & prepare data
plot_data <- parcels_flag |> 
  st_drop_geometry() |> 
  filter(!is.na(parcel_neighborhood)) |>  # drop NA neighborhoods
  arrange(desc(r2_share)) |> 
  mutate(neighborhood = factor(parcel_neighborhood, levels = unique(parcel_neighborhood))) |> 
  glimpse()

plot_data |> 
  filter(r2_parcels  > 0 ) |> 
# Lollipop chart with smaller neighborhood labels and counts on the right
ggplot(aes(x = r2_share, y = neighborhood)) +
  # "stick"
  geom_segment(aes(x = 0, xend = r2_share, y = neighborhood, yend = neighborhood),
               color = "grey80", linewidth = 1) +
  # "dot"
  geom_point(size = 3, color = "firebrick", fill = "firebrick") +
  # counts on the right
  geom_text(aes(label = r2_parcels, x = r2_share + 0.02),
            hjust = 0, size = 3, color = "black") +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1),
                     limits = c(0, max(plot_data$r2_share) + 0.1)) +
  labs(
    title = "Share of R2 Parcels by Neighborhood",
    #subtitle = "Proportion of parcels zoned R2 in each neighborhood",
    x = "Share of Parcels (R2)",
    y = NULL
  ) +
  theme_minimal(base_size = 12)  # slightly smaller base font size

# save
ggsave(here("output/figures/r2_shares_by_neighborhood.png"))
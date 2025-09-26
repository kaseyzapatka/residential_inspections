# ==========================================================================
# o02_dbi_clusters.r

# Summary: Spatial cluster analysis for dbi risk scores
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
  spdep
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

# risk scores
dbi_risk_scores <- qread(here("data/processed/dbi_risk_scores.qs")) |> st_as_sf()

# ==========================================================================
# SPATIAL CLUSTERING (MORAN'S I)
# ==========================================================================

# 1. compute spatial weights 
# ----------
nb <- poly2nb(dbi_risk_scores, queen = TRUE)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

# 2. Local Moran's I (LISA) 
# ----------
local_moran <- localmoran(dbi_risk_scores$risk_score, lw, zero.policy = TRUE)

# 3. calculate risk scores 
# ----------
p_col <- tail(colnames(local_moran), 1)

dbi_risk_scores <- 
  dbi_risk_scores %>%
  mutate(
    lisa_i = local_moran[, "Ii"],
    lisa_p = local_moran[, p_col],
    cluster = case_when(
      lisa_i > 0 & lisa_p < 0.05 ~ "High-High",
      TRUE ~ "Not significant"
    )
  )

# 4. Plot map using cluster as fill 
# ----------
ggplot(dbi_risk_scores) +
  geom_sf(aes(fill = cluster), color = NA) +   # transparent borders
  scale_fill_manual(values = c("High-High" = "darkred", "Not significant" = "lightgrey")) +
  theme_minimal() +
  labs(
   # title = "Risk Score Hot Spots",
    #subtitle = "Clusters of high risk scores surrounded by other high risk scores",
    fill = ""
  ) +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    legend.position = "bottom",
    plot.subtitle = element_text(face = "italic")
  )

# save
ggsave(here("output/maps/dbi_risk_score_clusters.png"))

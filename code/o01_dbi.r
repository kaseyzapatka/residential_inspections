# ==========================================================================
# o01_dbi.r

# Summary: Output for dbi risk analysis 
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


# load fire risk 
# ---------
risk <- qread(here("data/processed/dbi_risk_scores.qs"))
dbi_inspect_count <- qread(here("data/temp/dbi_inspect_count.qs"))
dbi_inspect_panel <- qread(here("data/temp/dbi_inspect_panel.qs"))
parcels_with_tax <- st_read(here("data/processed/parcels_with_tax.gpkg"))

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
# table
# --------------------------------------------------------------------------
library(gt)

risk_summary <- risk %>%
  mutate(priority_tier = ntile(risk_score, 5)) %>%
  group_by(priority_tier) %>%
  summarise(
    mean_risk = mean(risk_score, na.rm = TRUE),
    median_risk = median(risk_score, na.rm = TRUE),
    min_risk = min(risk_score, na.rm = TRUE),
    max_risk = max(risk_score, na.rm = TRUE),
    n = n()
  )

risk_summary %>%
  gt() %>%
  tab_header(
    title = "Risk Score Summary by Priority Tier",
    subtitle = "Tier 1 = lowest risk, Tier 5 = highest risk"
  ) %>%
  fmt_number(
    columns = c(mean_risk, median_risk, min_risk, max_risk),
    decimals = 2
  )


#
# histogram
# --------------------------------------------------------------------------
risk %>%
  mutate(priority_tier = factor(ntile(risk_score, 5))) %>%
  ggplot(aes(x = priority_tier, y = risk_score, fill = priority_tier)) +
  geom_boxplot(alpha = 0.7) +
  labs(
    title = "Distribution of Risk Scores by Priority Tier",
    x = "Priority Tier",
    y = "Risk Score"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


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
  filter(bl == "6320008E")  |> 
  glimpse()

# example of high fire risk
risk |> 
  filter(bl == "1027003")  |> 
  glimpse()

# example of high inspection risk
risk |> 
  filter(bl == "2770038")  |> 
  glimpse()

# example of high risk across the board
risk |> 
  filter(bl == "4093088")  |> 
  glimpse()

# example of high risk across the board
risk |> 
  filter(bl == "6423041")  |> 
  glimpse()

# example of highest risk building 
risk |> 
  filter(bl == "4715013")  |> 
  glimpse()


# boxplot by percentiles 
# -------- 
risk %>%
  filter(risk_score > 0.4) |> 
  dim()

 
risk %>%
  mutate(priority_tier = ntile(risk_score, 5)) |> # 1 = lowest risk, 5 = highest risk
  arrange(desc(risk_score)) |> 
  filter(priority_tier == 5) |> 
  select(ends_with("risk"), risk_score) |> 
  summary()




# ==========================================================================
# ANALYSES
# ==========================================================================

#
# supervisor inspection inequity
# --------------------------------------------------------------------------
dbi_inspection_inequity <- 
  dbi_inspect_panel |> 
  mutate(year = year(dbi_inspect_date_filed)) |> 
  right_join(parcels_with_tax) |> 
  group_by(dbi_inspect_supervisor, year) |> 
  count(name = "inspection_count") |> 
  ungroup() |> 
  filter(!year %in% c("208", "200")) |> 
  filter(year > 2005) |> 
  drop_na()

# Calculate average inspections per year
dbi_inspection_inequity_avg <- 
  dbi_inspection_inequity |> 
  group_by(year) |> 
  summarise(inspection_count = mean(inspection_count, na.rm = TRUE)) |> 
  mutate(dbi_inspect_supervisor = "Average")

# Combine back into full dataset
dbi_inspection_inequity_with_avg <- bind_rows(dbi_inspection_inequity, dbi_inspection_inequity_avg)

ggplot(dbi_inspection_inequity_with_avg, aes(
  x = year,
  y = inspection_count,
  group = dbi_inspect_supervisor,
  color = dbi_inspect_supervisor
)) +
  # All supervisors in light grey
  geom_line(
    data = dbi_inspection_inequity_with_avg |> filter(dbi_inspect_supervisor != "Average"),
    color = "grey80",
    linewidth = 0.8,
    alpha = 0.7
  ) +
  # Average line in red
  geom_line(
    data = dbi_inspection_inequity_with_avg |> filter(dbi_inspect_supervisor == "Average"),
    color = "red",
    linewidth = 1.3
  ) +
  geom_point(
    data = dbi_inspection_inequity_with_avg |> filter(dbi_inspect_supervisor == "Average"),
    color = "red",
    size = 1
  ) +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Supervisor District Inspections Inequity Over Time",
    subtitle = "Red = yearly average",
    x = "Year",
    y = "Number of Inspections"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5)
  )

# save
ggsave(here("output/figures/dbi_inspector_inequity.png"), width = 10, height = 8, dpi = 300)



# ==========================================================================
# _f01_utils.

# Summary: Functions for projects
# ==========================================================================


# ==========================================================================
# Script option
# ==========================================================================

# set terminal width options and increase Java memory in R
options(
  java.parameters = paste0("-Xmx200g"), # Increase Java memory
  scipen = 999 # avoid scientific notation
)

# set everything to local sf crs
sf_crs = 2227

# set census API key - will need to install local key into environment
census_api_key <- Sys.getenv("CENSUS_API_KEY")


# ==========================================================================
# Set ggplot themes
# ==========================================================================
plot_theme <-
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 16, face = "bold"),
    axis.title.x = element_text(size = 16), # x-axis label size
    axis.title.y = element_text(size = 16), # y-axis label size
    axis.text.x = element_text(size = 16), # x-axis tick labels
    axis.text.y = element_text(size = 16), # y-axis tick labels
    plot.title.position = "plot",
    plot.title = element_text(size = 22, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 18, face = "bold.italic", hjust = 0.05),
    plot.caption = element_text(size = 14, hjust = 0),
    plot.caption.position = "plot",

    # Facet label size
    strip.text = element_text(size = 14, face = "bold"),

    # Custom panel border (only left and bottom)
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black"), # Bottom border
    axis.line.y = element_line(color = "black") # Left border
  )

# SCRIPT: "height_diameter_analysis.R"
# DESCRIPTION:
#   1) Loading the data
#   2) Calculating mean height and diameter
#   3) Visualization

# AUTHOR: Lukas Lindenthal
# DATE: October 2025

#==============================================================================
# Dependencies
#==============================================================================
# library(gasanalyzer)
# library(units)
library(ggplot2)
library(tidyverse)
library(dplyr)
library(ggsignif)
library(ggpubr)
library(patchwork)

#==============================================================================
# Global Settings and Paths
#==============================================================================
path <- paste0(getwd(), "/Data/")

wp_height <- read.csv2(paste0(path, "WP_height_diam_IR_pigments.csv"),header = TRUE)

#==============================================================================
# Calculate mean height and diameter
#==============================================================================
colnames(wp_height) # get needed columns
str(wp_height)      # columns are characters (get them numeric)

# convert chr columns to numeric
wp_height <- wp_height %>%
  mutate(
    height_cm = as.numeric(height_cm),
    diameter_mm = as.numeric(diameter_mm)
  )


# Function to calculate standard error
se <- function(x) sd(x) / sqrt(length(x))

# Summarize the data
summary_stats <- wp_height %>%
  group_by(Species, Treatment) %>%
  summarise(
    mean_height = mean(height_cm, na.rm = TRUE),
    se_height = se(height_cm),
    mean_diameter = mean(diameter_mm, na.rm = TRUE),
    se_diameter = se(diameter_mm)
  )

# View the summary table
print(summary_stats)


#==============================================================================
# Visualization
#==============================================================================

# ensure nice ordering
summary_stats <- summary_stats %>%
  mutate(Treatment = factor(Treatment, levels = c("Control","Drought")))


green_palette <- c(
  "Control" = "#8BC34A",   # lively green
  "Drought" = "#C07A27"    # warm brown-orange
)


# ---- base plots (no legend) ----
p_height <- ggplot(summary_stats,
                   aes(x = Species, y = mean_height, fill = Treatment)) +
  geom_col(position = position_dodge(0.5), width = 0.4,
           color = "black", linewidth = 0.3) +
  geom_errorbar(aes(ymin = mean_height - se_height,
                    ymax = mean_height + se_height),
                position = position_dodge(0.5), width = 0.1, linewidth = 0.4) +
  scale_fill_manual(values = green_palette) +
  labs(x = NULL, y = NULL) +
  ggtitle("Height (cm)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5,
                              margin = margin(b = 3)),
    legend.position = "none",
    panel.border = element_rect(color = "darkgray", fill = NA, linewidth = 0.2),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(size = 10)
  )

p_diam <- ggplot(summary_stats,
                 aes(x = Species, y = mean_diameter, fill = Treatment)) +
  geom_col(position = position_dodge(0.5), width = 0.4,
           color = "black", linewidth = 0.3) +
  geom_errorbar(aes(ymin = mean_diameter - se_diameter,
                    ymax = mean_diameter + se_diameter),
                position = position_dodge(0.5), width = 0.1, linewidth = 0.4) +
  scale_fill_manual(values = green_palette) +
  labs(x = NULL, y = NULL) +
  ggtitle("Stem diameter (mm)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5,
                              margin = margin(b = 3)),
    legend.position = "none",
    panel.border = element_rect(color = "darkgray", fill = NA, linewidth = 0.2),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(size = 10)
  )

# ---- one legend for both (here bold and stacked) ----
p_for_legend <- ggplot(summary_stats,
                       aes(Species, mean_height, fill = Treatment)) +
  geom_col() +
  scale_fill_manual(values = green_palette,
                    name = expression(bold("Treatment"))) +
  guides(fill = guide_legend(title.position = "top", title.hjust = 0.5)) +
  theme_minimal() +
  theme(legend.position = "right")  

legend_grob <- cowplot::get_legend(p_for_legend)

# ---- arrange: left plot | legend | right plot ----
combined <- cowplot::plot_grid(
  p_height,
  cowplot::ggdraw(legend_grob),
  p_diam,
  nrow = 1,
  rel_widths = c(1, 0.35, 1)   # adjustable middle legend
)

combined


#==============================================================================
# Saving plots
#==============================================================================


ggsave(
  filename = "Outputs/Tree_Traits_Treatment_Figure.png",
  plot = combined,
  width = 7,       # inches (~180 mm)
  height = 4,      # inches (~100 mm)
  dpi = 300,       # high-quality print resolution
  units = "in"
)

ggsave(
  filename = "Outputs/Tree_Traits_Treatment_Figure.pdf",
  plot = combined,
  width = 7,
  height = 4,
  dpi = 300,
  units = "in"
)



#==============================================================================
# Pigment indices: CCI, ARI1, CRI1
#==============================================================================
path <- file.path(getwd(), "Data")

wp_height <- read.csv2(
  file.path(path, "WP_height_diam_IR_pigments.csv"),
  header = TRUE,
  stringsAsFactors = FALSE
)

# Basic formatting ------------------------------------------------------------
wp_height <- wp_height %>%
  mutate(
    Day       = factor(Day,       levels = c("Stress", "Recovery")),
    Treatment = factor(Treatment, levels = c("Control", "Drought")),
    Slot      = factor(Slot,      levels = c("Morning", "Afternoon")),
    Species   = factor(Species),
    across(c(CCI, ARI1, CRI1), as.numeric)   # <-- important fix
  )

# Small helper function to avoid repetition -----------------------------------

plot_pigment <- function(df, var, y_label, file_name) {
  
  # global y-range (shared across all panels for this variable)
  yr <- range(df[[var]], na.rm = TRUE)
  
  p <- ggplot(df, aes(x = Day, y = .data[[var]], fill = Treatment)) +
    geom_boxplot(
      width    = 0.7,
      position = position_dodge(width = 0.8),
      outlier.shape = NA
    ) +
    geom_point(
      position = position_dodge(width = 0.8),
      size  = 1.8,
      alpha = 0.9,
      colour = "black"
    ) +
    scale_fill_manual(
      values = c("Control" = "skyblue", "Drought" = "tomato3"),
      name   = "Treatment"
    ) +
    scale_x_discrete(labels = c("Stress", "Recovery")) +
    scale_y_continuous(
      limits = yr,
      expand = expansion(mult = c(0.02, 0.08)),
      name   = y_label
    ) +
    facet_grid(Slot ~ Species) +
    theme_bw() +
    theme(
      legend.position  = "right",
      strip.background = element_rect(fill = "grey90"),
      strip.text.x     = element_text(face = "italic"),
      strip.text.y     = element_text(face = "plain"),
      axis.text.x      = element_text(angle = 0, hjust = 0.5)
    ) +
    # dashed separator between Stress and Recovery
    annotate(
      "segment",
      x = 1.5, xend = 1.5,
      y = -Inf, yend = Inf,
      linetype = "dashed",
      linewidth = 0.35
    )
  
  print(p)
  
  ggsave(
    filename = file_name,
    plot     = p,
    width    = 8,
    height   = 6,
    dpi      = 300
  )
}

#==============================================================================
# Create the three pigment plots
#==============================================================================

# 1) Chlorophyll Content Index (CCI)
plot_pigment(
  df        = wp_height,
  var       = "CCI",
  y_label   = "Chlorophyll Content Index (CCI, dimensionless)",
  file_name = "Outputs/Pigments_CCI.png"
)

# 2) Anthocyanin Reflectance Index (ARI1)
plot_pigment(
  df        = wp_height,
  var       = "ARI1",
  y_label   = "Anthocyanin Reflectance Index (ARI1, dimensionless)",
  file_name = "Outputs/Pigments_ARI1.png"
)

# 3) Carotenoid Reflectance Index (CRI1)
plot_pigment(
  df        = wp_height,
  var       = "CRI1",
  y_label   = "Carotenoid Reflectance Index (CRI1, dimensionless)",
  file_name = "Outputs/Pigments_CRI1.png"
)



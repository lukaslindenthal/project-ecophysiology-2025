# SCRIPT: "meteo_combined.R"
# AUTHOR: Lukas Lindenthal
# DATE: October 2025

#==============================================================================
# Dependencies
#==============================================================================
library(dplyr)
library(ggplot2)
library(lubridate)
library(patchwork)

#==============================================================================
# Read + basic processing
#==============================================================================
path  <- file.path(getwd(), "Data")
Meteo <- read.csv2(file.path(path, "Meteo.csv"), header = TRUE)

Meteo <- Meteo %>% 
  mutate(
    Datetime = as.POSIXct(TIMESTAMP, format = "%Y-%m-%d %H:%M:%S", tz = "GMT"),
    Date     = as.Date(Datetime),
    Hour     = hour(Datetime),
    PAR_Den_Avg = as.numeric(PAR_Den_Avg),
    AirTC_Avg   = as.numeric(AirTC_Avg),
    RH_Avg      = as.numeric(RH_Avg),
    Species     = factor(Species)          # ensure factor
  )

#==============================================================================
# (1) Daily mean temperature (10–18 h)
#==============================================================================

MeteoSum <- Meteo %>% 
  filter(Hour >= 10, Hour <= 18) %>% 
  group_by(Date, Species) %>%
  summarize(
    mPAR = mean(PAR_Den_Avg, na.rm = TRUE), 
    mT   = mean(AirTC_Avg,   na.rm = TRUE), 
    mRH  = mean(RH_Avg,      na.rm = TRUE),
    .groups = "drop"
  )

p_daily <- ggplot(MeteoSum, aes(Date, mT, colour = Species)) +
  geom_line() +
  geom_point() +
  scale_colour_manual(values = c("darkblue", "darkred"), name = "Species") +
  labs(
    x = "Date",
    y = expression("Mean air temperature (10–18 h, " * degree*C * ")"),
    title = "Daily mean air temperature"
  ) +
  theme_bw() +
  theme(
    legend.position  = "bottom",
    plot.title       = element_text(hjust = 0.5)
  )

#==============================================================================
# (2) Mean diurnal temperature course
#==============================================================================

MeteoHourly <- Meteo %>% 
  group_by(Species, Hour) %>%
  summarize(
    mPAR = mean(PAR_Den_Avg, na.rm = TRUE), 
    mT   = mean(AirTC_Avg,   na.rm = TRUE), 
    mRH  = mean(RH_Avg,      na.rm = TRUE),
    .groups = "drop"
  )

p_diurnal <- ggplot(MeteoHourly, aes(Hour, mT, colour = Species)) +
  geom_line() +
  geom_point() +
  scale_colour_manual(values = c("darkblue", "darkred"), name = "Species") +
  labs(
    x = "Hour of day",
    y = expression("Air temperature (" * degree*C * ")"),
    title = "Mean diurnal air temperature"
  ) +
  theme_bw() +
  theme(
    legend.position  = "bottom",
    plot.title       = element_text(hjust = 0.5)
  )

#==============================================================================
# Combine both panels side by side
#==============================================================================

p_temp_combined <- p_daily + p_diurnal + plot_layout(ncol = 2, guides = "collect") &
  theme(legend.position = "bottom")

p_temp_combined

ggsave(
  filename = "outputs/Temperature_combined.png",
  plot     = p_temp_combined,
  width    = 10, height = 4.5, dpi = 300
)


#==============================================================================
# Soil Water Content (SWC)
#==============================================================================

# Read and prepare data --------------------------------------------------------
SWC_df <- read.csv2(file.path(path, "SoilWaterContent_mean.csv"), header = TRUE)

SWC_df <- SWC_df %>%
  mutate(
    Date             = as.Date(Date),                 # simpler than POSIXct for daily data
    SWC_mean_percent = as.numeric(SWC_mean_percent),
    SWC_sd           = as.numeric(SWC_sd),
    Species          = factor(Species),
    Treatment        = factor(Treatment)
  )

# Combined SWC plot (both species as facets) -----------------------------------

p_swc <- ggplot(
  SWC_df,
  aes(x = Date, y = SWC_mean_percent,
      colour = Treatment, fill = Treatment)
) +
  geom_line() +
  geom_ribbon(
    aes(ymin = SWC_mean_percent - SWC_sd,
        ymax = SWC_mean_percent + SWC_sd),
    alpha = 0.3, colour = NA
  ) +
  facet_wrap(~ Species, nrow = 1) +
  scale_colour_manual(
    values = c("Control" = "darkblue", "Drought" = "darkred"),
    name   = "Treatment"
  ) +
  scale_fill_manual(
    values = c("Control" = "darkblue", "Drought" = "darkred"),
    name   = "Treatment"
  ) +
  labs(
    title = "Soil water content over time",
    x     = "Date",
    y     = expression("Soil water content (" * "%" * ")")
  ) +
  theme_bw() +
  theme(
    legend.position  = "bottom",
    strip.background = element_rect(fill = "grey90"),
    strip.text.x     = element_text(face = "italic"),  # italic species names
    axis.text.x      = element_text(angle = 0, hjust = 0.5),
    plot.title       = element_text(hjust = 0.5)
  )

p_swc

ggsave(
  filename = "Outputs/SWC_combined.png",
  plot     = p_swc,
  width    = 9, height = 5, dpi = 300
)


#==============================================================================
# Soil Water Content (SWC) – Combined Plot With 5% Reference Line
#==============================================================================

# Create a dummy variable for the 5% reference line (so it appears in legend)
SWC_df$Reference <- "Target 5% SWC"


p_swc <- ggplot(
  SWC_df,
  aes(x = Date, y = SWC_mean_percent,
      colour = Treatment, fill = Treatment)
) +
  
  # Confidence ribbon
  geom_ribbon(
    aes(ymin = SWC_mean_percent - SWC_sd,
        ymax = SWC_mean_percent + SWC_sd),
    alpha = 0.3, colour = NA
  ) +
  
  # Data lines
  geom_line(size = 0.7) +
  
  # 5% drought target line (with legend)
  geom_hline(
    aes(yintercept = 5, linetype = Reference),
    colour = "black", linewidth = 0.6
  ) +
  
  facet_wrap(~ Species, nrow = 1) +
  
  # Colours
  scale_colour_manual(
    values = c("Control" = "darkblue", "Drought" = "darkred"),
    name   = "Treatment"
  ) +
  scale_fill_manual(
    values = c("Control" = "darkblue", "Drought" = "darkred"),
    name   = "Treatment"
  ) +
  
  # Line type legend label
  scale_linetype_manual(
    name   = "",
    values = c("Target 5% SWC" = "dashed")
  ) +
  
  labs(
    title = "Soil water content over time",
    x     = "Date",
    y     = expression("Soil water content (" * "%" * ")")
  ) +
  
  theme_bw() +
  theme(
    legend.position  = "bottom",
    strip.background = element_rect(fill = "grey90"),
    strip.text.x     = element_text(face = "italic"),
    axis.text.x      = element_text(angle = 0, hjust = 0.5),
    plot.title       = element_text(hjust = 0.5)
  )


p_swc

ggsave(
  filename = "Outputs/SWC_combined_target.png",
  plot     = p_swc,
  width    = 9, height = 5, dpi = 300
)

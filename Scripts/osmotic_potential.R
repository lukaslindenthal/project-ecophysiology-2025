## Code for plots and calculations of osmotic potential of Abies alba and Quercus petraea
## Ecophysiology course 22/09/2025-26/09/2025
## Author: Vanessa Herr (2125779)

# Loading required packages
library('dplyr')
library('ggplot2')
library('tidyverse')
library('ggsignif')     


# Measurement of osmometer on 23/09/2025
# Morning and afternoon are not seperated: only one measurement for each species
osmo_df <- read.csv("data/Osmometer.csv", sep = ";")

# Filter the data
osmo_df <- osmo_df %>%
  mutate(
    Day = factor(Day, levels = c("Stress", "Recovery")),
    Species = factor(Species, levels = c("Abies alba", "Quercus petraea")),
    Treatment = factor(Treatment, levels = c("Control", "Drought")),
    osmotic_potential_MPa = as.numeric(osmotic_potential_MPa)
  )

# Label in plot in italic
osmo_df$Species_label <- paste0("italic('", osmo_df$Species, "')")

# Plot
osmotic_combined <- ggplot(osmo_df, aes(x = Day, 
                                        y = osmotic_potential_MPa, 
                                        fill = Treatment)) +
  geom_boxplot(
    position = position_dodge(width = 0.8), 
    width = 0.6,
    outlier.shape = NA
  ) +
  geom_point(
    position = position_dodge(width = 0.8),
    size = 1.5,
    alpha = 0.6
  ) +
  scale_fill_manual(values = c("Control" = "skyblue", "Drought" = "tomato3")) +
  facet_wrap(~Species_label, labeller = label_parsed)+
  theme_bw(base_size = 13) +
  labs(
    title = "",
    x = "Day",
    y = "Osmotic potential (MPa)",
    fill = "Treatment"
  ) +
  theme(
    strip.text = element_text(size = 12)
  )

osmotic_combined

# Saving the plot
ggsave(filename = "Outputs/osmo_final.png", 
       plot = osmotic_combined, 
       height = 5, width = 10)


# Significance Quercus petraea with drought treatment (stress and recovery day)
# Filter data
qp_drought <- osmo_df %>%
  filter(Species == "Quercus petraea",
         Treatment == "Drought")

wilcox.test(osmotic_potential_MPa ~ Day,
            data = qp_drought,
            paired = TRUE)
# p = 0.125, not significant

# Significance Abies alba with drought treatment (stress and recovery day)
# Filter data
ab_drought <- osmo_df %>%
  filter(Species == "Abies alba",
         Treatment == "Drought")

wilcox.test(osmotic_potential_MPa ~ Day,
            data = ab_drought,
            paired = TRUE)
# p = 0.1875, not significant


# Significance Abies alba control and drought on stress day
# Filter data
ab_stress <- osmo_df %>%
  filter(Species == "Abies alba",
         Day == "Stress")

# Wilcoxon Rank-Sum Test (ungepaart)
wilcox.test(osmotic_potential_MPa ~ Treatment,
            data = ab_stress,
            paired = FALSE)
# p = 0.2222, not significant


# Significance Abies alba control and drought on recovery day
# Filter data
ab_recovery <- osmo_df %>%
  filter(Species == "Abies alba",
         Day == "Recovery")

# Wilcoxon Rank-Sum Test (ungepaart)
wilcox.test(osmotic_potential_MPa ~ Treatment,
            data = ab_recovery,
            paired = FALSE)
# p = 0.007937, significant


# Significance Quercus petraea control and drought on stress day
# Filter data
qp_stress <- osmo_df %>%
  filter(Species == "Quercus petraea",
         Day == "Stress")

# Wilcoxon Rank-Sum Test (ungepaart)
wilcox.test(osmotic_potential_MPa ~ Treatment,
            data = qp_stress,
            paired = FALSE)
# p = 0.007937, significant


# Significance Quercus petraea control and drought on recovery day
# Filter data
qp_recovery <- osmo_df %>%
  filter(Species == "Quercus petraea",
         Day == "Recovery")

# Wilcoxon Rank-Sum Test (ungepaart)
wilcox.test(osmotic_potential_MPa ~ Treatment,
            data = qp_recovery,
            paired = FALSE)
# p = 1, not significant


# Because there are not so many significances, the effect (a clear trent)
# can be calculated with rstatix
rstatix::wilcox_effsize(qp_drought, osmotic_potential_MPa ~ Day, paired = TRUE)
# large effect for QP drought

rstatix::wilcox_effsize(ab_drought, osmotic_potential_MPa ~ Day, paired = TRUE)
# large effect for AB drought


# Calculating medians
osmo_df %>%
  filter(Species == "Abies alba",
         Treatment == "Drought") %>%
  group_by(Day) %>%
  summarise(
    median_osm = median(osmotic_potential_MPa, na.rm = TRUE)
  )
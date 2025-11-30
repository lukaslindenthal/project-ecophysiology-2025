# SCRIPT: "Licor.R"
# AUTHOR: Lukas Lindenthal
# DATE: October 2025

#==============================================================================
# Dependencies
#==============================================================================

library(ggplot2)
library(tidyverse)
library(dplyr)
library(ggsignif)
library(ggpubr)
library(patchwork)
library(rstatix)

#==============================================================================
# Global settings and data import
#==============================================================================

path <- file.path(getwd(), "Data")
Licor_data <- read.csv2(file.path(path, "Licor.csv"), header = TRUE)

#==============================================================================
# Data preparation
#==============================================================================

str(Licor_data)

Licor_data <- Licor_data %>%
  select(-1) %>%                      # remove first column (units)
  mutate(across(E:gsw, as.numeric)) %>%  # numeric
  filter(Treatment %in% c("Control", "Drought"))   # relevant treatments

# Split into stress and recovery subsets 
Licor_stress   <- Licor_data %>% filter(Day == "Stress")
Licor_recovery <- Licor_data %>% filter(Day == "Recovery")

#==============================================================================
# STRESS DAY: Photosynthesis (A)
#==============================================================================
# this part of the code is not mandatory; only suitable for first indviual look 
# into the different stress/ recovery day data subset!

# global y-range for stress day
y_min <- min(Licor_stress$A, na.rm = TRUE) + 1
y_max <- max(Licor_stress$A, na.rm = TRUE) + 1

# Morning (Stress)
p_morning_A_stress <- Licor_stress %>%
  filter(Slot == "Morning") %>%
  ggplot(aes(x = Treatment, y = A, fill = Treatment)) +
  geom_boxplot() +
  geom_point() +
  geom_signif(
    comparisons      = list(c("Control", "Drought")),
    y_position       = 14.5,
    test             = "wilcox.test",
    map_signif_level = TRUE
  ) +
  labs(
    title    = "Net assimilation (Morning)",
    subtitle = "Stress day",
    x        = "Treatment",
    y        = bquote(A[net]~(mu * mol~m^-2~s^-1))
  ) +
  theme_bw() +
  scale_fill_manual(values = c("skyblue", "tomato3")) +
  facet_grid(~ Species) +
  coord_cartesian(ylim = c(y_min, y_max))

# Afternoon (Stress)
p_afternoon_A_stress <- Licor_stress %>%
  filter(Slot == "Afternoon") %>%
  ggplot(aes(x = Treatment, y = A, fill = Treatment)) +
  geom_boxplot() +
  geom_point() +
  geom_signif(
    comparisons      = list(c("Control", "Drought")),
    y_position       = 14.5,
    test             = "wilcox.test",
    map_signif_level = TRUE
  ) +
  labs(
    title    = "Net assimilation (Afternoon)",
    subtitle = "Stress day",
    x        = "Treatment",
    y        = bquote(A[net]~(mu * mol~m^-2~s^-1))
  ) +
  theme_bw() +
  scale_fill_manual(values = c("skyblue", "tomato3")) +
  facet_grid(~ Species) +
  coord_cartesian(ylim = c(y_min, y_max))

# Stress plots side by side
plot_A_stress <- p_morning_A_stress + p_afternoon_A_stress
plot(plot_A_stress)

#==============================================================================
# RECOVERY DAY: Photosynthesis (A)
#==============================================================================

# global y-range for recovery day
y_min <- min(Licor_recovery$A, na.rm = TRUE) + 1
y_max <- max(Licor_recovery$A, na.rm = TRUE) + 1

# Morning (Recovery)
p_morning_A_rec <- Licor_recovery %>%
  filter(Slot == "Morning") %>%
  ggplot(aes(x = Treatment, y = A, fill = Treatment)) +
  geom_boxplot() +
  geom_point() +
  geom_signif(
    comparisons      = list(c("Control", "Drought")),
    y_position       = 14.5,
    test             = "wilcox.test",
    map_signif_level = TRUE
  ) +
  labs(
    title    = "Net assimilation (Morning)",
    subtitle = "Recovery day",
    x        = "Treatment",
    y        = bquote(A[net]~(mu * mol~m^-2~s^-1))
  ) +
  theme_bw() +
  scale_fill_manual(values = c("skyblue", "tomato3")) +
  facet_grid(~ Species) +
  coord_cartesian(ylim = c(y_min, y_max))

# Afternoon (Recovery)
p_afternoon_A_rec <- Licor_recovery %>%
  filter(Slot == "Afternoon") %>%
  ggplot(aes(x = Treatment, y = A, fill = Treatment)) +
  geom_boxplot() +
  geom_point() +
  geom_signif(
    comparisons      = list(c("Control", "Drought")),
    y_position       = 14.5,
    test             = "wilcox.test",
    map_signif_level = TRUE
  ) +
  labs(
    title    = "Net assimilation (Afternoon)",
    subtitle = "Recovery day",
    x        = "Treatment",
    y        = bquote(A[net]~(mu * mol~m^-2~s^-1))
  ) +
  theme_bw() +
  scale_fill_manual(values = c("skyblue", "tomato3")) +
  facet_grid(~ Species) +
  coord_cartesian(ylim = c(y_min, y_max))

# Recovery plots side by side
plot_A_rec <- p_morning_A_rec + p_afternoon_A_rec
plot(plot_A_rec)


#==============================================================================
# Combined figure: Stress and Recovery, Morning and Afternoon, for Anet
#==============================================================================

# Prepare data for combined plots
df <- Licor_data %>%
  filter(
    Treatment %in% c("Control", "Drought"),
    Day       %in% c("Stress", "Recovery"),
    Slot      %in% c("Morning", "Afternoon")
  ) %>%
  mutate(
    Day       = factor(Day,       levels = c("Stress", "Recovery")),
    Treatment = factor(Treatment, levels = c("Control", "Drought")),
    Species   = factor(Species),
    Slot      = factor(Slot,      levels = c("Morning", "Afternoon"))
  )

# Remove known bad outlier in Abies alba (Recovery)
df <- df %>%
  filter(!(Species == "Abies alba" & Day == "Recovery" & A < -5))

#==============================================================================
# Significance testing (for Species and Treatment)
#==============================================================================

# Significance testing
sig_df <- df %>%
  group_by(Species, Slot, Day) %>%
  wilcox_test(A ~ Treatment) %>%
  mutate(
    p_label = case_when(
      p < 0.001 ~ "***",
      p < 0.01  ~ "**",
      p < 0.05  ~ "*",
      TRUE      ~ "NS"
    )
  )

# Get max Anet per facet and create bracket (for text positions)
range_A <- range(df$A, na.rm = TRUE)
span_A  <- diff(range_A)

sig_df <- sig_df %>%
  left_join(
    df %>% group_by(Species, Slot, Day) %>%
      summarise(y_max = max(A, na.rm = TRUE), .groups = "drop"),
    by = c("Species", "Slot", "Day")
  ) %>%
  mutate(
    x_center   = as.numeric(Day),          # Stress = 1, Recovery = 2
    x_start    = x_center - 0.2,           # left end of bracket
    x_end      = x_center + 0.2,           # right end of bracket
    y_bracket  = y_max + 0.08 * span_A,    # height of bracket
    y_text     = y_bracket + 0.05 * span_A # height of label
  )


# Plot
p_all <- ggplot(df, aes(x = Day, y = A, fill = Treatment)) +
  # boxplots
  geom_boxplot(
    width    = 0.7,
    position = position_dodge(width = 0.8),
    outlier.shape = NA
  ) +
  # points aligned with boxes
  geom_point(
    position = position_dodge(width = 0.8),
    size  = 1.8,
    alpha = 0.9,
    colour = "black"
  ) +
  #================ comment this section to leave out significance
  # horizontal bracket line
  geom_segment(
    data        = sig_df,
    inherit.aes = FALSE,
    aes(x = x_start, xend = x_end,
        y = y_bracket, yend = y_bracket),
    linewidth = 0.4
  ) +
  # small vertical ticks at both ends of the bracket
  geom_segment(
    data        = sig_df,
    inherit.aes = FALSE,
    aes(x = x_start, xend = x_start,
        y = y_bracket, yend = y_bracket - 0.02 * span_A),
    linewidth = 0.4
  ) +
  geom_segment(
    data        = sig_df,
    inherit.aes = FALSE,
    aes(x = x_end, xend = x_end,
        y = y_bracket, yend = y_bracket - 0.02 * span_A),
    linewidth = 0.4
  ) +
  # significance label above bracket
  geom_text(
    data        = sig_df,
    inherit.aes = FALSE,
    aes(x = x_center, y = y_text, label = p_label),
    size  = 4
  ) +
  #================
  # scales and theme
  scale_fill_manual(
    values = c("Control" = "skyblue", "Drought" = "tomato3"),
    name   = "Treatment"
  ) +
  scale_x_discrete(labels = c("Stress", "Recovery")) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.12))) +
  labs(
    x = "Day",
    y = bquote(A[net]~(mu * mol~m^-2~s^-1))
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

p_all

ggsave(
  filename = "outputs/Assimilation_plot_nosignif.png",
  plot     = p_all,
  height   = 6, width = 8, dpi = 300
)


#==============================================================================
# Combined figure: Stress vs Recovery, Morning vs Afternoon, for E
#==============================================================================

# Significance testing
sig_E <- df %>%
  group_by(Species, Slot, Day) %>%
  wilcox_test(E ~ Treatment) %>%
  mutate(
    p_label = case_when(
      p < 0.001 ~ "***",
      p < 0.01  ~ "**",
      p < 0.05  ~ "*",
      TRUE      ~ "NS"
    )
  )

# Get max E per facet and create bracket (for text positions)
range_E <- range(df$E, na.rm = TRUE)
span_E  <- diff(range_E)

sig_E <- sig_E %>%
  left_join(
    df %>% group_by(Species, Slot, Day) %>%
      summarise(y_max = max(E, na.rm = TRUE), .groups = "drop"),
    by = c("Species", "Slot", "Day")
  ) %>%
  mutate(
    x_center   = as.numeric(Day),          # Stress = 1, Recovery = 2
    x_start    = x_center - 0.2,           # left end of bracket
    x_end      = x_center + 0.2,           # right end of bracket
    y_bracket  = y_max + 0.08 * span_E,    # height of bracket
    y_text     = y_bracket + 0.05 * span_E # height of label
  )

# Plot for E
p_E <- ggplot(df, aes(x = Day, y = E, fill = Treatment)) +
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
  #================ comment this section to leave out significance
  # brackets + labels
  geom_segment(
    data        = sig_E,
    inherit.aes = FALSE,
    aes(x = x_start, xend = x_end,
        y = y_bracket, yend = y_bracket),
    linewidth = 0.4
  ) +
  geom_segment(
    data        = sig_E,
    inherit.aes = FALSE,
    aes(x = x_start, xend = x_start,
        y = y_bracket, yend = y_bracket - 0.02 * span_E),
    linewidth = 0.4
  ) +
  geom_segment(
    data        = sig_E,
    inherit.aes = FALSE,
    aes(x = x_end, xend = x_end,
        y = y_bracket, yend = y_bracket - 0.02 * span_E),
    linewidth = 0.4
  ) +
  geom_text(
    data        = sig_E,
    inherit.aes = FALSE,
    aes(x = x_center, y = y_text, label = p_label),
    size  = 4
  ) +
  #================
  # scales and theme
  scale_fill_manual(
    values = c("Control" = "skyblue", "Drought" = "tomato3"),
    name   = "Treatment"
  ) +
  scale_x_discrete(labels = c("Stress", "Recovery")) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.12))) +
  labs(
    x = "Day",
    y = expression(E~(mol~H[2]*O~m^-2~s^-1))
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
  annotate(
    "segment",
    x = 1.5, xend = 1.5,
    y = -Inf, yend = Inf,
    linetype = "dashed",
    linewidth = 0.35
  )

p_E

ggsave(
  filename = "outputs/Transpiration_plot_nosignif.png",
  plot     = p_E,
  height   = 6, width = 8, dpi = 300
)


#==============================================================================
# Combined figure: Stress vs Recovery, Morning vs Afternoon, for gsw
#==============================================================================

# Significance testing (per: Species × Slot × Day)
sig_gsw <- df %>%
  group_by(Species, Slot, Day) %>%
  wilcox_test(gsw ~ Treatment) %>%
  mutate(
    p_label = case_when(
      p < 0.001 ~ "***",
      p < 0.01  ~ "**",
      p < 0.05  ~ "*",
      TRUE      ~ "NS"
    )
  )

# Get max gsw per facet and create bracket / text positions
range_gsw <- range(df$gsw, na.rm = TRUE)
span_gsw  <- diff(range_gsw)

sig_gsw <- sig_gsw %>%
  left_join(
    df %>% group_by(Species, Slot, Day) %>%
      summarise(y_max = max(gsw, na.rm = TRUE), .groups = "drop"),
    by = c("Species", "Slot", "Day")
  ) %>%
  mutate(
    x_center   = as.numeric(Day),
    x_start    = x_center - 0.2,
    x_end      = x_center + 0.2,
    y_bracket  = y_max + 0.08 * span_gsw,
    y_text     = y_bracket + 0.05 * span_gsw
  )

# Plot for gsw
p_gsw <- ggplot(df, aes(x = Day, y = gsw, fill = Treatment)) +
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
  #================ comment this section to leave out significance
  # geom_segment(
  #   data        = sig_gsw,
  #   inherit.aes = FALSE,
  #   aes(x = x_start, xend = x_end,
  #       y = y_bracket, yend = y_bracket),
  #   linewidth = 0.4
  # ) +
  # geom_segment(
  #   data        = sig_gsw,
  #   inherit.aes = FALSE,
  #   aes(x = x_start, xend = x_start,
  #       y = y_bracket, yend = y_bracket - 0.02 * span_g),
  #   linewidth = 0.4
  # ) +
  # geom_segment(
  #   data        = sig_gsw,
  #   inherit.aes = FALSE,
  #   aes(x = x_end, xend = x_end,
  #       y = y_bracket, yend = y_bracket - 0.02 * span_gsw),
  #   linewidth = 0.4
  # ) +
  # geom_text(
  #   data        = sig_gsw,
  #   inherit.aes = FALSE,
  #   aes(x = x_center, y = y_text, label = p_label),
  #   size  = 4
  # ) +
  #================
  # scales and theme
  scale_fill_manual(
    values = c("Control" = "skyblue", "Drought" = "tomato3"),
    name   = "Treatment"
  ) +
  scale_x_discrete(labels = c("Stress", "Recovery")) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.12))) +
  labs(
    x = "Day",
    y = expression(g[s]~(mol~H[2]*O~m^-2~s^-1))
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
  annotate(
    "segment",
    x = 1.5, xend = 1.5,
    y = -Inf, yend = Inf,
    linetype = "dashed",
    linewidth = 0.35
  )

p_gsw

ggsave(
  filename = "outputs/Stomatalconductance_plot_nosignif.png",
  plot     = p_gsw,
  height   = 6, width = 8, dpi = 300
)




#==============================================================================
# NMDS mit Variablen als Vektoren
#==============================================================================
# 1) Prepare data (both Stress and Recovery included)
nmds_dat <- Licor_data %>%
  filter(Treatment %in% c("Control","Drought"),
         Day %in% c("Stress","Recovery"),
         Slot %in% c("Morning","Afternoon")) %>%
  select(TreeID, Species, Treatment, Day, Slot, A, E, gsw) %>%
  tidyr::drop_na(A, E, gsw)

physio <- nmds_dat %>% select(A, E, gsw)

# 2) NMDS (Bray–Curtis)
set.seed(123)
nmds <- metaMDS(physio, distance = "bray", k = 2, trymax = 100)

# 3) Fit variable vectors
vf <- envfit(nmds, physio, permutations = 999)

# 4) Extract scores
sites <- as.data.frame(scores(nmds, display = "sites"))
sites <- cbind(sites, nmds_dat %>% select(Species, Treatment, Day, Slot))

vec   <- as.data.frame(scores(vf, display = "vectors"))
vec$Variable <- rownames(vec)

# 5) Scale arrows to fit nicely inside current NMDS ranges (simple & robust)
rx <- range(sites$NMDS1); ry <- range(sites$NMDS2)
sx <- ifelse(max(abs(vec$NMDS1)) == 0, 1, 0.9 * diff(rx) / (2 * max(abs(vec$NMDS1))))
sy <- ifelse(max(abs(vec$NMDS2)) == 0, 1, 0.9 * diff(ry) / (2 * max(abs(vec$NMDS2))))
arrow_mult <- min(sx, sy)

vec_plot <- transform(vec,
                      NMDS1 = NMDS1 * arrow_mult,
                      NMDS2 = NMDS2 * arrow_mult)

# 6) Plot: single panel, color = Treatment, shape = Species
p_nmds <- ggplot(sites, aes(NMDS1, NMDS2)) +
  geom_point(aes(color = Treatment, shape = Species),
             size = 2.2, alpha = 0.9) +
  # variable vectors
  geom_segment(data = vec_plot,
               aes(x = 0, y = 0, xend = NMDS1, yend = NMDS2),
               arrow = arrow(length = unit(0.25, "cm")),
               color = "black") +
  geom_text(data = vec_plot,
            aes(x = NMDS1 * 1.05, y = NMDS2 * 1.05, label = Variable),
            size = 3.3, fontface = "bold") +
  # original color scheme you used earlier
  scale_color_manual(values = c(Control = "skyblue", Drought = "tomato3")) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "top",
    panel.border = element_rect(color = "black", fill = NA)
  ) +
  labs(
    title = "NMDS of physiological profiles",
    subtitle = "Based on A, E, and gsw (Bray–Curtis distance)",
    x = "NMDS1", y = "NMDS2",
    color = "Treatment", shape = "Species"
  )

p_nmds



# =============================================================================
# Time-series of gas-exchange: A and gsw over Day, by Treatment, faceted by Species
# =============================================================================

library(dplyr)
library(readr)
library(ggplot2)
library(tidyr)
library(stringr)

df <- Licor_data %>%
  filter(
    Treatment %in% c("Control","Drought"),
    Day %in% c("Stress","Recovery"),
    Slot %in% c("Morning","Afternoon")
  ) %>%
  mutate(
    Species   = factor(Species),
    Treatment = factor(Treatment, levels = c("Control","Drought")),
    Day       = factor(Day, levels = c("Stress","Recovery")),
    Slot      = factor(Slot, levels = c("Morning","Afternoon")),
    A   = as.numeric(A),
    E   = as.numeric(E),
    gsw = as.numeric(gsw)
  )

# helper for SEM
se <- function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))

# tidy summary (mean ± SEM) per Species × Treatment × Day × Slot × Variable
sum_long <- df %>%
  tidyr::pivot_longer(cols = c(A, E, gsw),
                      names_to = "Variable", values_to = "Value") %>%
  group_by(Species, Treatment, Day, Slot, Variable) %>%
  summarise(mean = mean(Value, na.rm = TRUE),
            se   = se(Value),
            .groups = "drop")

# nice y-axis labels (plain strings; no expressions in mutate)
var_labels <- c(
  A   = "A_net (µmol m⁻² s⁻¹)",
  E   = "E (mol m⁻² s⁻¹)",
  gsw = "g_sw (mol m⁻² s⁻¹)"
)

# color palette (adjust to your preference)
pal <- c(Control = "skyblue", Drought = "tomato3")

## ------------------------------
## 2) A small plotting helper
## ------------------------------

plot_time <- function(dat, var) {
  sub <- filter(dat, Variable == var)
  
  ggplot(sub, aes(x = Day, y = mean, group = Treatment, color = Treatment)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 2) +
    geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                  width = 0.08, linewidth = 0.5) +
    scale_color_manual(values = pal, name = "Treatment") +
    labs(x = "Day", y = var_labels[[var]]) +
    facet_grid(rows = vars(NULL), cols = vars(Species)) +
    theme_bw(base_size = 12) +
    theme(
      legend.position = "top",
      strip.text.x = element_text(face = "italic"), # italic species names
      panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6)
    )
}

## ------------------------------
## 3) Make the plots
## ------------------------------

# Morning and Afternoon separately (like your example)
sum_morning   <- filter(sum_long, Slot == "Morning")
sum_afternoon <- filter(sum_long, Slot == "Afternoon")

p_A_morning   <- plot_time(sum_morning,   "A")   + ggtitle("Net assimilation (Morning)")
p_A_afternoon <- plot_time(sum_afternoon, "A")   + ggtitle("Net assimilation (Afternoon)")

p_gsw_morning   <- plot_time(sum_morning,   "gsw") + ggtitle("Stomatal conductance (Morning)")
p_gsw_afternoon <- plot_time(sum_afternoon, "gsw") + ggtitle("Stomatal conductance (Afternoon)")

p_E_morning   <- plot_time(sum_morning,   "E")   + ggtitle("Transpiration (Morning)")
p_E_afternoon <- plot_time(sum_afternoon, "E")   + ggtitle("Transpiration (Afternoon)")

# Show any of them
p_A_morning
p_A_afternoon
p_gsw_morning
p_gsw_afternoon
p_E_morning
p_E_afternoon

## ------------------------------
## 4) Optional: combine and save
## ------------------------------

# If you like, combine with patchwork
# install.packages("patchwork") # if needed
library(patchwork)
fig_A   <- p_A_morning   / p_A_afternoon
fig_gsw <- p_gsw_morning / p_gsw_afternoon
fig_E   <- p_E_morning   / p_E_afternoon

fig_A
fig_E
fig_gsw

# Save one as example
ggsave("outputs/Anet_time.png", fig_A, width = 8, height = 6, dpi = 300)
ggsave("outputs/E_time.png", fig_E, width = 8, height = 6, dpi = 300)
ggsave("outputs/GSW_time.png", fig_gsw, width = 8, height = 6, dpi = 300)


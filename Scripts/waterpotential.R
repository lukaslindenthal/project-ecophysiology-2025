## Ökophysiologie der Pflanzen Oktober 2025 - Water Potential - Kira Eder
library(tidyverse)
library(ggpubr)
library(broom)

## -------Daten einlesen------
# Licor Daten
Licor_data <- read.csv("Data/Licor.csv", sep = ";") 
Licor_data <- Licor_data %>% 
  select(-1) %>%     
  mutate_at(vars(E:gsw), as.numeric) %>%       
  filter(Treatment %in% c("Control", "Drought"))  
# Water Potential
datamix <- read.csv("Data/WP_height_diam_IR_pigments.csv", sep = ";") 
datamix <- datamix %>% 
  mutate(Water_Potential_Mpa = - Water_Potential_Mpa)
#nur Stress Tag: 
datamixStress <- datamix %>% 
  filter(Day %in% "Stress") 

## -------Boxplot Water Potential-------
# Stress & Recovery richtig anordnen
datamix$Day <- factor(datamix$Day, levels = c("Stress", "Recovery"))
# Boxen nach Stress/Recovery
ggplot(datamix, aes(x = interaction(Treatment, Species), y = Water_Potential_Mpa, fill = Treatment))+
  geom_boxplot()+
  geom_point()+
  labs(
    x = "Treatment",
    y = expression("Water Potential "~ Psi ~"(MPa)"))+
  theme_bw()+
  scale_fill_manual(values = c("skyblue", "tomato3"))+
  scale_x_discrete(labels = c(
    "Control.Quercus petraea" = "Quercus petraea",
    "Drought.Quercus petraea" = "Quercus petraea",
    "Control.Abies alba" = "Abies alba",
    "Drought.Abies alba" = "Abies alba"
  )) +
  facet_grid(~Day)

# Boxen nach Arten
# Artnamen kursiv schreiben
datamix$Species_label <- paste0("italic('", datamix$Species, "')")
waterpot <- ggplot(datamix, aes(x = Day, y = Water_Potential_Mpa, fill = Treatment)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  geom_point(position = position_jitterdodge(jitter.width = 0, dodge.width = 0.8),
             size = 0.5) +
  labs(
    x = "",
    y = expression("Water potential "~ Psi ~"(MPa)")) +
  theme_bw() +
  scale_fill_manual(values = c("skyblue", "tomato3")) +
  facet_wrap(~Species_label, labeller = label_parsed)
waterpot

#Abspeichern
#ggsave(filename = "Outputs/waterpot_final.png",
#       plot = waterpot,
#       height = 5, width = 10, dpi = 300)

# Statistische Werte berechnen
summary_stats <- datamix %>%
  group_by(Species, Treatment, Day) %>%
  summarise(
    mean_WP = mean(Water_Potential_Mpa, na.rm = TRUE),
    sd_WP   = sd(Water_Potential_Mpa, na.rm = TRUE),
    n       = n()
  ) %>%
  ungroup()
summary_stats

# Wilcoxon Test
wilcox_results <- datamix %>%
  group_by(Species, Day) %>%
  do(tidy(wilcox.test(Water_Potential_Mpa ~ Treatment, data = .)))

wilcox_results %>%
  select(Species, Day, p.value) # jeweils hoch signifikante Unterschiede zwischen Stress & Control
                                # nicht signifikant für Recovery & Control

## ------ nach Vor- & Nachmittag trennen------
data_Stress <- datamix %>% 
  filter(Day %in% "Stress") 
data_Stress$Slot <- factor(data_Stress$Slot, levels = c("Morning", "Afternoon"))
data_Recovery <- datamix %>% 
  filter(Day %in% "Recovery") 
data_Recovery$Slot <- factor(data_Stress$Slot, levels = c("Morning", "Afternoon"))
##Stress
ggplot(data_Stress, aes(x = interaction(Treatment, Species), y = Water_Potential_Mpa, fill = Treatment))+
  geom_boxplot()+
  geom_point()+
  labs(
    title = "Variability of Water Potential across Treatments",
    x = "Treatment",
    y = "Water Potential (MPa)")+
  theme_bw()+
  scale_fill_manual(values = c("skyblue", "tomato3"))+
  facet_grid(~Slot)
##Recovery
ggplot(data_Recovery, aes(x = interaction(Treatment, Species), y = Water_Potential_Mpa, fill = Treatment))+
  geom_boxplot()+
  geom_point()+
  labs(
    title = "Variability of Water Potential across Treatments",
    x = "Treatment",
    y = "Water Potential (MPa)")+
  theme_bw()+
  scale_fill_manual(values = c("skyblue", "tomato3"))+
  facet_grid(~Slot)+
  ylim(-3.7,-0.2)

## jeweils Vor- und Nachmittag sehr ähnlich, deshalb Trennung wenig sinnvoll

## -------- Licor Daten mit Water Potential mergen ------
data_merged <- merge(datamix, Licor_data)
# negative gsw-Werte rausnehmen
data_merged <- data_merged %>% 
  filter(gsw >= 0)

# Arten und Treatment richtig sortieren
data_merged$Species <- factor(data_merged$Species,
                              levels = c("Quercus petraea", "Abies alba"))
data_merged$Treatment <- factor(data_merged$Treatment,
                                levels = c("Drought", "Control"))


## ------- Stomatal Conductance gegen Water Potential -------
gsw_lwp <- ggplot(data_merged, aes(x = Water_Potential_Mpa, y = gsw, color = Species)) +
  geom_point(linewidth = 1.7, alpha = 0.7, aes(shape = Treatment)) +
  scale_color_manual(values = c("Abies alba" = "purple", "Quercus petraea" = "darkolivegreen3"), labels = c("Quercus petraea" = expression(italic(Quercus)~" "~italic(petraea)), "Abies alba" = expression(italic(Abies)~" "~italic(alba))))+
  stat_smooth(method = nls,
              formula = y ~ a * exp(b * x),
              method.args = list(start = list(a = max(data_merged$gsw, na.rm = TRUE), 
                                              b = -0.5)), se = FALSE, size = 1.2) +
  labs(
    #title = "Relationship between stomatal conductance and water potential",
    subtitle = "Fitted with exponential regression",
    x = expression("Water potential "~ Psi ~"(MPa)"),
    y = expression("Stomatal conductance"~(mol~m^-2~s^-1))
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 12, face = "bold"),
    plot.subtitle = element_text(size = 10, face = "italic"),
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 10),
    panel.grid = element_blank()
  )

plot(gsw_lwp)


## gsw ~ WP nur Stresstag plotten
Merged_Stress <- data_merged %>%
  filter(Day %in% "Stress")
ggplot(Merged_Stress, aes(x = Water_Potential_Mpa, y = gsw, color = Species)) +
  geom_point(aes(shape = Treatment)) +
  geom_smooth(
    method = "lm",
    formula = y ~ exp(x),  
    se = FALSE
  )

gsw_lwp_Stress <- ggplot(Merged_Stress, aes(x = Water_Potential_Mpa, y = gsw, color = Species)) +
  geom_point(linewidth = 1.7, alpha = 0.7, aes(shape = Treatment)) +
  scale_color_manual(values = c("Abies alba" = "purple", "Quercus petraea" = "darkolivegreen3"), labels = c("Quercus petraea" = expression(italic(Quercus)~" "~italic(petraea)), "Abies alba" = expression(italic(Abies)~" "~italic(alba))))+
  stat_smooth(method = nls,
              formula = y ~ a * exp(b * x),
              method.args = list(start = list(a = max(data_merged$gsw, na.rm = TRUE), 
                                              b = -0.5)), se = FALSE, size = 1.2) +
  labs(
    #title = "Relationship between stomatal conductance and water potential",
    subtitle = "Fitted with exponential regression",
    x = expression("Water potential "~ Psi ~"(MPa)"),
    y = expression("Stomatal conductance"~(mol~m^-2~s^-1))
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 12, face = "bold"),
    plot.subtitle = element_text(size = 10, face = "italic"),
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 10),
    panel.grid = element_blank()
  )

plot(gsw_lwp_Stress)

#ggsave(filename = "Outputs/gsw_lwp_plot_stress.png",
#       plot = gsw_lwp_Stress,
#       height = 5, width = 10, dpi = 300)


## gsw ~ WP nur Recoverytag 
Merged_Recovery <- data_merged %>%
  filter(Day %in% "Recovery")
ggplot(Merged_Recovery, aes(x = Water_Potential_Mpa, y = gsw, color = Species)) +
  geom_point(aes(shape = Treatment)) +
  geom_smooth(
    method = "lm",
    formula = y ~ exp(x),  # Darstellung exponentiell
    se = FALSE
  )


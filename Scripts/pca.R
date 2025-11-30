# SCRIPT: "pca.R"
# AUTHOR: Moritz Schirmer
# DATE: November 2025

library(vegan)
library(caret)
library(factoextra)
library(ggplot2)
library(dplyr)
library(ggpubr)
library(corrplot)
library(tidyverse)


path <- paste0(getwd(), "/Data/")

wp_height   <- read.csv2(paste0(path, "WP_height_diam_IR_pigments.csv"),header = TRUE)
Licor_data  <- read.csv2(paste0(path, "Licor.csv"), header = TRUE)
osmo        <- read.csv2(paste0(path, "Osmometer.csv"), header = TRUE)
#meteo       <- read.csv2(paste0(path, "Meteo.csv"), header = TRUE)      #Datensätze werden hier nicht benutzt
#soil_water  <- read.csv2(paste0(path, "SoilWaterContent_mean.csv"), header = TRUE)    #Datensätze werden hier nicht benutzt

str(Licor_data)
#nur relevante Variablen im Datensatz lassen
Licor_short <-data.frame(Licor_data[ ,c("sample", "Species", "Treatment", "Day",
                                        "Slot", "A", "E", "gsw")])
#Gruppierungsvariable erstellen um alle 8 Behandlungsgruppen zu unterscheiden
Licor_short$group <- paste(Licor_short$sample,
                           Licor_short$Day,
                           Licor_short$Treatment,
                           Licor_short$Slot,
                           sep = "_")

Licor_short <- Licor_short %>% 
  slice(-1) %>%     # erste Reihe die die Einheiten enthält löschen und Datene in numerische Variablenumwandeln
  mutate_at(vars(A:gsw), as.numeric)

#selbe Gruppierung für wp Datensatz einführen
wp_height$group <-  paste(wp_height$TreeID,
                          wp_height$Day,
                          wp_height$Treatment,
                          wp_height$Slot,
                          sep = "_")

#Vorebereitung fürs Zusammenführen
wp_height <- wp_height %>% 
  mutate_at(vars(Water_Potential_Mpa:CRI1), as.numeric) %>%
  select( -Day, -Treatment, -Slot, -Species)

#Zusammenführen
data_all <- Licor_short %>%
  left_join(wp_height, by = "group")

#Gruppierung als Vorbereitung der Mittelung zwischen Vormittag und Nachmittag
data_all$group3 <- paste(data_all$sample, data_all$Species, data_all$Day,
                         data_all$Treatment, sep = "_")


#Mittelwertbildung zwischen Vormittag und Nachmittag
data_all_collapsed <- data_all %>%
  group_by(group3) %>%
  summarise(
    across(where(is.numeric), ~ mean(.x, na.rm = TRUE)),
    across(where(~ !is.numeric(.x)), ~ first(.x)),
    .groups = "drop"
  )


#tugorpotential berechnen
data_all_collapsed$tugor <- data_all_collapsed$Water_Potential_Mpa - data_all_collapsed$osmotic_potential_MPa

#Vorzeichenwechsel bei Wasserpotential
#data_all_collapsed$Water_Potential_Mpa <- data_all_collapsed$Water_Potential_Mpa 

#Vorberitung um die Datensätze über gemeinsame Gruppe zusammenzuführen (osmo datensatz unterscheidet nicht zwischen vormittag und nachmittag, deshalb wurden die anderen Daten tagesweise gemittelt)
osmo$group3 <- paste(osmo$TreeID, osmo$Species, osmo$Day, osmo$Treatment, sep = "_")

osmo <- osmo %>%
  mutate_at(vars(osmotic_potential_mmol.kg:osmotic_potential_MPa), as.numeric) %>%
  select( -Day, -Treatment, -Species, -TreeID)

#Zusammenführung
data_all_collapsed <- data_all_collapsed %>%
  left_join(osmo, by = "group3")


#PCA ausführen mit ausgewählten Variablen
pca_collapsed <- prcomp(data_all_collapsed[ , c("A", "E", "gsw", "Water_Potential_Mpa", "osmotic_potential_mmol.kg", "tugor")], scale. = TRUE)

#der mittlere Abstand der Individuen der Tanne zum Ursprung des PCA Plots ist kleiner als der der Eiche ->anisohydrische strategie der Eiche = Variablere Messwerte 
distances <- sqrt(pca_collapsed$x[, "PC1"]^2 + pca_collapsed$x[, "PC2"]^2)
data_all_collapsed$distance <- distances
species_distances <- aggregate(distance ~ Species, data = data_all_collapsed, FUN = mean)



#Plotpunkte aus der PCA an den Datensatz anhängen
data_all_collapsed <- cbind(data_all_collapsed, pca_collapsed$x)
colnames(data_all_collapsed)[22:26] <- c("PC1co", "PC2co", "PC3co", "PC4co", "PC5co")
data_all_collapsed <- cbind(data_all_collapsed, pca_collapsed$rotation) #Fehler: wiederholt rotation 8x bis die Länge der des restlichen dataframes entspricht 
colnames(data_all_collapsed)[27:31] <- c("PC1lo", "PC2lo", "PC3lo", "PC4lo", "PC5lo")

loadings <- as.data.frame(pca_collapsed$rotation)
rownames(loadings) <- c("A[net]", "E", "G[s]", "Water~potential", "Osmotic~potential" )

#Variable der Ladungspfeile für den PCA Biplor erstellen
loadings$label_x <- loadings$PC1 * 5.5
loadings$label_y <- loadings$PC2 * 5.5

# Für die Pfeile, die sich überlappen (z.B. "gsw" und "E"), leicht verschieben
loadings$label_x[rownames(loadings) == "gsw"] <- loadings$label_x[rownames(loadings) == "gsw"] + 0.3
loadings$label_y[rownames(loadings) == "gsw"] <- loadings$label_y[rownames(loadings) == "gsw"] + 0.2

loadings$label_x[rownames(loadings) == "E"] <- loadings$label_x[rownames(loadings) == "E"] - 0.3
loadings$label_y[rownames(loadings) == "E"] <- loadings$label_y[rownames(loadings) == "E"] - 0.2

#Füllvariable definieren
data_all_collapsed$fill_var <- ifelse(
  data_all_collapsed$Treatment == "Drought",
  as.character(data_all_collapsed$Species),  
  "white"                                    
)

#Farben für die unterschiedlichen Arten definieren
species_colors <- c("Abies alba" = "darkorchid", "Quercus petraea" = "darkolivegreen2")

#Varianzen für Achsenbeschriftung erstellen
variance_explained <- summary(pca_collapsed)$importance[2, ] * 100
pc1_var <- round(variance_explained[1], 1)
pc2_var <- round(variance_explained[2], 1)

#plotten gruppiert nach Art, Treatment und Messtag
first_pca_plot <- ggplot(data = data_all_collapsed) +
  geom_point(aes(x = PC1co,
                 y = PC2co,
                 color = Species,
                 shape = Day,
                 fill = fill_var),
             size = 4,
             stroke = 1.2
  ) +
  
  scale_shape_manual(values = c(21, 24)) +
  
  scale_color_manual(values = species_colors,
                     labels = c(
                       expression(italic("Abies alba")),
                       expression(italic("Quercus petraea"))
                     ),                     ) +
  
  scale_fill_manual(
    name = "Treatment",
    values = c(species_colors, "white" = "white"),
    breaks = c("Abies alba", "white"),  # Nur diese zwei in der Legende zeigen
    labels = c("Drought", "Control")    # Mit passenden Labels
  ) +
  
  guides(
    color = guide_legend(order = 1),
    fill = guide_legend(
      order = 2,
      override.aes = list(
        shape = 22,           # Rechteck-Symbol
        color = "black",
        fill = c("black", "white"),
        size = 4
      )
    ),
    shape = guide_legend(order = 3)
  ) +
  
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  
  geom_segment(data = loadings, aes(x = 0, y = 0, xend = PC1 * 5 , yend = PC2 * 5),
               arrow = arrow(length = unit(0.25, "cm")),
               color = "black") +
  geom_text(
    data = loadings,
    aes(x = label_x, y = label_y, label = rownames(loadings)),
    size = 4,
    fontface = "bold",
    parse = TRUE
  ) +
  labs(
    x = paste0("PC1 (", pc1_var, "%)"),
    y = paste0("PC2 (", pc2_var, "%)")
  ) +
  theme_minimal()


first_pca_plot
#speichern
ggsave(filename = "Outputs/first_pca_plot.png", 
       plot = first_pca_plot, 
       height = 5, width = 10)


#Korrelation aller variablen ----
#hier wird noch eine Korrelationsmatrix erstellt
library(corrplot)
cor_matrix <- cor(data_all_collapsed[ , c("A", "E", "gsw", "Water_Potential_Mpa",
                                          "osmotic_potential_MPa")])

colnames(cor_matrix) <- c("A[net]", "E", "G[s]", "Water potential", "Osmotic potential" )
rownames(cor_matrix) <- c("A[net]", "E", "G[s]", "Water potential", "Osmotic potential" )

round(cor_matrix, 2)

cor_plot <- corrplot(cor_matrix,
         method = "color",
         type = "upper",
         order = "hclust",
         tl.cex = 0.8,
         addCoef.col = "black")

cor_plot

png("cor_matrix.png",
    width = 10, 
    height = 5, 
    units = "in",
    res = 300)

corrplot(cor_matrix,
         method = "color",
         type = "upper",
         order = "hclust",
         tl.cex = 0.8,
         addCoef.col = "black")

cor.test(data_all$Water_Potential_Mpa, data_all$A)
cor(data_all_collapsed$Water_Potential_Mpa, data_all_collapsed$A)

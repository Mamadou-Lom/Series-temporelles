# ==============================================================================
# Analyse de séries temporelles sur des données
# agricoles relatives à la collecte hebdomadaire de lait de vache, 
# de lait de brebis et de lait de chèvre.
# ==============================================================================
# Auteurs :
# Ndiaye Mame Laye
# Lom Mamadou Hamady
# Dabo Abdou Khadre
# Oseni Morade
# Ndeye Aida Diongue

# Date : 18/12/2025
#
# Source des données : FranceAgriMer
# ==============================================================================
# ==============================================================================
# 1. IMPORTATION DES LIBRAIRIES
# ==============================================================================

library(tidyverse)
library(readxl)
library(fable)
library(tsibble) # yearmonth()
library(ggtext) # element_markdown()
library(feasts) # Pour diagramme des saisonnalités

# ==============================================================================
#                                 MISSION 3
# ==============================================================================

#----------partie 1 : -------------------------------------------------------------
# Proposer `a l’aide de la librairie ggplot2 une représentation visuelle des trois chronogrammes.
# ---------------------------------------------------------------------------------

# Importation des données

laitdataset <- readRDS("../Data/laitdataset.rds") 
head(laitdataset)
tail(laitdataset)

# Transformation au format long pour faciliter l'affichage avec ggplot
lait_long <- laitdataset %>%
  pivot_longer(
    cols = c(Brebis, Chèvre , Vache), 
    names_to = "Type_Lait", 
    values_to = "Indice"
  )

head(lait_long, 15)

# 1. Préparation des données (Format Long + Conversion Date pour l'axe)
# On convertit 'Date' (qui est en format week) en format Date standard (as.Date)
# pour pouvoir utiliser scale_x_date et avoir "2009-01"

lait_plot_data <- laitdataset |> 
  pivot_longer(
    cols = c(Brebis, Chèvre, Vache), 
    names_to = "Type", 
    values_to = "Indice"
  ) |> 
  mutate(Date_plot = as.Date(Date)) 

# 2. Le Graphique 
ggplot(data = lait_plot_data, aes(x = Date_plot, y = Indice, color = Type)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ Type,  ncol = 3) +
  scale_color_manual(values = c(
    "Brebis" = "navy",
    "Chèvre" = "red",
    "Vache" = "darkgreen"
  )) +
  scale_x_date(
    date_labels = "%Y-%m",    # Format Année-Mois
    date_breaks = "4 years"   # Un label tous les 4 ans environ pour ne pas surcharger
  ) +
  labs(
    title = "Chronogrammes des indices de collecte selon le type de lait",
    subtitle = "(Base 100 sur la moyenne des collectes hebdomadaires en 2018)",
    x = "Période : Semaine 1 en 2009 - Semaine 38 en 2025",
    y = "Indice",
    caption = c("BUT Science des Données - Lisieux", "Auteur : Diongue-Lom-Dabo-Oseni-Ndiaye")
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    plot.title = element_text(
      face = "bold",
      size = 13,
      hjust = 0.5
    ),
    plot.subtitle = element_text(
      face = "bold",
      size = 10,
      hjust = 0.5,
      color = "chocolate4" 
    ),
    strip.background = element_rect(fill = "lightgrey"),
    strip.text = element_text(
      face = "bold",
      size = 10,
      color = "black"
    ),
    axis.text.x = element_text(
      angle = 0,
      size = 7
    ),
    axis.text.y = element_text(
      size = 7
    ),
    axis.title = element_text(
      face = "bold",
      size = 10
    ),
    axis.title.x = element_text( 
      face = "bold",
      margin = margin(t = 10)
    ),
    plot.caption = element_text(
      color = "purple4",
      face = "bold",
      hjust = c(0,1), 
      size = 8,
      margin = margin(t = 10)
    ),
    panel.spacing = unit(0.6, "lines")
  )

# -------------------------------------------------------
# ----------partie 2 : -----------------------------------
# --------------------------------------------------------



# 1. Préparation des données (Période 2018-2025)
lait_tendance_final <- laitdataset %>%
  filter(year(Date) >= 2018 & year(Date) <= 2025) %>%
  pivot_longer(
    cols = c(Vache, Brebis, Chèvre), 
    names_to = "Type", 
    values_to = "Indice"
  ) %>%
  mutate(Date_plot = as.Date(Date))

# 2. Le Graphique 
ggplot(data = lait_tendance_final, aes(x = Date_plot, y = Indice, color = Type)) +
  geom_line(linewidth = 0.8) +
  geom_smooth(method = "loess", span = 1, color = "grey40", se = FALSE, linewidth = 1.2) +
  facet_wrap(~ Type,  ncol = 3) +
  scale_color_manual(values = c(
    "Brebis" = "navy",
    "Chèvre" = "red",
    "Vache" = "darkgreen"
  )) +
  scale_x_date(
    date_breaks = "2 years",  # Une date tous les 2 ans
    date_labels = "%Y-%m"     # Format Année-Mois
  ) +
  labs(
    title = "Chronogrammes des indices de collecte selon le type de lait",
    subtitle = "(Base 100 sur la moyenne des collectes hebdomadaires en 2018)",
    x = "Période : Semaine 1 en 2018 - Semaine 38 en 2025",
    y = "Indice",
    caption = c("BUT Science des Données - Lisieux", "Auteur : Diongue-Lom-Dabo-Oseni-Ndiaye")
  ) +
  theme_bw() + 
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(face = "bold", size = 10, hjust = 0.5, color = "purple"), 
    strip.background = element_rect(fill = "lightgrey"),
    strip.text = element_text(face = "bold", size = 10, color = "black"),
    axis.text.x = element_text(angle = 0, size = 8), # Horizontal (angle 0)
    axis.text.y = element_text(size = 8),
    axis.title = element_text(face = "bold", size = 10),
    axis.title.x = element_text(face = "bold", margin = margin(t = 10)),
    plot.caption = element_text(color = "purple4", face = "bold", hjust = c(0,1), size = 8, margin = margin(t = 10)),
    panel.spacing = unit(0.5, "lines")
  )
# -------------------------------------------------------------------------

#----------partie 3 : -----------------------------------

#A l’aide de la librairie feasts, creer un diagramme des saisonnalites.

# -------------------------------------------------------------------------
# On reprend l'objet de l'étape précédente

lait_tendance_final %>%
  as_tsibble(key = Type, index = Date) %>% 
  gg_season(y = Indice, labels = "both") + 
  
  facet_grid(rows = vars(Type), scales = "free_y") + 
  
  labs(
    title = "Diagramme des saisonnalités des indices de collecte selon le type de lait",
    subtitle = "(Base 100 sur la moyenne des collectes hebdomadaires en 2018)",
    y = "Indice",
    x = "Période : Semaine 1 en 2018 - Semaine 38 en 2025",
    caption = c("BUT Science des Données - Lisieux", "Auteur : Diongue-Lom-Dabo-Oseni-Ndiaye")
  ) +
  
  theme_bw() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(face = "bold", size = 10, hjust = 0.5, color = "purple"),
    strip.background = element_rect(fill = "lightgrey"),
    strip.text = element_text(face = "bold", size = 10, color = "black"),
    axis.title.y = element_text(face = "bold", size = 10),
    plot.caption = element_text(color = "purple4", face = "bold", hjust = c(0,1), size = 8, margin = margin(t = 10))
  )

# ==============================================================================
#                                 MISSION 4
# ==============================================================================

# Sélection de la période concernée (2018 - 2025)
laitdataset |> 
  filter(year(Date) >= 2018) -> laitdataset_2018   # On garde uniquement les données à partir de 2018

## -------- Model Vache -------

model_vache = laitdataset_2018 |> 
  model(TSLM(Vache ~ trend()))   # Modèle linéaire de série temporelle avec tendance pour la variable Vache

report(model_vache)  # Affiche le résumé statistique du modèle

# Graphique pour la Vache
model_vache |> 
  augment() |>                      # Ajoute .fitted et .resid au dataset
  mutate(Date = as.Date(Date)) |>   # S'assure que Date est bien au format Date
  ggplot(aes(x = Date, y = Vache)) +  # Initialise le graphique
  geom_line(aes(colour = "0"), linewidth = 1.2) +  # Série observée
  geom_smooth(aes(y = Vache, colour = "1"),
              method = "loess", linewidth = 1.2, se = FALSE) +  # Lissage LOESS
  geom_line(aes(y = .fitted, colour = "2"), linewidth = 1.2) +  # Tendance du modèle
  scale_colour_manual(name = "",
                      labels = c("0","1","2"),
                      values = c("forestgreen","grey","purple3")) +  # Couleurs personnalisées
  theme_bw() +  # Thème noir et blanc
  theme(plot.title = element_text(hjust = 0.5, size = 15, colour = "black",
                                  face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(hjust = 0.5, colour = "purple2",
                                     size = 10, margin = margin(b = 10)),
        plot.caption = element_text(hjust = c(0,1), colour = "purple4",
                                    face = "bold"),
        axis.title.x = element_text(margin = margin(t = 20), face = "bold"),
        axis.title.y = element_text(margin = margin(r = 5), face = "bold"),
        legend.position = "none") +  # On masque la légende
  labs(title = "Evolution de l'indice de collecte de lait de Vache avec la tendance",
       subtitle = "(Base de 100 sur la moyenne des collectes hebdomadaires en 2018)",
       x = "Période : Semaine 1 en 2018 - Semaine 38 en 2025",
       y = "Indice",
       caption = c("BUT Science des Données - Lisieux",
                   "Auteurs : Oseni-Lom-Dabo-Ndiaye-Diongue")) +
  scale_x_date(date_labels = "%Y-%b", date_breaks = "1 year",
               limits = c(as.Date("2018-01-01"), as.Date("2025-12-31")))  # Axe temporel

## -------- Model Brebis ------

model_brebis = laitdataset_2018 |> 
  model(TSLM(Brebis ~ trend()))   # Modèle TSLM pour la série Brebis

report(model_brebis)  # Résumé du modèle

# Graphique pour la Brebis
model_brebis |> 
  augment() |> 
  mutate(Date = as.Date(Date)) |> 
  ggplot(aes(x = Date, y = Brebis)) +
  geom_line(aes(colour = "0"), linewidth = 1.2) +  # Série observée
  geom_smooth(aes(y = Brebis, colour = "1"),
              method = "loess", linewidth = 1.2, se = FALSE) +  # Lissage LOESS
  geom_line(aes(y = .fitted, colour = "2"), linewidth = 1.2) +  # Tendance
  scale_colour_manual(name = "",
                      labels = c("0","1","2"),
                      values = c("navy","grey","purple3")) +  # Couleurs
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, size = 15, colour = "black",
                                  face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(hjust = 0.5, colour = "purple2",
                                     size = 10, margin = margin(b = 10)),
        plot.caption = element_text(hjust = c(0,1), colour = "purple4",
                                    face = "bold"),
        axis.title.x = element_text(margin = margin(t = 20), face = "bold"),
        axis.title.y = element_text(margin = margin(r = 5), face = "bold"),
        legend.position = "none") +
  labs(title = "Evolution de l'indice de collecte de lait de Brebis avec la tendance",
       subtitle = "(Base de 100 sur la moyenne des collectes hebdomadaires en 2018)",
       x = "Période : Semaine 1 en 2018 - Semaine 38 en 2025",
       y = "Indice",
       caption = c("BUT Science des Données - Lisieux",
                   "Auteurs : Oseni-Lom-Dabo-Ndiaye-Diongue")) +
  scale_x_date(date_labels = "%Y-%b", date_breaks = "1 year",
               limits = c(as.Date("2018-01-01"), as.Date("2025-12-31")))

## -------- Model Chèvre -------

model_chevre = laitdataset_2018 |> 
  model(TSLM(Chèvre ~ trend()))   # Modèle TSLM pour la série Chèvre

report(model_chevre)  # Résumé du modèle

# Graphique pour la Chèvre
model_chevre |> 
  augment() |> 
  mutate(Date = as.Date(Date)) |> 
  ggplot(aes(x = Date, y = Chèvre)) +
  geom_line(aes(colour = "0"), linewidth = 1.2) +  # Série observée
  geom_smooth(aes(y = Chèvre, colour = "1"),
              method = "loess", linewidth = 1.2, se = FALSE) +  # Lissage LOESS
  geom_line(aes(y = .fitted, colour = "2"), linewidth = 1.2) +  # Tendance
  scale_colour_manual(name = "",
                      labels = c("0","1","2"),
                      values = c("red","grey","purple3")) +  # Couleurs
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, size = 15, colour = "black",
                                  face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(hjust = 0.5, colour = "purple2",
                                     size = 10, margin = margin(b = 10)),
        plot.caption = element_text(hjust = c(0,1), colour = "purple4",
                                    face = "bold"),
        axis.title.x = element_text(margin = margin(t = 20), face = "bold"),
        axis.title.y = element_text(margin = margin(r = 5), face = "bold"),
        legend.position = "none") +
  labs(title = "Evolution de l'indice de collecte de lait de Chèvre avec la tendance",
       subtitle = "(Base de 100 sur la moyenne des collectes hebdomadaires en 2018)",
       x = "Période : Semaine 1 en 2018 - Semaine 38 en 2025",
       y = "Indice",
       caption = c("BUT Science des Données - Lisieux",
                   "Auteurs : Oseni-Lom-Dabo-Ndiaye-Diongue")) +
  scale_x_date(date_labels = "%Y-%b", date_breaks = "1 year",
               limits = c(as.Date("2018-01-01"), as.Date("2025-12-31")))

# ==============================================================================
#                                 MISSION 5
# ==============================================================================

#-----Modélisation de la tendance et de la saisonalité-----#

#------------ Pour brebis ------------#
# Modèle
#On'a vu que pour chévre c'est le modéle constant avec saisonnalité qui est adequat

options(contrasts = c("contr.sum", "contr.poly"))

TSLM_brebis_saison <- laitdataset |>
  model(
    Brebis_saison = TSLM(
      Brebis ~ 1 + season(period = 52)  # Modèle constant + effet saisonnier
    )
  )

# Affichage du résumé du modèle (coefficients, tests, qualité d’ajustement)
report(TSLM_brebis_saison)

#------------ Graphique ------------#

# Ajout des valeurs ajustées du modèle aux données
fitted_brebis <- TSLM_brebis_saison |>
  augment()

# Nuage de points entre valeurs ajustées et valeurs observées
# permettant d’évaluer visuellement la qualité d’ajustement
ggplot(fitted_brebis, aes(x = .fitted, y = Brebis)) +
  geom_point(color = "darkblue", size = 1.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linewidth = 1) +
  labs(
    title = "Nuage de dispersion des indices bruts selon les indices ajustées",
    subtitle = "Collecte de lait des Brebis - Période 2018 - 2025",
    x = "Indices ajustées",
    y = "Indices brutes",
    caption = c("BUT Science des Données - Lisieux", "Auteurs:Lom-Ndiaye-Dabo-Oseni-Diongue")
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(color = "purple4", hjust = 0.5),
    axis.title = element_text(face = "bold"),
    plot.caption = element_text(size = 9, hjust = c(0,1), colour = "purple4")
  )

#------------ Pour chèvre ------------#
# Modèle
#On'a vu que pour chévre c'est le modéle constant avec saisonnalité qui est adequat

TSLM_chevre_saison <- laitdataset |>
  filter(year(Date) >= 2018) |>  # Restriction à partir de 2018
  model(
    Chevre_saison = TSLM(
      Chèvre ~ 1 + season(period = 52)  # Modèle constant + saisonnalité
    )
  )

# Affichage du résumé du modèle
report(TSLM_chevre_saison)

#------------ Graphique ------------#

# Ajout des valeurs ajustées du modèle
fitted_chevre <- TSLM_chevre_saison |>
  augment()

# Nuage de dispersion entre valeurs ajustées et observées
ggplot(fitted_chevre, aes(x = .fitted, y = Chèvre)) +
  geom_point(color = "red3", size = 1.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linewidth = 1) +
  labs(
    title = "Nuage de dispersion des indices bruts selon les indices ajustées",
    subtitle = "Collecte de lait de chèvre - Période 2018 - 2025",
    x = "Indices ajustées",
    y = "Indices brutes",
    caption = c("BUT Science des Données - Lisieux", "Auteurs:Lom-Ndiaye-Dabo-Oseni-Diongue")
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(color = "purple4", hjust = 0.5),
    axis.title = element_text(face = "bold"),
    plot.caption = element_text(size = 9, hjust = c(0,1), colour = "purple4")
  )

#------------ Pour vache ------------#
# Modèle
#On'a vu que pour chévre c'est le modéle additif avec tendance et saisonnalité qui est adequat

TSLM_vache_saison <- laitdataset |>
  filter(year(Date) >= 2018) |>  # Restriction à partir de 2018
  model(
    Vache_saison = TSLM(
      Vache ~ trend() + season(period = 52)  # Tendance + saisonnalité
    )
  )

# Affichage du résumé du modèle
report(TSLM_vache_saison)

#------------ Graphique ------------#

# Ajout des valeurs ajustées du modèle
fitted_vache <- TSLM_vache_saison |>
  augment()

# Nuage de dispersion entre valeurs ajustées et valeurs observées
ggplot(fitted_vache, aes(x = .fitted, y = Vache)) +
  geom_point(color = "green4", size = 1.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linewidth = 1) +
  labs(
    title = "Nuage de dispersion des indices bruts selon les indices ajustées",
    subtitle = "Collecte de lait de vache - Période 2018 - 2025",
    x = "Indices ajustées",
    y = "Indices brutes",
    caption = c("BUT Science des Données - Lisieux", "Auteurs:Lom-Ndiaye-Dabo-Oseni-Diongue")
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(color = "purple4", hjust = 0.5),
    axis.title = element_text(face = "bold"),
    plot.caption = element_text(size = 9, hjust = c(0,1), colour = "purple4")
  )
# ==============================================================================
#                                 MISSION 6
# ==============================================================================

############################################################
# PRÉVISION SUR 3 ANS – SÉRIE VACHE
############################################################

vache_ts <- laitdataset |>
  select(Date, Vache) |>                          # On ne garde que les colonnes Date et Vache
  filter(Date >= yearweek(x = "2018 W01")) |>     # On filtre à partir de la semaine 1 de 2018
  as_tsibble(index = Date)                        # Conversion en tsibble avec Date comme index temporel

fit_vache <- vache_ts |> 
  model(
    TSLM(Vache ~ trend() + season())              # Modèle TSLM avec tendance + saisonnalité pour Vache
  )

fc_vache <- fit_vache |> 
  forecast(h = 156)                               # Prévision sur 156 périodes (≈ 3 ans si hebdo)

autoplot(fc_vache, vache_ts) +                    # Graphique des prévisions avec la série observée
  theme_minimal() +                               # Thème minimaliste
  theme(plot.title = element_text(hjust = 0.5,
                                  size = 15,
                                  colour = "black",
                                  face = "bold",
                                  margin = margin(b = 10)),
        plot.subtitle = element_markdown(hjust = 0.5,
                                         colour = "purple",
                                         size = 10,
                                         margin = margin(b = 10)),
        plot.caption = element_text(hjust = c(0,1),
                                    colour = "purple4",
                                    face = "bold"),
        axis.title.x = element_text(margin = margin(t = 20),
                                    face = "bold"),
        axis.title.y = element_text(margin = margin(r = 20),
                                    face = "bold"),
        panel.grid.major = element_line(color = "grey92"),
        panel.grid.minor = element_line(color = "grey92"),
        legend.position = "bottom") +             # Légende en bas
  labs(title = paste0("Prévision sur 3 ans de l'indice de production du lait de Vache"),
       subtitle = paste0("Collecte de lait de Vache"),
       x = "Période 2018 - 2025",
       y = "Indices brutes",
       caption = c("BUT Science des Données - Lisieux",
                   "Auteur : Diongue-Lom-Dabo-Oseni-Ndiaye"))


############################################################
# PRÉVISION SUR 3 ANS – SÉRIE BREBIS
############################################################

brebis_ts <- laitdataset |>
  select(Date, Brebis) |>                         # On ne garde que Date et Brebis
  filter(Date >= yearweek(x = "2018 W01")) |>     # Filtre à partir de 2018 Semaine 1
  as_tsibble(index = Date)                        # tsibble indexée par Date

fit_brebis <- brebis_ts |> 
  model(
    TSLM(Brebis ~ trend() + season())             # Modèle TSLM avec tendance + saisonnalité pour Brebis
  )

fc_brebis <- fit_brebis |> 
  forecast(h = 156)                               # Prévision sur 3 ans (156 semaines)

autoplot(fc_brebis, brebis_ts) +                  # Graphique des prévisions + série observée
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5,
                                  size = 15,
                                  colour = "black",
                                  face = "bold",
                                  margin = margin(b = 10)),
        plot.subtitle = element_markdown(hjust = 0.5,
                                         colour = "purple",
                                         size = 10,
                                         margin = margin(b = 10)),
        plot.caption = element_text(hjust = c(0,1),
                                    colour = "purple4",
                                    face = "bold"),
        axis.title.x = element_text(margin = margin(t = 20),
                                    face = "bold"),
        axis.title.y = element_text(margin = margin(r = 20),
                                    face = "bold"),
        panel.grid.major = element_line(color = "grey92"),
        panel.grid.minor = element_line(color = "grey92"),
        legend.position = "bottom") +
  labs(title = paste0("Prévision sur 3 ans de l'indice de production du lait de Brebis"),
       subtitle = paste0("Collecte de lait de Brebis"),
       x = "Période 2018 - 2025",
       y = "Indices brutes",
       caption = c("BUT Science des Données - Lisieux",
                   "Auteur : Diongue-Lom-Dabo-Oseni-Ndiaye"))


############################################################
# PRÉVISION SUR 3 ANS – SÉRIE CHÈVRE
############################################################

chevre_ts <- laitdataset |>
  select(Date, Chèvre) |>                         # On ne garde que Date et Chèvre
  filter(Date >= yearweek(x = "2018 W01")) |>     # Filtre à partir de 2018 Semaine 1
  as_tsibble(index = Date)                        # tsibble indexée par Date

fit_chevre <- chevre_ts |> 
  model(
    TSLM(Chèvre ~ trend() + season())             # Modèle TSLM avec tendance + saisonnalité pour Chèvre
  )

fc_chevre <- fit_chevre |> 
  forecast(h = 156)                               # Prévision sur 3 ans

autoplot(fc_chevre, chevre_ts) +                  # Graphique des prévisions + série observée
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5,
                                  size = 15,
                                  colour = "black",
                                  face = "bold",
                                  margin = margin(b = 10)),
        plot.subtitle = element_markdown)













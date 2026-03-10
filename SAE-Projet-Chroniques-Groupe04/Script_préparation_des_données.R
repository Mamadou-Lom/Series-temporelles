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
# MISSION 1 : Préparation des données
# ==============================================================================

# 1. IMPORTATION DES LIBRAIRIES
# ------------------------------------------------------------------------------
# tsibble   : pour manipuler des séries temporelles au format "tidy"
# tidyverse : pour la manipulation de données (dplyr, stringr, etc.)
# readxl    : pour lire des fichiers Excel
library(tsibble)
library(tidyverse)
library(readxl)


# 2. LECTURE DES DONNÉES BRUTES
# ------------------------------------------------------------------------------
# On lit les fichiers Excel contenant les collectes hebdomadaires
# de lait de vache, de brebis et de chèvre.

Vache <- read_xlsx(path = "../Data/SCR-LAI-CollHebdoVache-A25.xls",
                   sheet = 1,
                   col_names = TRUE,
                   range = "A5:C878")   # on ignore les premières lignes d'en-tête

Brebis <- read_xlsx(path = "../Data/SCR-LAI-CollHebdoBrebis-A25.xls",
                    sheet = 1,
                    col_names = TRUE,
                    range = "A5:C408")

Chevre <- read_xls(path = "../Data/SCR-LAI-CollHebdoChevre-A25.xls",
                   sheet = 1,
                   col_names = TRUE,
                   range = "A5:C721")


# 3. PRÉPARATION DES DONNÉES
# ------------------------------------------------------------------------------
# Objectif : obtenir un tableau propre avec Année, Semaine, Vache, Brebis, Chèvre,
# puis créer une variable Date au format "yearweek" pour la tsibble.

# --- Table Vache : nettoyage de la variable Collecte et renommage en Vache ----
Vache |>
  mutate(
    Vache = Collecte |>
      str_replace(",", ".") |>   # remplace les virgules par des points (format décimal)
      str_trim() |>              # enlève les espaces en trop
      na_if("") |>               # transforme les chaînes vides en NA
      as.numeric()               # convertit en numérique
  ) |>
  select(Année, Semaine, Vache) -> Vache   # on garde seulement les colonnes utiles

# --- Table Chèvre : simple renommage de Collecte en Chèvre --------------------
Chevre |>
  mutate(Chèvre = Collecte) |>             # on renomme la variable de collecte
  select(Année, Semaine, Chèvre) -> Chevre # on garde Année, Semaine, Chèvre

# --- Table Brebis : simple renommage de Collecte en Brebis --------------------
Brebis |>
  mutate(Brebis = Collecte) |>             # on renomme la variable de collecte
  select(Année, Semaine, Brebis) -> Brebis # on garde Année, Semaine, Brebis


# 4. FUSION DES TABLES
# ------------------------------------------------------------------------------
# On fusionne les trois tables sur les clés communes : Année et Semaine.
# Résultat : un tableau avec Année, Semaine, Vache, Chèvre, Brebis.

workdataset <- Vache |>
  left_join(Chevre, by = c("Année", "Semaine")) |>
  left_join(Brebis, by = c("Année", "Semaine"))


# 5. CRÉATION DE LA VARIABLE DATE ET CONVERSION EN TSIBBLE
# ------------------------------------------------------------------------------
# On crée une variable Date au format "yearweek" à partir de Année et Semaine.
# Puis on sélectionne seulement Date et les trois séries, et on convertit en tsibble.

workdataset |>
  mutate(
    # On construit une chaîne du type "2018 W05" puis on la convertit en yearweek
    Date = yearweek(paste0(Année, " W", sprintf("%02d", Semaine)))
  ) |>
  select(Date, Brebis, Chèvre, Vache) |>   # on garde uniquement ce qui est utile
  as_tsibble(index = Date) -> workdataset  # on définit Date comme index temporel


# ==============================================================================
# MISSION 2 : Rebasage des séries (base 100 en 2018)
# ==============================================================================

# 1. CALCUL DES MOYENNES 2018 POUR VACHE ET CHÈVRE
# ------------------------------------------------------------------------------
# On filtre les données pour l'année 2018, puis on calcule la moyenne annuelle
# de la collecte pour Vache et Chèvre. Ces moyennes serviront de base 100.

data_2018 <- workdataset |> filter(year(Date) == 2018)

moy_chevre_2018 <- mean(data_2018$Chèvre, na.rm = TRUE)  # moyenne chèvre 2018
moy_chevre_2018

moy_vache_2018 <- mean(data_2018$Vache, na.rm = TRUE)    # moyenne vache 2018
moy_vache_2018


# 2. REBASAGE DES INDICES
# ------------------------------------------------------------------------------
# On transforme les séries Vache et Chèvre en indices base 100,
# où 100 correspond à la moyenne de l'année 2018.
# Formule : valeur_rebasée = valeur_observée * 100 / moyenne_2018

finalworkdataset <- workdataset |>
  mutate(
    Vache  = Vache  * 100 / moy_vache_2018,
    Chèvre = Chèvre * 100 / moy_chevre_2018
    # Brebis n'est pas rebasée ici, mais on pourrait le faire de la même façon
  )

# On affiche les objets pour vérifier
workdataset        # données originales (non rebasées)
finalworkdataset   # données rebasées
tail(finalworkdataset)  # aperçu des dernières lignes


# 3. ENREGISTREMENT DE L’OBJET EN RDS
# ------------------------------------------------------------------------------
# On sauvegarde l'objet finalworkdataset dans un fichier .rds.
# Cela permet de le recharger plus tard avec readRDS() sans refaire tout le traitement.

saveRDS(finalworkdataset, file = "../Data/laitdataset.rds")

# Fait de même que précédemment : on conserve l'objet dans son état final.

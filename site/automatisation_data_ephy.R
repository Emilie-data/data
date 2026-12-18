# Modification des donnÃ©es sources de EPHY pour le rendre lisible pour le site BiocontrÃ´le
#-----------------------------------------------------------------------------------------
# Appel des packages
suppressPackageStartupMessages({
  library(tidyverse)
  library(jsonlite)
  library(stringi)
  library(writexl)
})

# Import des donnÃ©es
setwd("https://raw.githubusercontent.com/biocontroledata/data/main/site/donnees")
  url_csv <- "https://raw.githubusercontent.com/biocontroledata/data/main/site/donnees/usages_des_produits_autorises_utf8.csv"
  data <- read_delim(url_csv, delim = ";", locale = locale(encoding = "UTF-8"), show_col_types = FALSE)
  select(where(~ !all(is.na(.x)))) %>%
  rename_with(~ str_replace_all(.x, " ", "_"))

# DÃ©finition des types de donnÃ©es (factor)
#summary(data)


# Filtrage selon les biocontrÃ´les
## CrÃ©ation des colonnes supplÃ©mentaires pour sÃ©parer les infos des mentions autorisÃ©es

data<-data %>% 
  mutate(biocontrole = if_else(str_detect(mentions_autorisees, regex("Liste biocontrÃ´le", ignore_case = TRUE)), "oui", "non"),
         agri_bio = if_else(str_detect(mentions_autorisees, regex("Utilisable en agriculture biologique", ignore_case = TRUE)), "oui", "non"),
         bio_amateur = if_else(str_detect(mentions_autorisees, regex("Production biologique amateur", ignore_case = TRUE)), "oui", "non"),
         jardins = if_else(str_detect(mentions_autorisees, regex("Emploi autorisÃ© dans les jardins", ignore_case = TRUE)),"oui","non"),
         faible_risque = if_else(str_detect(mentions_autorisees, regex("Produit Ã  faible risque", ignore_case = TRUE)), "oui", "non"))

## filtrage pour ne garder que les produits de biocontrole
data<-data %>% filter(biocontrole == "oui")

# SÃ©parer les usages

data<-data %>% 
  separate(col = identifiant_usage, into = c("culture","type_de_traitement", "cible"), sep = "\\*")

## Eclaircir les significations (Ã  complÃ©ter)

data<- data %>% 
  mutate(type_de_traitement = str_replace_all(type_de_traitement, "Trt.Part.Aer.", "Parties aÃ©riennes"),
         type_de_traitement = str_replace_all(type_de_traitement, "Trt Plants Boutures", "Bouturage"))

# Trier les cultures
## HomogÃ©neiser les noms

data<- data %>% 
  mutate(culture = str_replace_all(culture, "Petit fruit", "Petits fruits"),
         culture = str_replace_all(culture, "JEVI", "Jardins, Espaces verts et Infrastructures"))

## Ne garder que les cultures spÃ©cialisÃ©es. Comment faire sans appeler de ficher extÃ©rieur Ã  nouveau ? rÃ©ussir Ã  copier le contenu du tableau pour Ã§a
library(readxl)
correspondance_culture <- read_excel("//DiskStation/DonnÃ©es Est horticole/Essais/ESSAIS 2026/DRAAF BiocontrÃ´le/Guide biocontrÃ´le/DonnÃ©es EPHY/correspondance_culture.xlsx")
# culture<-correspondance_culture$Culture
# corres_culture <- as.data.frame(culture<-culture)

data<-data %>% 
  filter(culture %in% correspondance_culture$culture)

## Faire une colonne de regroupement des types de culture
data<- data %>% 
  left_join(correspondance_culture, by = "culture")

# Afficher une seule colonne avec la dose et l'unitÃ©
data <- data %>% 
  mutate(dose = str_c(dose_retenue, dose_retenue_unite, sep = " "))

#-------------------------------MATIERES ACTIVES--------------------------
# HomogÃ©nÃ©iser les noms de matiÃ¨res actives
## Faire un nouveau tableau avec une ligne par produit, sans usages, pour ensuite pouvoir avoir plusieurs lignes, une par substance active.

data_prod <- data %>% 
  select(numero_AMM, nom_produit, seconds_noms_commerciaux, titulaire, type_commercial, gamme_usage, 
         Substances_actives, fonctions, formulations, agri_bio, bio_amateur, jardins, faible_risque) %>% 
  distinct(nom_produit, .keep_all = TRUE)

## SÃ©parer les substances actives pour n'en garder qu'une par ligne (-> pls lignes par produit)
data_sa <- data_prod %>%
  mutate(id_ligne = row_number()) %>%
  separate_rows(Substances_actives, sep = "\\s*\\|\\s*") %>% 
  separate_rows(Substances_actives, sep = "\\s*\\+\\s*")

## homogÃ©neiser 
#Recherche pas mots clÃ©s
## Faudra extraire ce tableau en excel pour le bidouiller plus facilement puisque y a une SA par ligne
library(writexl)
#write_xlsx(data_sa, "data_substance_active_7.xlsx") # crÃ©er les mots clÃ©s via cet excel
## Supprimer les concentrations
data_sa <- data_sa %>%
  mutate(substance_sans_concentration = str_remove(Substances_actives,
                    "\\s+[0-9][0-9. ]*\\s*(g/L|g/kg|mg/diffuseur|g/piÃ¨ge|mg/L|UFC/g|Corps viraux/L|%|spores/g|spores/kg|OB/L|UFC/kg|UFC/L|UFC/mL|UI/g|UI/mg|particules virales/ÂµL|g/diffuseur|mg/Unite|mg/piege|mg/piÃ¨ge)$"))
### Supprimer les accents
data_sa <- data_sa %>% 
  mutate(substance = stringi::stri_trans_general(substance_sans_concentration, "Latin-ASCII"))

## Appel du tableau de correspondance
correspondance_sa <- read_excel("//DiskStation/DonnÃ©es Est horticole/Essais/ESSAIS 2026/DRAAF BiocontrÃ´le/Guide biocontrÃ´le/DonnÃ©es EPHY/correspondance_substance_active.xlsx")

## Nettoyage des espaces invisibles pour palier une erreur qui restait
nettoyer_substance <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "[\u00A0\u202F\u2007]", " ")
  x <- str_replace_all(x, "[\u200B\uFEFF]", "")
  x <- str_squish(x)
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x}

## Nettoyer les deux tableaux de la mÃªme faÃ§on
data_sa <- data_sa %>%
  mutate(substance = nettoyer_substance(substance))

correspondance_sa <- correspondance_sa %>%
  mutate(substance = nettoyer_substance(substance))

## Faire une colonne de regroupement des types de culture
data_sa<- data_sa %>% 
  left_join(correspondance_sa, by = "substance")
### Et hop ! des substances plus faciles Ã  lire, lissÃ©es malgrÃ© les erreurs d'Ã©criture -> colonne substance_lisse
#-----------------------------------------------------------------------------------------------

# SÃ©parer les fonctions
data<-data %>% 
  mutate(insecticide = if_else(str_detect(fonctions, regex("Insecticide", ignore_case = TRUE)), "oui", "non"),
         fongicide = if_else(str_detect(fonctions, regex("Fongicide", ignore_case = TRUE)), "oui", "non"),
         acaricide = if_else(str_detect(fonctions, regex("Acaricide", ignore_case = TRUE)), "oui", "non"),
         regulateur_croissance = if_else(str_detect(fonctions, regex("RÃ©gulateur de croissance", ignore_case = TRUE)),"oui","non"),
         subst_croiss = if_else(str_detect(fonctions, regex("Subst. Croiss.", ignore_case = TRUE)), "oui", "non"),
         inhib_germi = if_else(str_detect(fonctions, regex("Inhibiteur de germination", ignore_case = TRUE)), "oui", "non"),
         greffage_bouturage = if_else(str_detect(fonctions, regex("Greffage et bouturage", ignore_case = TRUE)), "oui", "non"),
         herbicide = if_else(str_detect(fonctions, regex("Herbicide", ignore_case = TRUE)), "oui", "non"),
         sdp = if_else(str_detect(fonctions, regex("Stimul. DÃ©f. Plantes - Maladies", ignore_case = TRUE)), "oui", "non"),
         pheromone = if_else(str_detect(fonctions, regex("Attractif phÃ©romone (confusion sexuelle)", ignore_case = TRUE)), "oui", "non"),
         molluscicide = if_else(str_detect(fonctions, regex("Molluscicide", ignore_case = TRUE)), "oui", "non"),
         repulsif = if_else(str_detect(fonctions, regex("RÃ©pulsif", ignore_case = TRUE)), "oui", "non"),
         nematicide = if_else(str_detect(fonctions, regex("NÃ©maticide", ignore_case = TRUE)), "oui", "non"),
         sdn = if_else(str_detect(fonctions, regex("Stimulateur des dÃ©fenses naturelles", ignore_case = TRUE)), "oui", "non"),
         virus = if_else(str_detect(fonctions, regex("Traitement des maladies Ã  virus et/ou mycoplasme", ignore_case = TRUE)), "oui", "non"))

# Ajouter un identifiant unique par ligne pour permettre un appel usage par usage (Ã©viter les bugs si doublon genre BBCH)
data<- data %>% 
  mutate(url_usage = row_number())


# Fin Exporter en JSON
dir.create("site", showWarnings = FALSE, recursive = TRUE)

write_xlsx(data, "site/data_ephy.xlsx")
write_xlsx(data_sa, "site/data_substances_actives.xlsx")
write_json(data, "site/data_ephy.json", dataframe = "rows", auto_unbox = TRUE, pretty = TRUE, na = "null")
write_json(data_sa, "site/data_substances_actives.json", dataframe = "rows", auto_unbox = TRUE, pretty = TRUE, na = "null")

# Modification des données sources de EPHY pour le rendre lisible pour le site Biocontrôle
#-----------------------------------------------------------------------------------------
# Appel des packages
library(tidyverse)
library(jsonlite)
library(stringi)

# Import des données
setwd("//DiskStation/Données Est horticole/Essais/ESSAIS 2026/DRAAF Biocontrôle/Guide biocontrôle/Données EPHY")
data <- read.csv("//DiskStation/Données Est horticole/Essais/ESSAIS 2026/DRAAF Biocontrôle/Guide biocontrôle/Données EPHY/usages_des_produits_autorises_utf8.csv", sep = ";", check.names = FALSE)
data <- data %>%
  select(where(~ !all(is.na(.x)))) %>%
  rename_with(~ str_replace_all(.x, " ", "_"))

# Définition des types de données (factor)
#summary(data)


# Filtrage selon les biocontrôles
## Création des colonnes supplémentaires pour séparer les infos des mentions autorisées

data<-data %>% 
  mutate(biocontrole = if_else(str_detect(mentions_autorisees, regex("Liste biocontrôle", ignore_case = TRUE)), "oui", "non"),
         agri_bio = if_else(str_detect(mentions_autorisees, regex("Utilisable en agriculture biologique", ignore_case = TRUE)), "oui", "non"),
         bio_amateur = if_else(str_detect(mentions_autorisees, regex("Production biologique amateur", ignore_case = TRUE)), "oui", "non"),
         jardins = if_else(str_detect(mentions_autorisees, regex("Emploi autorisé dans les jardins", ignore_case = TRUE)),"oui","non"),
         faible_risque = if_else(str_detect(mentions_autorisees, regex("Produit à faible risque", ignore_case = TRUE)), "oui", "non"))

## filtrage pour ne garder que les produits de biocontrole
data<-data %>% filter(biocontrole == "oui")

# Séparer les usages

data<-data %>% 
  separate(col = identifiant_usage, into = c("culture","type_de_traitement", "cible"), sep = "\\*")

## Eclaircir les significations (à compléter)

data<- data %>% 
  mutate(type_de_traitement = str_replace_all(type_de_traitement, "Trt.Part.Aer.", "Parties aériennes"),
         type_de_traitement = str_replace_all(type_de_traitement, "Trt Plants Boutures", "Bouturage"))

# Trier les cultures
## Homogéneiser les noms

data<- data %>% 
  mutate(culture = str_replace_all(culture, "Petit fruit", "Petits fruits"),
         culture = str_replace_all(culture, "JEVI", "Jardins, Espaces verts et Infrastructures"))

## Ne garder que les cultures spécialisées. Comment faire sans appeler de ficher extérieur à nouveau ? réussir à copier le contenu du tableau pour ça
library(readxl)
correspondance_culture <- read_excel("//DiskStation/Données Est horticole/Essais/ESSAIS 2026/DRAAF Biocontrôle/Guide biocontrôle/Données EPHY/correspondance_culture.xlsx")
# culture<-correspondance_culture$Culture
# corres_culture <- as.data.frame(culture<-culture)

data<-data %>% 
  filter(culture %in% correspondance_culture$culture)

## Faire une colonne de regroupement des types de culture
data<- data %>% 
  left_join(correspondance_culture, by = "culture")

# Afficher une seule colonne avec la dose et l'unité
data <- data %>% 
  mutate(dose = str_c(dose_retenue, dose_retenue_unite, sep = " "))

#-------------------------------MATIERES ACTIVES--------------------------
# Homogénéiser les noms de matières actives
## Faire un nouveau tableau avec une ligne par produit, sans usages, pour ensuite pouvoir avoir plusieurs lignes, une par substance active.

data_prod <- data %>% 
  select(numero_AMM, nom_produit, seconds_noms_commerciaux, titulaire, type_commercial, gamme_usage, 
         Substances_actives, fonctions, formulations, agri_bio, bio_amateur, jardins, faible_risque) %>% 
  distinct(nom_produit, .keep_all = TRUE)

## Séparer les substances actives pour n'en garder qu'une par ligne (-> pls lignes par produit)
data_sa <- data_prod %>%
  mutate(id_ligne = row_number()) %>%
  separate_rows(Substances_actives, sep = "\\s*\\|\\s*") %>% 
  separate_rows(Substances_actives, sep = "\\s*\\+\\s*")

## homogéneiser 
#Recherche pas mots clés
## Faudra extraire ce tableau en excel pour le bidouiller plus facilement puisque y a une SA par ligne
library(writexl)
#write_xlsx(data_sa, "data_substance_active_7.xlsx") # créer les mots clés via cet excel
## Supprimer les concentrations
data_sa <- data_sa %>%
  mutate(substance_sans_concentration = str_remove(Substances_actives,
                    "\\s+[0-9][0-9. ]*\\s*(g/L|g/kg|mg/diffuseur|g/piège|mg/L|UFC/g|Corps viraux/L|%|spores/g|spores/kg|OB/L|UFC/kg|UFC/L|UFC/mL|UI/g|UI/mg|particules virales/µL|g/diffuseur|mg/Unite|mg/piege|mg/piège)$"))
### Supprimer les accents
data_sa <- data_sa %>% 
  mutate(substance = stringi::stri_trans_general(substance_sans_concentration, "Latin-ASCII"))

## Appel du tableau de correspondance
correspondance_sa <- read_excel("//DiskStation/Données Est horticole/Essais/ESSAIS 2026/DRAAF Biocontrôle/Guide biocontrôle/Données EPHY/correspondance_substance_active.xlsx")

## Nettoyage des espaces invisibles pour palier une erreur qui restait
nettoyer_substance <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "[\u00A0\u202F\u2007]", " ")
  x <- str_replace_all(x, "[\u200B\uFEFF]", "")
  x <- str_squish(x)
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x}

## Nettoyer les deux tableaux de la même façon
data_sa <- data_sa %>%
  mutate(substance = nettoyer_substance(substance))

correspondance_sa <- correspondance_sa %>%
  mutate(substance = nettoyer_substance(substance))

## Faire une colonne de regroupement des types de culture
data_sa<- data_sa %>% 
  left_join(correspondance_sa, by = "substance")
### Et hop ! des substances plus faciles à lire, lissées malgré les erreurs d'écriture -> colonne substance_lisse
#-----------------------------------------------------------------------------------------------

# Séparer les fonctions
data<-data %>% 
  mutate(insecticide = if_else(str_detect(fonctions, regex("Insecticide", ignore_case = TRUE)), "oui", "non"),
         fongicide = if_else(str_detect(fonctions, regex("Fongicide", ignore_case = TRUE)), "oui", "non"),
         acaricide = if_else(str_detect(fonctions, regex("Acaricide", ignore_case = TRUE)), "oui", "non"),
         regulateur_croissance = if_else(str_detect(fonctions, regex("Régulateur de croissance", ignore_case = TRUE)),"oui","non"),
         subst_croiss = if_else(str_detect(fonctions, regex("Subst. Croiss.", ignore_case = TRUE)), "oui", "non"),
         inhib_germi = if_else(str_detect(fonctions, regex("Inhibiteur de germination", ignore_case = TRUE)), "oui", "non"),
         greffage_bouturage = if_else(str_detect(fonctions, regex("Greffage et bouturage", ignore_case = TRUE)), "oui", "non"),
         herbicide = if_else(str_detect(fonctions, regex("Herbicide", ignore_case = TRUE)), "oui", "non"),
         sdp = if_else(str_detect(fonctions, regex("Stimul. Déf. Plantes - Maladies", ignore_case = TRUE)), "oui", "non"),
         pheromone = if_else(str_detect(fonctions, regex("Attractif phéromone (confusion sexuelle)", ignore_case = TRUE)), "oui", "non"),
         molluscicide = if_else(str_detect(fonctions, regex("Molluscicide", ignore_case = TRUE)), "oui", "non"),
         repulsif = if_else(str_detect(fonctions, regex("Répulsif", ignore_case = TRUE)), "oui", "non"),
         nematicide = if_else(str_detect(fonctions, regex("Nématicide", ignore_case = TRUE)), "oui", "non"),
         sdn = if_else(str_detect(fonctions, regex("Stimulateur des défenses naturelles", ignore_case = TRUE)), "oui", "non"),
         virus = if_else(str_detect(fonctions, regex("Traitement des maladies à virus et/ou mycoplasme", ignore_case = TRUE)), "oui", "non"))

# Ajouter un identifiant unique par ligne pour permettre un appel usage par usage (éviter les bugs si doublon genre BBCH)
data<- data %>% 
  mutate(url_usage = row_number())


# Fin Exporter en JSON
final_data <- data
data_substances_actives<-data_sa
write_xlsx(final_data, "data_ephy.xlsx")
write_xlsx(data_substances_actives, "data_substances_actives.xlsx")
write_json(final_data, "data_ephy.json", dataframe = "rows", auto_unbox = TRUE, pretty = TRUE, na = "null")
write_json(data_substances_actives, "data_substances_actives.json", dataframe = "rows", auto_unbox = TRUE, pretty = TRUE, na = "null")

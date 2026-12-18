# Modification des données sources d'EPHY pour le site Biocontrôle
suppressPackageStartupMessages({
  library(tidyverse)
  library(jsonlite)
  library(stringi)
  library(readxl)
  library(writexl)
})

# Chemins relatifs (compatibles GitHub Actions / Linux)
fichier_csv <- Sys.getenv("EPHY_CSV", unset = "site/donnees/usages_des_produits_autorises_utf8.csv")
fichier_corresp_culture <- Sys.getenv("CORRESP_CULTURE", unset = "site/correspondance_culture.xlsx")
fichier_corresp_sa <- Sys.getenv("CORRESP_SA", unset = "site/correspondance_substance_active.xlsx")
dossier_sortie <- Sys.getenv("SORTIE_DIR", unset = "site")

dir.create(dossier_sortie, recursive = TRUE, showWarnings = FALSE)

# Import des données
data <- read.csv(fichier_csv, sep = ";", check.names = FALSE, fileEncoding = "UTF-8")

data <- data %>%
  select(where(~ !all(is.na(.x)))) %>%
  rename_with(~ str_replace_all(.x, " ", "_"))

# Filtrage selon les biocontrôles
data <- data %>%
  mutate(
    biocontrole = if_else(str_detect(mentions_autorisees, regex("Liste biocontrôle", ignore_case = TRUE)), "oui", "non"),
    agri_bio = if_else(str_detect(mentions_autorisees, regex("Utilisable en agriculture biologique", ignore_case = TRUE)), "oui", "non"),
    bio_amateur = if_else(str_detect(mentions_autorisees, regex("Production biologique amateur", ignore_case = TRUE)), "oui", "non"),
    jardins = if_else(str_detect(mentions_autorisees, regex("Emploi autorisé dans les jardins", ignore_case = TRUE)), "oui", "non"),
    faible_risque = if_else(str_detect(mentions_autorisees, regex("Produit à faible risque", ignore_case = TRUE)), "oui", "non")
  ) %>%
  filter(biocontrole == "oui")

# Séparer les usages
data <- data %>%
  separate(col = identifiant_usage, into = c("culture", "type_de_traitement", "cible"), sep = "\\*", fill = "right")

# Éclaircir les significations
data <- data %>%
  mutate(
    type_de_traitement = str_replace_all(type_de_traitement, "Trt\\.Part\\.Aer\\.", "Parties aériennes"),
    type_de_traitement = str_replace_all(type_de_traitement, "Trt Plants Boutures", "Bouturage")
  )

# Homogénéiser les noms de cultures
data <- data %>%
  mutate(
    culture = str_replace_all(culture, "Petit fruit", "Petits fruits"),
    culture = str_replace_all(culture, "JEVI", "Jardins, Espaces verts et Infrastructures")
  )

# Correspondance cultures (sans setwd)
correspondance_culture <- read_excel(correspondance_culture)

data <- data %>%
  filter(culture %in% correspondance_culture$culture) %>%
  left_join(correspondance_culture, by = "culture")

# Dose + unité
data <- data %>%
  mutate(dose = str_c(dose_retenue, dose_retenue_unite, sep = " "))

# --- MATIÈRES ACTIVES ---
data_prod <- data %>%
  select(
    numero_AMM, nom_produit, seconds_noms_commerciaux, titulaire, type_commercial,
    gamme_usage, Substances_actives, fonctions, formulations,
    agri_bio, bio_amateur, jardins, faible_risque
  ) %>%
  distinct(nom_produit, .keep_all = TRUE)

# Séparer les substances actives (sans couper sur les virgules internes)
data_sa <- data_prod %>%
  mutate(id_ligne = row_number()) %>%
  separate_rows(Substances_actives, sep = "\\s*\\|\\s*") %>%
  separate_rows(Substances_actives, sep = "\\s*\\+\\s*")

# Supprimer les concentrations en fin de chaîne
unites_regex <- paste(
  "g/L", "g/kg", "mg/diffuseur", "g/piège", "g/piege", "mg/L", "UFC/g",
  "Corps viraux/L", "%", "spores/g", "spores/kg", "OB/L", "UFC/kg", "UFC/L",
  "UFC/mL", "UI/g", "UI/mg", "particules virales/µL", "particules virales/uL",
  "mg/Unite", "mg/Unité", "mg/piege", "mg/piège",
  sep = "|"
)

data_sa <- data_sa %>%
  mutate(
    substance_sans_concentration = str_remove(
      Substances_actives,
      paste0("\\s+[0-9][0-9., ]*\\s*(", unites_regex, ")$")
    ),
    substance = stri_trans_general(substance_sans_concentration, "Latin-ASCII")
  )

nettoyer_substance <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "[\u00A0\u202F\u2007]", " ")
  x <- str_replace_all(x, "[\u200B\uFEFF]", "")
  x <- str_squish(x)
  stri_trans_general(x, "Latin-ASCII")
}

correspondance_sa <- read_excel(correspondance_substance_active)

data_sa <- data_sa %>%
  mutate(substance = nettoyer_substance(substance))

correspondance_sa <- correspondance_sa %>%
  mutate(substance = nettoyer_substance(substance))

data_sa <- data_sa %>%
  left_join(correspondance_sa, by = "substance")

# --- FONCTIONS ---
data <- data %>%
  mutate(
    insecticide = if_else(str_detect(fonctions, regex("Insecticide", ignore_case = TRUE)), "oui", "non"),
    fongicide = if_else(str_detect(fonctions, regex("Fongicide", ignore_case = TRUE)), "oui", "non"),
    acaricide = if_else(str_detect(fonctions, regex("Acaricide", ignore_case = TRUE)), "oui", "non"),
    regulateur_croissance = if_else(str_detect(fonctions, regex("Régulateur de croissance", ignore_case = TRUE)), "oui", "non"),
    subst_croiss = if_else(str_detect(fonctions, regex("Subst\\. Croiss\\.", ignore_case = TRUE)), "oui", "non"),
    inhib_germi = if_else(str_detect(fonctions, regex("Inhibiteur de germination", ignore_case = TRUE)), "oui", "non"),
    greffage_bouturage = if_else(str_detect(fonctions, regex("Greffage et bouturage", ignore_case = TRUE)), "oui", "non"),
    herbicide = if_else(str_detect(fonctions, regex("Herbicide", ignore_case = TRUE)), "oui", "non"),
    sdp = if_else(str_detect(fonctions, regex("Stimul\\. Déf\\. Plantes - Maladies", ignore_case = TRUE)), "oui", "non"),
    pheromone = if_else(str_detect(fonctions, regex("Attractif phéromone \\(confusion sexuelle\\)", ignore_case = TRUE)), "oui", "non"),
    molluscicide = if_else(str_detect(fonctions, regex("Molluscicide", ignore_case = TRUE)), "oui", "non"),
    repulsif = if_else(str_detect(fonctions, regex("Répulsif", ignore_case = TRUE)), "oui", "non"),
    nematicide = if_else(str_detect(fonctions, regex("Nématicide", ignore_case = TRUE)), "oui", "non"),
    sdn = if_else(str_detect(fonctions, regex("Stimulateur des défenses naturelles", ignore_case = TRUE)), "oui", "non"),
    virus = if_else(str_detect(fonctions, regex("Traitement des maladies à virus et/ou mycoplasme", ignore_case = TRUE)), "oui", "non"),
    url_usage = row_number()
  )

# Exports
write_xlsx(data, file.path(dossier_sortie, "data_ephy.xlsx"))
write_xlsx(data_sa, file.path(dossier_sortie, "data_substances_actives.xlsx"))
write_json(data, file.path(dossier_sortie, "data_ephy.json"), dataframe = "rows", auto_unbox = TRUE, pretty = TRUE, na = "null")
write_json(data_sa, file.path(dossier_sortie, "data_substances_actives.json"), dataframe = "rows", auto_unbox = TRUE, pretty = TRUE, na = "null")

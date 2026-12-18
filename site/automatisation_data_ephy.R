# Modification des données sources de EPHY pour le rendre lisible pour le site Biocontrôle
suppressPackageStartupMessages({
  library(tidyverse)
  library(jsonlite)
  library(stringi)
  library(writexl)
})

# 1. Import des données (priorité au dossier dézippé par le workflow, repli sur raw GitHub)
fichiers_locaux <- list.files("site/donnees", pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)

if (length(fichiers_locaux) > 0) {
  fichier_csv <- fichiers_locaux[str_detect(basename(fichiers_locaux), "usages")][1]
  if (is.na(fichier_csv)) fichier_csv <- fichiers_locaux[1]
  data <- read_delim(fichier_csv, delim = ";", locale = locale(encoding = "Windows-1252"), show_col_types = FALSE)
} else {
  url_csv <- "https://raw.githubusercontent.com/biocontroledata/data/main/site/donnees/usages_des_produits_autorises_Windows-1252.csv"
  data <- read_delim(url_csv, delim = ";", locale = locale(encoding = "Windows-1252"), show_col_types = FALSE)
}

data <- data %>%
  select(where(~ !all(is.na(.x)))) %>%
  rename_with(~ {
    .x %>%
      stringi::stri_trans_general("Latin-ASCII") %>%
      str_to_lower() %>%
      str_squish() %>%
      str_replace_all("[^a-z0-9]+", "_") %>%
      str_remove("^_|_$")
  })

# Vérification / repli si la colonne a un nom légèrement différent
col_mentions <- names(data)[str_detect(names(data), "mentions_autorise")]
if (length(col_mentions) == 0) {
  stop(paste("Colonne mentions autorisées introuvable. Colonnes :", paste(names(data), collapse = ", ")))
}
data <- data %>% rename(mentions_autorisees = all_of(col_mentions[1]))

# 2. Filtrage selon les biocontrôles
data <- data %>%
  mutate(
    biocontrole   = if_else(str_detect(mentions_autorisees, regex("Liste biocontrôle", ignore_case = TRUE)), "oui", "non"),
    agri_bio      = if_else(str_detect(mentions_autorisees, regex("Utilisable en agriculture biologique", ignore_case = TRUE)), "oui", "non"),
    bio_amateur   = if_else(str_detect(mentions_autorisees, regex("Production biologique amateur", ignore_case = TRUE)), "oui", "non"),
    jardins       = if_else(str_detect(mentions_autorisees, regex("Emploi autorisé dans les jardins", ignore_case = TRUE)), "oui", "non"),
    faible_risque = if_else(str_detect(mentions_autorisees, regex("Produit à faible risque", ignore_case = TRUE)), "oui", "non")
  ) %>%
  filter(biocontrole == "oui")

# 3. Séparer les usages et homogénéiser
data <- data %>%
  separate(col = identifiant_usage, into = c("culture", "type_de_traitement", "cible"), sep = "\\*", extra = "merge", fill = "right") %>%
  mutate(
    type_de_traitement = str_replace_all(type_de_traitement, fixed("Trt.Part.Aer."), "Parties aériennes"),
    type_de_traitement = str_replace_all(type_de_traitement, fixed("Trt Plants Boutures"), "Bouturage"),
    culture = str_replace_all(culture, fixed("Petit fruit"), "Petits fruits"),
    culture = str_replace_all(culture, fixed("JEVI"), "Jardins, Espaces verts et Infrastructures")
  )

# 4. Tables de correspondance embarquées (remplace read_excel("//DiskStation/..."))
# Astuce : en local, exécutez d'abord dput(correspondance_culture) pour coller vos lignes ici.
correspondance_culture <- tribble(
  ~culture, ~groupe_culture,
  "Arbres et arbustes", "Horticulture",
  "Petits fruits", "Arboriculture"
)

correspondance_sa <- tribble(
  ~substance, ~substance_lisse,
  "SOUFRE", "Soufre"
)

nettoyer_substance <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "[\u00A0\u202F\u2007]", " ")
  x <- str_replace_all(x, "[\u200B\uFEFF]", "")
  x <- str_squish(x)
  stringi::stri_trans_general(x, "Latin-ASCII")
}

correspondance_culture <- correspondance_culture %>%
  mutate(culture = str_squish(culture))

data <- data %>%
  filter(culture %in% correspondance_culture$culture) %>%
  left_join(correspondance_culture, by = "culture") %>%
  mutate(dose = str_c(dose_retenue, dose_retenue_unite, sep = " "))

# 5. Matières actives
data_prod <- data %>%
  select(
    numero_AMM, nom_produit, seconds_noms_commerciaux, titulaire, type_commercial, gamme_usage,
    Substances_actives, fonctions, formulations, agri_bio, bio_amateur, jardins, faible_risque
  ) %>%
  distinct(nom_produit, .keep_all = TRUE)

motif_unite <- "\\s+[0-9][0-9., ]*\\s*(g/L|g/kg|mg/diffuseur|g/piège|g/piege|mg/L|UFC/g|Corps viraux/L|%|spores/g|spores/kg|OB/L|UFC/kg|UFC/L|UFC/mL|UI/g|UI/mg|particules virales/µL|mg/Unite)$"

data_sa <- data_prod %>%
  mutate(id_ligne = row_number()) %>%
  separate_rows(Substances_actives, sep = "\\s*\\|\\s*") %>%
  separate_rows(Substances_actives, sep = "\\s*\\+\\s*") %>%
  mutate(
    substance_sans_concentration = str_remove(Substances_actives, regex(motif_unite, ignore_case = TRUE)),
    substance = nettoyer_substance(substance_sans_concentration)
  )

correspondance_sa <- correspondance_sa %>%
  mutate(substance = nettoyer_substance(substance))

data_sa <- data_sa %>%
  left_join(correspondance_sa, by = "substance")

# 6. Fonctions (parenthèses échappées dans la regex phéromone)
data <- data %>%
  mutate(
    insecticide         = if_else(str_detect(fonctions, regex("Insecticide", ignore_case = TRUE)), "oui", "non"),
    fongicide           = if_else(str_detect(fonctions, regex("Fongicide", ignore_case = TRUE)), "oui", "non"),
    acaricide           = if_else(str_detect(fonctions, regex("Acaricide", ignore_case = TRUE)), "oui", "non"),
    regulateur_croissance = if_else(str_detect(fonctions, regex("Régulateur de croissance", ignore_case = TRUE)), "oui", "non"),
    subst_croiss        = if_else(str_detect(fonctions, regex("Subst. Croiss.", ignore_case = TRUE)), "oui", "non"),
    inhib_germi         = if_else(str_detect(fonctions, regex("Inhibiteur de germination", ignore_case = TRUE)), "oui", "non"),
    greffage_bouturage  = if_else(str_detect(fonctions, regex("Greffage et bouturage", ignore_case = TRUE)), "oui", "non"),
    herbicide           = if_else(str_detect(fonctions, regex("Herbicide", ignore_case = TRUE)), "oui", "non"),
    sdp                 = if_else(str_detect(fonctions, regex("Stimul. Déf. Plantes - Maladies", ignore_case = TRUE)), "oui", "non"),
    pheromone           = if_else(str_detect(fonctions, regex("Attractif phéromone \\(confusion sexuelle\\)", ignore_case = TRUE)), "oui", "non"),
    molluscicide        = if_else(str_detect(fonctions, regex("Molluscicide", ignore_case = TRUE)), "oui", "non"),
    repulsif            = if_else(str_detect(fonctions, regex("Répulsif", ignore_case = TRUE)), "oui", "non"),
    nematicide          = if_else(str_detect(fonctions, regex("Nématicide", ignore_case = TRUE)), "oui", "non"),
    sdn                 = if_else(str_detect(fonctions, regex("Stimulateur des défenses naturelles", ignore_case = TRUE)), "oui", "non"),
    virus               = if_else(str_detect(fonctions, regex("Traitement des maladies à virus et/ou mycoplasme", ignore_case = TRUE)), "oui", "non"),
    url_usage           = row_number()
  )

# 7. Exports dans site/
dir.create("site", showWarnings = FALSE, recursive = TRUE)

write_xlsx(data, "site/data_ephy.xlsx")
write_xlsx(data_sa, "site/data_substances_actives.xlsx")
write_json(data, "site/data_ephy.json", dataframe = "rows", auto_unbox = TRUE, pretty = TRUE, na = "null")
write_json(data_sa, "site/data_substances_actives.json", dataframe = "rows", auto_unbox = TRUE, pretty = TRUE, na = "null")

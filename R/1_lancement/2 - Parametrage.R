
################################################################################
# 2 - Parametrage.R -------------------------------------------------------
################################################################################

################################################################################
# Sélection des paramètres & du chemin des données initiales :
# 2.1 - Paramètres 
# 2.2 - Chemins
################################################################################

################################################################################
# 2.1 - Paramètres : indique la version du kit (qui change chaque année : versionSL42),
# le département et la région. La région pourrait être obtenue à partir du département.
# à implémenter ultérieurement
################################################################################

# Niveau géographique
niveau <- "dep"                 # "epci", "dep" ou "reg"
#niveau <- "epci"

# Version du kit SL42
versionSL42 <- "26_2"
versionSL42_ <- paste0("20", versionSL42)

millesime_epci <- 26 # vient de changer entre 26_1 (25) et 26_2 (26)
# il deviendra nécessaire de mettre des paramétrages pour tous les zonages.
# Actuellement (version 26_2), les zonages correspondent aux n° suivants : 
# ze20, bv22, aav20, uu20, epci26, ze20, bv22, aav20, uu20
# Rien d'urgent, mais le changement des epci (qui semble fréquent m'alerte
# sur cette nécessité. 

# Codes géographiques
# Le pgm est actuellement constitué pour permettre d'extraire des données soit
# au niveau départemental, soit au niveau epci.
# un code epci peut être renseigné même si l'on ne souhaite qu'extraire des données
# au niveau départemental. Dans ce cas à il ne sert juste à rien.
region <- "84"

# Liste des départements d'Auvergne-Rhône-Alpes
departements_AURA <- c(
  "01", "03", "07", "15",
  "26", "38", "42", "43",
  "63", "69", "73", "74"
)

# Paramètres des villes secondaires

population_min_ville <- 2500
nombre_max_villes <- 15
distance_min_villes <- 10000  # 10 km

# Années de référence
an  <- 2023
an1 <- 2017
an2 <- 2012

an_  <- substr(an, 3, 4)
an1_ <- substr(an1, 3, 4)
an2_ <- substr(an2, 3, 4)

# Millésime cartographique
millesime_carte <- 2026
annee_bpe <- 2025

# Chemin des données SL42
chem_fichier_parquet <- glue::glue(
  "P:/PSAR_SL/SL42/V{versionSL42}/data/"
)

chem_fichier_parquet

# Chemin des données AT29

annee_bpe <- 2025

chem_fichier_parquet_AT29 <- paste0(
  "P:/PSAR_AT/AT29_acces equipements/Data/",
  "bpe_", annee_bpe,
  "/reg=", region,
  "/dep=", depart
)
chem_fichier_parquet_AT29



# Chemin des fond de cartes PSAR
chemin_fond <- paste0(
  "P:/PSAR_AT/ZONAGES/Fonds rapprochés Métro+DOM/an2025/gpkg/"
)

# Chemin fond de cartes Creacartes
chemin_creacartes <- "//pd_as4_ge_d1_50/ge_data_pd/creacartes_pd/fichiers-ihm/2026/francemetro"

# Chemin de sauvegegarde des fichiers RDS
chemin_rds <- "R/4_sorties_figures"

# Chemin entrée de données
chemin_entrees_donnees <- file.path(
  "V:/DR69-SED69/automatisation-des-portraits-de-territoires-donnees", "entrees_donnees")

# Chemin de récupération des fichiers de sorties
chemin_sorties_figures <- file.path(
  "V:/DR69-SED69/automatisation-des-portraits-de-territoires-donnees", "sorties_figures", versionSL42_, niveau, territoire_)

# Base permanente des équipements (BPE) (à aménager suivant les besoins...)
dossier_bpe <- file.path(chemin_entrees_donnees,"B_Dynamiques démographiques_donnees/BPE")

cat(territoire_)

################################################################################
# Fin : 2 - Parametrage.R
################################################################################
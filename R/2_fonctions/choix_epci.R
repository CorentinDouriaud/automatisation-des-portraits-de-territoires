
# Données géographiques : communes_france
# Source : GPKG/commune_francemetro_2026.gpkg
# Chargement initial dans B.3 - taux croiss pop com et pmun.R (B.3.2).
# Les communes sont sélectionnées selon le département ou l'EPCI étudié.

# B.5.1 – Préparation des données communales

# Sélection du niveau géographique
var_zonage <- switch(
  niveau,
  "dep"  = "dep",
  "epci" = "epc",
  stop("Niveau géographique inconnu")
)

code_territoire <- switch(
  niveau,
  "dep"  = depart,
  "epci" = epci,
  stop("Niveau géographique inconnu")
)

# Sélection des communes du territoire
# Source géographique : commune_francemetro_2026.gpkg
# Table communes_france, chargée dans B.3 - taux croiss pop com et pmun.R

communes_territoire <- communes_france %>%
  filter(.data[[var_zonage]] == code_territoire)

# Récupération des données communales nécessaires au calcul des soldes
AGGM02_com <- M02 %>%
  select(dc, all_of(vars_solde)) %>%
  inner_join(
    communes_territoire %>%
      st_drop_geometry() %>%
      transmute(dc = code),
    by = "dc"
  ) %>%
  collect()
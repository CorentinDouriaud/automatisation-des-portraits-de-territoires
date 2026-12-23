
################################################################################
# 4 - Import données.R----------------------------------------------------------
################################################################################
# Harmonisation du zonage EPCI
################################################################################

var_epci <- paste0("epci", millesime_epci)
 
var_lepci <- paste0("lepci", millesime_epci)

dc_zonages <- arrow::open_dataset(
  file.path(chem_fichier_parquet, "dc_zonages.parquet")
) # exemple : P:/PSAR_SL/SL42/V26_2/data/

lepci <- arrow::open_dataset(
  file.path(
    chem_fichier_parquet,
    paste0("lepci", millesime_epci, ".parquet")
  )
)

ldep <- arrow::open_dataset(file.path(chem_fichier_parquet, "ldep.parquet"))

lreg <- arrow::open_dataset(file.path(chem_fichier_parquet, "lreg.parquet"))

ldc <- arrow::open_dataset(file.path(chem_fichier_parquet, "ldc.parquet"))


M02 <- arrow::open_dataset(file.path(chem_fichier_parquet, "M02.parquet"))

M07 <- arrow::open_dataset(file.path(chem_fichier_parquet, "M07.parquet"))

depart_ <- ldep %>%
  filter(.data$dep == .env$depart) %>%
  mutate(territoire = paste0(dep, "-", ldep)) %>%
  select(territoire) %>%
  collect() %>%
  pull(territoire)

# region_ contient le nom de la région 
# ex : Corse

region_ <- lreg %>%
  filter(.data$reg == .env$region) %>%
  select(lreg) %>%
  collect() %>%
  pull(lreg)

# epci_ contient le n° de l'epci et son nom 
# ex : 240100883-La Plaine de l'Ain

epci_ <- lepci %>%
  filter(.data[[var_epci]] == .env$epci) %>%
  select(
    code = all_of(var_epci),
    libelle = all_of(var_lepci)
  ) %>%
  collect() %>%
  mutate(territoire = paste0(code, "-", libelle)) %>%
  pull(territoire)

dc_zonages_epci <- dc_zonages %>%
  filter(.data[[var_epci]] == .env$epci)

dc_zonages_dep <- dc_zonages %>%
  filter(.data$dep == .env$depart)

dc_zonages_reg <- dc_zonages %>%
  filter(.data$reg == .env$region)

dc_zonages_nat <- dc_zonages

zonage <- switch(
  niveau,
  "epci" = dc_zonages_epci,
  "dep"  = dc_zonages_dep,
  "reg"  = dc_zonages_reg,
  stop("Niveau géographique inconnu")
)

territoire_ <- switch(
  niveau,
  "dep"  = depart_,
  "epci" = epci_,
  stop("Niveau géographique inconnu")
)

################################################################################
# Fond de cartes----------------------------------------------------------------
################################################################################

chemin_fond <- paste0(
  "P:/PSAR_AT/ZONAGES/Fonds rapprochés Métro+DOM/an2025/gpkg/"
)

# Lecture du fond des communes
fond_com <- sf::st_read(paste0(chemin_fond, "commune_France_DOM_2025.gpkg"), 
                        quiet = TRUE)

#Simplification du fond communal
# Communes valides, projetées, puis simplifiées une seule fois
fond_com <- fond_com |>
  st_transform(2154) |>
  st_make_valid() |>
  rmapshaper::ms_simplify(keep = 0.05, keep_shapes = TRUE)

#Création des fond regroupés à partir du fond communal simplifié
fond_dep <- fusion_communes(fond_com,"dep",0.05)
fond_reg <- fusion_communes(fond_com,"reg",0.05)

################################################################################
# Fin : 4 - Import données.R----------------------------------------------------
################################################################################
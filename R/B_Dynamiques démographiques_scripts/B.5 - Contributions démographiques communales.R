
################################################################################
# B.5 - Contributions démographiques communales
################################################################################
#
# SOMMAIRE
#
# B.5.1 – Préparation des données communales
# B.5.2 – Calcul des contributions communales
# B.5.3 – Préparation des données cartographiques
# B.5.4 – Définition des classes et des couleurs
# B.5.5 – Construction et enregistrement de la carte du solde naturel
################################################################################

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
M02_com <- M02 %>%
  select(dc, all_of(vars_solde)) %>%
  inner_join(
    communes_territoire %>%
      st_drop_geometry() %>%
      transmute(dc = code),
    by = "dc"
  ) %>%
  collect()

nrow(communes_territoire)
nrow(M02_com)
anyDuplicated(M02_com$dc)
head(M02_com)

# B.5.2 – Calcul des contributions communales

# Variation de population entre deux recensements

M02_com[[var_pmun_dnb_an2_an1]] <-
  M02_com[[var_pmun_dnb_an1]] -
  M02_com[[var_pmun_dnb_an2]]

M02_com[[var_pmun_dnb_an1_an]] <-
  M02_com[[var_pmun_dnb_an]] -
  M02_com[[var_pmun_dnb_an1]]

# Variation annuelle moyenne entre deux recensements

M02_com[[var_moy_pmun_dnb_an2_an1]] <-
  M02_com[[var_pmun_dnb_an2_an1]] / (an1 - an2)

M02_com[[var_moy_pmun_dnb_an1_an]] <-
  M02_com[[var_pmun_dnb_an1_an]] / (an - an1)

# Solde naturel entre deux recensements

M02_com[[var_solde_nat_dnb_an2_an1]] <-
  M02_com[[var_nais_dnb_an2_an1]] -
  M02_com[[var_dec_dnb_an2_an1]]

M02_com[[var_solde_nat_dnb_an1_an]] <-
  M02_com[[var_nais_dnb_an1_an]] -
  M02_com[[var_dec_dnb_an1_an]]

# Taux de croissance annuel moyen

M02_com[[var_pct_moy_pmun_dnb_an2_an1]] <-
  (M02_com[[var_pmun_dnb_an1]] /
     M02_com[[var_pmun_dnb_an2]])^(1 / (an1 - an2)) - 1

M02_com[[var_pct_moy_pmun_dnb_an1_an]] <-
  (M02_com[[var_pmun_dnb_an]] /
     M02_com[[var_pmun_dnb_an1]])^(1 / (an - an1)) - 1

# Contribution du solde naturel – période an2-an1

M02_com[[var_contrib_evol_solde_nat_an2_an1]] <-
  if_else(
    M02_com[[var_pmun_dnb_an2_an1]] == 0,
    M02_com[[var_solde_nat_dnb_an2_an1]] /
      (M02_com[[var_pmun_dnb_an2]] * (an1 - an2)),
    M02_com[[var_pct_moy_pmun_dnb_an2_an1]] *
      (M02_com[[var_solde_nat_dnb_an2_an1]] /
         M02_com[[var_pmun_dnb_an2_an1]])
  )

# Contribution du solde naturel – période an1-an

M02_com[[var_contrib_evol_solde_nat_an1_an]] <-
  if_else(
    M02_com[[var_pmun_dnb_an1_an]] == 0,
    M02_com[[var_solde_nat_dnb_an1_an]] /
      (M02_com[[var_pmun_dnb_an1]] * (an - an1)),
    M02_com[[var_pct_moy_pmun_dnb_an1_an]] *
      (M02_com[[var_solde_nat_dnb_an1_an]] /
         M02_com[[var_pmun_dnb_an1_an]])
  )

# Contribution du solde migratoire apparent

M02_com[[var_contrib_evol_solde_mig_an2_an1]] <-
  M02_com[[var_pct_moy_pmun_dnb_an2_an1]] -
  M02_com[[var_contrib_evol_solde_nat_an2_an1]]

M02_com[[var_contrib_evol_solde_mig_an1_an]] <-
  M02_com[[var_pct_moy_pmun_dnb_an1_an]] -
  M02_com[[var_contrib_evol_solde_nat_an1_an]]

# Vérification des contributions pour la période 2017-2023

M02_com %>%
  select(
    dc,
    all_of(c(
      var_pct_moy_pmun_dnb_an1_an,
      var_contrib_evol_solde_nat_an1_an,
      var_contrib_evol_solde_mig_an1_an
    ))
  ) %>%
  head()

# Vérification de l'absence de valeurs non finies
sum(!is.finite(M02_com[[var_contrib_evol_solde_nat_an1_an]]))
sum(!is.finite(M02_com[[var_contrib_evol_solde_mig_an1_an]]))

# B.5.3 – Préparation des données cartographiques

# Jointure des contributions démographiques aux contours communaux
communes_territoire_tcam <- communes_territoire %>%
  left_join(
    M02_com %>%
      select(
        dc,
        all_of(c(
          var_contrib_evol_solde_nat_an1_an,
          var_contrib_evol_solde_mig_an1_an
        ))
      ),
    by = c("code" = "dc")
  )

# Contributions exprimées en points de pourcentage par an
communes_territoire_tcam <- communes_territoire_tcam %>%
  mutate(
    contrib_nat = .data[[var_contrib_evol_solde_nat_an1_an]] * 100,
    contrib_mig = .data[[var_contrib_evol_solde_mig_an1_an]] * 100
  )

nrow(communes_territoire_tcam)

communes_territoire_tcam %>%
  st_drop_geometry() %>%
  select(code, contrib_nat, contrib_mig)%>%
  head()

sum(is.na(communes_territoire_tcam$contrib_nat))
sum(is.na(communes_territoire_tcam$contrib_mig))

# B.5.4 – Définition des classes et des couleurs

bornes_contrib <- c(-Inf, -0.75, -0.35, -0.15,
                    0.15, 0.35, 0.75, Inf)

libelles_contrib <- c(
  "Moins de -0,75",
  "De -0,75 à -0,35",
  "De -0,35 à -0,15",
  "De -0,15 à +0,15",
  "De +0,15 à +0,35",
  "De +0,35 à +0,75",
  "+0,75 ou plus"
)

couleurs_contrib <- c(
  "#248BFF", "#86C6FF", "#CDE5FF",
  "#FDF0C9",
  "#FFB9BB", "#FB5A5A", "#C4101D"
)

communes_territoire_tcam <- communes_territoire_tcam %>%
  mutate(
    classe_nat = cut(
      contrib_nat,
      breaks = bornes_contrib,
      labels = libelles_contrib,
      right = FALSE
    ),
    classe_mig = cut(
      contrib_mig,
      breaks = bornes_contrib,
      labels = libelles_contrib,
      right = FALSE
    )
  )

table(communes_territoire_tcam$classe_nat)
table(communes_territoire_tcam$classe_mig)

# B.5.5 – Construction de la carte du solde naturel

# Préparation du fichier PNG
repertoire_cartes <- file.path(chemin_sorties_figures,
  "C-Dynamique démographique", "cartes"
)

dir.create(repertoire_cartes, recursive = TRUE, showWarnings = FALSE)

fichier_png <- file.path(
  repertoire_cartes,
  paste0("Contribution_solde_naturel_", an1, "_", an, ".png")
)

# Sélection de Grenoble
grenoble <- communes_territoire_tcam %>%
  filter(code == "38185") %>%
  mutate(nom_ville = "Grenoble")

png(
  filename = fichier_png,
  width = 10, height = 8,
  units = "in", res = 200, pointsize = 12
)

# Carte choroplèthe des communes

mf_map(
  communes_territoire_tcam,
  var = "classe_nat",
  type = "typo",
  pal = couleurs_contrib[
    match(as.character(communes_territoire_tcam$classe_nat),
          libelles_contrib)
  ],
  border = "grey50",
  lwd = 0.4,
  expandBB = c(0, 0.5, 0, 0),
  leg_pos = NA
)

# Localisation de Grenoble

# Point vert localisant Grenoble
# Localisation de Grenoble, si la commune appartient au territoire

if (nrow(grenoble) > 0) {
  
  points(
    sf::st_coordinates(sf::st_point_on_surface(grenoble)),
    pch = 21,
    cex = 1.2,
    col = "black",
    bg = "#00C853"
  )
  
  mf_label(
    sf::st_point_on_surface(grenoble),
    var = "nom_ville",
    col = "black",
    halo = TRUE,
    pos = 4,
    offset = 0.5
  )
  
}

# Légende complète des 7 classes

mf_legend(
  type = "typo",
  pos = "left",
  val = rev(libelles_contrib),
  pal = rev(couleurs_contrib),
  title = "Points de % par an",
  val_cex = .85,
  title_cex = .9
)

mf_title(
  txt = paste0(
    "Contribution du solde naturel à la croissance\n",
    "de la population entre ", an1, " et ", an
  ),
  cex = 1.2
)

mf_credits(
  txt = paste0(
    "Source : Insee, recensements de la population de ",
    an1, " et ", an,
    " ; état civil"
  ),
  cex = 0.7,
  col = "grey50"
)

dev.off()

################################################################################
# Fin - B.5 - Contributions démographiques communales
################################################################################
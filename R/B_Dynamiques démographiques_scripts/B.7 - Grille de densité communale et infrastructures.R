################################################################################
# B.7 - Grille de densité communale et infrastructures
################################################################################
#
# SOMMAIRE
#
# B.7.1 – Importation de la grille communale de densité
# B.7.2 – Sélection des communes et jointure
# B.7.3 – Préparation des données géographiques
# B.7.4 – Définition des classes et des couleurs
# B.7.5 – Construction et enregistrement de la carte
#
################################################################################

###################################
# B.7.1 – Importation de la grille communale de densité
getwd()
grille_densite <- read_excel(file.path(chemin_entrees_donnees,"B_Dynamiques démographiques_donnees/grille_densité_2026_com_7.xlsx"),
  sheet = "Maille communale",
  col_types = c("text", "text", "numeric","numeric", "text")
)

# CODGEO : texte, pour conserver les cinq caractères des codes communaux, notamment 01001.
# LIBGEO : texte.
# DENS7 : numérique, pour les valeurs de 1 à 7.
# LIBDENS7 : texte.

# Contrôles

dim(grille_densite)

head(grille_densite)

names(grille_densite)

table(grille_densite$DENS7, grille_densite$LIBDENS7)
# Cela permettra de vérifier la correspondance entre les sept codes et leurs libellés.
anyDuplicated(grille_densite$CODGEO)

sum(is.na(grille_densite$DENS7))
#Nous vérifierons qu'aucune commune n'est dépourvue de catégorie de densité.

###################################
# B.7.2 – Sélection des communes et jointure

# Jointure de la grille de densité aux contours communaux
communes_territoire_densite <- communes_territoire %>%
  left_join(
    grille_densite %>%
      select(CODGEO, DENS7, LIBDENS7),
    by = c("code" = "CODGEO")
  )

# Contrôles

nrow(communes_territoire_densite)

table(communes_territoire_densite$DENS7,
      communes_territoire_densite$LIBDENS7)

sum(is.na(communes_territoire_densite$DENS7))

###################################
# B.7.3 – Préparation des données géographiques


# B.7.3.1 – Chargement des fonds IGN

fleuves_france <- sf::st_read(
  file.path(chemin_creacartes,"fleuve_francemetro_2026.gpkg"),
  quiet = TRUE
)
# Chargement des surfaces en eau

eau_france <- sf::st_read(
  file.path(chemin_creacartes,"eau_francemetro_2026.gpkg"),
  quiet = TRUE
)

# Calcul de la superficie des plans d'eau en km²

eau_france <- eau_france %>%
  mutate(
    surface_km2 = as.numeric(sf::st_area(geometry)) / 1000000
  )

routes_france <- sf::st_read(
  file.path(chemin_creacartes,"rteprim_francemetro_2026.gpkg"),
  quiet = TRUE
)

voies_ferrees_france <- sf::st_read(
  file.path(chemin_creacartes,"voief_francemetro_2026.gpkg"),
  quiet = TRUE
)

departements_france <- sf::st_read(
  file.path(chemin_creacartes,"dep_francemetro_2026.gpkg"),
  quiet = TRUE
)

chefs_lieux_dep <- sf::st_read(
  file.path(chemin_creacartes,"chflDep_francemetro_2026.gpkg"),
  quiet = TRUE
)

chefs_lieux <- sf::st_read(
  file.path(chemin_creacartes,"cheflieu_francemetro_2026.gpkg"),
  quiet = TRUE
)


# B.7.3.2 – Contrôle des fonds IGN

dim(fleuves_france)
dim(routes_france)
dim(voies_ferrees_france)
dim(departements_france)
dim(chefs_lieux_dep)
dim(chefs_lieux)

# Vérification des systèmes de coordonnées

sf::st_crs(fleuves_france)$epsg
sf::st_crs(routes_france)$epsg
sf::st_crs(voies_ferrees_france)$epsg
sf::st_crs(departements_france)$epsg
sf::st_crs(chefs_lieux_dep)$epsg
sf::st_crs(chefs_lieux)$epsg
sf::st_crs(communes_france)$epsg

dim(eau_france)

names(eau_france)

sf::st_crs(eau_france)$epsg
# Contrôle des surfaces en eau

dim(eau_france)

names(eau_france)

sf::st_crs(eau_france)$epsg

summary(eau_france$surface_km2)

stopifnot(
  all(c("surface_km2", "nature") %in% names(eau_france))
)
# B.7.3.3 – Sélection des autoroutes et routes nationales

routes_AN_france <- routes_france %>%
  filter(grepl("^[AN][0-9]", importance))

# Contrôles

nrow(routes_AN_france)

table(substr(routes_AN_france$importance, 1, 1))


# B.7.3.4 – Constitution du contour du territoire

if (niveau == "dep") {
  
  contour_territoire <- departements_france %>%
    filter(code == depart)
  
} else if (niveau == "epci") {
  
  contour_territoire <- communes_territoire_densite %>%
    summarise() %>%
    sf::st_make_valid()
  
}

# Contrôles

nrow(contour_territoire)

sf::st_is_valid(contour_territoire)


# B.7.3.5 – Définition de l'emprise cartographique élargie

# Marge de 20 km autour du territoire
marge_carte <- 20000

# Création d'une zone tampon
zone_tampon <- sf::st_buffer(
  contour_territoire,
  dist = marge_carte
)

# Rectangle englobant la zone tampon
emprise_carte <- sf::st_as_sfc(
  sf::st_bbox(zone_tampon)
)

# Contrôles

sf::st_bbox(emprise_carte)

sf::st_crs(emprise_carte)$epsg


# B.7.3.6 – Sélection des communes dans l'emprise

# Sélection des communes intersectant l'emprise
communes_emprise <- sf::st_filter(
  communes_france,
  emprise_carte
)

# Identification des communes du territoire étudié
communes_emprise <- communes_emprise %>%
  mutate(
    dans_territoire = code %in% communes_territoire_densite$code
  )

# Ajout des classes de densité aux communes de l'emprise
communes_emprise <- communes_emprise %>%
  left_join(
    grille_densite %>%
      select(CODGEO, PMUN23, DENS7, LIBDENS7),
    by = c("code" = "CODGEO")
  )

# Contrôles

nrow(communes_emprise)

table(communes_emprise$dans_territoire)

table(communes_emprise$DENS7, useNA = "ifany")


# B.7.3.7 – Sélection des infrastructures dans l'emprise

# Découpage des routes
routes_AN_emprise <- sf::st_intersection(
  routes_AN_france,
  emprise_carte
)

# Découpage des voies ferrées
voies_ferrees_emprise <- sf::st_intersection(
  voies_ferrees_france,
  emprise_carte
)

# Découpage des cours d'eau
fleuves_emprise <- sf::st_intersection(
  fleuves_france,
  emprise_carte
)

# Découpage des surfaces en eau

eau_emprise <- sf::st_intersection(
  eau_france,
  emprise_carte
)

# Contrôles

nrow(routes_AN_emprise)
nrow(voies_ferrees_emprise)
nrow(fleuves_emprise)
nrow(eau_emprise)

# B.7.3.8 – Sélection des villes repères

# Préfecture du département étudié
if (niveau == "dep") {
  
  prefecture_territoire <- chefs_lieux_dep %>%
    filter(coddep == depart)
  
} else {
  
  prefecture_territoire <- chefs_lieux_dep[0, ]
  
}

# Chefs-lieux administratifs dans l'emprise
villes_reperes_emprise <- chefs_lieux %>%
  filter(cheflieu %in% c(2, 3, 4)) %>%
  sf::st_filter(emprise_carte)

# Contrôles

nrow(prefecture_territoire)

nrow(villes_reperes_emprise)

villes_reperes_emprise %>%
  sf::st_drop_geometry() %>%
  select(code, libelle, cheflieu, dep)


# B.7.3.9 – Contrôles finaux

# Nombre de communes du territoire étudié
sum(communes_emprise$dans_territoire)

# Nombre de communes extérieures
sum(!communes_emprise$dans_territoire)

# Nombre de communes sans classe de densité
sum(is.na(communes_emprise$DENS7))

# Vérification des coordonnées
sf::st_crs(communes_emprise)$epsg
sf::st_crs(routes_AN_emprise)$epsg
sf::st_crs(voies_ferrees_emprise)$epsg
sf::st_crs(fleuves_emprise)$epsg
sf::st_crs(eau_emprise)$epsg

###################################
# B.7.4 – Définition des classes et des couleurs


# B.7.4.1 – Libellés des sept classes de densité

libelles_densite <- c(
  "Grands centres urbains",
  "Centres urbains intermédiaires",
  "Petites villes",
  "Ceintures urbaines",
  "Bourgs ruraux",
  "Rural à habitat dispersé",
  "Rural à habitat très dispersé"
)

names(libelles_densite) <- as.character(1:7)


# B.7.4.2 – Palette principale (territoire étudié)

couleurs_densite <- c(
  "1" = "#E91422",  # R5 - Rouge
  "2" = "#D97900",  # J5 - Orange
  "3" = "#FFDA5A",  # J3 - Jaune
  "4" = "#42BB65",  # V4 - Vert
  "5" = "#08ABAB",  # T4 - Turquoise
  "6" = "#FFF0D6",  # Crème clair
  "7" = "#F7F7F2"   # Blanc cassé
)


# B.7.4.3 – Palette atténuée (communes extérieures)

couleurs_densite_ext <- c(
  "1" = "#FFB9B8",  # Rouge clair
  "2" = "#FFE5B5",  # Orange clair
  "3" = "#FFF2C2",  # Jaune clair
  "4" = "#A3ECB6",  # Vert clair
  "5" = "#9BEDEB",  # Turquoise clair
  "6" = "#FFF8EB",  # Crème très clair
  "7" = "#FCFCFA"   # Blanc presque pur
)

# B.7.4.4 – Couleurs des éléments cartographiques

couleur_contour_dep <- "#2D363F"  # G9 - Anthracite
couleur_limites_com <- "#B2B2B2"  # G3 - Gris clair
couleur_routes      <- "#757575"  # G5 - Gris moyen
couleur_fer         <- "#404040"  # G8 - Gris foncé
couleur_fleuves     <- "#55AAFF"  # B3 - Bleu clair


# B.7.4.5 – Contrôles

length(libelles_densite)
length(couleurs_densite)
length(couleurs_densite_ext)

# Vérification de la correspondance classes / couleurs

data.frame(
  classe = 1:7,
  libelle = unname(libelles_densite),
  couleur_territoire = unname(couleurs_densite),
  couleur_exterieure = unname(couleurs_densite_ext)
)

###################################
# B.7.5 – Réalisation de la carte communale de densité
# Version 4 – Sélection démographique des villes


# B.7.5.1 – Paramètres graphiques

# Palettes définies dans B.7.4
couleurs_densite_carte <- couleurs_densite
couleurs_densite_ext_carte <- couleurs_densite_ext

# Couleurs des infrastructures
couleur_autoroutes <- "#D97900"
couleur_nationales <- "#404040"
couleur_fer_carte <- "#2D363F"
couleur_rivieres <- "#2674DD"
couleur_lacs <- "#86C6FF"


# B.7.5.2 – Préparation des communes

communes_ext_carte <- communes_emprise %>%
  filter(!dans_territoire)

communes_int_carte <- communes_emprise %>%
  filter(dans_territoire)

# Découpage au rectangle cartographique
communes_ext_carte <- sf::st_intersection(
  communes_ext_carte,
  emprise_carte
)

communes_int_carte <- sf::st_intersection(
  communes_int_carte,
  emprise_carte
)

# Affectation des couleurs
communes_ext_carte$couleur <- couleurs_densite_ext_carte[
  as.character(communes_ext_carte$DENS7)
]

communes_int_carte$couleur <- couleurs_densite_carte[
  as.character(communes_int_carte$DENS7)
]


# B.7.5.3 – Sélection des infrastructures

autoroutes_carte <- routes_AN_emprise %>%
  filter(grepl("^A[0-9]", importance))

nationales_carte <- routes_AN_emprise %>%
  filter(grepl("^N[0-9]", importance))

# Surfaces en eau

surface_min_eau <- 0.5  # km²

lacs_carte <- eau_emprise %>%
  filter(
    surface_km2 >= surface_min_eau,
    nature != "Glacier, névé"
  )

# B.7.5.4 – Sélection automatique des villes
# Critères : population, nombre maximal et distance minimale

# Population et appartenance au territoire
population_villes <- communes_emprise %>%
  sf::st_drop_geometry() %>%
  select(code, PMUN23, dans_territoire)

# Association des populations aux points géographiques
villes_candidates <- chefs_lieux %>%
  sf::st_filter(emprise_carte) %>%
  left_join(
    population_villes,
    by = "code"
  )

# Villes du département étudié
villes_departement <- villes_candidates %>%
  filter(dans_territoire %in% TRUE)

# Chefs-lieux administratifs prioritaires
villes_prioritaires <- villes_departement %>%
  filter(cheflieu %in% c(2, 3, 4))

# Autres villes dépassant le seuil démographique
villes_candidates_secondaires <- villes_departement %>%
  filter(
    !code %in% villes_prioritaires$code,
    !is.na(PMUN23),
    PMUN23 >= population_min_ville
  ) %>%
  arrange(desc(PMUN23))

# Initialisation de la sélection avec les chefs-lieux prioritaires
villes_retenues <- villes_prioritaires

# Nombre de places disponibles
places_restantes <- max(
  0,
  nombre_max_villes - nrow(villes_prioritaires)
)

# Sélection des villes secondaires avec distance minimale
if (places_restantes > 0 && nrow(villes_candidates_secondaires) > 0) {
  
  for (i in seq_len(nrow(villes_candidates_secondaires))) {
    
    if (nrow(villes_retenues) >= nombre_max_villes) {
      break
    }
    
    ville_test <- villes_candidates_secondaires[i, ]
    
    # Distance entre la ville candidate et les villes déjà retenues
    distances <- sf::st_distance(
      ville_test,
      villes_retenues
    )
    
    # On conserve la ville si elle est suffisamment éloignée
    if (
      nrow(villes_retenues) == 0 ||
      all(as.numeric(distances) >= distance_min_villes)
    ) {
      
      villes_retenues <- dplyr::bind_rows(
        villes_retenues,
        ville_test
      )
    }
  }
}

# Villes secondaires effectivement sélectionnées
villes_secondaires <- villes_retenues %>%
  filter(!code %in% villes_prioritaires$code)

# Préfectures situées à l'extérieur du département
villes_exterieures <- villes_candidates %>%
  filter(
    dans_territoire %in% FALSE,
    cheflieu == 3
  )

# Regroupement des villes
villes_carte <- dplyr::bind_rows(
  villes_retenues,
  villes_exterieures
) %>%
  distinct(code, .keep_all = TRUE) %>%
  mutate(
    est_prefecture = cheflieu == 3
  )

# B.7.5.5 – Fonction de dessin
# Version 6 – Carte et légende dans une seule composition

dessiner_carte_densite <- function() {
  
  # Sauvegarde et restauration des paramètres graphiques
  anciens_parametres <- par(no.readonly = TRUE)
  
  on.exit({
    par(anciens_parametres)
  }, add = TRUE)
  
  # =====================================
  # 1 – DÉFINITION DES ZONES GRAPHIQUES
  # =====================================
  
  # Carte à gauche, légende à droite
  # Les coordonnées sont des proportions de la fenêtre
  
  zone_carte <- c(0.02, 0.79, 0.05, 0.93)
  zone_legende <- c(0.81, 0.99, 0.10, 0.88)
  
  # =====================================
  # 2 – CARTE
  # =====================================
  
  par(
    fig = zone_carte,
    mar = c(0, 0, 0, 0),
    new = FALSE,
    xpd = FALSE
  )
  
  plot(
    sf::st_geometry(emprise_carte),
    col = "white",
    border = NA,
    axes = FALSE,
    asp = 1
  )
  
  # Communes extérieures
  plot(
    sf::st_geometry(communes_ext_carte),
    col = communes_ext_carte$couleur,
    border = "#D9D9D9",
    lwd = 0.15,
    add = TRUE
  )
  
  # Communes du territoire
  plot(
    sf::st_geometry(communes_int_carte),
    col = communes_int_carte$couleur,
    border = couleur_limites_com,
    lwd = 0.20,
    add = TRUE
  )
  
  # Cours d'eau
  plot(
    sf::st_geometry(fleuves_emprise),
    col = couleur_rivieres,
    lwd = 2.2,
    add = TRUE
  )
  
  # Lacs et retenues
  if (nrow(lacs_carte) > 0) {
    
    plot(
      sf::st_geometry(lacs_carte),
      col = couleur_lacs,
      border = couleur_rivieres,
      lwd = 0.5,
      add = TRUE
    )
  }
  
  # Voies ferrées
  plot(
    sf::st_geometry(voies_ferrees_emprise),
    col = couleur_fer_carte,
    lwd = 2.2,
    lty = 2,
    add = TRUE
  )
  
  # Routes nationales
  plot(
    sf::st_geometry(nationales_carte),
    col = couleur_nationales,
    lwd = 2.5,
    add = TRUE
  )
  
  # Autoroutes
  plot(
    sf::st_geometry(autoroutes_carte),
    col = couleur_autoroutes,
    lwd = 2.3,
    add = TRUE
  )
  
  # Contour du territoire
  plot(
    sf::st_geometry(contour_territoire),
    col = NA,
    border = couleur_contour_dep,
    lwd = 2.5,
    add = TRUE
  )
  
  # Villes
  if (nrow(villes_carte) > 0) {
    
    coord_villes <- sf::st_coordinates(villes_carte)
    
    points(
      coord_villes[, 1],
      coord_villes[, 2],
      pch = 21,
      bg = "white",
      col = couleur_contour_dep,
      cex = ifelse(villes_carte$est_prefecture, 1.1, 0.8),
      lwd = 1.2
    )
    
    text(
      coord_villes[, 1],
      coord_villes[, 2],
      labels = villes_carte$libelle,
      pos = 4,
      offset = 0.45,
      cex = ifelse(villes_carte$est_prefecture, 0.95, 0.80),
      font = ifelse(villes_carte$est_prefecture, 2, 1),
      col = couleur_contour_dep
    )
  }
  
  # =====================================
  # 3 – LÉGENDE
  # =====================================
  
  par(
    fig = zone_legende,
    mar = c(0, 0, 0, 0),
    new = TRUE,
    xpd = NA
  )
  
  plot.new()
  plot.window(
    xlim = c(0, 1),
    ylim = c(0, 1)
  )
  
  # Titre de la légende
  text(
    0.02, 0.90,
    "Grille de densité",
    adj = 0,
    font = 2,
    cex = 1
  )
  
  # Classes de densité
  for (i in 1:7) {
    
    y <- 0.83 - (i - 1) * 0.065
    
    rect(
      0.02, y - 0.015,
      0.14, y + 0.015,
      col = unname(couleurs_densite[i]),
      border = "#B2B2B2"
    )
    
    text(
      0.19, y,
      unname(libelles_densite[i]),
      adj = 0,
      cex = 0.75
    )
  }
  
  # Infrastructures
  text(
    0.02, 0.31,
    "Infrastructures",
    adj = 0,
    font = 2,
    cex = 1
  )
  
  infra <- data.frame(
    nom = c(
      "Autoroutes",
      "Routes nationales",
      "Voies ferrées",
      "Cours d'eau",
      "Lacs et retenues"
    ),
    couleur = c(
      couleur_autoroutes,
      couleur_nationales,
      couleur_fer_carte,
      couleur_rivieres,
      couleur_lacs
    ),
    stringsAsFactors = FALSE
  )
  
  for (i in 1:5) {
    
    y <- 0.25 - (i - 1) * 0.05
    
    if (i < 5) {
      
      segments(
        0.02, y,
        0.15, y,
        col = infra$couleur[i],
        lwd = c(2.3, 2.5, 2.2, 2.2)[i],
        lty = ifelse(i == 3, 2, 1)
      )
      
    } else {
      
      rect(
        0.02, y - 0.012,
        0.15, y + 0.012,
        col = couleur_lacs,
        border = couleur_rivieres
      )
    }
    
    text(
      0.19, y,
      infra$nom[i],
      adj = 0,
      cex = 0.75
    )
  }
  
  # =====================================
  # 4 – TITRE GÉNÉRAL
  # =====================================
  
  # Zone couvrant toute la largeur de la figure
  par(
    fig = c(0, 1, 0, 1),
    mar = c(0, 0, 0, 0),
    new = TRUE,
    xpd = NA
  )
  
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))
  
  text(
    0.5, 0.97,
    "Grille communale de densité – 7 niveaux",
    font = 2,
    cex = 1.3
  )
}

# B.7.5.6 – Affichage

dessiner_carte_densite()


# B.7.5.7 – Contrôles

nrow(villes_prioritaires)
nrow(villes_secondaires)
nrow(villes_carte)

villes_carte %>%
  sf::st_drop_geometry() %>%
  arrange(desc(PMUN23)) %>%
  select(libelle, dep, PMUN23, cheflieu)

# ==========================================================
# B.7.5.8 – Sauvegarde de la carte
# ==========================================================

# Nom du programme
nom_programme <- "B.7 - Grille de densité communale et infrastructures"

# Identification automatique du territoire
code_territoire <- if (niveau == "dep") depart else epci

# Répertoire de sortie
dossier_sortie <- file.path(
  "R",
  "4_sorties_figures",
  versionSL42_,
  niveau,
  territoire_,
  "B-Population",
  "cartes"
)

# Création du répertoire
dir.create(dossier_sortie, recursive = TRUE, showWarnings = FALSE)

# Nom du fichier
fichier_sortie <- file.path(
  dossier_sortie,
  paste0(nom_programme, ".png")
)

# Sauvegarde PNG
png(
  filename = fichier_sortie,
  width = 3200,
  height = 2000,
  res = 250
)

dessiner_carte_densite()

dev.off()

cat("\nCarte enregistrée :", fichier_sortie, "\n")

################################################################################
# Fin : B.7 - Grille de densité communale et infrastructures
################################################################################
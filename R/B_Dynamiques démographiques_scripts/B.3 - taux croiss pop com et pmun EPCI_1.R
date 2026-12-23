
################################################################################
# B.3 - taux croiss pop com et pmun.R -------------------------------------
################################################################################
#
# SOMMAIRE
#
# B.3.1 - Paramètres géographiques
# B.3.2 - Lecture et contrôle du GeoPackage
# B.3.3 - Définition des classes et des couleurs du TCAM
# B.3.4 - Préparation des données cartographiques
# B.3.5 - Construction de la carte
#

########################################
# B.3.1 - Paramètres géographiques

# Les deux switch() ont des rôles différents :

# var_zonage contient le nom de la colonne du GeoPackage à utiliser : "dep" ou "epc".

# code_territoire contient la valeur à rechercher dans cette colonne : "01" pour 
# l'Ain ou "240100610" pour La Côtière à Montluel par exemple.

# Nom de la colonne du GeoPackage à utiliser

var_zonage <- switch(
  niveau,
  "dep"  = "dep",
  "epci" = "epc",
  stop("Niveau géographique inconnu")
)

# Code du territoire à sélectionner

code_territoire <- switch(
  niveau,
  "dep"  = depart,
  "epci" = epci,
  stop("Niveau géographique inconnu")
)

var_zonage

code_territoire

########################################
# B.3.2 - Lecture et contrôle du GeoPackage

# carte_france contient le chemin du fichier GeoPackage (.gpkg).

carte_france <- file.path(chemin_creacartes,"commune_francemetro_2026.gpkg")

# dsn (Data Source Name) désigne la source de données à lire.
# layer désigne la couche géographique à extraire du GeoPackage.
# st_read() est une fonction du package sf. Elle lit la couche et crée ici 
#   l'objet communes_france.
# Un GeoPackage peut contenir plusieurs couches géographiques, d'où l'intérêt 
# de préciser layer

communes_france <- st_read(
  dsn = carte_france,
  layer = "commune_francemetro_2026"
)

st_layers(carte_france) # Liste les couches disponibles dans le GeoPackage

class(communes_france) # Affiche les classes de l'objet, notamment sf
names(communes_france) # Affiche les noms des colonnes 
nrow(communes_france) # Donne le nombre de lignes, ici les entités géographiques

head(communes_france) # Affiche les six premières lignes par défaut

# Dans B.3.4, nous utiliserons :
# filter(.data[[var_zonage]] == code_territoire)
#
# Soit dans nos exemples :
#   - pour le département : dep == "01"
#   - pour l'EPCI        : epc == "240100610"
#
# Il faut donc vérifier que communes_france contient bien les colonnes
# dep, epc et code (cette dernière servira à la jointure avec M02).
#
# L'instruction suivante doit renvoyer [1] TRUE TRUE TRUE :

c("dep", "epc", "code") %in% names(communes_france)

########################################
# B.3.3 - Définition des classes et des couleurs du TCAM

bornes_tcam <- c(
  -Inf, -0.35, -0.15,
  0.15, 0.35, 0.75, Inf
)

libelles_tcam <- c(
  "Moins de -0,35 %",
  "De -0,35 % à -0,15 %",
  "De -0,15 % à +0,15 %",
  "De +0,15 % à +0,35 %",
  "De +0,35 % à +0,75 %",
  "+0,75 % ou plus"
)

# couleurs_tcam <- c(
#   "#2166AC",
#   "#92C5DE",
#   "#F7F7F2",
#   "#FDDBC7",
#   "#EF8A62",
#   "#B2182B"
# )

couleurs_tcam <- c(
  "#248BFF", #B4
  "#86C6FF", #B2
  "#FDF0C9", #J1 ou #FFE58E J2
  "#FFB9BB", #R2
  "#FB5A5A", #R4
  "#C4101D" #R6
)

# Classification du TCAM en 6 classes, avec libellés et couleurs
# associés pour la représentation cartographique.

length(bornes_tcam) - 1
length(libelles_tcam)
length(couleurs_tcam)

########################################
# B.3.4 - Préparation des données cartographiques

# Sélection des communes du territoire et jointure avec les populations
# municipales de M02 pour les deux années étudiées.
# La jointure conserve la géométrie et l'ensemble des communes sélectionnées.

communes_territoire_1 <- communes_france %>%
  filter(.data[[var_zonage]] == code_territoire) %>%
  left_join(
    M02 %>%
      select(
        dc,
        all_of(c(var_pmun_dnb_an1, var_pmun_dnb_an))
      ) %>%
      collect(),
    by = c("code" = "dc")
  )

# Contrôle des populations après jointure, sans affichage de la géométrie

nrow(communes_territoire_1)

head(
  st_drop_geometry(communes_territoire_1)[,
                                          c("code", var_pmun_dnb_an1, var_pmun_dnb_an)
  ]
)

colSums(
  is.na(
    st_drop_geometry(communes_territoire_1)[,
                                            c(var_pmun_dnb_an1, var_pmun_dnb_an)
    ]
  )
)

# Calcul du taux de croissance annuel moyen de la population communale (en %).

communes_territoire_1 <- communes_territoire_1 %>%
  mutate(
    tcam =
      ((.data[[var_pmun_dnb_an]] /
          .data[[var_pmun_dnb_an1]])^(1 / (an - an1)) - 1) * 100
  )

# Contrôle de la distribution des TCAM et des valeurs non finies.
# summary() fournit les principaux indicateurs statistiques.
# is.finite() repère les valeurs numériques finies ;
# ! inverse le test et sum() compte les valeurs non finies
# (NA, NaN, Inf et -Inf). Le résultat attendu est 0.

summary(communes_territoire_1$tcam)

sum(!is.finite(communes_territoire_1$tcam))

# Classification des communes selon leur TCAM et préparation des points cartographiques

communes_territoire_1 <- communes_territoire_1 %>%
  mutate(
    classe_tcam = cut(
      tcam,
      breaks = bornes_tcam,
      labels = libelles_tcam,
      right = FALSE,
      include.lowest = TRUE
    )
  )

table(communes_territoire_1$classe_tcam, useNA = "ifany")

# Création d'un point situé sur la surface de chaque commune pour
# positionner les cercles proportionnels sur la carte.
# Les attributs statistiques communaux sont conservés.

points_communes <- st_point_on_surface(communes_territoire_1)

st_geometry_type(communes_territoire_1)[1]
st_geometry_type(points_communes)[1]

########################################
# B.3.5 - Construction de la carte

# Définition du fichier PNG

fichier_png <- file.path(chemin_sorties_figures,
  "C-Dynamique démographique",
  "cartes",
  paste0(
    "TCAM_communes_",
    territoire_, "_", an1, "_", an, ".png"
  )
)

# Création du répertoire de sortie s'il n'existe pas.

dir.create(
  dirname(fichier_png),
  recursive = TRUE, # permet de créer les répertoires intermédiaires s'ils n'existent pas
  showWarnings = FALSE # évite notamment le message indiquant que le répertoire existe déjà
)

# Ouverture du périphérique graphique
# produit une image de 2 000 × 1 600 pixels, à une résolution de 200 dpi.

png(
  filename = fichier_png,
  width = 10,
  height = 8,
  units = "in",
  res = 200,
  pointsize = 12
)

# Initialisation de la carte et représentation des limites communales

mf_map(
  communes_territoire_1,
  col = "white",
  border = "grey70",
  lwd = 0.3,
  expandBB = c(0, 0.5, 0, 0)
)

mf_map(
  points_communes,
  var = c(
    var_pmun_dnb_an,     # variable déterminant la taille des cercles
    "classe_tcam"        # variable déterminant la couleur des cercles
  ),
  type = "prop_typo",    # symboles proportionnels avec couleurs qualitatives
  pal = couleurs_tcam,   # palette de couleurs des classes de TCAM
  val_order = libelles_tcam, # ordre des classes dans la légende
  border = "black",      # couleur du contour des cercles
  lwd = 0.3,             # épaisseur du contour des cercles
  inches = 0.25,         # taille de référence des cercles proportionnels
  # Le paramètre inches règle l'échelle visuelle des cercles :
  # son augmentation agrandit les symboles en conservant leurs proportions.
  add = TRUE,            # ajout des cercles sur le fond de carte
  leg_pos = c(
    "topleft",           # position de la légende de population
    "left"               # position de la légende du TCAM
  ),
  leg_title = c(
    paste0("Population ", an),       # titre de la légende des cercles
    "Évolution annuelle moyenne"     # titre de la légende des couleurs
  )
)

mf_title(
  txt = paste0(
    "Taux de croissance annuel moyen des communes\n",
    "de la population entre ", an1, " et ", an
  ),
  pos = "center",
  cex = 1.25
)

mf_credits(
  txt = paste0(
    "Source : Insee, recensements de la population de ", an1, " et ", an
  ),
  cex = 0.7,             # taille du texte de la source
  col = "grey50"         # couleur du texte de la source
)

dev.off()                # fermeture du fichier PNG et enregistrement

################################################################################
# Fin B.3 - taux croiss pop com et pmun.R -------------------------------------
################################################################################
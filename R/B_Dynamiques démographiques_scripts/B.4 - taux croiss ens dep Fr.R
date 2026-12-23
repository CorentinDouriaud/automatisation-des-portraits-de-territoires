
################################################################################
# B.4 - taux croiss ens dep Fr.R ------------------------------------------
################################################################################
#
# SOMMAIRE
#
# B.4.1 - Calcul du TCAM par département
# B.4.2 - Lecture et contrôle du GeoPackage
# B.4.3 - Définition des classes et des couleurs du TCAM
# B.4.4 - Préparation des données cartographiques
# B.4.5 - Préparation du fichier PNG
# B.4.6 - Construction et enregistrement de la carte
#
################################################################################

########################################
# B.4.1 - Calcul du TCAM par département

# Agrégation des populations communales par département
AGGM02_Fr <- M02 %>%
  select(
    dc,
    all_of(c(var_pmun_dnb_an1, var_pmun_dnb_an))
  ) %>%
  inner_join(
    dc_zonages %>%
      select(dc, dep) %>%
      distinct(),
    by = "dc"
  ) %>%
  group_by(dep) %>%
  summarise(
    across(
      all_of(c(var_pmun_dnb_an1, var_pmun_dnb_an)),
      ~ sum(.x, na.rm = TRUE)
    )
  ) %>%
  # Calcul du TCAM à partir des populations départementales
  transmute(
    dep,
    tcam =
      ((.data[[var_pmun_dnb_an]] /
          .data[[var_pmun_dnb_an1]])^(1 / (an - an1)) - 1) * 100
  ) %>%
  collect()

########################################
# B.4.2 - Lecture et contrôle du GeoPackage

########################################
# B.4.2 - Lecture et contrôle du GeoPackage

carte_FR <- file.path(chemin_fond,"dep_France_DOM_zoomPC_2025.gpkg")

# Vérification des couches disponibles
st_layers(carte_FR)

# Chargement des contours départementaux
dep_France_DOM_zoomPC_2025 <- st_read(
  dsn = carte_FR,
  layer = "dep_France_DOM_zoomPC_2025"
)

# Contrôle de la structure et du contenu
class(dep_France_DOM_zoomPC_2025)
names(dep_France_DOM_zoomPC_2025)
nrow(dep_France_DOM_zoomPC_2025)
str(dep_France_DOM_zoomPC_2025)
head(dep_France_DOM_zoomPC_2025)

# Vérification du type des codes utilisés pour la jointure
str(dep_France_DOM_zoomPC_2025$code)
str(AGGM02_Fr$dep)

########################################
# B.4.3 - Définition des classes et des couleurs du TCAM

# Définition des bornes, des libellés des couleurs et des couleurs 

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

couleurs_tcam <- c(
  "#248BFF", #B4
  "#86C6FF", #B2
  "#FDF0C9", #J1 ou #FFE58E J2
  "#FFB9BB", #R2
  "#FB5A5A", #R4
  "#C4101D" #R6
)

########################################
# B.4.4 - Préparation des données cartographiques

# Jointure des TCAM aux contours départementaux.
# Certains départements de la petite couronne possèdent deux entités géographiques.

dep_France_DOM_zoomPC_2025_tcam <- dep_France_DOM_zoomPC_2025 %>%
  left_join(
    AGGM02_Fr,
    by = c("code" = "dep")
  ) %>%
  mutate(
    classe_tcam = cut(
      tcam,
      breaks = bornes_tcam, 
      labels = libelles_tcam,
      right = FALSE,
      include.lowest = TRUE
    )
  )

# Contrôles B.4.4

nrow(dep_France_DOM_zoomPC_2025_tcam)

sum(is.na(dep_France_DOM_zoomPC_2025_tcam$tcam))

table(dep_France_DOM_zoomPC_2025_tcam$classe_tcam, useNA = "ifany")

table(dep_France_DOM_zoomPC_2025_tcam$code)[
  table(dep_France_DOM_zoomPC_2025_tcam$code) > 1
]

########################################
# B.4.5 - Préparation du fichier PNG

# En cas de fichier PNG verrouillé, vérifier qu'aucun périphérique
# graphique précédent n'est resté ouvert (dev.off() ou graphics.off()).

repertoire_cartes <- file.path(chemin_sorties_figures,
  "C-Dynamique démographique",
  "cartes"
)

dir.create(repertoire_cartes, recursive = TRUE, showWarnings = FALSE)

fichier_png <- file.path(
  repertoire_cartes,
  paste0("TCAM_Departements_", an1, "_", an, ".png")
)

png(
  filename = fichier_png,
  width = 10,
  height = 8,
  units = "in",
  res = 200,
  pointsize = 12
)

########################################
# B.4.6 - Construction et enregistrement de la carte

mf_map(
  dep_France_DOM_zoomPC_2025_tcam,
  var = "classe_tcam",
  type = "typo",
  pal = couleurs_tcam,
  border = "black",
  lwd = 0.4,
  
  leg_pos = "left",
  leg_title = NA,
  
  # Taille générale de la légende
  leg_size = 1.35,
  
  # Ajustements facultatifs
  leg_val_cex = 0.9,
  leg_box_cex = c(0.9, 0.9)
)

mf_title(
  txt = paste0("Taux de croissance annuel moyen\nde la population entre ",
               an1," et ", an),
  cex = 1.25
)

mf_credits(
  txt = paste0(
    "Source : Insee, recensements de la population de ",
    an1, " et ", an
  ),
  cex = 0.7,
  col = "grey50"
)

dev.off()

################################################################################
# Fin B.4 - taux croiss ens dep Fr.R ------------------------------------------
################################################################################
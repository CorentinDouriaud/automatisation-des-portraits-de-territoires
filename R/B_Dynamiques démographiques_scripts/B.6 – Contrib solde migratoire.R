
################################################################################
# B.6 - Carte du solde migratoire apparent
################################################################################
#
# SOMMAIRE
#
# B.6.1 – Préparation du fichier PNG
# B.6.2 – Construction et enregistrement de la carte
#
# Prérequis : exécution préalable de B.5
# Données cartographiques : communes_territoire_tcam
# Classes et couleurs : définies dans B.5.4
################################################################################

# B.6.1 – Préparation du fichier PNG

repertoire_cartes <- file.path(chemin_sorties_figures,
  "C-Dynamique démographique", "cartes"
)

dir.create(
  repertoire_cartes,
  recursive = TRUE,
  showWarnings = FALSE
)

fichier_png <- file.path(
  repertoire_cartes,
  paste0("Contribution_solde_migratoire_", an1, "_", an, ".png")
)

png(
  filename = fichier_png,
  width = 10,
  height = 8,
  units = "in",
  res = 200,
  pointsize = 12
)


# B.6.2 – Construction de la carte

# Carte choroplèthe des contributions communales
mf_map(
  communes_territoire_tcam,
  var = "classe_mig",
  type = "typo",
  pal = couleurs_contrib[
    match(
      as.character(communes_territoire_tcam$classe_mig),
      libelles_contrib
    )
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

# Titre
mf_title(
  txt = paste0(
    "Contribution du solde migratoire apparent à la croissance\n",
    "de la population entre ", an1, " et ", an
  ),
  cex = 1.2
)

# Source
mf_credits(
  txt = paste0(
    "Source : Insee, recensements de la population de ",
    an1, " et ", an,
    " ; état civil"
  ),
  cex = 0.7,
  col = "grey50"
)

# Enregistrement
dev.off()

################################################################################
# Fin - B.6 - Carte du solde migratoire apparent
################################################################################
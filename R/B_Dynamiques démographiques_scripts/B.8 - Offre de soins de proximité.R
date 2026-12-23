################################################################################
# B.8 - Offre de soins de proximité
################################################################################

# ==========================================================
# B.8.1 - Lecture des données BPE santé
# ==========================================================

fichier_bpe <- file.path(
  dossier_bpe,
  "BPE_D_SANTE_ACTION_SOCIALE.xlsx"
)

# Codes BPE des équipements étudiés
code_generalistes <- "D265"
code_pharmacies <- "D307"

# Importation des données brutes
bpe_sante_brut <- readxl::read_excel(
  fichier_bpe,
  sheet = "COM",
  col_names = TRUE,
  col_types = "text"
)

# Contrôle de la présence des deux équipements
stopifnot(
  code_generalistes %in% colnames(bpe_sante_brut),
  code_pharmacies %in% colnames(bpe_sante_brut)
)

# Contrôle des dimensions
dim(bpe_sante_brut)
# ==========================================================
# B.8.2 - Mise en forme des données communales
# ==========================================================

# ----------------------------------------------------------
# B.8.2.1 - Création du dictionnaire des équipements
# ----------------------------------------------------------

dictionnaire_bpe_sante <- data.frame(
  code = colnames(bpe_sante_brut),
  libelle = as.character(unlist(bpe_sante_brut[1, ]))
)

# Contrôle des libellés des équipements étudiés
print(
  dictionnaire_bpe_sante %>%
    filter(code %in% c(code_generalistes, code_pharmacies))
)


# ----------------------------------------------------------
# B.8.2.2 - Nettoyage des données communales
# ----------------------------------------------------------

# Suppression de la première ligne contenant les libellés
bpe_sante <- bpe_sante_brut[-1, ]

# Renommage des deux premières colonnes
colnames(bpe_sante)[1:2] <- c("code", "libelle")

# Conversion des effectifs en numérique
bpe_sante <- bpe_sante %>%
  mutate(across(-c(code, libelle), as.numeric))

# Contrôle de l'unicité des codes communaux
stopifnot(anyDuplicated(bpe_sante$code) == 0)

# Contrôle des dimensions
dim(bpe_sante)

# Aperçu des données
head(bpe_sante[, c("code", "libelle", "D265", "D307")])

# ==========================================================
# B.8.3 - Rattachement aux communes du territoire
# ==========================================================

# ----------------------------------------------------------
# B.8.3.1 - Extraction des équipements étudiés
# ----------------------------------------------------------

offre_soins <- bpe_sante %>%
  select(
    code,
    nb_generalistes = all_of(code_generalistes),
    nb_pharmacies = all_of(code_pharmacies)
  )

# Aperçu de la table nationale
head(offre_soins)


# ----------------------------------------------------------
# B.8.3.2 - Jointure avec les communes du territoire
# ----------------------------------------------------------

offre_soins_territoire <- communes_territoire %>%
  left_join(offre_soins, by = "code")

# Contrôle du nombre de communes après jointure
stopifnot(
  nrow(offre_soins_territoire) == nrow(communes_territoire)
)


# ----------------------------------------------------------
# B.8.3.3 - Contrôle des résultats
# ----------------------------------------------------------

controle_offre_soins <- offre_soins_territoire %>%
  sf::st_drop_geometry() %>%
  summarise(
    nb_communes = n(),
    
    total_generalistes = sum(nb_generalistes, na.rm = TRUE),
    total_pharmacies = sum(nb_pharmacies, na.rm = TRUE),
    
    communes_avec_generaliste = sum(nb_generalistes > 0, na.rm = TRUE),
    communes_avec_pharmacie = sum(nb_pharmacies > 0, na.rm = TRUE),
    
    na_generalistes = sum(is.na(nb_generalistes)),
    na_pharmacies = sum(is.na(nb_pharmacies))
  )

print(controle_offre_soins)

# ==========================================================
# B.8.4 - Calcul et validation des indicateurs de synthèse
# ==========================================================

# ----------------------------------------------------------
# B.8.4.1 - Contrôle avec les données agrégées de la BPE
# ----------------------------------------------------------

# Sélection de la feuille selon le niveau géographique
feuille_bpe_controle <- if (niveau == "dep") "DEP" else "EPCI"

# Code du territoire étudié
code_territoire_bpe <- if (niveau == "dep") depart else epci

# Importation des données agrégées
bpe_sante_agrege <- readxl::read_excel(
  fichier_bpe,
  sheet = feuille_bpe_controle,
  col_names = TRUE,
  col_types = "text"
)

# Suppression de la ligne des libellés
bpe_sante_agrege <- bpe_sante_agrege[-1, ]

# Renommage des deux premières colonnes
colnames(bpe_sante_agrege)[1:2] <- c("code", "libelle")

# Sélection du territoire et des équipements
controle_bpe_agrege <- bpe_sante_agrege %>%
  filter(code == code_territoire_bpe) %>%
  select(
    code,
    libelle,
    nb_generalistes = all_of(code_generalistes),
    nb_pharmacies = all_of(code_pharmacies)
  )

print(controle_bpe_agrege)

# ----------------------------------------------------------
# B.8.4.2 - Contrôle automatique de cohérence
# ----------------------------------------------------------

stopifnot(
  nrow(controle_bpe_agrege) == 1,
  
  controle_offre_soins$total_generalistes ==
    as.numeric(controle_bpe_agrege$nb_generalistes),
  
  controle_offre_soins$total_pharmacies ==
    as.numeric(controle_bpe_agrege$nb_pharmacies)
)

cat("\nContrôle BPE : concordance des effectifs validée.\n")

# ----------------------------------------------------------
# B.8.4.3 - Traitement des communes absentes de la BPE
# ----------------------------------------------------------

offre_soins_territoire <- offre_soins_territoire %>%
  mutate(
    presente_bpe = code %in% offre_soins$code,
    
    nb_generalistes = if_else(
      !presente_bpe, 0, nb_generalistes
    ),
    
    nb_pharmacies = if_else(
      !presente_bpe, 0, nb_pharmacies
    )
  )

# Contrôles

table(offre_soins_territoire$presente_bpe)

summary(offre_soins_territoire$nb_generalistes)
summary(offre_soins_territoire$nb_pharmacies)

# ==========================================================
# B.8.5 - Préparation du fond cartographique
# ==========================================================

# ----------------------------------------------------------
# B.8.5.1 - Rattachement des équipements aux chefs-lieux
# ----------------------------------------------------------

points_offre_soins <- chefs_lieux %>%
  filter(code %in% communes_territoire$code) %>%
  left_join(
    offre_soins_territoire %>%
      sf::st_drop_geometry() %>%
      select(code, nb_generalistes, nb_pharmacies),
    by = "code"
  )

# ----------------------------------------------------------
# B.8.5.2 - Sélection des communes équipées
# ----------------------------------------------------------

points_generalistes <- points_offre_soins %>%
  filter(nb_generalistes > 0) %>%
  arrange(desc(nb_generalistes))

points_pharmacies <- points_offre_soins %>%
  filter(nb_pharmacies > 0) %>%
  arrange(desc(nb_pharmacies))

# ----------------------------------------------------------
# B.8.5.3 - Contrôles
# ----------------------------------------------------------

cat("\nNombre de points - généralistes :",
    nrow(points_generalistes))

cat("\nNombre de points - pharmacies :",
    nrow(points_pharmacies))

cat("\nEffectif total - généralistes :",
    sum(points_generalistes$nb_generalistes))

cat("\nEffectif total - pharmacies :",
    sum(points_pharmacies$nb_pharmacies))

cat("\n")


# ==========================================================
# B.8.6 - Cartographie des médecins généralistes
# ==========================================================

# ----------------------------------------------------------
# B.8.6.1 - Fonction générique de cartographie des équipements
# ----------------------------------------------------------

dessiner_carte_equipements <- function(
    points_equipements,
    variable,
    titre,
    couleur = "#2166AC",
    taille_max = 4
) {
  
  # Sauvegarde des paramètres graphiques
  anciens_par <- par(no.readonly = TRUE)
  on.exit(par(anciens_par))
  
  par(mar = c(1, 1, 3, 1))
  
  # Fond cartographique : communes environnantes
  plot(
    sf::st_geometry(communes_emprise),
    col = "#F5F5F5",
    border = "#D0D0D0",
    lwd = 0.3,
    main = titre
  )
  
  # Communes du territoire étudié
  plot(
    sf::st_geometry(communes_territoire),
    col = "#E2E2E2",
    border = "#B0B0B0",
    lwd = 0.4,
    add = TRUE
  )
  
  # Cours d'eau
  plot(
    sf::st_geometry(fleuves_emprise),
    col = "#91BDD9",
    lwd = 0.6,
    add = TRUE
  )
  
  # Lacs et plans d'eau
  plot(
    sf::st_geometry(eau_emprise),
    col = "#C3DDEB",
    border = NA,
    add = TRUE
  )
  
  # Routes principales
  plot(
    sf::st_geometry(routes_AN_emprise),
    col = "#C98B8B",
    lwd = 0.7,
    add = TRUE
  )
  
  # Contour du territoire
  plot(
    sf::st_geometry(contour_territoire),
    col = NA,
    border = "#555555",
    lwd = 1.3,
    add = TRUE
  )
  
  # Effectifs des équipements
  effectifs <- points_equipements[[variable]]
  
  # Valeur maximale
  maximum <- max(c(0, effectifs), na.rm = TRUE)
  
  # Cercles proportionnels
  if (maximum > 0) {
    
    tailles <- taille_max * sqrt(effectifs / maximum)
    
    coordonnees <- sf::st_coordinates(points_equipements)
    
    points(
      coordonnees[, 1],
      coordonnees[, 2],
      pch = 21,
      cex = tailles,
      bg = adjustcolor(couleur, alpha.f = 0.65),
      col = couleur,
      lwd = 0.6
    )
    
    # Valeurs de référence pour la légende
    valeurs_legende <- pretty(c(0, maximum), n = 4)
    
    valeurs_legende <- valeurs_legende[
      valeurs_legende > 0 & valeurs_legende <= maximum
    ]
    
    valeurs_legende <- sort(unique(c(
      valeurs_legende, maximum
    )))
    
    # Légende des cercles proportionnels
    legend(
      "bottomleft",
      legend = valeurs_legende,
      pch = 21,
      pt.cex = taille_max * sqrt(valeurs_legende / maximum),
      pt.bg = adjustcolor(couleur, alpha.f = 0.65),
      col = couleur,
      title = "Nombre d'équipements",
      bty = "n",
      cex = 0.8,
      y.intersp = 1.8
    )
    
  }
  
  # Noms des principales villes
  if (nrow(villes_carte) > 0) {
    
    coord_villes <- sf::st_coordinates(villes_carte)
    
    text(
      coord_villes[, 1],
      coord_villes[, 2],
      labels = villes_carte$libelle,
      cex = 0.65,
      pos = 3,
      col = "#333333"
    )
    
  }
  
}

# ----------------------------------------------------------
# B.8.6.2 - Carte des médecins généralistes
# ----------------------------------------------------------

dessiner_carte_equipements(
  points_equipements = points_generalistes,
  variable = "nb_generalistes",
  titre = "Nombre de médecins généralistes par commune",
  couleur = "#2166AC",
  taille_max = 4
)

# ==========================================================
# B.8.7 - Cartographie des pharmacies
# ==========================================================

dessiner_carte_equipements(
  points_equipements = points_pharmacies,
  variable = "nb_pharmacies",
  titre = "Nombre de pharmacies par commune",
  couleur = "#238B45",
  taille_max = 4
)

# ==========================================================
# B.8.8 - Sauvegarde des cartes
# ==========================================================

# ----------------------------------------------------------
# B.8.8.1 - Définition du dossier de sortie
# ----------------------------------------------------------

dossier_sortie <- file.path(
  "R",
  "4_sorties_figures",
  versionSL42_,
  niveau,
  territoire_,
  "B-Population",
  "cartes"
)

dir.create(
  dossier_sortie,
  recursive = TRUE,
  showWarnings = FALSE
)

# ----------------------------------------------------------
# B.8.8.2 - Sauvegarde de la carte des médecins généralistes
# ----------------------------------------------------------

fichier_sortie <- file.path(
  dossier_sortie,
  "B.8 - Médecins généralistes.png"
)

png(
  filename = fichier_sortie,
  width = 3200,
  height = 2000,
  res = 250
)

dessiner_carte_equipements(
  points_equipements = points_generalistes,
  variable = "nb_generalistes",
  titre = "Nombre de médecins généralistes par commune",
  couleur = "#2166AC",
  taille_max = 4
)

dev.off()

cat("\nCarte enregistrée :", fichier_sortie, "\n")

# ----------------------------------------------------------
# B.8.8.3 - Sauvegarde de la carte des pharmacies
# ----------------------------------------------------------

fichier_sortie <- file.path(
  dossier_sortie,
  "B.8 - Pharmacies.png"
)

png(
  filename = fichier_sortie,
  width = 3200,
  height = 2000,
  res = 250
)

dessiner_carte_equipements(
  points_equipements = points_pharmacies,
  variable = "nb_pharmacies",
  titre = "Nombre de pharmacies par commune",
  couleur = "#238B45",
  taille_max = 4
)

dev.off()

cat("\nCarte enregistrée :", fichier_sortie, "\n")

# ==========================================================
# FIN : B.8 - Offre de soins de proximité
# ==========================================================

# Packages utilisés : tidyr, dplyr, purrr

# Dossier racine des départements
dossier_dep <- file.path("R", "4_sorties_figures", "2026_2", "dep")

# Départements de la région Auvergne-Rhône-Alpes
departements <- c(
  "01-Ain",
  "03-Allier",
  "07-Ardèche",
  "15-Cantal",
  "26-Drôme",
  "38-Isère",
  "42-Loire",
  "43-Haute-Loire",
  "63-Puy-de-Dôme",
  "69-Rhône",
  "73-Savoie",
  "74-Haute-Savoie"
)

# Thématiques de chaque département
thematiques <- c(
  "A-Topographie",
  "B-Population",
  "C-Dynamique démographique",
  "D-Tissu economique",
  "E-Population active",
  "F-Richesse du territoire",
  "G-Conditions de vie",
  "H-Transition écologique-environnement"
)

# Types de fichiers de chaque thématique
types_sortie <- c("rds", "cartes", "xlsx")

# Chemin de chaque dossier à créer, par combinaison des trois niveaux
chemins <- tidyr::expand_grid(
  departement = departements,
  thematique = thematiques,
  type = types_sortie
) |>
  dplyr::mutate(
    chemin = file.path(dossier_dep, departement, thematique, type)
  ) |>
  dplyr::pull(chemin)

# Création des dossiers, sans erreur ni avis si certains existent déjà
purrr::walk(chemins, dir.create, recursive = TRUE, showWarnings = FALSE)

# Vérification : tous les dossiers doivent exister
stopifnot(all(dir.exists(chemins)))
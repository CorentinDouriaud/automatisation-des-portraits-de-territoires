################################################################################
# 3 - Extraction de descriptif_tables
################################################################################

library(arrow)
library(openxlsx)

# Les variables versionSL42 et chem_fichier_parquet
# sont déjà définies dans 2 - Parametrage.R

# Lecture du fichier Parquet
descriptif_tables <- arrow::read_parquet(
  file.path(chem_fichier_parquet, "descriptif_tables.parquet")
)

# Répertoire de sortie dans le projet RStudio
repertoire_sortie <- file.path("documentation/calc")

# Création du répertoire si nécessaire
dir.create(repertoire_sortie, recursive = TRUE, showWarnings = FALSE)
# recursive = TRUE signifie que R peut créer tous les répertoires intermédiaires
# nécessaires, s'ils n'existent pas
# showWarnings = FALSE signifie que R n'affichera pas les messages d'avertissement.
# Attention : cela masque aussi d'autres avertissements, notamment si R n'a pas 
# les droits nécessaires pour créer le répertoire.
# Alternativement, on pourrait écrire :
# if (!dir.exists(repertoire_sortie)) {
#    dir.create(repertoire_sortie)
# }

# Nom du fichier Excel
fichier_sortie <- file.path(
  repertoire_sortie,
  paste0("descriptif_tables_", versionSL42, ".xlsx")
)

# Export Excel
openxlsx::write.xlsx(
  descriptif_tables,
  fichier_sortie,
  overwrite = TRUE
)

cat("Fichier créé :", fichier_sortie, "\n")

# "\n " indique un retour à la ligne après affichage

# cat("Bonjour", "\n")
# cat("Au revoir")
# renvoie : 
# Bonjour
# Au revoir

# cat("Bonjour")
# cat("Au revoir")
# renvoie : 
# BonjourAu revoir

# Astuce : cat("Première ligne\n\nDeuxième ligne\n")
# renvoie :
# Première ligne
#
#Deuxième ligne

################################################################################
# Fin : 3 - Extraction de descriptif_tables
################################################################################

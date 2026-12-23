#--------------------------------------------------------------------------
# Téléchargement du fichier sirene etab depuis data.gouv.fr               -
#--------------------------------------------------------------------------

# Charger les packages nécessaires
library(httr)
library(utils)

# Paramètres

# Définition des chemins 
PATH_DATA  <- "data"       
PATH_INPUT <- file.path(PATH_DATA, "input") # répertoire input (non utilisé pour le téléchargement final, mais on le crée)
PATH_FINAL <- file.path(PATH_DATA, "final") # répertoire final pour le fichier téléchargé
PATH_OUTPUT <- "output"
PARQUET_NAME <- "StockEtablissement_utf8.parquet"

# Création des dossiers s'ils n'existent pas 
for (path in c(PATH_DATA, PATH_INPUT, PATH_FINAL)){
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

# Chemin de sortie final (on télécharge directement ici)
parquet_final <- file.path(PATH_FINAL, PARQUET_NAME)

# URL du fichier (Data.gouv)
url <- "https://www.data.gouv.fr/api/1/datasets/r/a29c1297-1f92-4e2a-8f6b-8c902ce96c5f"

# dernière version arrêtée au 1er juin 2026

# Télécharger avec timeout important et mesurer la durée
cat("Téléchargement en cours vers : ", normalizePath(PATH_FINAL, mustWork = FALSE), "\n", sep = "")
start_time <- Sys.time()

options(timeout = 10000)  # 10000 secondes
# Si tu veux écraser un fichier existant, supprime-le avant
if (file.exists(parquet_final)) {
  unlink(parquet_final, force = TRUE)
}

download.file(url, destfile = parquet_final, mode = "wb", method = "libcurl")

end_time <- Sys.time()
duree    <- end_time - start_time
cat("Téléchargement terminé en ", round(as.numeric(duree), 2), " ", attr(duree, "units"), "\n", sep = "")

# Vérification que le fichier existe et n'est pas vide
if (!file.exists(parquet_final) || file.size(parquet_final) == 0) {
  stop("Le fichier PARQUET n'existe pas ou est vide: ", parquet_final)
}

cat("Fichier enregistré dans : ", normalizePath(parquet_final, mustWork = TRUE), "\n", sep = "")

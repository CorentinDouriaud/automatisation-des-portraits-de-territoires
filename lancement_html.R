# Packages utilisés : quarto, purrr

# Départements à produire
departements <- c("01")
versionSL42 <- "V26_2"
################################################################################
source("R/1_lancement/1 - Import packages.R")
source("R/2_fonctions/fonctions.R")
source("R/5_rendu_qmd/constantes.R")
source("R/5_rendu_qmd/fonctions_rendus_qmd.R")

# Rendu de chaque département, l'un après l'autre
statuts <- purrr::map_lgl(purrr::set_names(departements), generer_diapo)

# Bilan
if (any(!statuts)) {
  message(
    "Départements en échec : ",
    paste(names(statuts)[!statuts], collapse = ", ")
  )
} else {
  message("Tous les départements ont été générés.")
}


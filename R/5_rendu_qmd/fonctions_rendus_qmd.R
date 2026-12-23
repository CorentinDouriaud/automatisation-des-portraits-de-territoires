#' Titre de la présentation d'un département
#'
#' @param dep Code du département, en texte.
#' @param titres Vecteur nommé : code vers complément du nom avec article.
#' @return Titre, avec le retour à la ligne attendu par le thème.
titre_departement <- function(dep, titres = titres_departements) {
  
  # Complément du nom, ou le numéro si le département n'est pas dans la liste
  complement <- if (dep %in% names(titres)) {
    titres[[dep]]
  } else {
    paste0("n° ", dep)
  }
  
  # Titre complet
  paste0("Le département ", complement, "<br>")
}

#' Générer la diapositive d'un département
#'
#' @param dep Code du département, en texte.
#' @param fichier_qmd Document Quarto à rendre.
#' @return TRUE si le rendu a réussi, FALSE sinon.
generer_diapo <- function(dep, fichier_qmd = "index.qmd") {
  
  # Message de début
  message("Rendu du département ", dep, "...")
  
  # Rendu avec le département en paramètre et le titre adapté
  tryCatch(
    {
      quarto::quarto_render(
        input = fichier_qmd,
        output_file = paste0("diapo_", dep, ".html"),
        execute_params = list(dep = dep, versionSL42 = versionSL42),
        metadata = list(title = titre_departement(dep)),
        as_job = FALSE
      )
      TRUE
    },
    error = function(e) {
      message("Échec pour le département ", dep, " : ", conditionMessage(e))
      FALSE
    }
  )
}

#' Noms de dossiers "code-Nom" des départements demandés
#'
#' @param codes Codes de départements, en texte (par exemple c("15", "2A")).
#' @param referentiel Vecteur de tous les départements, au format "code-Nom".
#' @return Vecteur de noms de dossiers, dans l'ordre des codes demandés.
noms_departements <- function(codes, referentiel = departements_france) {
  
  # Codes normalisés : texte, majuscules, sans doublon, deux caractères au moins
  codes <- unique(toupper(as.character(codes)))
  codes <- dplyr::if_else(nchar(codes) == 1, paste0("0", codes), codes)
  
  # Code de chaque département du référentiel
  codes_referentiel <- sub("-.*$", "", referentiel)
  
  # Vérification : tous les codes demandés doivent exister
  inconnus <- setdiff(codes, codes_referentiel)
  if (length(inconnus) > 0) {
    stop(
      "Code(s) de département inconnu(s) : ",
      paste(inconnus, collapse = ", "),
      call. = FALSE
    )
  }
  
  # Noms de dossiers, dans l'ordre demandé
  referentiel[match(codes, codes_referentiel)]
}
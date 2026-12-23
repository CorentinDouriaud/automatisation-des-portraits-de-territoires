#'
#' @param fond_com Fond communal simplifié
#' @param colonne_regr Nom, en texte, de la colonne de regroupement
#'   (par exemple "dep" ou "reg"). Pour garder les communes, passer
#'   la colonne de leur code.
#' @param garder Part des sommets conservée, entre 0 et 1.
#' @return Fond regroupé simplifié


fusion_communes <- function(fond_com,colonne_regr, garder = 0.05) {
  
  # Fusion des communes simplifiées selon la colonne de regroupement
  fond_com |>
    group_by(across(all_of(colonne_regr))) |>
    summarise(.groups = "drop") |>
    # Passage en degrés pour mapgl
    st_transform(4326)
}
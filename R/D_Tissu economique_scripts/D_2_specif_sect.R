# Fonction de calcul de la part de chaque secteur dans l'emploi total du territoire
calcul_spec <- function(data) {
  # Effectif salarié total du territoire
  effsal <- data$effsal
  res  <- data |>
    dplyr::select(dplyr::starts_with("nbpostes_n38")) |>
    # On inverse colonnes et lignes
    tidyr::pivot_longer(dplyr::everything(), names_to = "secteur", values_to = "eff") |>
    # On retire le préfixe des noms pour garder uniquement le secteur
    dplyr::mutate(secteur = sub("nbpostes_n38", "", secteur)) |>
    # Part du secteur dans l'effectif salarié total
    dplyr::mutate(eff = eff/effsal) |>
    # Suppression de l'interim
    dplyr::filter(secteur != "NZB")
  return(res)
}

# Indice de spécificité : part du secteur dans le département / part dans la région
M04_specif_secteur <- calcul_spec(M04_emploi_secteurs_dep) |>
  # Rapprochement des parts du département (eff.x) et de la région (eff.y)
  inner_join(calcul_spec(M04_emploi_secteurs_reg), by = "secteur") |>
  # Ajout du libellé de chaque secteur
  dplyr::mutate(lib_secteur = naf_ajouter_libelles(secteur, niveau = "A38")) |>
  # Calcul de l'indice, base 1, arrondi à une décimale
  mutate(spec_sect = round(eff.x/eff.y, 1))

# Fonction du diagramme en batons
diagramme_specificite_secteur <- function(n = 20) {
  
  df_spec <- M04_specif_secteur |>
    # Écart à la référence (1) et couleur selon sur / sous-représentation
    dplyr::mutate(
      ecart = spec_sect - 1,
      color = ifelse(spec_sect >= 1, "#1f77b4", "#d95f02")
    ) |>
    # Les n secteurs qui pèsent le plus dans l'emploi du département
    dplyr::slice_max(abs(eff.x), n = 20, with_ties = FALSE) |>
    # Tri croissant : le plus spécifique apparaît en haut
    dplyr::arrange(ecart)
  
  # Construction du diagramme
  df_spec |>
    echarts4r::e_charts(lib_secteur, height = 800, width = "100%") |>
    # Barres de l'écart à 1, sans légende
    echarts4r::e_bar(ecart, legend = FALSE) |>
    # Couleur propre à chaque barre
    echarts4r::e_add_nested("itemStyle", color) |>
    # Barres horizontales
    echarts4r::e_flip_coords() |>
    # Graduations de l'axe : on remet l'écart en indice (+ 1)
    echarts4r::e_x_axis(
      axisLabel = list(
        formatter = htmlwidgets::JS("function(v){ return (Number(v) + 1).toLocaleString('fr-FR'); }")
      )
    ) |>
    # Libellés des secteurs : tous affichés, sur deux lignes maximum
    echarts4r::e_y_axis(
      axisLabel = list(
        interval = 0,             # affiche tous les libellés
        width = 140,              # largeur maximale du libellé
        height = 28,              # hauteur maximale du libellé
        overflow = "break",       # retour à la ligne automatique
        lineOverflow = "truncate",
        ellipsis = "…",
        fontSize = 16,
        lineHeight = 13
      )
    ) |>
    # Infobulle au survol : nom du secteur et indice à une décimale
    echarts4r::e_tooltip(
      trigger = "item",
      formatter = htmlwidgets::JS("
        function(p) {
          return '<b>' + p.name + '</b><br/>Indice : ' +
                 (Number(p.value[0]) + 1).toLocaleString('fr-FR', {minimumFractionDigits: 1, maximumFractionDigits: 1});
        }
      ")
    )
}

saveRDS(diagramme_specificite_secteur(),
        file.path(chemin_sorties_tissu_economique,"rds","diagramme_specificite_secteur.rds")
)

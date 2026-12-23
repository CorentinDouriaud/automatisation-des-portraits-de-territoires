# Création de la palette de couleurs
set.copie.palette(FALSE)
couleurs_arbre <- palette_sur_mesure(
    list(couleur = "Rouge",positif = 1),
    list(couleur = "Bleu",positif = 1),
    list(couleur = "Jaune",positif = 1),
    list(couleur = "Vert",positif = 1),
    list(couleur = "Violet",positif = 1)
)

# Fonction de création du treemap
diagramme_batons_secteur_emploi <- function(palette = couleurs_arbre) {
    
  
  df_tree <- M04_emploi_secteurs_dep |>
    dplyr::select(dplyr::starts_with("nbpostes_n38")) |>
    # On inverse colonnes et lignes
    tidyr::pivot_longer(dplyr::everything(), names_to = "secteur", values_to = "eff") |>
    # On retire le préfixe des noms pour garder uniquement le secteur
    dplyr::mutate(secteur = sub("nbpostes_n38", "", secteur)) |>
    # Suppression de l'interim
    dplyr::filter(secteur != "NZB") |>
    # Ajout du libellé de chaque secteur
    dplyr::mutate(lib_secteur = naf_ajouter_libelles(secteur, niveau = "A38")) |>
    # Somme des effectifs par libellé
    dplyr::group_by(lib_secteur) |>
    dplyr::summarise(eff = sum(eff, na.rm = TRUE), .groups = "drop") |>
    # Les n plus gros secteurs affichés
    dplyr::slice_max(eff, n = 20, with_ties = FALSE)    
  
  # Palette répétée pour couvrir toutes les cases (1re couleur pour le plus gros secteur)
  couleurs <- rep_len(palette, nrow(df_tree))
  
  # arbre construit à la main : une liste de {name, value}
  arbre <- lapply(seq_len(nrow(df_tree)), function(i) {
    list(
      name = df_tree$lib_secteur[i],
      value = df_tree$eff[i],
      # Couleur de fond de la case
      itemStyle = list(color = couleurs[i])
    )
  })
  
  # COnstruction de l'arbre
  df_tree |>
    echarts4r::e_charts(height = 600, width = "100%") |>
    echarts4r::e_list(list(
      series = list(list(
        type = "treemap",
        data = arbre,
        roam = FALSE,
        # Pour enlever les sous-secteurs
        breadcrumb = list(show = FALSE),
        # Les étiquettes dans les carrés
        label = list(
          fontSize = 18,
          show = TRUE,
          formatter = htmlwidgets::JS(
            "function(p){ return p.name + '\\n' + p.value.toLocaleString('fr-FR'); }"
          )
        )
      )),
      # Les étiquettes au passage de la souris
      tooltip = list(
        formatter = htmlwidgets::JS(
          "function(p){ return '<b>' + p.name + '</b><br/>' + p.value.toLocaleString('fr-FR') + ' postes'; }"
        )
      )
    ))
}

saveRDS(diagramme_batons_secteur_emploi(),
        file.path(chemin_sorties_tissu_economique,"rds","diagramme_batons_secteur_emploi.rds")
)

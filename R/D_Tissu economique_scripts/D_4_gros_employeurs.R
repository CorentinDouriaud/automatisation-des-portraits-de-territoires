# Création des libellés pour le tableau

tableau_reactable_gros_employeurs <- function(){
  
  # Chaque colonne du data frame devient une ligne, dans l'ordre demandé
flores_gros_employeurs_dep |>
    mutate(nom = ifelse(nomet =="",nomen,nomet))|>
    select(nom, pub_priv, lib_dc, lib_a38, treffect) |>
    reactable(
      pagination = TRUE,
      defaultPageSize = 7,
      searchable = TRUE,
      bordered   = TRUE,
      highlight  = TRUE,
      columns = list(
        nom  = colDef(name = "Nom"),
        lib_dc = colDef(name = "Commune"),
        pub_priv = colDef(name = "Sphère"),
        lib_a38 = colDef(name = "Activité"),
        treffect = colDef(name = "Effectifs")
        
      ),
    theme = reactable::reactableTheme(
      borderColor      = "#dfe2e5",
      highlightColor   = "#f0f5f9",
      headerStyle      = list(
        fontWeight   = "600",
        borderBottom = "2px solid #555",
        background   = "transparent"
      ),
      cellStyle        = list(display = "flex", flexDirection = "column", justifyContent = "center"),
      style            = list(fontFamily = "inherit")
    )
  )
}

saveRDS(tableau_reactable_gros_employeurs(),
        file.path(chemin_sorties_tissu_economique,"rds","tableau_reactable_gros_employeurs.rds")
)
# Structure du tableau : libellé et niveau de chaque ligne (1 = total, 2 = détail, 3 = "dont")
structure_tableau <- data.frame(
  libelle = c("Activités présentielles",
              "Établissements du domaine public",
              "dont OZ Administration publique",
              "dont PZ Enseignement",
              "dont QA Activités pour la santé humaine",
              "dont QB Hébergement médico-social et social et action sans hébergement",
              "Établissements hors domaine public",
              "Activités productives",
              "Établissements du domaine public",
              "Établissements hors domaine public",
              "Ensemble",
              "Établissements du domaine public",
              "Établissements hors domaine public"),
  niveau = c(1, 2, 3, 3, 3, 3, 2, 1, 2, 2, 1, 2, 2)
)

# Fonction qui renvoie les postes des 13 lignes pour un territoire
postes_territoire <- function(df) {
  c(
    # Activités présentielles
    df$eff_resi,
    # Établissements du domaine public
    df$eff_resi_pub,
    # Détail des secteurs publics : OZ, PZ, QA, QB
    df$nbpostes_n38OZ_p,
    df$nbpostes_n38PZ_p,
    df$nbpostes_n38QA_p,
    df$nbpostes_n38QB_p,
    # Établissements hors domaine public
    df$eff_resi - df$eff_resi_pub,
    # Activités productives
    df$eff_prod,
    # Établissements du domaine public
    df$eff_prod_pub,
    # Établissements hors domaine public
    df$eff_prod - df$eff_prod_pub,
    # Ensemble
    df$effsal,
    # Établissements du domaine public
    df$eff_resi_pub + df$eff_prod_pub,
    # Établissements hors domaine public
    df$effsal - df$eff_resi_pub - df$eff_prod_pub
  )
}

# Fonction du tableau comparant le département et la région
tableau_reactable_prive_public <- function(df1 = M04_public_prive_dep,
                                           df2 = M04_public_prive_reg,
                                           noms_territoires = c(depart_, region_)) {
  
  # Variables nécessaires au calcul des lignes
  variables <- c("effsal", "eff_prod", "eff_prod_pub", "eff_resi", "eff_resi_pub",
                 "nbpostes_n38OZ_p", "nbpostes_n38PZ_p", "nbpostes_n38QA_p", "nbpostes_n38QB_p")
  
  # Postes de chaque ligne pour le département et pour la région
  postes_dep <- postes_territoire(df1)
  postes_reg <- postes_territoire(df2)
  
  # Construction du tableau : postes et part dans l'effectif total du territoire
  tab <- data.frame(
    lib        = structure_tableau$libelle,
    postes_dep = postes_dep,
    pct_dep    = 100 * postes_dep / df1$effsal,
    postes_reg = postes_reg,
    pct_reg    = 100 * postes_reg / df2$effsal
  )
  
  # Format des colonnes de postes : espace des milliers
  col_postes <- reactable::colDef(
    name = "Postes",
    align = "right",
    format = reactable::colFormat(separators = TRUE, locales = "fr-FR")
  )
  
  # Format des colonnes de parts : une décimale, virgule
  col_pct <- reactable::colDef(
    name = "%",
    align = "right",
    format = reactable::colFormat(digits = 1, locales = "fr-FR")
  )
  
  # Affichage du tableau
  reactable::reactable(
    tab,
    pagination = FALSE,
    sortable   = FALSE,
    bordered   = TRUE,
    highlight  = TRUE,
    # Lignes plus serrées
    compact = TRUE,
    # En-têtes groupés : un par territoire
    columnGroups = list(
      reactable::colGroup(name = noms_territoires[1], columns = c("postes_dep", "pct_dep")),
      reactable::colGroup(name = noms_territoires[2], columns = c("postes_reg", "pct_reg"))
    ),
    # Colonnes : libellés à gauche, puis postes et parts de chaque territoire
    columns = list(
      lib = reactable::colDef(
        name = "Sphère d'activité",
        minWidth = 300,
        headerVAlign = "center",
        # Retrait des lignes "dont"
        cell = function(value, index) {
          if (structure_tableau$niveau[index] == 3) {
            htmltools::div(style = "padding-left: 16px;", value)
          } else {
            value
          }
        }
      ),
      postes_dep = col_postes,
      pct_dep    = col_pct,
      postes_reg = col_postes,
      pct_reg    = col_pct
    ),
    # Style des lignes : gras pour les totaux, italique pour les "dont"
    rowStyle = function(index) {
      niveau <- structure_tableau$niveau[index]
      if (niveau == 1) {
        list(fontWeight = "bold")
      } else if (niveau == 3) {
        list(fontStyle = "italic")
      }
    },
    # Style du tableau : bordures et en-têtes
    theme = reactable::reactableTheme(
      borderColor      = "#dfe2e5",
      highlightColor   = "#f0f5f9",
      headerStyle = list(
        fontWeight = "bold",
        textAlign = "center",
        background = "#ede4e4"
      ),
      groupHeaderStyle = list(
        fontWeight = "bold",
        textAlign = "center",
        background = "#ede4e4"
      ),
      style = list(fontFamily = "inherit", fontSize = 16)
    )
  )
}

saveRDS(tableau_reactable_prive_public(),
        file.path(chemin_sorties_tissu_economique,"rds","tableau_reactable_prive_public.rds")
)

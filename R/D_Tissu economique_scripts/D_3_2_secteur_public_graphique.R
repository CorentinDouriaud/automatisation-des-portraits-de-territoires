# Création de la palette de couleurs
couleur_bleu <- insee.pal2("Bleu",7,0,-1)
couleur_jaune <- insee.pal2("Jaune",3,0,-1)

# Fonction qui choisit un texte noir ou blanc selon la luminosité de la couleur
couleur_texte <- function(hex) {
  rgb <- grDevices::col2rgb(hex)
  luminance <- (0.299 * rgb[1] + 0.587 * rgb[2] + 0.114 * rgb[3]) / 255
  ifelse(luminance > 0.6, "#000000", "#ffffff")
}

# Fonction qui crée un noeud de l'arbre : un noeud avec enfants prend la somme de ses enfants
noeud <- function(nom, valeur, couleur, valeur_parent = NULL, enfants = NULL,
                  couleur_label = couleur_texte(couleur)) {
  n <- list(
    name = nom,
    itemStyle = list(color = couleur),
    label = list(color = couleur_label)
  )
  # Valeur portée uniquement par les noeuds sans enfants
  if (is.null(enfants)) n$value <- valeur
  if (!is.null(enfants)) n$children <- enfants
  # Part dans le niveau supérieur, utilisée par l'infobulle
  if (!is.null(valeur_parent)) n$part_parent <- 100 * valeur / valeur_parent
  n
}

# Fonction du sunburst : sphères, public / hors public, puis détail du public présentiel
sunburst_sphere_public_prive <- function(data = M04_public_prive_dep) {
  
  # Variables nécessaires au calcul des parts
  variables <- c("eff_resi", "eff_prod", "eff_resi_pub", "eff_prod_pub",
                 "nbpostes_n38OZ_p", "nbpostes_n38PZ_p", "nbpostes_n38QA_p", "nbpostes_n38QB_p")
  
  # Vérification : une seule ligne dans le data frame
  stopifnot(nrow(data) == 1)
  # Vérification : toutes les variables existent dans le data frame
  stopifnot("Variables absentes du data frame" = all(variables %in% names(data)))
  
  # Total des postes du territoire
  total <- data$eff_resi + data$eff_prod
  
  # Reste du domaine public présentiel, non détaillé dans les 4 secteurs
  autres_public <- data$eff_resi_pub - (data$nbpostes_n38OZ_p + data$nbpostes_n38PZ_p +
                                          data$nbpostes_n38QA_p + data$nbpostes_n38QB_p)
  
  # Arbre des données : sphère, puis public / hors public, puis détail
  arbre <- list(
    noeud("Activités présentielles", data$eff_resi, couleur_bleu[1], enfants = list(
      noeud("Hors domaine public", data$eff_resi - data$eff_resi_pub, couleur_bleu[2],
            valeur_parent = data$eff_resi),
      noeud("Domaine public", data$eff_resi_pub, couleur_bleu[3], valeur_parent = data$eff_resi, enfants = list(
        noeud("Administration publique", data$nbpostes_n38OZ_p, couleur_bleu[4],
              valeur_parent = data$eff_resi_pub, couleur_label = "#333333"),
        noeud("Enseignement", data$nbpostes_n38PZ_p, couleur_bleu[5],
              valeur_parent = data$eff_resi_pub, couleur_label = "#333333"),
        noeud("Santé humaine", data$nbpostes_n38QA_p, couleur_bleu[6],
              valeur_parent = data$eff_resi_pub, couleur_label = "#333333"),
        noeud("Hébergement médico-social et action sociale", data$nbpostes_n38QB_p, couleur_bleu[7],
              valeur_parent = data$eff_resi_pub, couleur_label = "#333333"),
        noeud("Autres établissements du domaine public", autres_public, couleur_bleu[8],
              valeur_parent = data$eff_resi_pub, couleur_label = "#333333")
      ))
    )),
    noeud("Activités productives", data$eff_prod, couleur_jaune[1], enfants = list(
      noeud("Hors domaine public", data$eff_prod - data$eff_prod_pub, couleur_jaune[2],
            valeur_parent = data$eff_prod),
      noeud("Domaine public", data$eff_prod_pub, couleur_jaune[3], valeur_parent = data$eff_prod)
    ))
  )
  
  # Étiquette : nom et part dans l'ensemble des postes
  formatter_label <- htmlwidgets::JS(paste0(
    "function(p){ return p.name + '\\n' + (100 * p.value / ",
    format(total, scientific = FALSE),
    ").toFixed(1).replace('.', ',') + ' %'; }"
  ))
  
  # Infobulle : effectif, part dans l'ensemble et part dans le niveau supérieur
  formatter_tooltip <- htmlwidgets::JS(paste0(
    "function(p){ ",
    "var t = '<b>' + p.name + '</b><br/>' + p.value.toLocaleString('fr-FR') + ' postes<br/>' + ",
    "(100 * p.value / ", format(total, scientific = FALSE),
    ").toFixed(1).replace('.', ',') + ' % de l’ensemble'; ",
    "if (p.data.part_parent !== undefined) { ",
    "t += '<br/>' + p.data.part_parent.toFixed(1).replace('.', ',') + ' % de ' + ",
    "p.treePathInfo[p.treePathInfo.length - 2].name; } ",
    "return t; }"
  ))
  
  # Étiquette sur une seule ligne, pour l'anneau extérieur
  formatter_une_ligne <- htmlwidgets::JS(paste0(
    "function(p){ return p.name + ' ' + (100 * p.value / ",
    format(total, scientific = FALSE),
    ").toFixed(1).replace('.', ',') + ' %'; }"
  ))
  
  # Construction du graphique
  data |>
    echarts4r::e_charts(height = 620, width = "100%") |>
    echarts4r::e_list(list(
      series = list(list(
        type = "sunburst",
        data = arbre,
        # Rayon de la série : les rayons des anneaux en sont des parts
        radius = c("0%", "100%"),
        # Centre légèrement abaissé pour laisser la place au titre
        center = c("50%", "50%"),
        # Pas de tri automatique : on garde l'ordre des données
        sort = htmlwidgets::JS("null"),
        # Clic : zoom sur la branche, clic au centre pour revenir
        nodeClick = "rootToNode",
        # Survol : la branche concernée reste en évidence
        emphasis = list(focus = "ancestor"),
        itemStyle = list(borderColor = "#ffffff", borderWidth = 1),
        label = list(formatter = formatter_label),
        # Anneaux plus grands : le premier élément correspond à la racine invisible
        levels = list(
          structure(list(), names = character(0)),
          list(r0 = "10%", r = "33%",
               label = list(rotate = 0, fontSize = 15, minAngle = 8)),
          list(r0 = "33%", r = "64%",
               label = list(rotate = 0, fontSize = 13, minAngle = 8,
                            width = 85, overflow = "break")),
          list(r0 = "66%", r = "90%",
               label = list(position = "outside", rotate = 0, fontSize = 13,
                            width = 170, overflow = "break", minAngle = 3,
                            padding = 2, silent = FALSE,
                            formatter = formatter_une_ligne))
        )
      )),
      # Les étiquettes au passage de la souris
      tooltip = list(trigger = "item", formatter = formatter_tooltip)
    ))
}

saveRDS(sunburst_sphere_public_prive(),
        file.path(chemin_sorties_tissu_economique,"rds","sunburst_sphere_public_prive.rds")
)
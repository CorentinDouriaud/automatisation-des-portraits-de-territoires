# Import des données d'estimations d'emplois
donnees_est_emp <- read.csv2(
  file.path(chemin_entrees_donnees,"D_Tissu economique_donnees/donnees_D_1_evol_volume_emploi.csv"),
  sep = ",") |>
  # Filtre pour avoir le total sur la région et ses départements
  filter(NA5=="T", STATUT =="ENS", substr(GEO,2,3)=="84")

# Packages utilisés : dplyr, purrr, echarts4r, htmlwidgets

# Libellés des territoires d'Auvergne-Rhône-Alpes
# Le code d'un département est "F84" suivi de son numéro
libelles_geo_aura <- c(
  F84   = "Auvergne-Rhône-Alpes",
  F8401 = "Ain",
  F8403 = "Allier",
  F8407 = "Ardèche",
  F8415 = "Cantal",
  F8426 = "Drôme",
  F8438 = "Isère",
  F8442 = "Loire",
  F8443 = "Haute-Loire",
  F8463 = "Puy-de-Dôme",
  F8469 = "Rhône",
  F8473 = "Savoie",
  F8474 = "Haute-Savoie"
)

#' Bar chart race des effectifs d'emploi, région et départements
#'
#' @param data Data frame avec les colonnes ANNEE2, GEO et EFFTOT.
#' @param dep_focus Département affiché en jaune ("69" ou "F8469"), ou NULL.
#' @param libelles_geo Vecteur nommé : code géographique vers libellé.
#' @param couleurs Vecteur nommé de trois couleurs : bleu, rouge et jaune.
#' @param inclure_region Afficher la région (F84) parmi les barres.
#' @param duree_annee Durée du passage d'une année à la suivante, en ms.
#' @param sous_etapes Nombre d'étapes entre deux années.
#' @param une_annee_sur Une étiquette d'année sur n dans la barre temporelle.
#' @param lecture_auto Lancer l'animation à l'ouverture du graphique.
#' @param hauteur Hauteur du graphique, en pixels.
bar_race_emploi <- function(data,
                            dep_focus = NULL,
                            libelles_geo = libelles_geo_aura,
                            couleurs = c(bleu = insee.pal2("Bleu",1,0), 
                                         rouge = insee.pal2("Rouge",1,0), 
                                         jaune = insee.pal2("Jaune",1,0)),
                            inclure_region = TRUE,
                            duree_annee = 800,
                            sous_etapes = 5,
                            une_annee_sur = 3,
                            lecture_auto = FALSE,
                            hauteur = 600) {
  
  # Vérification : colonnes attendues
  stopifnot(all(c("ANNEE2", "GEO", "EFFTOT") %in% names(data)))
  
  # Code géographique du département ciblé : "69" et "F8469" sont acceptés
  geo_focus <- NA_character_
  if (!is.null(dep_focus)) {
    dep_focus <- as.character(dep_focus)
    geo_focus <- if (grepl("^F", dep_focus)) {
      dep_focus
    } else {
      paste0("F84", dep_focus)
    }
    stopifnot("dep_focus est absent des données" = geo_focus %in% data$GEO)
  }
  
  # Effectifs en nombre, et région retirée si demandé
  data <- dplyr::mutate(data, EFFTOT = as.numeric(EFFTOT))
  if (!inclure_region) {
    data <- dplyr::filter(data, GEO != "F84")
  }
  
  # Années dans l'ordre chronologique
  annees <- sort(unique(data$ANNEE2))
  derniere_annee <- annees[length(annees)]
  
  # Territoires dans un ordre fixe : celui de la dernière année
  derniere <- data |>
    dplyr::filter(ANNEE2 == derniere_annee) |>
    dplyr::arrange(dplyr::desc(EFFTOT))
  ordre_geo <- unique(c(derniere$GEO, data$GEO))
  
  # Libellé de chaque territoire, ou son code à défaut
  libelles <- dplyr::coalesce(unname(libelles_geo[ordre_geo]), ordre_geo)
  
  # Couleur de chaque territoire : région en rouge, département en jaune
  couleur_geo <- dplyr::case_when(
    ordre_geo == "F84"       ~ couleurs[["rouge"]],
    ordre_geo %in% geo_focus ~ couleurs[["jaune"]],
    TRUE                     ~ couleurs[["bleu"]]
  )
  
  # Effectifs : une ligne par territoire, une colonne par année
  matrice <- matrix(
    vapply(
      annees,
      function(annee) {
        effectifs <- data[data$ANNEE2 == annee, ]
        effectifs$EFFTOT[match(ordre_geo, effectifs$GEO)]
      },
      numeric(length(ordre_geo))
    ),
    nrow = length(ordre_geo)
  )
  
  # Étapes : chaque année, suivie de valeurs intermédiaires vers la suivante
  etapes <- purrr::map(seq_along(annees), \(i) {
    n_etapes <- if (i < length(annees)) sous_etapes else 1
    data.frame(i = i, k = seq_len(n_etapes) - 1)
  }) |>
    purrr::list_rbind()
  
  # Durée d'une étape, en millisecondes
  duree_etape <- max(round(duree_annee / sous_etapes), 50)
  
  # Valeurs d'une étape : interpolation linéaire entre l'année i et la suivante
  valeurs_etape <- function(i, k) {
    valeurs <- matrice[, i]
    if (k > 0) {
      valeurs <- valeurs + (matrice[, i + 1] - valeurs) * k / sous_etapes
    }
    purrr::map(seq_along(ordre_geo), \(j) {
      list(value = valeurs[j], itemStyle = list(color = couleur_geo[j]))
    })
  }
  
  # Une option par étape : nouvelles valeurs et année affichée en grand
  options_etapes <- purrr::map2(etapes$i, etapes$k, \(i, k) {
    list(
      series = list(list(id = "emploi", data = valeurs_etape(i, k))),
      graphic = list(list(
        id = "annee",
        type = "text",
        right = 60,
        bottom = 90,
        z = 100,
        style = list(
          text = as.character(annees[i]),
          font = "bold 60px sans-serif",
          fill = "rgba(120,120,120,0.35)"
        )
      ))
    )
  })
  
  # Étiquettes de la barre temporelle : l'année au début de chaque année
  etiquettes <- dplyr::if_else(
    etapes$k == 0,
    as.character(annees[etapes$i]),
    ""
  )
  
  # Formateurs JavaScript : nombres à la française
  js_valeur <- "var v = Array.isArray(p.value) ? p.value[0] : p.value;"
  js_etiquette <- htmlwidgets::JS(paste0(
    "function(p){ ", js_valeur,
    " return Math.round(Number(v)).toLocaleString('fr-FR'); }"
  ))
  js_infobulle <- htmlwidgets::JS(paste0(
    "function(p){ ", js_valeur, " return '<b>' + p.name + '</b><br/>' + ",
    "Math.round(Number(v)).toLocaleString('fr-FR') + ' emplois'; }"
  ))
  js_axe <- htmlwidgets::JS(
    "function(v){ return Number(v).toLocaleString('fr-FR'); }"
  )
  
  # Une étiquette d'année sur n, vide pour les autres
  js_annee <- htmlwidgets::JS(paste0(
    "function(value, index){ return index % ",
    une_annee_sur * sous_etapes,
    " === 0 ? value : ''; }"
  ))
  
  # Construction du graphique
  data |>
    echarts4r::e_charts(height = hauteur, width = "100%") |>
    echarts4r::e_list(list(
      baseOption = list(
        # Barre temporelle : une étape toutes les duree_etape millisecondes
        timeline = list(
          axisType = "category",
          autoPlay = lecture_auto,
          loop = FALSE,
          playInterval = duree_etape,
          data = as.list(etiquettes),
          left = 40,
          right = 40,
          bottom = 5,
          label = list(fontSize = 14, interval = 0, formatter = js_annee),
          controlStyle = list(showPlayBtn = TRUE)
        ),
        grid = list(left = 190, right = 90, top = 20, bottom = 90),
        # Axe des effectifs, avec la plus grande valeur de l'étape en maximum
        xAxis = list(
          type = "value",
          max = "dataMax",
          axisLabel = list(formatter = js_axe)
        ),
        # Axe des territoires : la barre la plus grande en haut
        yAxis = list(
          type = "category",
          data = as.list(libelles),
          inverse = TRUE,
          animationDuration = 300,
          animationDurationUpdate = min(300, duree_etape),
          axisLabel = list(fontSize = 14)
        ),
        # Les barres se réordonnent en temps réel à chaque étape
        series = list(list(
          id = "emploi",
          type = "bar",
          realtimeSort = TRUE,
          data = valeurs_etape(1, 0),
          label = list(
            show = TRUE,
            position = "right",
            valueAnimation = TRUE,
            fontSize = 14,
            formatter = js_etiquette
          )
        )),
        # Les étiquettes au passage de la souris
        tooltip = list(trigger = "item", formatter = js_infobulle),
        # Animation continue : le déplacement dure autant que l'étape
        animationDuration = 0,
        animationDurationUpdate = duree_etape,
        animationEasing = "linear",
        animationEasingUpdate = "linear"
      ),
      options = options_etapes
    ))
}

# Sauvegarde du graphique
saveRDS(bar_race_emploi(donnees_est_emp, dep_focus = depart),
        file.path(chemin_sorties_tissu_economique,"rds","bar_race_emploi.rds")
)


chemin_sorties_cond_vie <-  file.path(chemin_sorties_figures,
  "G-Conditions de vie")

# Lecture des niveaux de vie
donnees_niveaux_vie <- xlsx::read.xlsx2(file.path(chemin_entrees_donnees,"G_Conditions_de_vie_donnees/donnees_G_3_carte_niveaux_de_vie.xlsx"),
                                        sheetIndex = 1,
                                        startRow = 4)

# Noms des colonnes
names(donnees_niveaux_vie) <- c("code", "libelle", "med_niv_vie")

# Mise en forme : code commune sur 5 caractères et médiane en nombre
donnees_niveaux_vie <- donnees_niveaux_vie |>
  dplyr::mutate(
    code = stringr::str_pad(trimws(code), 5, pad = "0"),
    med_niv_vie = as.numeric(gsub(",", ".", gsub("[^0-9,.-]", "", med_niv_vie)))
  )

# Fonction de la carte du niveau de vie médian par commune
carte_niveau_vie_com <- function(data = donnees_niveaux_vie,
                                 contours_com = fond_com,
                                 contours_dep = fond_dep,
                                 contours_reg = fond_reg,
                                 dep_focus = depart,                 # code d'un seul département, ex. "38"
                                 col_com = "code",                   # colonne du code dans le fond des communes
                                 col_dep = "dep",                   # colonne du code dans le fond des départements
                                 bornes = c(-Inf, 24430, 27800, 33250, Inf),
                                 couleurs = c(insee.pal2("Rouge", 4, 0, 1)),
                                 libelles = c("12 420 à 24 430", "24 440 à 27 800", "27 810 à 33 250", "33 260 à 62 730"),
                                 titre_legende = "Médiane du niveau de vie (€ par an)",
                                 rayon_contexte = 30000) {          # communes gardées autour du département, en mètres
  
  # Vérification : les colonnes de code existent et les classes sont cohérentes
  stopifnot(col_com %in% names(contours_com),
            col_dep %in% names(contours_dep),
            length(couleurs) == length(bornes) - 1,
            length(libelles) == length(bornes) - 1)
  
  # Fond des départements avec une colonne de code normalisée
  fd <- contours_dep |>
    dplyr::rename(dep_code = dplyr::all_of(col_dep)) |>
    dplyr::mutate(dep_code = as.character(dep_code))
  
  # Vérification : le département ciblé existe dans le fond
  if (!is.null(dep_focus)) {
    dep_focus <- as.character(dep_focus)
    stopifnot("dep_focus est absent du fond des départements" = dep_focus %in% fd$dep_code)
  }
  
  # Fond des communes avec une colonne de code normalisée
  fc <- contours_com |>
    dplyr::rename(com_code = dplyr::all_of(col_com)) |>
    dplyr::mutate(com_code = as.character(com_code)) |>
    dplyr::select(com_code)
  
  # Communes du département et de ses voisines seulement, pour alléger la carte
  if (!is.null(dep_focus) && !is.null(rayon_contexte)) {
    zone_contexte <- fd |>
      dplyr::filter(dep_code == dep_focus) |>
      sf::st_transform(2154) |>
      sf::st_buffer(rayon_contexte)
    fc <- fc |>
      sf::st_transform(2154) |>
      sf::st_filter(zone_contexte)
  }
  
  # Jointure des niveaux de vie, classe, couleur et infobulle de chaque commune
  communes <- fc |>
    dplyr::left_join(dplyr::select(data, code, libelle, med_niv_vie),
                     by = c("com_code" = "code")) |>
    dplyr::mutate(
      classe  = cut(med_niv_vie, breaks = bornes, labels = libelles, right = TRUE),
      couleur = couleurs[as.integer(classe)],
      couleur = ifelse(is.na(couleur), "#cccccc", couleur),
      info = paste0(
        "<b>", ifelse(is.na(libelle), com_code, libelle), "</b><br>",
        ifelse(is.na(med_niv_vie),
               "Donnée non diffusable",
               paste0("Médiane du niveau de vie : ", format(round(med_niv_vie), big.mark = " "), " €"))
      )
    ) |>
    sf::st_transform(4326)
  
  # Zone de départ : le département ciblé, sinon l'ensemble des communes
  zone <- if (is.null(dep_focus)) {
    communes
  } else {
    sf::st_transform(dplyr::filter(fd, dep_code == dep_focus), 4326)
  }
  
  # Carte : fond uni sans requête externe
  style_vide <- list(
    version = 8,
    sources = setNames(list(), character(0)),
    layers  = list(list(id = "fond", type = "background",
                        paint = list("background-color" = "#eef2f6")))
  )
  
  carte <- mapgl::maplibre(style = style_vide, bounds = zone, height = "650px") |>
    # Communes colorées selon la classe de niveau de vie
    mapgl::add_fill_layer(
      id = "communes",
      source = communes,
      fill_color = mapgl::get_column("couleur"),
      fill_opacity = 0.9,
      #fill_outline_color = "#ffffff",
      tooltip = "info",
      hover_options = list(
        fill_opacity = 0.7
      )
    ) |>
    # Limites des départements, en trait fin
    mapgl::add_line_layer(
      id = "departements",
      source = sf::st_transform(sf::st_boundary(fd), 4326),
      line_color = "#7f8c97",
      line_width = 1
    ) |>
    # Contour régional épais, en noir
    mapgl::add_line_layer(
      id = "regions",
      source = sf::st_transform(sf::st_cast(contours_reg, "MULTILINESTRING", warn = FALSE), 4326),
      line_color = "#000000",
      line_width = 2.5
    )
  
  # Contour jaune du département ciblé
  if (!is.null(dep_focus)) {
    contour_focus <- fd |>
      dplyr::filter(dep_code == dep_focus) |>
      sf::st_transform(4326) |>
      sf::st_boundary()
    
    carte <- carte |>
      mapgl::add_line_layer(
        id = "dep_focus",
        source = contour_focus,
        line_color = "#ffc300",
        line_width = 5
      )
  }
  
  # Légende : classes, et donnée non disponible si des communes n'ont pas de valeur
  couleurs_leg <- couleurs
  libelles_leg <- libelles
  if (anyNA(communes$med_niv_vie)) {
    couleurs_leg <- c(couleurs, "#cccccc")
    libelles_leg <- c(libelles, "Donnée non disponible")
  }
  
  # Légende HTML
  lignes <- lapply(seq_along(libelles_leg), function(i) {
    htmltools::div(
      style = "display:flex; align-items:center; margin:3px 0;",
      htmltools::span(style = paste0(
        "display:inline-block; width:18px; height:18px; margin-right:10px;",
        "background:", couleurs_leg[i], ";")),
      htmltools::span(libelles_leg[i])
    )
  })
  
  legende <- htmltools::div(
    style = paste0(
      "position:absolute; bottom:25px; left:15px; z-index:10;",
      "background:rgba(255,255,255,0.92); padding:10px 14px; border-radius:6px;",
      "font-size:18px; line-height:1.3; box-shadow:0 1px 4px rgba(0,0,0,0.25);"
    ),
    htmltools::div(style = "font-weight:bold; margin-bottom:4px;", titre_legende),
    lignes
  )
  
  # Carte et légende
  htmltools::browsable(
    htmltools::div(style = "position:relative;", carte, legende)
  )
}

# Sauvegarde de la carte

saveRDS(carte_niveau_vie_com(),
        file.path(chemin_sorties_cond_vie,"rds",
                  "carte_niveau_vie.rds"))

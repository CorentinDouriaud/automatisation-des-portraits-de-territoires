colonnes_pop_ref_tcam <- c("dc", "pmun_dnb_2023","pmun_dnb_2017")

# FIltre sur les emplois secteurs
M02_pop_ref_tcam <- M02 |> 
  select(all_of(colonnes_pop_ref_tcam)) |>
  mutate(dep = ifelse(substr(dc, 1, 2) == "97", substr(dc, 1, 3), substr(dc, 1, 2))) |>
  group_by(dep) |>
  summarise(
    pmun_dnb_2017 = sum(pmun_dnb_2017, na.rm = TRUE),
    pmun_dnb_2023 = sum(pmun_dnb_2023, na.rm = TRUE),
    .groups = "drop"
  ) |> collect() |>
  mutate(tcam = ((pmun_dnb_2023 / pmun_dnb_2017)^(1 / (2023 - 2017)) - 1))

carte_ronds_tcam_dep <- function(data = M02_pop_ref_tcam,
                                 contours_dep = fond_dep,
                                 contours_reg = fond_reg,
                                 dep_focus = depart,                 # code d'un seul département, ex. "38"
                                 col_dep = "dep",
                                 rayon_max = 45,
                                 bornes = c(-Inf, -0.35, -0.15,0.15, 0.35, 0.75, Inf),
                                 couleurs = c(insee.pal2("Rouge",4,2,1)),
                                 libelles = c("< -0,35 %","-0,35 à -0.15 %", "-0,15 à 0.15 %", "0.15 à 0,35 %", "0,35 à 0.75 %", "> 0.75 %"),
                                 titre_legende = "TCAM annuel 2017-2023") {
  
  stopifnot(length(couleurs) == length(bornes) - 1,
            length(libelles) == length(bornes) - 1,
            col_dep %in% names(contours_dep),
            is.null(dep_focus) || length(dep_focus) == 1)
  
  # Fond des départements avec une colonne de code normalisée
  fd <- contours_dep |>
    rename(dep_code = all_of(col_dep)) |>
    mutate(dep_code = as.character(dep_code))
  
  if (!is.null(dep_focus)) {
    dep_focus <- as.character(dep_focus)
    stopifnot("dep_focus est absent du fond des départements" = dep_focus %in% fd$dep_code)
  }
  
  # 1. Données : classe, couleur, rayon (surface du rond proportionnelle à la population)
  d <- data |>
    mutate(
      dep_code = as.character(dep),
      tcam_pct = 100 * tcam,
      classe   = cut(tcam_pct, breaks = bornes, labels = libelles, right = FALSE),
      couleur  = couleurs[as.integer(classe)],
      couleur  = ifelse(is.na(couleur), "#cccccc", couleur),
      rayon    = rayon_max * sqrt(pmun_dnb_2023 / max(pmun_dnb_2023, na.rm = TRUE))
    ) |>
    filter(!is.na(pmun_dnb_2023), pmun_dnb_2023 > 0) |>
    select(-dep)
  
  # 2. Un point par département : calcul en Lambert-93, retour en WGS84
  points <- fd |>
    select(dep_code) |>
    inner_join(d, by = "dep_code") |>
    st_transform(2154) |>
    st_set_agr("constant") |>
    st_point_on_surface() |>
    st_transform(4326) |>
    mutate(
      info = paste0(
        "<b>", dep_code, "</b><br>",
        "Population 2023 : ", format(pmun_dnb_2023, big.mark = " "), "<br>",
        "TCAM 2017-2023 : ", format(round(tcam_pct, 2), decimal.mark = ","), " % par an"
      )
    ) |>
    arrange(desc(pmun_dnb_2023))
  
  # 3. Zone de départ : le département ciblé, sinon l'ensemble des ronds
  zone <- if (is.null(dep_focus)) {
    points
  } else {
    st_transform(filter(fd, dep_code == dep_focus), 4326)
  }
  
  # 4. Carte : fond uni sans requête externe
  style_vide <- list(
    version = 8,
    sources = setNames(list(), character(0)),
    layers  = list(list(id = "fond", type = "background",
                        paint = list("background-color" = "#eef2f6")))
  )
  
  carte <- maplibre(style = style_vide, bounds = zone, height = "650px") |>
    add_fill_layer(
      id = "departements",
      source = st_transform(fd, 4326),
      fill_color = "#ffffff",
      fill_outline_color = "#b5bdc6",
      hover_options = list(
        fill_outline_color = "#FF0000", # Couleur du contour au survol
        fill_opacity = 0.7
      )
    ) |>
    add_line_layer(
      id = "regions",
      source = st_transform(st_cast(contours_reg, "MULTILINESTRING", warn = FALSE), 4326),
      line_color = "#000000",
      line_width = 2.5
    )
  
  # Contour jaune du département ciblé
  if (!is.null(dep_focus)) {
    contour_focus <- fd |>
      filter(dep_code == dep_focus) |>
      st_transform(4326) |>
      st_boundary()
    
    carte <- carte |>
      add_line_layer(
        id = "dep_focus",
        source = contour_focus,
        line_color = "#ffc300",
        line_width = 5
      )
  }
  
  carte <- carte |>
    add_circle_layer(
      id = "ronds",
      source = points,
      circle_radius = get_column("rayon"),
      circle_color = get_column("couleur"),
      circle_opacity = 0.8,
      circle_stroke_color = "#ffffff",
      circle_stroke_width = 0.8,
      tooltip = "info"
    )
  
  # 5. Légende HTML
  lignes <- lapply(seq_along(libelles), function(i) {
    htmltools::div(
      style = "display:flex; align-items:center; margin:3px 0;",
      htmltools::span(style = paste0(
        "display:inline-block; width:18px; height:18px; border-radius:50%; margin-right:10px;",
        "background:", couleurs[i], ";")),
      htmltools::span(libelles[i])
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
  
  htmltools::browsable(
    htmltools::div(style = "position:relative;", carte, legende)
  )
}

saveRDS(carte_ronds_tcam_dep(),
        file.path(chemin_sorties_tissu_economique,
                  "carte_ronds_tcam.rds"))
 

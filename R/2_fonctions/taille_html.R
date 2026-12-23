# Packages utilisés : xml2

# Lecture de la page HTML

page <- xml2::read_html("sorties_html/index.html")

# Données de chaque widget
noeuds <- xml2::xml_find_all(
  page,
  "//script[@type='application/json'][@data-for]"
)

# Conteneur HTML de chaque widget
conteneurs <- purrr::map(
  xml2::xml_attr(noeuds, "data-for"),
  \(id) xml2::xml_find_first(page, sprintf("//div[@id='%s']", id))
)

# Poids, type et diapositive de chaque widget
widgets <- data.frame(
  id = xml2::xml_attr(noeuds, "data-for"),
  type = purrr::map_chr(conteneurs, \(x) xml2::xml_attr(x, "class")),
  diapo = purrr::map_chr(
    conteneurs,
    \(x) xml2::xml_attr(
      xml2::xml_find_first(x, "ancestor::section[@id][1]"),
      "id"
    )
  ),
  poids_mo = nchar(as.character(noeuds), type = "bytes") / 1024^2
) |>
  dplyr::arrange(dplyr::desc(poids_mo))

# Les quinze widgets les plus lourds
head(widgets, 15)
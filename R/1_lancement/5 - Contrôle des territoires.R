
################################################################################
# 5 - Contrôle des territoires.R
################################################################################

# Les objets depart_, epci_, territoire_ et zonage
# ont déjà été créés dans le programme 4 - Import données.R.
cat(territoire_)

var_epci <- paste0("epci", millesime_epci)
# Vérification du territoire sélectionné
stopifnot(
  length(territoire_) == 1,
  !is.na(territoire_),
  nzchar(territoire_)
)

# Vérification des colonnes EPCI
stopifnot(
  var_epci %in% names(dc_zonages),
  var_epci %in% names(lepci),
  var_lepci %in% names(lepci)
)

# Nombre de communes du territoire sélectionné
nb_communes <- zonage %>%
  summarise(n = n()) %>%
  collect() %>%
  pull(n)

stopifnot(length(nb_communes) == 1, nb_communes > 0)

# Affichage des résultats
cat("Niveau :", niveau, "\n")
cat("Territoire :", territoire_, "\n")
cat("Nombre de communes :", nb_communes, "\n")

################################################################################
# Fin : 5 - Contrôle des territoires.R
################################################################################

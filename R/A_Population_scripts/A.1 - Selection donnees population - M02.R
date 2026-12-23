
################################################################################
# A.1 - Sélection données population - M02.R
################################################################################

################################################################################
#
# SOMMAIRE
#
# A.1.1 – Constitution du vecteur vars_age
# A.1.2 – Construction de la requête Arrow paresseuse reqM02
# A.1.3 – Agrégation des données communales sur le territoire sélectionné
#         – Contrôles des résultats
#
################################################################################
# A.1.1 - Constitution du vecteur vars_age
#
# Sélection des variables nécessaires à la pyramide des âges :
# - 100 âges pour les femmes (0 à 99 ans)
# - 100 âges pour les hommes (0 à 99 ans)
# - 2 variables pour les 100 ans et plus
#
# Soit 202 variables au total.
#
# Le suffixe des variables dépend de l'année an,
# définie dans le programme 2 - Parametrage.R.
################################################################################

vars_age_f <- paste0("f_age", sprintf("%03d", 0:99), "_anrp", an_)

vars_age_h <- paste0("h_age", sprintf("%03d", 0:99), "_anrp", an_)

vars_age <- c(
  vars_age_f,
  paste0("f_agetce_anrp", an_),
  vars_age_h,
  paste0("h_agetce_anrp", an_)
)

################################################################################
# A.1.2 - Construction de la requête Arrow paresseuse reqM02
################################################################################

# Vérification de la présence des variables dans M02
stopifnot(all(vars_age %in% names(M02)))

reqM02 <- M02 %>%
  select(dc, all_of(vars_age))

reqM02

################################################################################
# A.1.3 - Agrégation des données communales
#         sur le territoire sélectionné
#
# zonage est l'objet Arrow créé dans le programme 4.
# Il contient les communes du département ou de l'EPCI choisi.
#
# La jointure avec M02 permet de sélectionner ces communes.
# summarise() calcule ensuite les effectifs par âge et par sexe
# pour l'ensemble du territoire.
################################################################################

AGGM02 <- reqM02 %>%
  right_join(zonage, by = "dc") %>%
  summarise(
    across(
      all_of(vars_age),
      ~ sum(.x, na.rm = TRUE)
    )
  ) %>%
  collect()

################################################################################
# Contrôles
################################################################################

cat("Territoire :", territoire_, "\n")
cat("Nombre de variables d'âge :", length(vars_age), "\n")
cat("Nombre de lignes AGGM02 :", nrow(AGGM02), "\n")

sum(is.na(AGGM02))

################################################################################
# Fin A.1 - Sélection données population - M02.R
################################################################################

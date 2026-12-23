
################################################################################
# 6 - Sélection territoire dc_zonages.R
################################################################################

# Sélection des colonnes dc, EPCI, dep et reg de dc_zonages
# selon le millésime EPCI défini dans le programme 2.
#
# var_epci : "epci25", "epci26", etc.
# var_lepci : "lepci25", "lepci26", etc.
#
# Les objets créés ici sont des data.frames après collect().
################################################################################

################################################################################
# 6.0 - EPCI sélectionné
################################################################################

dc_zonages_epci_1 <- dc_zonages %>%
  select(dc, all_of(var_epci), dep, reg) %>%
  filter(.data[[var_epci]] == .env$epci) %>%
  left_join(lepci, by = var_epci) %>%
  collect()

################################################################################
# 6.1 - Département sélectionné
################################################################################

dc_zonages_dep_1 <- dc_zonages %>%
  select(dc, all_of(var_epci), dep, reg) %>%
  filter(.data$dep == .env$depart) %>%
  left_join(ldep, by = "dep") %>%
  collect()

################################################################################
# Complément théorique : fonctionnement d'Arrow
#
# Avant collect(), les opérations select(), filter() et left_join()
# construisent une requête Arrow.
#
# Par exemple :
#
# dc_zonages_dep_0 <- dc_zonages %>%
#   select(dc, all_of(var_epci), dep, reg) %>%
#   filter(.data$dep == .env$depart) %>%
#   left_join(ldep, by = "dep")
#
# La requête est évaluée lors de collect().
#
# dc_zonages_dep_1 <- dc_zonages_dep_0 %>% collect()
#
# On obtient alors un data.frame (généralement un tibble).
#
# Remarque :
# .data$dep désigne la colonne dep de la table.
# .env$depart désigne le paramètre R depart.
#
# .data[[var_epci]] désigne la colonne dont le nom est
# contenu dans la variable R var_epci.
#
# all_of(var_epci) s'utilise dans select() pour sélectionner
# cette colonne à partir de son nom.
################################################################################

################################################################################
# 6.2 - Région sélectionnée
################################################################################

dc_zonages_reg_1 <- dc_zonages %>%
  select(dc, all_of(var_epci), dep, reg) %>%
  filter(.data$reg == .env$region) %>%
  left_join(lreg, by = "reg") %>%
  collect()

################################################################################
# 6.3 - France entière
################################################################################

dc_zonages_nat_1 <- dc_zonages %>%
  select(dc, all_of(var_epci), dep, reg) %>%
  collect()

################################################################################
# Contrôles
################################################################################

cat("Millésime EPCI :", millesime_epci, "\n")

cat("Communes EPCI :", nrow(dc_zonages_epci_1), "\n")
cat("Communes département :", nrow(dc_zonages_dep_1), "\n")
cat("Communes région :", nrow(dc_zonages_reg_1), "\n")
cat("Communes France :", nrow(dc_zonages_nat_1), "\n")

nrow(dc_zonages_epci_1) == dplyr::n_distinct(dc_zonages_epci_1$dc)
nrow(dc_zonages_dep_1)  == dplyr::n_distinct(dc_zonages_dep_1$dc)
nrow(dc_zonages_reg_1)  == dplyr::n_distinct(dc_zonages_reg_1$dc)
################################################################################
# Fin : 6 - Sélection territoire dc_zonages.R
################################################################################

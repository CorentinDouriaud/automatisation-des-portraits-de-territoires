library(nomenclathourra)
chemin_sorties_tissu_economique <-  file.path(chemin_sorties_figures,
  "D-Tissu economique")

# Import du tableau du module 4 de SL42
M04 <- arrow::open_dataset(
  file.path(chem_fichier_parquet, "M04.parquet")
) # exemple : P:/PSAR_SL/SL42/V26_2/data/

#Import de Flores
flores <- arrow::open_dataset(
  file.path("X:/HAB-Mise-a-disposition-FLORES/HAB_A1219240_TOP20/flores_top20_2024.parquet")
) 

# Liste des colonnes pour D_1

colonnes_emplois_secteurs <- 
  c(
    "dc", "effsal",
    "nbpostes_n38AZ", "nbpostes_n38BZ",
    "nbpostes_n38CA", "nbpostes_n38CB", "nbpostes_n38CC", "nbpostes_n38CD",
    "nbpostes_n38CE", "nbpostes_n38CF", "nbpostes_n38CG", "nbpostes_n38CH",
    "nbpostes_n38CI", "nbpostes_n38CJ", "nbpostes_n38CK", "nbpostes_n38CL",
    "nbpostes_n38CM",
    "nbpostes_n38DZ", "nbpostes_n38EZ", "nbpostes_n38FZ", "nbpostes_n38GZ",
    "nbpostes_n38HZ", "nbpostes_n38IZ",
    "nbpostes_n38JA", "nbpostes_n38JB", "nbpostes_n38JC",
    "nbpostes_n38KZ", "nbpostes_n38LZ",
    "nbpostes_n38MA", "nbpostes_n38MB", "nbpostes_n38MC",
    "nbpostes_n38NZ", "nbpostes_n38NZB",
    "nbpostes_n38OZ", "nbpostes_n38PZ",
    "nbpostes_n38QA", "nbpostes_n38QB",
    "nbpostes_n38RZ", "nbpostes_n38SZ", "nbpostes_n38TZ", "nbpostes_n38UZ"
  )

colonnes_emploi_public <- c(
  "dc", "effsal",
  "eff_prod", "eff_prod_pub", "eff_resi", "eff_resi_pub",
  "nbpostes_n38OZ_p", "nbpostes_n38PZ_p", "nbpostes_n38QA_p", 
  "nbpostes_n38QB_p", "nbetab_n38OZ_p", "nbetab_n38PZ_p", "nbetab_n38QA_p", 
  "nbetab_n38QB_p", "nbetab_prod", "nbetab_prod_pub", "nbetab_resi", 
  "nbetab_resi_pub"
)

colonnes_gros_employeurs <- c("dc", "siret", "eff3112_dans_etab", "apet", "a38", "nom")



# FIltre sur les emplois secteurs
M04_emploi_secteurs <- M04 |>
  select(all_of(colonnes_emplois_secteurs)) |>
  collect()

# FIltre sur les emplois secteurs dans le département
M04_emploi_secteurs_dep <- M04_emploi_secteurs |>
  filter(substr(dc,1,2)==depart) |>
  summarise(across(-dc, \(x) sum(x, na.rm = TRUE))) 

# FIltre sur les emplois secteurs dans la région
M04_emploi_secteurs_reg <- M04_emploi_secteurs |>
  filter(com_to_dep(dep_to_reg(substr(dc,1,2)))==region)|>
  summarise(across(-dc, \(x) sum(x, na.rm = TRUE))) 




# FIltre sur les emplois public/prive
M04_public_prive <- M04 |>
  select(all_of(colonnes_emploi_public)) |>
  collect()

# FIltre sur les emplois public/privé  dans le département
M04_public_prive_dep <- M04_public_prive |>
  filter(substr(dc,1,2)==depart) |>
  summarise(across(-dc, \(x) sum(x, na.rm = TRUE))) 

# FIltre sur les emplois public/privé dans la région
M04_public_prive_reg <- M04_public_prive |>
  filter(com_to_dep(dep_to_reg(substr(dc,1,2)))==region)|>
  summarise(across(-dc, \(x) sum(x, na.rm = TRUE))) 




# FIltre sur les gros employeurs dans le département
flores_gros_employeurs_dep <- flores |>
  filter(substr(dc,1,2)==depart) |>
  arrange(desc(eff3112_dans_etab)) |>
  head(20) |>
  collect()


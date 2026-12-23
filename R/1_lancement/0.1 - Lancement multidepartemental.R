
################################################################################
# 0.1 - LANCEMENT MULTIDEPARTEMENTAL - PORTRAIT DE TERRITOIRE SL42
################################################################################

################################################################################
# 0.1.1 - Initialisation générale
################################################################################

# Vérification de l'encodage de la session R
stopifnot(l10n_info()[["UTF-8"]])


# Répertoire contenant les programmes R
dossier_scripts <- "U:/projets-gitlab/automatisation-des-portraits-de-territoires/R"

# Fonction d'exécution des PGM
executer <- function(fichier, echo = FALSE) {
  
  chemin <- file.path(dossier_scripts, fichier)
  
  if (!file.exists(chemin)) {
    stop("Programme introuvable : ", chemin)
  }
  
  cat("\n>>> Exécution :", fichier, "\n")
  
  source(
    chemin,
    echo = echo,
    encoding = "UTF-8"
  )
}

# Import des packages et paramétrage général
executer("1_lancement/1 - Import packages.R", echo = FALSE)
executer("2_fonctions/fonctions.R")
executer("5_rendu_qmd/constantes.R")
executer("5_rendu_qmd/fonctions_rendus_qmd.R")

# Fonctions
executer("2_fonctions/fonctions.R", echo = FALSE)

################################################################################
# 0.1.2 - Sélection des départements à traiter
################################################################################

niveau <- "dep"

# Premier test : Cantal et Savoie
departements_a_traiter <- c("01","03","07","15","26","38","42","43","63","69","73","74")

# Pour traiter ultérieurement les douze départements :
# departements_a_traiter <- departements_AURA

################################################################################
# 0.1.3 - Boucle sur les départements
################################################################################

for (code_dep in departements_a_traiter) {
  cat(code_dep)
  # Affectation du département
  depart <- code_dep
  
  depart_ <- noms_departements(depart)
  territoire_ <- depart_
  
  executer("1_lancement/2 - Parametrage.R", echo = FALSE)
  
  cat("\n============================================================\n")
  cat("DEBUT DU TRAITEMENT DU DEPARTEMENT :", depart, "\n")
  cat("============================================================\n")
  
  # Recalcul du chemin des données AT29
  chem_fichier_parquet_AT29 <- paste0(
    "P:/PSAR_AT/AT29_acces equipements/Data/",
    "bpe_", annee_bpe,
    "/reg=", region,
    "/dep=", depart
  )
  
  
  # Préparation des données
  executer("1_lancement/3 - Extraction de descriptif_tables.R", echo = FALSE)
  executer("1_lancement/4 - Import données.R", echo = FALSE)
  executer("1_lancement/5 - Contrôle des territoires.R", echo = FALSE)
  executer("1_lancement/6 - Selection territoire dc_zonages.R", echo = FALSE)

  # A – Pyramide des âges
  executer("A_Population_scripts/A.1 - Selection donnees population - M02.R", echo = FALSE)
  executer("A_Population_scripts/A.2 - mise en forme donnee pour pyramide.R", echo = FALSE)
  executer("A_Population_scripts/A.3 - pyramide ggplot_1.R", echo = FALSE)

  # B – Dynamiques démographiques
  executer("B_Dynamiques démographiques_scripts/B.1 - dyn demo - croiss.R", echo = FALSE)
  executer("B_Dynamiques démographiques_scripts/B.2 - dyn demo - contrib.R", echo = FALSE)
  executer("B_Dynamiques démographiques_scripts/B.3 - taux croiss pop com et pmun EPCI_1.R", echo = FALSE)
  executer("B_Dynamiques démographiques_scripts/B.4 - taux croiss ens dep Fr.R", echo = FALSE)
  executer("B_Dynamiques démographiques_scripts/B.5 - Contributions démographiques communales.R", echo = FALSE)
  executer("B_Dynamiques démographiques_scripts/B.6 – Contrib solde migratoire.R", echo = FALSE)

  # B.7 – Cartographie
  executer("B_Dynamiques démographiques_scripts/B.7 - Grille de densité communale et infrastructures.R",
           echo = FALSE)

  executer("B_Dynamiques démographiques_scripts/B.8 - Offre de soins de proximité.R", echo = FALSE)

  # D – Tissu economique
  executer("D_Tissu economique_scripts/D_0_import donnees.R", echo = FALSE)
  executer("D_Tissu economique_scripts/D_1_evol_volume_emploi.R", echo = FALSE)
  executer("D_Tissu economique_scripts/D_1_volume_emploi.R", echo = FALSE)
  executer("D_Tissu economique_scripts/D_2_specif_sect.R", echo = FALSE)
  executer("D_Tissu economique_scripts/D_3_1_secteur_public_tableau.R", echo = FALSE)
  executer("D_Tissu economique_scripts/D_3_2_secteur_public_graphique.R", echo = FALSE)
  executer("D_Tissu economique_scripts/D_4_gros_employeurs.R", echo = FALSE)
  
  # G – Conditions de vie
 executer("G_Conditions_de_vie_scripts/G_3_carte_niveaux_vie.R", echo = FALSE)
  
  cat("\n============================================================\n")
  cat("FIN DU TRAITEMENT DU DEPARTEMENT :", depart, "\n")
  cat("============================================================\n")
}

################################################################################
# 0.1.4 - Fin du lancement multidépartemental
################################################################################

cat("\n============================================================\n")
cat("Tous les départements sélectionnés ont été traités.\n")
cat("============================================================\n")

################################################################################
# FIN : 0.1 - LANCEMENT MULTIDEPARTEMENTAL
################################################################################


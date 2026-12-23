
################################################################################
# B.2 - dyn demo - contrib.R -----------------------------------------------
################################################################################
#
#  Evolution de la population et Contribution des soldes naturels et 
# migratoire : Département, Région, France hors mayotte
#
# On repart de l'objet arrow paresseux M02 et on utilise les tables de sélection 
# des zonages : dc_zonages_dep, dc_zonages_reg, dc_zonages_nat construites en 
# "4 - Selection territoire dc_zonages.R" (lignes 21, 92, 105) 


################################################################################
#
# SOMMAIRE
##
# B.2.1 - Préparation des variables
# B.2.3 - Préparation du tableau de sortie
#   B.2.3.1	Définition des variables à retenir (vars_tableau_demo)
#   B.2.3.2	Définition des territoires à afficher (territoires_demo)
#   B.2.3.3	Association des territoires aux résultats (resultats_demo)
#   B.2.3.4	Extraction des valeurs (valeurs_demo)
#   B.2.3.5	Définition des intitulés des lignes (intitules_demo)
#   B.2.3.6	Constitution du tableau tab_demo et sauvegarde RDS
#   B.2.3.7	Texte de lecture
#   B.2.3.8	Texte source, si cette partie figure bien dans B.2.3
# B.2.4 - Création du fichier Excel
#   B.2.4.1 Création du classeur
#   B.2.4.2 Écriture du tableau
#   B.2.4.3 Lecture
#   B.2.4.4 Format des valeurs numériques
# B.2.5   Enregistrement
#
################################################################################

# Contribution du solde naturel à la croissance démographique.
# Comme en 7.1 on travail les 3 dernières années de diffusion soit N, N-5(ou 6),
# N-11 (soit an, an1, an2). 
# Nous continuons à prendre l'exemple du millesime de diffusion 2022. On aura donc :
#
# Contribution du solde naturel à la croissance démographique entre 2016 et 2022 =
# Indice d'évolution annuel moyen de la population entre 2016 et 2022
# x (Evolution de la population due au solde naturel 2016 et 2022 [en nombre]
#   /Evolution de la population entre 2016 et 2022 [en nombre])
#
################################################################################

# vars_solde : vecteur des variables permettant de calculer le solde naturel et
# migratoire apparent

# variables présente dans le fichier en entrée :

# On utilise les scalaires issu du vecteur vars_flux définit au 7.1.0

# Les scalaires suffixés "var_" contiennent les nom de variables dépendant des 
# années de millésimes données en paramètre dans le pgm "2 - Parametrage.R". Par 
# exemple pour an=2022 et an1=2016, var_pmun_dnb_an1_an contient 
# paste0("pmun_dnb_",an1,"_" ,an), cad pmun_dnb_2016_2022. Cette technique permet
# de ne faire référence qu'au scalaire "contenant", et ainsi de ne pas dépendre
# de paramètre.

# Dans notre exemple, "var_nais_dnb_an1_an" contient la chaine de caractère et nom de 
# la variable "nais_dnb_2016_2022"
#
# Idem "var_dec_dnb_an1_an" contient "dec_dnb_2016_2022"
# Idem "var_nais_dnb_an2_an1" contient "nais_dnb_2011_2016"
# Idem "var_dec_dnb_an2_an1" contient "dec_dnb_2011_2016"

########################################
# B.2.1.1 - Variables nécessaires aux calculs

var_pmun_dnb_an2 = paste0("pmun_dnb_", an2)
var_pmun_dnb_an1 = paste0("pmun_dnb_", an1)
var_pmun_dnb_an = paste0("pmun_dnb_", an)

var_nais_dnb_an2_an1 <- vars_flux[3] # Naissances 2012-2017
var_nais_dnb_an1_an  <- vars_flux[1] # Naissances 2017-2023
var_dec_dnb_an2_an1  <- vars_flux[4] # Décès 2012-2017
var_dec_dnb_an1_an   <- vars_flux[2] # Décès 2017-2023

# Regroupemet des scalaires dans un vecteur

vars_solde <- c(var_pmun_dnb_an2,
                var_pmun_dnb_an1,
                var_pmun_dnb_an,
                
                var_nais_dnb_an2_an1,
                var_nais_dnb_an1_an,
                
                var_dec_dnb_an2_an1,
                var_dec_dnb_an1_an)

vars_solde # affichage du vecteur dans la console

########################################
# B.2.1.2 - Variables à calculer après agrégation

var_pmun_dnb_an2_an1 = paste0("pmun_dnb_",an2,"_", an1)
var_pmun_dnb_an1_an = paste0("pmun_dnb_",an1,"_" ,an)

var_moy_pmun_dnb_an2_an1 = paste0("moy_pmun_dnb_",an2,"_", an1)
var_moy_pmun_dnb_an1_an = paste0("moy_pmun_dnb_",an1,"_" ,an)

var_solde_nat_dnb_an2_an1 <- paste0("solde_nat_dnb_", an2, "_", an1)
var_solde_nat_dnb_an1_an  <- paste0("solde_nat_dnb_", an1, "_", an)

var_contrib_evol_solde_nat_an2_an1 <- paste0("contrib_evol_solde_nat_", an2, "_", an1)
var_contrib_evol_solde_nat_an1_an <- paste0("contrib_evol_solde_nat_", an1, "_", an)
var_contrib_evol_solde_mig_an2_an1 <- paste0("contrib_evol_solde_mig_", an2, "_", an1)
var_contrib_evol_solde_mig_an1_an <- paste0("contrib_evol_solde_mig_", an1, "_", an)

################################################################################
# B.2.2 - Calculs par territoire
################################################################################
# Définition de la fonction "calcul_solde" permettant l'agrégation des données 
# sur un zonage donné : 
#
# communes appartenent aux data.frame dc_zonages_dep, dc_zonages_reg et 
# dc_zonages_nat définits dans le pgm "4 - Selection territoire dc_zonages.R"
# pour des zonages de type "departement", "région" dépendant du paramétrage 
# initial définit dans le pgm "2 - Parametrage.R" et dc_zonages_nat pour le 
# niveau national.

# AGGM02 : Agrégation des données communales sur le zonage considéré (paramètre 
# "zonage" de la fonction zonage =  
# des 7 variables utiles au calcul des contributions à la croissance de la 
# population du solde naturel et du solde migratoire, soit les variables dont 
# le nom est contenu dans le vecteur "vars_solde" (pmun_dnb_2016_2022, 
# pmun_dnb_2011_2016, evol_solde_nat_2011_2016, evol_solde_nat_2016_2022,
# pmun_dnb_2011, pmun_dnb_2022, pmun_dnb_2016). 
# Utilisation de data.frame (on ne mélange pas les data.frame et les objets
# Arrow parresseux)

########################################
# B.2.2.1 - Fonction calcul_solde

calcul_solde <- function(zonage) {
  
  # Agrégation des données communales au niveau territorial demandé
  
  AGGM02 <- M02 %>%
    right_join(zonage, by = "dc") %>%
    summarise(
      across(
        all_of(vars_solde),
        ~ sum(.x, na.rm = TRUE)
      )
    ) %>%
    collect()

  # Variation de population entre deux recensements
  
  AGGM02[[var_pmun_dnb_an2_an1]] <-
    AGGM02[[var_pmun_dnb_an1]] -
    AGGM02[[var_pmun_dnb_an2]]
  
  AGGM02[[var_pmun_dnb_an1_an]] <-
    AGGM02[[var_pmun_dnb_an]] -
    AGGM02[[var_pmun_dnb_an1]]
  
  # Variation annuelle moyenne entre deux recensements
  
  AGGM02[[var_moy_pmun_dnb_an2_an1]] <-
    AGGM02[[var_pmun_dnb_an2_an1]] / (an1- an2)
    
  AGGM02[[var_moy_pmun_dnb_an1_an]] <-
    AGGM02[[var_pmun_dnb_an1_an]] / (an- an1)

  # Solde naturel entre deux recensements
  
  AGGM02[[var_solde_nat_dnb_an2_an1]] <-
    AGGM02[[var_nais_dnb_an2_an1]] -
    AGGM02[[var_dec_dnb_an2_an1]]
  
  AGGM02[[var_solde_nat_dnb_an1_an]] <-
    AGGM02[[var_nais_dnb_an1_an]] -
    AGGM02[[var_dec_dnb_an1_an]]

  # Taux de croissance annuel moyen
  
  AGGM02[[var_pct_moy_pmun_dnb_an2_an1]] <-
    (AGGM02[[var_pmun_dnb_an1]] /
       AGGM02[[var_pmun_dnb_an2]])^(1 / (an1 - an2)) - 1
  
  AGGM02[[var_pct_moy_pmun_dnb_an1_an]] <-
    (AGGM02[[var_pmun_dnb_an]] /
       AGGM02[[var_pmun_dnb_an1]])^(1 / (an - an1)) - 1
  
  # Contribution du solde naturel
  
  # Période an2-an1
  # Si var_pmun_dnb_an2_an1=0 alors on applique la formule : 
  # CN=SN/nP0
  
AGGM02[[var_contrib_evol_solde_nat_an2_an1]] <-
  if (AGGM02[[var_pmun_dnb_an2_an1]] == 0) {

    AGGM02[[var_solde_nat_dnb_an2_an1]] /
      (AGGM02[[var_pmun_dnb_an2]] * (an1 - an2))

  } else {

    AGGM02[[var_pct_moy_pmun_dnb_an2_an1]] *
      (AGGM02[[var_solde_nat_dnb_an2_an1]] /
         AGGM02[[var_pmun_dnb_an2_an1]])

  }

  # Période an1-an

AGGM02[[var_contrib_evol_solde_nat_an1_an]] <-
  if (AGGM02[[var_pmun_dnb_an1_an]] == 0) {

    AGGM02[[var_solde_nat_dnb_an1_an]] /
      (AGGM02[[var_pmun_dnb_an1]] * (an - an1))

  } else {

    AGGM02[[var_pct_moy_pmun_dnb_an1_an]] *
      (AGGM02[[var_solde_nat_dnb_an1_an]] /
         AGGM02[[var_pmun_dnb_an1_an]])

  }

# Contribution du solde migratoire apparent

AGGM02[[var_contrib_evol_solde_mig_an2_an1]] <-
  AGGM02[[var_pct_moy_pmun_dnb_an2_an1]] -
  AGGM02[[var_contrib_evol_solde_nat_an2_an1]]

AGGM02[[var_contrib_evol_solde_mig_an1_an]] <-
  AGGM02[[var_pct_moy_pmun_dnb_an1_an]] -
  AGGM02[[var_contrib_evol_solde_nat_an1_an]]
 
  return(AGGM02)
}

########################################
# B.2.2.2 - Application aux territoires

# Territoire étudié, défini par le paramètre niveau

# all_of(c(...)) permet de sélectionner plusieurs colonnes dont les noms sont contenus dans des variables R.
#print(width = Inf) demande au tibble d'afficher toutes les colonnes, plutôt que 
#de masquer celles qui ne tiennent pas dans la console.

AGGM02_territoire <- calcul_solde(zonage)

# Territoires de comparaison

AGGM02_dep <- calcul_solde(dc_zonages_dep)
AGGM02_reg <- calcul_solde(dc_zonages_reg)
AGGM02_nat <- calcul_solde(dc_zonages_nat)

################################################################################
# B.2.3 - Préparation du tableau de sortie
################################################################################

########################################
# B.2.3.1 - Définition des variables à retenir (vars_tableau_demo)

# Transformation des tables agrégées AGGM02_dep, AGGM02_reg et AGGM02_nat 
# dans le data.frame tab_demo 

# Ce data.frame servira directement à construire le tableau excel en sortie

# Récupération, dans le vecteur "vars_tableau_demo", des variables 
# utiles à la constitution du tableau en sortie,
# dans l'ordre qui nous convient

vars_tableau_demo <- c(
  var_pmun_dnb_an,
  var_moy_pmun_dnb_an1_an,
  var_pct_moy_pmun_dnb_an1_an,
  var_contrib_evol_solde_nat_an1_an,
  var_contrib_evol_solde_mig_an1_an,
  var_pmun_dnb_an1,
  var_moy_pmun_dnb_an2_an1,
  var_pct_moy_pmun_dnb_an2_an1,
  var_contrib_evol_solde_nat_an2_an1,
  var_contrib_evol_solde_mig_an2_an1
)

########################################
# B.2.3.2 - Définition des territoires à afficher (territoires_demo)

territoires_demo <- if (niveau == "epci") {
  c("territoire", "dep", "reg", "nat")
} else if (niveau == "dep") {
  c("territoire", "reg", "nat")
} else {
  stop("Niveau géographique non prévu pour B.2")
}

territoires_demo

########################################
# B.2.3.3 - Association des territoires aux résultats (resultats_demo)

resultats_demo <- list(
  territoire = AGGM02_territoire,
  dep        = AGGM02_dep,
  reg        = AGGM02_reg,
  nat        = AGGM02_nat
)

########################################
# B.2.3.4 - Extraction des valeurs (valeurs_demo)

# Explication de l'instruction suivante :
#
# valeurs_demo <- lapply(
#   resultats_demo[territoires_demo],
#   function(x) unlist(x[1, vars_tableau_demo], use.names = FALSE)
# )

# - territoires_demo est un vecteur de caractères contenant les noms des
# territoires à retenir pour le tableau en sortie.
# Pour l'instant, deux configurations sont possibles :
#   - EPCI : "territoire", "dep", "reg", "nat"
#   - Département : "territoire", "reg", "nat"
# Dans les deux cas, "territoire" désigne le territoire étudié.
# Ainsi, au niveau départemental, on évite de répéter le département.

# - resultats_demo est une liste de quatre data.frames (plus précisément
# des tibbles) d'une ligne et de 19 colonnes, contenant les résultats
# des calculs démographiques pour chaque territoire.
#
# Cette liste a été construite précédemment :
#
# resultats_demo <- list(
#   territoire = AGGM02_territoire,
#   dep        = AGGM02_dep,
#   reg        = AGGM02_reg,
#   nat        = AGGM02_nat
# )
#
# Lors de sa création, R récupère le contenu des objets AGGM02_territoire,
# AGGM02_dep, etc., et le place dans les éléments de la liste.
# Ces éléments portent désormais les noms "territoire", "dep", "reg", "nat".
# Les noms des objets d'origine ne sont pas conservés comme références :
# la liste contient directement leurs données.

# - resultats_demo[territoires_demo] sélectionne les éléments de la liste
# resultats_demo dont les noms figurent dans le vecteur territoires_demo.
# Le résultat de cette sélection est lui-même une liste.
#
# Dans l'état actuel des travaux, elle contient les territoires emboîtés
# depuis l'EPCI étudié jusqu'au niveau national, ou depuis le département
# étudié jusqu'au niveau national.
#
# Pour un EPCI, resultats_demo[territoires_demo] et resultats_demo
# ont un contenu identique, puisque les quatre éléments sont retenus.
# Pour un département, seuls trois éléments sont retenus.
#
# Cette sélection ne modifie pas la liste resultats_demo.

# - vars_tableau_demo est un vecteur de caractères construit précédemment
# par concaténation de dix variables R contenant chacune un nom de colonne.
#
# Par exemple :
# vars_tableau_demo <- c(var_pmun_dnb_an, ...)
#
# Si an = 2023, var_pmun_dnb_an contient la chaîne "pmun_dnb_2023".
# C'est donc cette chaîne qui est placée dans vars_tableau_demo,
# et non le nom de l'objet R "var_pmun_dnb_an".
#
# Ce vecteur contient ainsi les noms des dix colonnes que nous souhaitons
# sélectionner dans les tableaux agrégés, dans l'ordre du tableau final.

# - lapply() applique une même fonction successivement à chaque élément
# de la liste passée comme premier argument :
# resultats_demo[territoires_demo].
#
# - function(x) définit directement une fonction, sans lui donner de nom
# (fonction anonyme).
# x est simplement le nom choisi pour son argument.
# Ce n'est pas un mot-clé réservé de R.
#
# À chaque itération, x contient directement l'un des data.frames
# de la liste, et non son nom ("territoire", "dep", etc.).
#
# Par exemple, au premier passage, x contient les données initialement
# placées dans l'élément "territoire" à partir de AGGM02_territoire.

# - x[1, vars_tableau_demo] sélectionne dans ce data.frame :
#   - la première ligne (1) ;
#   - les dix colonnes dont les noms figurent dans vars_tableau_demo.
#
# On obtient donc un data.frame d'une ligne et de dix colonnes.

# - unlist(x[1, vars_tableau_demo], use.names = FALSE)
# transforme ce data.frame en un vecteur de dix valeurs numériques.
#
# use.names = FALSE évite de conserver les noms des colonnes comme
# noms des éléments du vecteur.
#
# Cette transformation est effectuée à chaque itération de lapply().
# Les trois ou quatre vecteurs obtenus sont ensuite rassemblés
# automatiquement par lapply() dans la nouvelle liste valeurs_demo.
# Les noms des éléments ("territoire", "dep", "reg", "nat") sont conservés.

# - valeurs_demo est ensuite utilisée pour créer le data.frame tab_demo.
#
# L'avantage est que data.frame() accepte directement une liste de
# vecteurs comme argument : chaque vecteur devient une colonne.
#
# tab_demo <- data.frame(
#   intitule = intitules_demo,
#   valeurs_demo,
#   check.names = FALSE
# )
#
# On obtient ainsi automatiquement :
#   - Pour un EPCI : intitule, territoire, dep, reg, nat
#   - Pour un département : intitule, territoire, reg, nat
#
# Le nombre de colonnes s'adapte donc au niveau géographique étudié,
# sans qu'il soit nécessaire de modifier la construction de tab_demo.

# Instruction exécutée :

valeurs_demo <- lapply(
  resultats_demo[territoires_demo],
  function(x) unlist(x[1, vars_tableau_demo], use.names = FALSE)
)

names(valeurs_demo)
lengths(valeurs_demo)

########################################
# B.2.3.5 - Définition des intitulés des lignes (intitules_demo)

# Ligne 1 : population de référence de l'année an.
# Lignes 2 à 5 : évolution démographique entre an1 et an,
#                et contributions des soldes naturel et migratoire.
#
# Ligne 6 : population de référence de l'année an1.
# Lignes 7 à 10 : évolution démographique entre an2 et an1,
#                 et contributions des soldes naturel et migratoire.

intitules_demo <- c(
  paste0("Population de référence ", an),
  "  en nombre d'habitants",
  "  en %",
  "    dû au solde naturel",
  "    dû au solde migratoire apparent",
  paste0("Population de référence ", an1),
  "  en nombre d'habitants",
  "  en %",
  "    dû au solde naturel",
  "    dû au solde migratoire apparent"
)

########################################
# B.2.3.6 - Constitution du tableau tab_demo et sauvegarde RDS

# On construit le data.frame tab_demo à partir du vecteur intitules_demo,
# créé en B.2.3.5, et de la liste de vecteurs valeurs_demo,
# construite en B.2.3.4.
# Chaque vecteur de la liste valeurs_demo devient une colonne du data.frame.

# Le paramètre check.names = FALSE indique à R de conserver les noms des
# colonnes tels qu'ils sont fournis, sans chercher à les rendre
# syntaxiquement valides.
# Par exemple, sans ce paramètre, "Taux en %" deviendrait "Taux.en.."
# (un point pour chaque espace et un point pour le symbole %).
# Ce paramètre n'est pas nécessaire ici, mais pourrait le devenir si
# nous ajoutions des colonnes ou modifiions leurs noms en utilisant
# des caractères que R transforme habituellement.

tab_demo <- data.frame(
  intitule = intitules_demo,
  valeurs_demo,
  check.names = FALSE
)

dim(tab_demo)
names(tab_demo)
tab_demo

reqM02_B.2.3.6 <- tab_demo

repertoire_rds <- file.path(
  "R",
  "4_sorties_figures",
  versionSL42_,
  niveau,
  territoire_,
  "C-Dynamique démographique",
  "rds"
)

dir.create(repertoire_rds, recursive = TRUE, showWarnings = FALSE)

saveRDS(
  reqM02_B.2.3.6,
  file.path(repertoire_rds, "reqM02_B.2.3.6.rds")
)

########################################
# B.2.3.7	- Texte de lecture

# On sélectionne la colonne "nat" par son nom et non par son numéro,
# car sa position varie selon le niveau géographique étudié :
#   - EPCI : colonne 5
#   - Département : colonne 4

texte_lecture <- paste0(
  "Entre ", an1, " et ", an,
  ", la population de la France hors Mayotte a augmenté en moyenne de ",
  format(tab_demo[3, "nat"] * 100, nsmall = 1, digits = 1, decimal.mark = ","),
  " % par an (",
  format(tab_demo[8, "nat"] * 100, nsmall = 1, digits = 1, decimal.mark = ","),
  " % entre ", an2, " et ", an1,
  "), soit de ",
  format(round(tab_demo[2, "nat"]), big.mark = " ", scientific = FALSE),
  " habitants par an en moyenne (",
  format(round(tab_demo[7, "nat"]), big.mark = " ", scientific = FALSE),
  " entre ", an2, " et ", an1, ")."
)

texte_lecture

########################################
# B.2.3.8	- Texte source, si cette partie figure bien dans B.2.3

texte_source <- paste0(
  "Insee, recensement de la population ", an2, ", ", an1, " et ", an, ", état civil."
)

texte_source

################################################################################
# B.2.4 - Création du fichier Excel
################################################################################

########################################
# B.2.4.1 - Création du classeur

# Création d'un nouveau classeur Excel
wb <- createWorkbook()

# Définition du nom de la feuille
nom_feuille <- "Dynamique démographique 2"

# Création de la feuille dans le classeur
addWorksheet(wb, nom_feuille)

########################################
# B.2.4.2 - Écriture du tableau

###################
# Écriture du titre

writeData(
  wb,
  sheet = nom_feuille,
  x = "Evolution de la population et contributions des soldes naturel et migratoire",
  startRow = 1,
  colNames = FALSE
)

mergeCells(
  wb,
  sheet = nom_feuille,
  cols = 1:ncol(tab_demo),
  rows = 1
)

###################
# En-têtes des colonnes

# Le premier en-tête correspond à la colonne des intitulés.
# Les autres sont définis en fonction des territoires retenus.

# c(
#   territoire = if (niveau == "epci") "EPCI" else "Département",
#   dep = "Département",
#   reg = "Région",
#   nat = "France"
# )
# construit un vecteur nommé.
# territoire, dep, reg, nat sont les noms des éléments du vecteur.
# "EPCI", "Département", "Région", "France" sont leurs valeurs.
# Rappelons-nous par ailleurs que 
# territoires_demo <- c("territoire", "dep", "reg", "nat")

# Lorsque nous écrivons :
# c(
#   territoire = "EPCI",
#   dep = "Département",
#   reg = "Région",
#   nat = "France"
# )[territoires_demo]
# R sélectionne les éléments du vecteur dont les noms figurent dans 
# territoires_demo, en respectant l'ordre de ce dernier.

entetes_demo <- c(
  "Population",
  c(
    territoire = if (niveau == "epci") "EPCI" else "Département",
    dep = "Département",
    reg = "Région",
    nat = "France"
  )[territoires_demo]
)

# Écriture des en-têtes sur une seule ligne Excel.
# t() transforme le vecteur entetes_demo en une matrice
# d'une ligne et de 4 ou 5 colonnes selon le niveau géographique.

writeData(
  wb,
  sheet = nom_feuille,
  x = t(entetes_demo),
  startRow = 3,
  colNames = FALSE
)

dim(t(entetes_demo))

# Centrage des en-têtes géographiques (ligne 3)

style_entetes <- createStyle(
  halign = "center"
)

addStyle(
  wb,
  sheet = nom_feuille,
  style = style_entetes,
  rows = 3,
  cols = 2:ncol(tab_demo),
  gridExpand = TRUE
)
###################
# Population an

writeData(
  wb, nom_feuille,
  tab_demo[1, ],
  startRow = 4,
  colNames = FALSE
)

###################
# Titre période an1-an

writeData(
  wb, nom_feuille,
  paste0("Variation annuelle moyenne ", an1, "-", an, " :"),
  startRow = 5,
  colNames = FALSE
)

# Les quatre indicateurs an1-an

writeData(
  wb, nom_feuille,
  tab_demo[2:5, ],
  startRow = 6,
  colNames = FALSE
)

###################
# Population an1

writeData(
  wb, nom_feuille,
  tab_demo[6, ],
  startRow = 10,
  colNames = FALSE
)

###################
# Titre période an2-an1

writeData(
  wb, nom_feuille,
  paste0("Variation annuelle moyenne ", an2, "-", an1, " :"),
  startRow = 11,
  colNames = FALSE
)

# Les quatre indicateurs an2-an1

writeData(
  wb, nom_feuille,
  tab_demo[7:10, ],
  startRow = 12,
  colNames = FALSE
)

# Vérification intermédiaire (désactivée)
#openxlsx::openXL(wb)

########################################
# B.2.4.3 - Lecture

# Style de "Lecture :"
style_lecture <- createStyle(
  textDecoration = "bold"
)

# Style du texte explicatif

# wrapText = TRUE : autorise le texte à revenir à la ligne selon la largeur de la cellule.
# valign = "top" : aligne le texte en haut de la cellule, plutôt qu'au centre ou en bas.

style_texte_lecture <- createStyle(
  wrapText = TRUE,
  valign = "top"
)

# Ligne 17 : "Lecture :" sur toute la largeur du tableau
mergeCells(
  wb,
  sheet = nom_feuille,
  cols = 1:ncol(tab_demo),
  rows = 17
)

writeData(
  wb,
  sheet = nom_feuille,
  x = "Lecture :",
  startRow = 17,
  startCol = 1,
  colNames = FALSE
)

addStyle(
  wb,
  sheet = nom_feuille,
  style = style_lecture,
  rows = 17,
  cols = 1
)

# Ligne 18 : texte de lecture sur toute la largeur du tableau
mergeCells(
  wb,
  sheet = nom_feuille,
  cols = 1:ncol(tab_demo),
  rows = 18
)

writeData(
  wb,
  sheet = nom_feuille,
  x = texte_lecture,
  startRow = 18,
  startCol = 1,
  colNames = FALSE
)

addStyle(
  wb,
  sheet = nom_feuille,
  style = style_texte_lecture,
  rows = 18,
  cols = 1
)

# Ligne 19 : libellé "Source :"

writeData(
  wb,
  sheet = nom_feuille,
  x = "Source :",
  startRow = 19,
  startCol = 1,
  colNames = FALSE
)

# On réutilise style_lecture, puisqu'il définit simplement une écriture en gras.
# Inutile de créer un deuxième style identique.

addStyle(
  wb,
  sheet = nom_feuille,
  style = style_lecture,
  rows = 19,
  cols = 1
)

# Ligne 20 : source des données

writeData(
  wb,
  sheet = nom_feuille,
  x = texte_source,
  startRow = 20,
  startCol = 1,
  colNames = FALSE
)

# Hauteur de la ligne contenant le texte

setRowHeights(
  wb,
  sheet = nom_feuille,
  rows = 18,
  heights = 45
)

# Ajustement des largeurs de colonnes

# rep() signifie repeat, c'est-à-dire répéter une valeur.
# - Si ncol(tab_demo) = 5, alors rep(14, 4) donne c(14, 14, 14, 14).
# - Si ncol(tab_demo) = 4, alors rep(14, 3) donne c(14, 14, 14).
# On ajoute 35 au début pour la colonne des intitulés.

setColWidths(
  wb,
  sheet = nom_feuille,
  cols = 1:ncol(tab_demo),
  widths = c(35, rep(14, ncol(tab_demo) - 1))
)

# Vérification intermédiaire (désactivée)
#openxlsx::openXL(wb)

################################################################################
# B.2.4.4 - Format des valeurs numériques

# Les valeurs numériques occupent les colonnes 2 à ncol(tab_demo).
# La colonne 1 contient les intitulés.

cols_valeurs <- 2:ncol(tab_demo)

###################
# Définition des styles

# Population de référence et variation annuelle en habitants :
# nombres entiers avec séparateur de milliers.

style_habitants <- createStyle(
  numFmt = "#,##0"
)

# Taux et contributions :
# une décimale, sans symbole %.

style_taux <- createStyle(
  numFmt = "0.0"
)

###################
# Mise en forme des nombres d'habitants

# Lignes Excel 4 et 10 : populations de référence.
# Lignes Excel 6 et 12 : variations annuelles en habitants.

addStyle(
  wb, nom_feuille,
  style = style_habitants,
  rows = c(4, 6, 10, 12),
  cols = cols_valeurs,
  gridExpand = TRUE
)

###################
# Conversion des taux en pourcentage

# Première période : 2017-2023
# Les lignes 3 à 5 de tab_demo correspondent
# aux lignes 7 à 9 du fichier Excel.

writeData(
  wb,
  sheet = nom_feuille,
  x = tab_demo[3:5, -1] * 100, # on aurait aussi put écrire tab_demo[3:5, 2:ncol(tab_demo)]
  startRow = 7,
  startCol = 2,
  colNames = FALSE
)

# Deuxième période : 2012-2017
# Les lignes 8 à 10 de tab_demo correspondent
# aux lignes 13 à 15 du fichier Excel.

writeData(
  wb,
  sheet = nom_feuille,
  x = tab_demo[8:10, -1] * 100, 
  startRow = 13,
  startCol = 2,
  colNames = FALSE
)

###################
# Mise en forme des taux

# Une décimale, sans symbole %.

addStyle(
  wb, nom_feuille,
  style = style_taux,
  rows = c(7:9, 13:15),
  cols = cols_valeurs,
  gridExpand = TRUE
)

###################
# Vérification visuelle

# Vérification intermédiaire (désactivée)
# openxlsx::openXL(wb)

################################################################################
# B.2.5 - Enregistrement
################################################################################

dir.create(repertoire_xlsx, recursive = TRUE, showWarnings = FALSE)

saveWorkbook(
  wb,
  file.path(repertoire_xlsx, "B.2 - dyn demo - contrib.xlsx"),
  overwrite = TRUE
)

file.exists(
  file.path(repertoire_xlsx, "B.2 - dyn demo - contrib.xlsx")
)

################################################################################
# Fin : B.2 - dyn demo - contrib.R ---------------------------------------------
################################################################################

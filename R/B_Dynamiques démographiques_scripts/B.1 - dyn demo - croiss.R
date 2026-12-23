
################################################################################
# B.1 - dyn demo - croiss.R -----------------------------------------------
################################################################################
#
# Extraction des communes du départements considéré : Les plus peuplées, celles
# en plus forte croissance, celles en plus forte décroissance (Diapo 5 PT Ain 2025) 
# 
################################################################################
#
# SOMMAIRE
#
# B.1 - Dynamique démographique des communes
#
# B.1.1 - Préparation des variables
#     B.1.1.1 - Variables d'entrée
#     B.1.1.2 - Variables calculées et variables de sortie
# 
# B.1.2 - Extraction et calculs
#     B.1.2.1 - Extraction des données communales
#     B.1.2.2 - Calcul des taux de croissance annuels moyens
# 
# B.1.3 - Sélection des communes
#     B.1.3.1 - Paramètres de sélection
#     B.1.3.2 - Communes les plus peuplées
#     B.1.3.3 - Communes à plus forte croissance
#     B.1.3.4 - Communes à plus faible croissance
# 
# B.1.4 - Constitution du tableau de sortie
#     B.1.4.1 - Empilement des trois sélections
#     B.1.4.2 - Enregistrement RDS
# 
# B.1.5 - Création du fichier Excel
#     B.1.5.1 - Paramètres du tableau Excel
#     B.1.5.2 - Création du classeur
#     B.1.5.3 - Écriture du tableau
#     B.1.5.4 - Styles et largeur des colonnes
# 
# B.1.6 - Enregistrement du fichier Excel

#
################################################################################
# B.1 - Dynamique démographique des communes

# Constitution du vecteur contenant les noms des variables utilisées dans
# le pgm : vars_demo (application des paramètres des années de millésime)
# 
# Sélection des populations de référence pour les 3 dernières années de
# diffusion soit N, N-5(ou 6), N-11 (soit an, an1, an2). Prenons l'exemple du 
# millesime de diffusion 2022. Les années RP comparables sont : 2022, 2016, 2011. 
# On calcule les taux de croissance annuels moyens 2016-2022 et 2011-2016.
# reqM02_B.1 contient une ligne par commune du département considéré.   
#
# construction du vecteur "vars_demo" pour paramétrage. Ce vecteur contient les
# nom des variables utiles en entrée (dépend du millesime) qui seront extraites de
# la table de population M02. Les données extraites serviront également au 
# programme suivant (7.2).
#
# Pour le millesime 2022 par exemple, on souhaite écrire :
#
# select(dc,ldc,poptot_anrp22,pmun_dnb_2011,pmun_dnb_2016,pmun_dnb_2022,
#        nais_dnb_2016_2022,dec_dnb_2016_2022,
#        nais_dnb_2011_2016,dec_dnb_2011_2016)
#
# Pour cela créons 3 vecteurs : 
# - vars_fixes contient les noms de variables souhaitées dont le nom ne dépend 
#     d'aucune année
# - vars_pmun contient les noms de variables souhaitées dont le nom dépend de 
#     l'une des années de collecte : an, an1, et an2 soit 2022, 2016 et 2011 dans 
#     notre exemple
# - vars_flux contient les noms de variables souhaitées dont le nom dépend de 
#     deux années de collecte : an et an1, an1 et an2, soit 2022 et 2016, 2016 et 2011 
# - Dans vars_demo, on assemble ces 3 vecteurs

################################################################################
# B.1.1.1 - Variables d'entrée
################################################################################
#
# Constitution des vecteurs contenant les noms des variables à extraire de M02
# en fonction des années de millésime définies dans le paramétrage.
#
# vars_fixes : variables dont le nom ne dépend pas du millésime
# vars_pmun  : variables de population dépendant de an, an1 et an2
# vars_flux  : variables de naissances et décès dépendant des périodes
# vars_demo  : ensemble des variables nécessaires à l'extraction

vars_fixes <- c(
  "dc",
  paste0("poptot_anrp", an_)
)

vars_pmun <- paste0(
  "pmun_dnb_",
  c(an, an1, an2)
)

vars_flux <- c(
  paste0("nais_dnb_", an1, "_", an),
  paste0("dec_dnb_",  an1, "_", an),
  paste0("nais_dnb_", an2, "_", an1),
  paste0("dec_dnb_",  an2, "_", an1)
)

vars_demo <- c(
  vars_fixes,
  vars_pmun,
  vars_flux
)
################################################################################
# B.1.1.2 - Variables calculées et variables de sortie
#
# Constitution des scalaires contenant les noms des variables calculées 
# dans le pgm : var_pct_moy_pmun_dnb_an2_an1, var_pct_moy_pmun_dnb_an2_an1,var_pmun_dnb_an,
# var_pmun_dnb_an1, var_pmun_dnb_an et du vecteur vars_tab contenant le nom des variables
# en sortie 
#
# Taux de croissance annuel moyen de la population de référence communale
# an2-an1 et an1-an soit, dans notre exemple : 2011-2016 et 2016-2022
#
# Permet également d'effectuer, pour ces années, le calcul de 1/6 et
# 1/5 directement puisqu'ils correspondent à : 1/(an-an1) et 1/(an1-an2).
#
# Les calculs non paramétrés correspond à :
#
# reqM02_B.1$pct_moy_pmun_dnb_2016_2022<-
#   (reqM02_B.1$pmun_dnb_2022/reqM02_B.1$pmun_dnb_2016)^(1/6)-1
# reqM02_B.1$pct_moy_pmun_dnb_2011_2016<-
#   (reqM02_B.1$pmun_dnb_2016/reqM02_B.1$pmun_dnb_2011)^(1/5)-1
#
# Passage des noms des variables utiles aux calculs dans un vecteur non-paramétré
# permettant les calculs avec les variables initialement paramétrées.
#
# Définition du vecteur vars_tab contenant les variables souhaitées en sortie soit :
#
# ldc = libellé de la commune
# var_pmun_dnb_an = population en an soit pmun_dnb_2022 dans notre exemple
# var_pct_moy_pmun_dnb_an1_an = taux de croissance annuel moyen sur la période an1-an,
#     soit : 2016-2022 dans notre exemple. La variable s'appelle donc dans notre 
#     exemple : var_pct_moy_pmun_dnb_2022_2016
# var_pct_moy_pmun_dnb_an2_an1 = taux de croissance annuel moyen sur la période an2-an1,
#     soit : 2011-2016 dans notre exemple. La variable s'appelle donc dans notre 
#     exemple : var_pct_moy_pmun_dnb_2016_2011
# vars_tab = vecteur contenant le nom des variables en sortie 
#
# NB : On était pas obligé de passé par ces vecteurs mais j'ai fait ça pour 
# gagner en clarté dans le pgm

var_pct_moy_pmun_dnb_an1_an  <-paste0("pct_moy_pmun_dnb_", an1, "_", an)
var_pct_moy_pmun_dnb_an2_an1  <-paste0("pct_moy_pmun_dnb_", an2, "_", an1)
var_pmun_dnb_an  <- vars_pmun[1] # premier élément de vars_pmun soit 2022 dans notre exemple
var_pmun_dnb_an1 <- vars_pmun[2] # second élément de vars_pmun soit 2016 dans notre exemple
var_pmun_dnb_an2 <- vars_pmun[3] # troisième élément de vars_pmun soit 2011 dans notre exemple
vars_tab <- c("ldc",var_pmun_dnb_an,var_pct_moy_pmun_dnb_an1_an,var_pct_moy_pmun_dnb_an2_an1)
# variables souhaitées dans la table en sortie pour pouvoir constituer le tableau désiré
# (cf. PT Ain 2025, diapo 5)

# Vérifier que les variables demandées existent dans M02
setdiff(vars_demo, names(M02))

# Vérifier le nombre de variables sélectionnées
length(vars_demo)

# Afficher les noms des variables de sortie
vars_tab

################################################################################
# B.1.2 - Extraction et calculs
################################################################################

# B.1.2.1 - Extraction des données communales
#
# Extraction des données communales pour ces variables et le département
# considéré à partir de M02 (data.frame reqM02_B.1)

reqM02_B.1.2.1 <- M02 %>%
  right_join(zonage, by = "dc") %>%
  left_join(ldc, by = "dc") %>%
  select(ldc, all_of(vars_demo)) %>%
  collect()

# Nombre de communes extraites
nrow(reqM02_B.1.2.1)

# Noms des variables
names(reqM02_B.1.2.1)

# Valeurs manquantes par variable
colSums(is.na(reqM02_B.1.2.1))

################################################################################
# B.1.2.2 - Calcul des taux de croissance annuels moyens
#
# Calcul du taux de croissance annuel moyen de la population sur les deux
# périodes et sélection des variables en sorties 

reqM02_B.1.2.2 <- reqM02_B.1.2.1

reqM02_B.1.2.2[[var_pct_moy_pmun_dnb_an1_an]] <-
  (reqM02_B.1.2.2[[var_pmun_dnb_an]] /
     reqM02_B.1.2.2[[var_pmun_dnb_an1]])^(1 / (an - an1)) - 1

reqM02_B.1.2.2[[var_pct_moy_pmun_dnb_an2_an1]] <-
  (reqM02_B.1.2.2[[var_pmun_dnb_an1]] /
     reqM02_B.1.2.2[[var_pmun_dnb_an2]])^(1 / (an1 - an2)) - 1

reqM02_B.1.2.2 <- reqM02_B.1.2.2[, vars_tab]

# nom de commune, population de référence 2022, Taux de croissance annuel moyen 
# 2016-2022, 2011-2016 trie par :
# Affichage des résultats pour les neuf communes
print(reqM02_B.1.2.2)

# Contrôle des valeurs manquantes
colSums(is.na(reqM02_B.1.2.2))

# Contrôle des valeurs infinies éventuelles
sapply(reqM02_B.1.2.2[, 3:4], function(x) sum(!is.finite(x)))

dim(reqM02_B.1.2.1)
dim(reqM02_B.1.2.2)

################################################################################
# B.1.3 - Sélection des communes
################################################################################

################################################################################
# B.1.3.1 - Paramètres de sélection
################################################################################

seuil_pop <- 3500
nb_com <- 5

# Sélection des communes atteignant le seuil de population
tampon <- reqM02_B.1.2.2[
  reqM02_B.1.2.2[[var_pmun_dnb_an]] >= seuil_pop,
]

# Nombre de communes effectivement retenues par classement
n_effectif <- min(nb_com, nrow(tampon))

################################################################################
# B.1.3.2 - Communes les plus peuplées
################################################################################

reqM02_B.1.3.2 <- tampon[order(-tampon[[var_pmun_dnb_an]]),]
reqM02_B.1.3.2 <- head(reqM02_B.1.3.2, n_effectif)

################################################################################
# B.1.3.3 - Communes à plus forte croissance
################################################################################

reqM02_B.1.3.3 <- tampon[order(-tampon[[var_pct_moy_pmun_dnb_an1_an]]),]
reqM02_B.1.3.3 <- head(reqM02_B.1.3.3, n_effectif)

################################################################################
# B.1.3.4 - Communes à plus faible croissance
################################################################################

reqM02_B.1.3.4 <- tampon[order(tampon[[var_pct_moy_pmun_dnb_an1_an]]),]
reqM02_B.1.3.4 <- head(reqM02_B.1.3.4, n_effectif)

reqM02_B.1.3.2$ldc
reqM02_B.1.3.3$ldc
reqM02_B.1.3.4$ldc

n_effectif

dim(reqM02_B.1.3.2)
dim(reqM02_B.1.3.3)
dim(reqM02_B.1.3.4)

################################################################################
# B.1.4 - Constitution du tableau de sortie
################################################################################

# B.1.4.1 - Empilement des trois sélections
#
# Regroupement des trois classements dans un seul data.frame :
# - les 5 communes les plus peuplées
# - les 5 communes à plus forte croissance
# - les 5 communes à plus faible croissance

reqM02_B.1.4.1 <- rbind(
  reqM02_B.1.3.2,
  reqM02_B.1.3.3,
  reqM02_B.1.3.4
)

dim(reqM02_B.1.4.1)

reqM02_B.1.4.1

################################################################################
# B.1.4.2 - Enregistrement RDS
################################################################################

# Définition du répertoire de sortie
repertoire_rds <- file.path(
  "R",
  "4_sorties_figures",
  versionSL42_,
  niveau,
  territoire_,
  "C-Dynamique démographique",
  "rds"
)

# Création du répertoire s'il n'existe pas
dir.create(repertoire_rds, recursive = TRUE, showWarnings = FALSE)

# Enregistrement du tableau des trois classements
fichier_rds <- file.path(repertoire_rds, "reqM02_B.1.4.1.rds")

saveRDS(reqM02_B.1.4.1, fichier_rds)

file.exists(fichier_rds)

dim(readRDS(fichier_rds))

################################################################################
# B.1.5.1 - Paramètres du tableau Excel
################################################################################

n <- n_effectif

tab_excel <- reqM02_B.1.4.1

# Conversion des taux en pourcentage pour l'affichage Excel
tab_excel[, 3:4] <- tab_excel[, 3:4] * 100

intitules_ligne1 <- c(
  "Communes",
  paste0("Population\nde référence\n", an),
  "Taux de croissance annuel moyen (en %)\nPopulation de référence",
  ""
)

intitules_ligne2 <- c(
  "",
  "",
  paste0(an1, "-", an),
  paste0(an2, "-", an1)
)

intitules_ligne1
intitules_ligne2
dim(tab_excel)

# B.1.5.2 - Création du classeur

wb <- createWorkbook()

# Création d'une feuille

nom_feuille <- "Dynamique démographique 1"

addWorksheet(wb, nom_feuille)

# Position des titres des trois sous-tableaux
# (les en-têtes généraux occupent les lignes 1 et 2)

ligne_titre_1 <- 3
ligne_titre_2 <- n + 5
ligne_titre_3 <- 2*n + 7

# Position des lignes de données pour chacun des 3 blocs

if (n > 0) {
  
  lignes_donnees <- c(
    (ligne_titre_1 + 1):(ligne_titre_1 + n),
    (ligne_titre_2 + 1):(ligne_titre_2 + n),
    (ligne_titre_3 + 1):(ligne_titre_3 + n)
  )
  
} else {
  
  lignes_donnees <- integer(0)
  
}
n
lignes_donnees
length(lignes_donnees)

# B.1.5.3 - Écriture du tableau

# Première ligne : intitulés principaux des quatre colonnes
# Deuxième ligne : périodes de référence des taux de croissance
# Fusion des cellules C1:D1, A1:A2 et B1:B2

# Les vecteurs intitules_ligne1 et intitules_ligne2 ne possèdent
# chacun qu'une dimension.
# t() les transforme en matrices d'une ligne et de quatre colonnes.
# Ces matrices possèdent des repères d'affichage ([,1], [,2], etc.),
# mais pas de véritables noms de colonnes (colnames = NULL).
# Par défaut, writeData() cherche à écrire les noms des colonnes dans Excel.
# En l'absence de noms, il peut utiliser des noms génériques (V1, V2, etc.).
# colNames = FALSE évite l'ajout de cette ligne d'en-têtes et permet
# d'écrire directement les valeurs à la ligne Excel souhaitée.

writeData(
  wb,
  sheet = nom_feuille,
  x = t(intitules_ligne1),
  startRow = 1,
  colNames = FALSE 
)

# Écriture des périodes de référence dans les cellules C2 et D2

writeData(
  wb,
  sheet = nom_feuille,
  x = t(intitules_ligne2),
  startRow = 2,
  colNames = FALSE
)

# Fusion des cellules C1 et D1 du fichier Excel afin que l'intitulé
# "Taux de croissance annuel moyen (en %)\nPopulation de référence"
# soit affiché au-dessus des deux colonnes correspondant aux deux périodes.

mergeCells(
  wb,
  sheet = nom_feuille,
  cols = 3:4,
  rows = 1
)

# Fusion des cellules A1:A2 et B1:B2 afin que les intitulés
# "Communes" et "Population de référence" (avec son millésime)
# occupent chacun les deux premières lignes du tableau Excel.
# Cela permet d'afficher ces intitulés avec l'en-tête des colonnes C et D,
# dont la deuxième ligne présente les deux périodes de référence.

mergeCells(
  wb,
  sheet = nom_feuille,
  cols = 1,
  rows = 1:2
)

mergeCells(
  wb,
  sheet = nom_feuille,
  cols = 2,
  rows = 1:2
)

# Écriture des trois classements si au moins une commune atteint le seuil

if (n > 0) {
  
  # Écriture du premier titre et des n premières communes
  
  writeData(
    wb,
    sheet = nom_feuille,
    x = "Les plus peuplées",
    startRow = ligne_titre_1,
    colNames = FALSE
  )
  
  writeData(
    wb,
    sheet = nom_feuille,
    x = tab_excel[1:n, ],
    startRow = ligne_titre_1 + 1,
    colNames = FALSE
  )
  
  # Écriture du second titre et des n secondes communes
  
  writeData(
    wb,
    sheet = nom_feuille,
    x = "En plus forte croissance*",
    startRow = ligne_titre_2,
    colNames = FALSE
  )
  
  writeData(
    wb,
    sheet = nom_feuille,
    x = tab_excel[(n + 1):(2*n), ],
    startRow = ligne_titre_2 + 1,
    colNames = FALSE
  )
  
  # Écriture du dernier titre et des n dernières communes
  
  writeData(
    wb,
    sheet = nom_feuille,
    x = "En plus faible croissance*",
    startRow = ligne_titre_3,
    colNames = FALSE
  )
  
  writeData(
    wb,
    sheet = nom_feuille,
    x = tab_excel[(2*n + 1):(3*n), ],
    startRow = ligne_titre_3 + 1,
    colNames = FALSE
  )
  
} else {
  
  # Avertissement lorsqu'aucune commune n'atteint le seuil
  
  writeData(
    wb,
    sheet = nom_feuille,
    x = paste0(
      "Aucune commune n'atteint le seuil de ",
      format(seuil_pop, big.mark = " ", scientific = FALSE, trim = TRUE),
      " habitants."
    ),
    startRow = ligne_titre_1,
    colNames = FALSE
  )
}

n
length(lignes_donnees)

# B.1.5.4 - Styles et largeur des colonnes

# Titres des sous-tableaux
# Sans gridExpand, addStyle associe les lignes et les colonnes
# terme à terme : (ligne1, col1), (ligne2, col2), etc.
# Les deux vecteurs doivent donc avoir la même longueur.
# gridExpand = TRUE applique au contraire le style à tous
# les croisements entre les lignes et les colonnes indiquées.

style_titre <- createStyle(
  textDecoration = "bold",
  fontSize = 12,
  fgFill = "#D9EAF7"
)

if (n > 0) {
 
  addStyle(
    wb,
    sheet = nom_feuille,
    style = style_titre,
    rows = c(ligne_titre_1, ligne_titre_2, ligne_titre_3),
    cols = 1:4,
    gridExpand = TRUE
  )
  
} else {
  
  addStyle(
    wb,
    sheet = nom_feuille,
    style = style_titre,
    rows = ligne_titre_1,
    cols = 1
  )
}

# En-têtes

# wrapText = TRUE autorise Excel à afficher le texte sur plusieurs lignes dans
# une même cellule. 
# Les caractères \n présents dans nos intitulés indiquent précisément où effectuer
# les retours à la ligne.
# gridExpand = TRUE applique le style sur tous les croisement cols x rows

style_entete <- createStyle(
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  wrapText = TRUE,
  fgFill = "#D9EAF7"
)

addStyle(
  wb,
  sheet = nom_feuille,
  style = style_entete,
  rows = c(1, 2),
  cols = 1:ncol(tab_excel),
  gridExpand = TRUE
)

# Hauteur des deux lignes d'en-têtes

# Les valeurs 50 et 22 correspondent à des hauteurs exprimées en points, et non
# au nombre de caractères ou de lignes.
# Nous vérifierons leur pertinence lors de l'ouverture du fichier Excel.

setRowHeights(
  wb,
  sheet = nom_feuille,
  rows = 1,
  heights = 50
)

setRowHeights(
  wb,
  sheet = nom_feuille,
  rows = 2,
  heights = 22
)

# Pourcentages

# Les taux ont déjà été multipliés par 100 dans B.1.5.1.
# Le format "0.0" affiche une décimale sans le symbole %.

style_pct <- createStyle(
  numFmt = "0.0"
)

# Application du style uniquement si des communes ont été sélectionnées

if (n > 0) {
  
  addStyle(
    wb,
    sheet = nom_feuille,
    style = style_pct,
    rows = lignes_donnees,
    cols = c(3, 4),
    gridExpand = TRUE
  )
}

# Séparateur de millier 

# - numFmt = "#,##0" : affiche les nombres entiers avec un séparateur de milliers, 
#   selon les paramètres régionaux d'Excel. Par exemple, 12543 pourra s'afficher 12 543.
# - cols = 2 : applique ce format uniquement à la colonne B, celle des populations.
# - rows = lignes_donnees : sélectionne toutes les lignes des trois classements.
# - gridExpand = TRUE : applique le style à tous les croisements entre les lignes 
#   et les colonnes indiquées.
# Avec n = 0, R crée bien style_sep_mil, mais n'exécute pas addStyle().

style_sep_mil <- createStyle(
  numFmt = "#,##0"
)

# Application du style uniquement si des communes ont été sélectionnées

if (n > 0) {
  
  addStyle(
    wb,
    sheet = nom_feuille,
    style = style_sep_mil,
    rows = lignes_donnees,
    cols = 2,
    gridExpand = TRUE
  )
}

# * et source

# Les trois millésimes utilisés pour calculer les taux de croissance

texte_source <- paste0(
  "Insee, recensements de la population ",
  an2, ", ", an1, " et ", an, "."
)

# Note précisant le seuil de population retenu pour les classements

texte_etoile <- paste0(
  "* Parmi les communes de ",
  format(seuil_pop, big.mark = " ", scientific = FALSE, trim = TRUE),
  " habitants ou plus."
)

# Style de "Source :"

style_source <- createStyle(
  textDecoration = "bold"
)

if (n > 0) {
  
  # Note sous le troisième classement
  
  writeData(
    wb,
    sheet = nom_feuille,
    x = texte_etoile,
    startRow = ligne_titre_3 + n + 1,
    startCol = 2,
    colNames = FALSE
  )
  
# Position de la source après la note
  
  ligne_source <- ligne_titre_3 + n + 2
  
} else {
  
  # Position de la source après le message d'avertissement
  
  ligne_source <- ligne_titre_1 + 2
  
}

# Écriture et mise en forme de "Source :"

writeData(
  wb,
  sheet = nom_feuille,
  x = "Source :",
  startRow = ligne_source,
  startCol = 1,
  colNames = FALSE
)

addStyle(
  wb,
  sheet = nom_feuille,
  style = style_source,
  rows = ligne_source,
  cols = 1
)

# Écriture de la référence des recensements

writeData(
  wb,
  sheet = nom_feuille,
  x = texte_source,
  startRow = ligne_source + 1,
  startCol = 1,
  colNames = FALSE
)

# Largeur des colonnes

setColWidths(
  wb,
  sheet = nom_feuille,
  cols = 1:4,
  widths = c(25, 18, 14, 14)
)

ligne_source
texte_source
texte_etoile

################################################################################
# B.1.6 - Enregistrement du fichier Excel
################################################################################

repertoire_xlsx <- file.path(chemin_sorties_figures,
  "C-Dynamique démographique",
  "xlsx"
)

dir.create(
  repertoire_xlsx,
  recursive = TRUE,
  showWarnings = FALSE
)

saveWorkbook(
  wb,
  file.path(repertoire_xlsx, "B.1 - dyn demo - croiss.xlsx"),
  overwrite = TRUE
)

################################################################################
# Fin : B.1 - dyn demo - croiss.R ----------------------------------------------
################################################################################
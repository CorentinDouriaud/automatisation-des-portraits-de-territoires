
################################################################################
# A.2 - mise en forme donnee pour pyramide.R --------------------------------
################################################################################
#
# On va constituer une pyramide des âges avec les caractéristique suivantes :
# On va non seulement avoir le nombre d'hommes par âge à gauche et le nombre de 
# femmes à droite mais on va pouvoir également visualiser le minimum entre
# nombre d'hommes et de femmes, cee qui fait qu'il va être possible de visualiser
# le surplus d'hommes ou de femme par âge.
# Pour être utilisé par ggplot() pour constituer une pyramide des âges, un
# data.frame doit contenir :
# - une variable age (modalité 0 à 100)
# - une variable sexe (h et f ou h, f, surplus h, surplus f comme dans notre cas)
# - une variable du nombre de population associé.
# Il faut empiler ces données de façon à ce que le graphique les prennent en 
# compte pour chaque age.  
# Si l'on veut avoir les 4 modalités de sexe (h et f ou h, f, surplus h, 
# surpus f), il faut donc constituer un data.frame de 404 (4 x 101) observations.
#
# Pour celà, on constite d'abord 6 colonnes : age, homme, femme, exed_h, exed_f,
# minh_f
# La première opération consiste donc à constiter un data.frame "pyr", de trois 
# colonnes constitué des colonnes age, pop_h, popf 
#
################################################################################
#
# SOMMAIRE
#
# A.2.1 - Constitution du data.frame pyr qui contient les variables age (0 à 100) et
# le nombre de personne de l'âge correspondant pour les hommes (pop_h) et pour
# les femmes (pop_f) 
#
# A.2.2 - calcul, pour chaque age de l'excédent d'homme et de l'excédent de femme 
# (l'une au moins de ces variable est nulle)  
#
# A.2.3 - construction de 4 data.frame : pyr_ex_h, pyr_ex_f, pyr_f, pyr_h en vu de 
# l'empilement 
#
# A.2.4 - Empilement des de 4 data.frame : pyr_ex_h, pyr_ex_f, pyr_f, pyr_h dans le 
# data.frame pyramide
################################################################################

################################################################################
# A.2.1 - Constitution du data.frame pyr qui contient les variables age (0 à 100) et
# le nombre de personne de l'âge correspondant pour les hommes (pop_h) et pour
# les femmes (pop_f) 
# Pyr est donc un data.frame que l'on constitue à partir de de trois vecteurs :
# age, pop_h et pop_f.
# - age est un vecteur constitué des éléments (entiers) 1 à 100, soit un vecteur
# de 101 éléments.
#
# Analyse de l'instruction :
#
# pop_h=unlist(AGGM02[1, c(vars_age_h, "h_agetce_anrp22")], use.names = FALSE)
#
# Pour effectuer cette analyse, commençons par décrire l'objet 
#   AGGM02[1, c(vars_age_h, "h_agetce_anrp22")], 
# et pour cela commençons par décrire l'objet c(vars_age_h, "h_agetce_anrp22") : 
# c(vars_age_h, "h_agetce_anrp22")est un vecteur contenant les éléments du 
# vecteur vars_age_h et la chaîne de caractère "h_agetce_anrp22". Il s'agit "in 
# fine" du vecteur "vars_age_h" augmenté de la chaîne de caractère "h_agetce_anrp22". 
# 
# AGGM02[1, c(vars_age_h, "h_agetce_anrp22")] contient les éléments de la
# première (et unique) ligne du data.frame AGGM02 pour les variables dont le
# nom est contenu dans le vecteur c(vars_age_h, "h_agetce_anrp22").
#
# Cet objet est un data.frame d'une ligne et de 101 colonnes.
# Comme tout data.frame en R, il est constitué d'une liste de colonnes.
# Ici, chacune des 101 colonnes est un vecteur numérique d'un seul élément et 
# surtout, ne pas oublier qu'un data.frame EST UNE LISTE, une liste de vecteur.
# D'ailleurs, lorsqu'on fait typeof() pour n'importe quel data.frame, par exemple 
# typeof(pyr), on obtient "list".
#
# "unlist()" transforme ce data.frame d'une ligne en un vecteur numérique de 
# longueur 101. Si on avait omis "use.names = FALSE",
# "unlist()" aurait conservé les noms des éléments des deux nouveaux vecteur :
# "unlist(AGGM02[1, c(vars_age_h, "h_agetce_anrp22")])" et
# "unlist(AGGM02[1, c(vars_age_f, "f_agetce_anrp22")])". Ces vecteurs seraient 
# devenus des "vecteur nommés". Au moment de l'assemblage du data.frame "pyr",
# le nom des éléments du premier vecteur seraient devenus le nom des lignes du 
# data.frame et pas une variable supplémentaire. Bien comprendre que les lignes
# d'un data.frame ont TOUJOURS un nom qui par défaut est la numérotation 
# automatique des lignes).
# Comme une ligne ne peut avoir qu'un nom, si on ne met pas use.names = FALSE
# dans "unlist()" pour aucun des deux vecteurs en entrée, le nom des colonnes du
# premier vecteur serviront de nom de ligne au data.frame "pyr". Le nom des 
# colonnes du second vecteur seront elles perdues car on ne peut pas avoir 
# deux noms différents pour une même ligne. R utilise les noms du premier vecteur
# rencontré.
#
# unlist(AGGM02[1, c(vars_age_h, "h_agetce_anrp22")],use.names = FALSE)
# constituera la seconde colonne du data.frame pyr soit pop_h. 
# De même, unlist(AGGM02[1, c(vars_age_fh, "h_agetce_anrp22")],use.names = FALSE)
# constituera la troisième colonne de pyr. 
#
# Pour que cette requête soit possible, il faut que les trois vecteurs 
# contiennent le même nombre d'éléments, ce qui est bien sur le cas (101).   

# pyr <- data.frame(
#   age=0:100,
#   pop_h=unlist(AGGM02[1, c(vars_age_h, "h_agetce_anrp22")],use.names = FALSE),
#   pop_f=unlist(AGGM02[1, c(vars_age_f, "f_agetce_anrp22")],use.names = FALSE)
# )
# avec paramétrage (utilisation de "an_" pour 22 - cf. pgm Parametrage.R) :

pyr <- data.frame(
  age=0:100,
  pop_h=unlist(AGGM02[1, c(vars_age_h,paste0("h_agetce_anrp",an_))],use.names = FALSE),
  pop_f=unlist(AGGM02[1, c(vars_age_f,paste0("f_agetce_anrp",an_))],use.names = FALSE)
)  

################################################################################
# A.2.2 - calcul, pour chaque age l'excédent d'homme et l'excédent de femme. 
# Pour une observation, la valeur de l'excédent d'homme est nulle si la valeur
# de l'excédent de femmes l'est et inversement :  

pyr$min_h_f<-pmin(pyr$pop_h,pyr$pop_f)
pyr$exc_h<--pmax(pyr$pop_h-pyr$pop_f, 0)
pyr$exc_f<-pmax(pyr$pop_f-pyr$pop_h, 0)

# Pour exc_h, les données sont mises directement en négatif pour pouvoir obtenir
# l'effet mirroir de la pyramide (présence du signe "-" à gauche de l'instruction pmax).

################################################################################
# A.2.3 - construction de 4 data.frame : pyr_ex_h, pyr_ex_f, pyr_f, pyr_h en vu de 
# l'empilement 
# 
# On crée 4 data.frame pyr_ex_h, pyr_ex_f, pyr_f, pyr_h qui contiennet respectivenemt :
# pyr_ex_h : - (excédent du nombre d'hommes) 
# pyr_ex_f : excédent du nombre de femmes
# pyr_h : - (minimum du nombre d'homme et de femmes)
# pyr_f : minimum du nombre d'homme et de femmes
#
# Ces 4 tables contiennent toutes trois le même nombre de variables et les mêmes 
# noms de variables (cequi permettra de les empliler) et le même 
# nombre d'observations (car elles proviennent toutes les quatres de la table "pyr"
# sans altération d'observation. 
#
# On commente la constitution d'un de ces 4 data.frame. Ce n'est pas la peine de
# procéder de même pour les 3 autres tant le code est semblalble

# A.2.3.1 - constitution du data.frame "pyr_ex_h"

pyr_ex_h<-pyr[,c("age","exc_h")] 
# on crée un data.frame "pyr_ex_h" qui ne garde du data.frame "pyr" que les 
# variables "age" et "exch" 
colnames(pyr_ex_h)[colnames(pyr_ex_h)=="exc_h"]<-"population" 
# on renomme "exc_h" par "population" - façon un peu désuète de renommer qui 
# permet de rester au niveau du langage de base de R et garder la cohérence du pgm
pyr_ex_h$sexe <- "Excédent d'hommes"
# on crée une variable "sexe" contenant pour toutes les 101 observation, la
# chaîne de caractère "Excédent d'hommes" 

# A.2.3.2 - constitution du data.frame "pyr_ex_f"

pyr_ex_f<-pyr[,c("age","exc_f")]
colnames(pyr_ex_f)[colnames(pyr_ex_f)=="exc_f"]<-"population" 
pyr_ex_f$sexe <- "Excédent de femmes"

# A.2.3.3 - constitution du data.frame "pyr_f"

pyr_f<-pyr[,c("age","min_h_f")]
colnames(pyr_f)[colnames(pyr_f)=="min_h_f"]<-"population" 
pyr_f$sexe<-"Femmes"

# A.2.3.4 - constitution du data.frame "pyr_h"

pyr_h<-pyr_f
pyr_h$population<--pyr_h$population
# on effectue l'instruction -pyr_h$population qui permet d'affecter à la variable 
# "population" du data.frame "pyr_h" l'opposé du minimum entre homme et femme,
# ce qui permet d'obtenir "l'effet" mirroir désiré dans le graphique.

pyr_h$sexe<-"Hommes"

################################################################################
# A.2.4 - Empilement des 4 data.frame : pyr_ex_h, pyr_ex_f, pyr_f, pyr_h dans le 
# data.frame pyramide
# 
# Pas de problème d'empilement car les 4 data.frame ont la même structure.
#
pyramide<-rbind(pyr_ex_h,pyr_h,pyr_f,pyr_ex_f)

################################################################################
# A.2.5 - Contrôles
################################################################################

cat("Nombre de lignes pyr :", nrow(pyr), "\n")
cat("Nombre de lignes pyramide :", nrow(pyramide), "\n")
cat("Nombre de modalités de sexe :", length(unique(pyramide$sexe)), "\n")
cat("Nombre de valeurs manquantes :", sum(is.na(pyramide)), "\n")

# Vérification des effectifs après transformation
stopifnot(
  nrow(pyr) == 101,
  nrow(pyramide) == 404,
  length(unique(pyramide$sexe)) == 4,
  sum(is.na(pyramide)) == 0,
  isTRUE(all.equal(
    sum(abs(pyramide$population)),
    sum(pyr$pop_h) + sum(pyr$pop_f)
  ))
)
################################################################################ 
# Fin - A.2 - mise en forme donnee pour pyramide.R -------------------------
################################################################################ 
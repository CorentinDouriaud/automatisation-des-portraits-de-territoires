
################################################################################
# A.3 - pyramide ggplot.R -------------------------------------------------
################################################################################
#
# On va constituer la pyramide à partir du data.frame "pyr" obtenu dans le script
# "6.1 - mise en forme donnee pour pyramide.R"
# Pour cela, on définit en premier le vecteur couleur et le vecteur légende, puis
# la figure elle-même.
#
################################################################################

#
# SOMMAIRE
#
# A.3.1 vecteur couleurs
# A.3.2 vecteur légendes
# A.3.3 constitution du ggplot
# ggplot agit par ajout successif de couche :
#
# A.3.3.1 : ggplot(
#   pyramide,
#   aes(x = age, y = population, fill = sexe)
#   ) +
# ça ne dessine encore pratiquement rien. Ça dit seulement : Je vais travailler
# avec pyramide, l'âge sera x, la population sera y, et la couleur dépendra de sexe
#
# A.3.3.2 : geom_col(width = 1) qu'est-ce que je dessine. Ici, des barres   
#
# A.3.3.3 : coord_flip()
# les noms scale_x_continuous() et scale_y_continuous() peuvent sembler inversés
# à l'écran. Mais ggplot2 raisonne d'abord sur les axes avant retournement :
# x = age          → scale_x_continuous() → apparaît verticalement
# y = population   → scale_y_continuous() → apparaît horizontalement
#
# A.3.3.4 : scale_fill_manual() 
#           scale_x_continuous()
#           scale_y_continuous()

# voilà comment je veux traduire les données en couleurs et en axes
#
# A.3.3.5 : theme_minimal()
#           theme(...)
# voilà comment je veux présenter visuellement le graphique
#
# A.3.3.6 : labs()
#
################################################################################
# A.3.1 vecteur couleurs

couleurs_pyramide <- c(
  "Hommes" ="#9ED3F0", # bleu clair
  "Excédent d'hommes" = "#003B70", # bleu marine
  "Femmes" = "#D9B77E", # beige plus soutenu
  "Excédent de femmes" = "#8B4513" # marron
)

################################################################################
# A.3.2 vecteur légendes

ordre_legende<- c(
  "Hommes",
  "Excédent d'hommes",
  "Femmes",
  "Excédent de femmes"
)  

################################################################################
# A.3.3 constitution du ggplot pour obtenir la pyramide des âges 
#
# Plusieurs phases à retenir dans la constitution du ggplot :
# 
################################################################################
# A.3.3.1  : instruction ggplot()
#
# dit : Je vais travailler avec pyramide, l'âge sera x, la population sera y, 
# et la couleur dépendra de sexe

graph_pyramide <- ggplot(
  pyramide,
  aes(x = age, y = population, fill = sexe)
) +
  
################################################################################ 
# geom_col() construit les barres à partir des valeurs de population.
# Contrairement à geom_bar(), il utilise directement les valeurs de y.
# width = 1 : les âges étant espacés d'une unité, les barres se touchent.

geom_col(width = 1) +

################################################################################
# coord_flip() inverse visuellement les axes :
# l'âge devient vertical et la population horizontale.
# C'est ce qui donne l'aspect classique d'une pyramide des âges.
# R raisonne AVANT inversion
  
coord_flip() +

################################################################################    
# scale associe manuellement chaque modalité de sexe à une couleur.
################################################################################
scale_fill_manual(
  values = couleurs_pyramide,
  breaks = ordre_legende
) +

# Réglage de l'axe de l'âge.
# Attention : il s'agit encore ici de l'axe x "logique" du graphique,
# même si coord_flip() le fait apparaître verticalement.
  
################################################################################
scale_x_continuous(

# Une graduation principale tous les 5 ans.
# breaks fixe uniquement l'ordre d'affichage des modalités dans la légende.  

breaks = seq(0, 100, by = 5),

# minor_breaks fixe Une graduation secondaire chaque année.

minor_breaks = seq(0, 100, by = 1),

# sec.axis duplique l'axe des âges sur l'autre côté de la pyramide.
sec.axis = dup_axis(name = NULL)
) +
  
################################################################################  
scale_y_continuous(

# Réglage de l'axe de population.
# Après coord_flip(), cet axe apparaît horizontalement.    
# Ancienne possibilité : imposer manuellement des limites symétriques.
# limits = c(-max_axe, max_axe),
    
# Ancienne possibilité : imposer un pas fixe de 500 habitants.
# breaks = seq(-max_axe, max_axe, by = 500),
    
# Choisit automatiquement environ 9 graduations "lisibles".
# Le pas dépend donc automatiquement de l'ordre de grandeur des populations.
breaks = scales::pretty_breaks(n = 9),
  
################################################################################ 
# Fonction appliquée aux valeurs affichées sur l'axe :
# abs(x) supprime le signe négatif utilisé pour placer les hommes à gauche ;
# big.mark = " " ajoute un espace pour les milliers ;
# scientific = FALSE évite l'écriture scientifique.

labels = function(x) {
  format(
    abs(x),
    big.mark = " ",
    scientific = FALSE
  )
}
) +
  
################################################################################   
# Titres des axes et de la légende.
# fill = NULL supprime le titre de la légende associé à la variable sexe.

labs(
  x = "Âge",
  y = "Population",
  fill = NULL
) +
 
################################################################################    
# Thème graphique général.
# theme_minimal() conserve notamment une grille de fond légère.
theme_minimal() +

################################################################################    
# Autres thèmes éventuellement testés :
# theme_classic() +
# theme_bw() +
 
################################################################################  
# Modifications ponctuelles du thème choisi ci-dessus.
theme(
# Place la légende au-dessus du graphique.
legend.position = "top",
    
# Épaisseur des lignes de grille secondaires
# (ici principalement les âges intermédiaires).
panel.grid.minor = element_line(linewidth = 0.2),
    
# Épaisseur des lignes de grille principales.
panel.grid.major = element_line(linewidth = 1)
)
# Répertoire de destination
repertoire_pyramide <- file.path(
  "R","4_sorties_figures", versionSL42_, niveau, territoire_,
  "B-Population", "cartes"
)

dir.create(repertoire_pyramide, recursive = TRUE, showWarnings = FALSE)

fichier_png <- file.path(
  repertoire_pyramide,
  paste0("Pyramide_ages_", territoire_, "_", an, ".png")
)

ggsave(
  filename = fichier_png,
  plot = graph_pyramide,
  width = 10,
  height = 8,
  dpi = 200
)

cat("Graphique enregistré :", normalizePath(fichier_png), "\n")

getwd()
file.exists(fichier_png)
normalizePath(fichier_png, mustWork = FALSE)

################################################################################ 
# Fin : A.3 - pyramide ggplot.R -------------------------------------------------
################################################################################ 


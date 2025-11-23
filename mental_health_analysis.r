# ============================================================================
# ÉTUDE DE LA SANTÉ MENTALE DES ÉTUDIANTS UNIVERSITAIRES
# Auteur: Ines Kraim
# Objectif: Analyser les facteurs de stress, anxiété et dépression chez les étudiants
# ============================================================================

# --- 1. CHARGEMENT DES LIBRAIRIES ---
suppressPackageStartupMessages({
  library(dplyr)
  library(FactoMineR)
  library(factoextra)
  library(corrplot)
  library(RColorBrewer)
  library(readxl)
})

# --- 2. IMPORTATION DES DONNÉES ---
formulaire <- read_excel("C:\\Users\\Pc\\Downloads\\Untitled form (Responses).xlsx")

# Afficher les noms des colonnes pour diagnostic
cat("Noms des colonnes:\n")
print(names(formulaire))
cat("\n")

# Fonction pour trouver une colonne par nom partiel (insensible à la casse)
find_column <- function(data, pattern) {
  cols <- names(data)
  matches <- grep(pattern, cols, ignore.case = TRUE, value = TRUE)
  if (length(matches) > 0) {
    return(matches[1])
  }
  return(NULL)
}

# ============================================================================
# PARTIE 1: STATISTIQUES DESCRIPTIVES
# ============================================================================

# --- 1.1 Répartition par sexe ---
cat("\n=== 1.1 RÉPARTITION PAR SEXE ===\n")
sex <- table(formulaire$Sexe)
proportions <- prop.table(sex) * 100
print(sex)
cat("\nProportions:\n")
print(proportions)
labels_with_percentages <- paste(names(proportions), ": ", 
                                  round(proportions, 1), "%", sep = "")

par(mfrow = c(1, 1))
pie(sex, 
    labels = labels_with_percentages,
    col = c("lightblue", "pink"),
    border = "white",
    main = "Répartition selon le sexe")

# Résultat: Féminin 59%, Masculin 41%

# --- 1.2 Répartition par niveau d'étude ---
cat("\n=== 1.2 RÉPARTITION PAR NIVEAU D'ÉTUDE ===\n")
niveau_col <- find_column(formulaire, "niveau")
if (!is.null(niveau_col)) {
  cat("Colonne trouvée:", niveau_col, "\n")
  education <- table(formulaire[[niveau_col]])
  proportions_education <- prop.table(education) * 100
  print(education)
  cat("\nProportions:\n")
  print(proportions_education)
  labels_education <- paste(names(proportions_education), ": ", 
                            round(proportions_education, 1), "%", sep = "")
  
  par(mfrow = c(1, 1))
  pie(education,
      labels = labels_education,
      col = c("lightblue", "lightgreen", "gray"),
      border = "white",
      main = "Répartition selon le niveau d'étude")
} else {
  cat("Attention: Colonne 'niveau' non trouvée\n")
}

# --- 1.3 Répartition par domaine d'étude ---
cat("\n=== 1.3 RÉPARTITION PAR DOMAINE D'ÉTUDE ===\n")
domaine_col <- find_column(formulaire, "domaine")
if (!is.null(domaine_col) && domaine_col %in% names(formulaire)) {
  cat("Colonne trouvée:", domaine_col, "\n")
  education_counts <- table(formulaire[[domaine_col]])
  if (length(education_counts) > 0) {
    proportions_domaine <- prop.table(education_counts) * 100
    print(education_counts)
    cat("\nProportions:\n")
    print(proportions_domaine)
    labels_domaine <- paste(names(education_counts), ": ", 
                            round(proportions_domaine, 1), "%", sep = "")
    
    n_domaines <- length(education_counts)
    colors <- rainbow(n_domaines)
    
    par(mfrow = c(1, 1))
    barplot(education_counts,
            main = "Répartition selon le domaine d'étude",
            xlab = "Domaine",
            ylab = "Nombre de personnes",
            col = colors,
            border = "white",
            las = 2,
            names.arg = rep("", n_domaines))
    
    legend("topleft",
           legend = labels_domaine,
           fill = colors,
           bty = "n",
           cex = 0.7)
  }
} else {
  cat("Attention: Colonne 'domaine' non trouvée\n")
}

# Résultat: Sciences de l'ingénieur 74.4%, Sciences de la santé 10.3%, etc.


# ============================================================================
# PARTIE 2: ANALYSE EN COMPOSANTES PRINCIPALES (ACP)
# ============================================================================

# --- 2.1 Préparation des données ---
cat("\n=== 2.1 PRÉPARATION DES DONNÉES POUR L'ACP ===\n")
# Extraction des questions (colonnes 5 à 17)
X <- as.matrix(formulaire[, c(5:17)])
cat("Dimensions initiales:", nrow(X), "lignes x", ncol(X), "colonnes\n")

# Conversion des réponses textuelles en valeurs numériques
X[X == "Fortement en désaccord" | X == "Pas du tout stressant"] <- 1
X[X == "En désaccord"] <- 2
X[X == "Neutre"] <- 3
X[X == "En accord" | X == "Modérément stressant" | X == "Légèrement stressant"] <- 4
X[X == "Fortement en accord" | X == "Extrêmement stressant" | X == "Très stressant"] <- 5

# Renommage des colonnes (q1 à q13)
colnames(X) <- paste0("q", 1:ncol(X))

# Conversion numérique et suppression des lignes incomplètes
X <- apply(X, 2, as.numeric)
X <- X[complete.cases(X), , drop = FALSE]
cat("Dimensions après nettoyage:", nrow(X), "lignes x", ncol(X), "colonnes\n")
cat("\nAperçu des données (5 premières lignes):\n")
print(head(X, 5))

# --- 2.2 Vérification de la pertinence de l'ACP ---
cat("\n=== 2.2 MATRICE DE CORRÉLATION ===\n")
# Matrice de corrélation entre les variables
correlation_matrix <- cor(X)
cat("Matrice de corrélation calculée\n")
par(mfrow = c(1, 1))
corrplot(correlation_matrix, 
         method = "color", 
         type = "upper", 
         order = "hclust",
         tl.col = "black")

# --- 2.3 Réalisation de l'ACP ---
cat("\n=== 2.3 RÉALISATION DE L'ACP ===\n")
res.pca <- PCA(X, ncp = 5, graph = FALSE)
cat("ACP réalisée avec succès\n")

# --- 2.4 Choix du nombre d'axes ---
cat("\n=== 2.4 VALEURS PROPRES ET VARIANCE EXPLIQUÉE ===\n")
print(res.pca$eig)

# Graphique d'éboulis
cat("\nGénération du graphique d'éboulis...\n")
par(mfrow = c(1, 1))
print(fviz_eig(res.pca, addlabels = TRUE))

# Interprétation:
# - Critère de Kaiser: retenir les axes avec eigenvalue > 1 → 5 axes
# - Critère de coude: le coude est au 3e axe → 2 ou 3 axes
# - Inertie cumulée 56.87% avec 3 axes
# Décision: On retient 2 à 3 axes pour l'analyse

# --- 2.5 Coordonnées des variables sur les axes ---
cat("\n=== 2.5 COORDONNÉES DES VARIABLES SUR LES AXES ===\n")
print(res.pca$var$coord)

# --- 2.6 Carte des variables ---
cat("\n=== 2.6 CARTE DES VARIABLES ===\n")
par(mfrow = c(1, 1))
print(fviz_pca_var(res.pca, col.var = "cos2") +
  scale_color_gradient2(low = "red", mid = "blue", high = "green", midpoint = 0.6) +
  theme_minimal())

# Interprétation:
# Axe 1 (30.1%): "Bien-être personnel"
#   - Responsabilités familiales, conciliation vie/études, changements de vie,
#     problèmes de santé et de sommeil, événements inattendus
# Axe 2 (15.1%): "Contraintes professionnelles"
#   - Exigences de temps, exigences académiques, avenir professionnel

# --- 2.7 Carte des individus ---
cat("\n=== 2.7 CARTE DES INDIVIDUS ===\n")
par(mfrow = c(1, 1))
print(fviz_pca_ind(res.pca, col.ind = "cos2",
             gradient.cols = c("green", "red", "blue"),
             repel = TRUE))

# Interprétation:
# - Haut-droit: Forte préoccupation pour bien-être personnel
# - Bas-droit: Forte préoccupation pour contraintes professionnelles
# - Bas-gauche: Peu de préoccupations sur les deux axes


# ============================================================================
# PARTIE 3: CLASSIFICATION HIÉRARCHIQUE ET K-MEANS
# ============================================================================

# --- 3.1 Classification hiérarchique ---
cat("\n=== 3.1 CLASSIFICATION HIÉRARCHIQUE ===\n")
if (nrow(X) > 0 && ncol(X) > 0) {
  distance_matrix <- dist(scale(X), method = "euclidean")
  hierarchical_clustering <- hclust(distance_matrix, method = "ward.D2")
  cat("Nombre d'observations:", nrow(X), "\n")
  
  par(mfrow = c(1, 1))
  plot(hierarchical_clustering, hang = -1, cex = 0.6, 
       main = "Dendrogramme de la classification hiérarchique")
} else {
  cat("Attention: Données insuffisantes pour la classification hiérarchique\n")
}

# --- 3.2 Classification hiérarchique avec HCPC ---
cat("\n=== 3.2 CLASSIFICATION HIÉRARCHIQUE SUR COMPOSANTES PRINCIPALES (HCPC) ===\n")
if (nrow(X) > 2) {
  res.HCPC <- HCPC(res.pca, consol = TRUE, graph = FALSE)
  cat("Nombre de clusters:", length(unique(res.HCPC$data.clust$clust)), "\n")
  cat("\nRépartition des individus par cluster:\n")
  print(table(res.HCPC$data.clust$clust))
  
  # Dendrogramme
  par(mfrow = c(1, 1))
  plot(res.HCPC, choice = 'tree', title = 'Arbre hiérarchique')
  
  # Carte factorielle avec clusters
  par(mfrow = c(1, 1))
  plot(res.HCPC, choice = 'map', draw.tree = FALSE, title = 'Carte factorielle')
} else {
  cat("Attention: Données insuffisantes pour HCPC\n")
}

# Interprétation:
# Cluster 1: Scores élevés en bien-être personnel → pressions personnelles
# Cluster 2: Scores faibles sur les deux axes → vie équilibrée
# Cluster 3: Scores élevés en contraintes professionnelles → pressions professionnelles

# --- 3.3 Clustering K-means ---
cat("\n=== 3.3 CLUSTERING K-MEANS ===\n")
if (nrow(X) > 0 && ncol(X) > 0) {
  res.km <- eclust(X, "kmeans", k = 3, nstart = 25, graph = FALSE)
  cat("Nombre de clusters:", length(unique(res.km$cluster)), "\n")
  cat("\nRépartition des individus par cluster:\n")
  print(table(res.km$cluster))
  cat("\nCentres des clusters:\n")
  print(res.km$centers)
  
  # Visualisation
  par(mfrow = c(1, 1))
  print(fviz_cluster(res.km, data = X, 
               geom = "point",
               ellipse.type = "convex",
               ggtheme = theme_minimal()))
} else {
  cat("Attention: Données insuffisantes pour le clustering K-means\n")
}

# Interprétation:
# Cluster 1: Bien-être personnel élevé
# Cluster 2: Contraintes professionnelles élevées
# Cluster 3: Scores faibles sur les deux axes


# ============================================================================
# PARTIE 4: ANALYSE DES CORRESPONDANCES MULTIPLES (ACM)
# ============================================================================

# --- 4.1 Préparation des données ---
cat("\n=== 4.1 PRÉPARATION DES DONNÉES POUR L'ACM ===\n")
# Renommage des colonnes 31-39 en q1-q9 (variables qualitatives)
if (ncol(formulaire) >= 39) {
  names(formulaire)[31:39] <- paste0("q", 1:9)
  cat("Colonnes 31-39 renommées en q1-q9\n")
} else {
  cat("Attention: Le formulaire n'a pas assez de colonnes (a ", ncol(formulaire), ", besoin de 39)\n")
}

# --- 4.2 Réalisation de l'ACM ---
cat("\n=== 4.2 RÉALISATION DE L'ACM ===\n")
if (ncol(formulaire) >= 39) {
  res.mca <- MCA(formulaire[, c(31:39)], graph = FALSE)
  cat("ACM réalisée avec succès\n")
} else {
  cat("ACM non réalisée: colonnes manquantes\n")
  res.mca <- NULL
}

# --- 4.3 Choix du nombre d'axes ---
cat("\n=== 4.3 VALEURS PROPRES ACM ===\n")
if (!is.null(res.mca)) {
  print(res.mca$eig)
  
  # Graphique d'éboulis
  cat("\nGénération du graphique d'éboulis ACM...\n")
  par(mfrow = c(1, 1))
  print(fviz_screeplot(res.mca))
} else {
  cat("ACM non disponible\n")
}

# Interprétation:
# - Critère de moyenne: 1/8 = 0.125 (puisque 8 variables)
# - Axes avec eigenvalue > 0.125 → on retient les 2 premiers axes
# - Ces 2 axes capturent 61.47% de l'inertie totale

# --- 4.4 Carte des catégories ---
cat("\n=== 4.4 CARTE DES CATÉGORIES ===\n")
if (!is.null(res.mca)) {
  par(mfrow = c(1, 1))
  print(fviz_mca_var(res.mca,
               repel = TRUE,
               ggtheme = theme_minimal()))
} else {
  cat("ACM non disponible\n")
}

# Interprétation:
# Axe 1 (41.9%): "Santé sociale"
#   - Les variables "oui" (q1_oui, q8_oui, etc.) vs "non" (q3_non, q6_non, etc.)
# Axe 2 (19.5%): "Relations interpersonnelles"

# --- 4.5 Carte des individus ---
cat("\n=== 4.5 CARTE DES INDIVIDUS ACM ===\n")
if (!is.null(res.mca)) {
  par(mfrow = c(1, 1))
  print(fviz_mca_ind(res.mca,
               select.ind = list(cos2 = 0.1),
               repel = TRUE,
               ggtheme = theme_minimal()))
} else {
  cat("ACM non disponible\n")
}

# Interprétation:
# - Individus en haut: Solitude, exclusion sociale, difficultés relationnelles
# - Individus en bas: Bonnes relations sociales, pas de problèmes émotionnels

# ============================================================================
# CONCLUSION
# ============================================================================
cat("\n\n")
cat("============================================================================\n")
cat("                             CONCLUSION                                     \n")
cat("============================================================================\n")
cat("L'analyse révèle 3 profils d'étudiants:\n")
cat("1. Préoccupés par le bien-être personnel (santé, sommeil, équilibre)\n")
cat("2. Bien équilibrés (peu de préoccupations)\n")
cat("3. Stressés par les contraintes professionnelles (exigences académiques, avenir)\n")
cat("\n")
cat("De plus, les aspects sociaux et relationnels constituent une dimension\n")
cat("importante séparant les étudiants qui se sentent seuls/exclus de ceux\n")
cat("ayant des relations sociales établies.\n")
cat("============================================================================\n")
cat("\nANALYSE TERMINÉE AVEC SUCCÈS!\n")
# ============================================================================
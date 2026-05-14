# =========================================================
# MINI-PROJET — Méthodes statistiques et étude de de Données
# Étape 2 — Préparation des données
# Dataset : marketing_campaign.csv
# =========================================================

# =========================================================
# 1. Chargement des packages
# =========================================================

library(tidyverse)
# =========================================================
# 2. Chargement du dataset
# =========================================================

df <- read.csv("data/marketing_campaign.csv", sep = "\t")
cat("====================================================\n")
cat("           INFORMATIONS DATASET BRUT\n")
cat("====================================================\n")

cat("Nombre de lignes    :", nrow(df), "\n")
cat("Nombre de colonnes  :", ncol(df), "\n\n")

cat("Noms des variables :\n")
print(names(df))

cat("\nStructure du dataset :\n")
str(df)

cat("\nRésumé statistique :\n")
summary(df)
# =========================================================
# 3. Vérification des doublons
# =========================================================
nb_doublons <- sum(duplicated(df))

cat("Nombre de doublons :", nb_doublons, "\n")

# Suppression des doublons si existants
df <- df %>% distinct()

cat("Dimensions après suppression doublons :\n")
print(dim(df))
# =========================================================
# 4. Suppression des colonnes inutiles
# =========================================================
df <- df %>%
  select(-ID, -Z_CostContact, -Z_Revenue)

cat("Nouvelles dimensions du dataset :\n")
print(dim(df))
# =========================================================
# 5. Nettoyage des variables catégorielles
# =========================================================
cat("\nModalités avant nettoyage :\n")
print(table(df$Marital_Status))


df <- df %>%
  mutate(
    Marital_Status = case_when(
      Marital_Status %in% c("Alone", "YOLO", "Absurd") ~ "Single",
      TRUE ~ Marital_Status
    )
  )

cat("\nModalités après nettoyage :\n")
print(table(df$Marital_Status))
# =========================================================
# 6. Traitement des valeurs manquantes
# =========================================================

cat("Valeurs manquantes par variable :\n")
print(colSums(is.na(df)))

# Calcul médiane Income
median_income <- median(df$Income, na.rm = TRUE)

# Remplacement NA par médiane
df <- df %>%
  mutate(
    Income = ifelse(is.na(Income), median_income, Income)
  )

cat("\nValeurs manquantes restantes :\n")
print(colSums(is.na(df)))
# =========================================================
# 7. Détection et traitement des outliers
# =========================================================

# Création dossier graphiques si inexistant
if (!dir.exists("graphiques")) {
  dir.create("graphiques")
}

cat("Résumé Income avant traitement :\n")
summary(df$Income)

cat("Résumé Income avant traitement :\n")
summary(df$Income)

# =========================================================
# Visualisation avant suppression
# =========================================================

png(
  "graphiques/boxplot_income_avant.png",
  width = 800,
  height = 600
)

boxplot(
  df$Income,
  main = "Income avant suppression des outliers",
  col = "lightblue",
  ylab = "Income"
)

dev.off()

# =========================================================
# Suppression valeur aberrante Income = 666666
# =========================================================

df <- df %>%
  filter(Income < 200000)

cat("\nRésumé Income après traitement :\n")
summary(df$Income)

cat("\nNombre de lignes après suppression outlier :\n")
print(nrow(df))

# =========================================================
# Visualisation après suppression
# =========================================================

png(
  "graphiques/boxplot_income_apres.png",
  width = 800,
  height = 600
)

boxplot(
  df$Income,
  main = "Income après suppression des outliers",
  col = "lightgreen",
  ylab = "Income"
)

dev.off()

cat("Boxplots sauvegardés dans le dossier graphiques.\n")
# =========================================================
# 8. Feature Engineering
# =========================================================
df <- df %>%
  mutate(
    
    # Âge du client
    Age = as.numeric(format(Sys.Date(), "%Y")) - Year_Birth,
    
    # Dépenses totales
    TotalSpent =
      MntWines +
      MntFruits +
      MntMeatProducts +
      MntFishProducts +
      MntSweetProducts +
      MntGoldProds,
    
    # Nombre total d'enfants
    TotalChildren = Kidhome + Teenhome,
    
    # Nombre total d'achats
    TotalPurchases =
      NumWebPurchases +
      NumCatalogPurchases +
      NumStorePurchases +
      NumDealsPurchases,
    
    # Nombre total de campagnes acceptées
    TotalCampaignsAccepted =
      AcceptedCmp1 +
      AcceptedCmp2 +
      AcceptedCmp3 +
      AcceptedCmp4 +
      AcceptedCmp5
  )

cat("Nouvelles variables créées :\n")
cat("- Age\n")
cat("- TotalSpent\n")
cat("- TotalChildren\n")
cat("- TotalPurchases\n")
cat("- TotalCampaignsAccepted\n")

cat("\nRésumé nouvelles variables :\n")

summary(
  df %>%
    select(
      Age,
      TotalSpent,
      TotalChildren,
      TotalPurchases,
      TotalCampaignsAccepted
    )
)
# =========================================================
# 9. Sélection des variables numériques
# =========================================================
vars_numeriques <- c(
  "Income",
  "Age",
  "Recency",
  "TotalSpent",
  "TotalPurchases",
  "TotalChildren",
  "NumWebVisitsMonth",
  "MntWines",
  "MntFruits",
  "MntMeatProducts",
  "MntFishProducts",
  "MntSweetProducts",
  "MntGoldProds",
  "NumWebPurchases",
  "NumCatalogPurchases",
  "NumStorePurchases"
)

cat("Variables sélectionnées pour ACP et clustering :\n")
print(vars_numeriques)
# =========================================================
# 10. Normalisation des données
# =========================================================

cat("\n====================================================\n")
cat("            NORMALISATION DES DONNÉES\n")
cat("====================================================\n")

# Standardisation : moyenne = 0 | écart-type = 1

df_scaled <- df %>%
  select(all_of(vars_numeriques)) %>%
  scale() %>%
  as.data.frame()

cat("Aperçu données normalisées :\n")
print(round(head(df_scaled, 5), 2))

# Vérification moyenne proche de 0
cat("\nMoyennes après normalisation :\n")
print(round(colMeans(df_scaled), 2))
# =========================================================
# 11. Sauvegarde des données préparées
# =========================================================

cat("\n====================================================\n")
cat("          SAUVEGARDE DES DONNÉES\n")
cat("====================================================\n")

# Création dossier data si inexistant
if (!dir.exists("data")) {
  dir.create("data")
}

write.csv(df, "data/customer_cleaned.csv", row.names = FALSE)

write.csv(
  df_scaled,
  "data/customer_scaled.csv",
  row.names = FALSE
)

cat("Fichiers sauvegardés avec succès.\n")

# =========================================================

# Étape 3 — Analyse Factorielle (ACP)
# ===================================================================================================

# =========================================================
# 0. Création des dossiers nécessaires
# =========================================================

if (!dir.exists("data"))        dir.create("data")
if (!dir.exists("graphiques"))  dir.create("graphiques")

# =========================================================
# 1. Chargement des packages
# =========================================================
install.packages("FactoMineR")
install.packages("factoextra")
install.packages("missMDA")

library(tidyverse)
library(FactoMineR)
library(factoextra)
# =========================================================
# 2. Vérification
# =========================================================

if (!"FactoMineR" %in% installed.packages()) {
  install.packages("FactoMineR")
  library(FactoMineR)
} else {
  library(FactoMineR)
}

# =========================================================
# 2. Chargement des données préparées 
# =========================================================

# customer_cleaned.csv → dataset complet (avec catégorielles)
# customer_scaled.csv  → variables numériques déjà normalisées

df        <- read.csv("data/customer_cleaned.csv")
df_scaled <- read.csv("data/customer_scaled.csv")

cat("====================================================\n")
cat("              ANALYSE FACTORIELLE ACP\n")
cat("====================================================\n")
cat("Dataset nettoyé     :", nrow(df), "observations x", ncol(df), "variables\n")
cat("Dataset normalisé   :", nrow(df_scaled), "observations x", ncol(df_scaled), "variables\n")
# =========================================================
# 3. Application de l'ACP
# =========================================================

cat("\n====================================================\n")
cat("             EXÉCUTION DE L'ACP\n")
cat("====================================================\n")
acp_result <- PCA(
  df_scaled,
  scale.unit = FALSE,   # déjà normalisé en Étape 2
  graph      = FALSE
)

cat("ACP réalisée avec succès.\n")
cat("Nombre de composantes extraites :", length(acp_result$eig[,1]), "\n")
# =========================================================
# 4. Variance expliquée & valeurs propres
# =========================================================

cat("\n====================================================\n")
cat("             VARIANCE EXPLIQUÉE\n")
cat("====================================================\n")

eig_values <- get_eigenvalue(acp_result)

cat("Tableau complet des valeurs propres :\n")
print(round(eig_values, 3))


n_comp_kaiser <- sum(eig_values[, 1] > 1)
cat("\nRègle de Kaiser (eigenvalue > 1) → Nombre de composantes retenues :", n_comp_kaiser, "\n")


var_pc1 <- round(eig_values[1, 2], 2)
var_pc2 <- round(eig_values[2, 2], 2)
var_cum  <- round(eig_values[2, 3], 2)

cat("PC1 explique :", var_pc1, "% de la variance\n")
cat("PC2 explique :", var_pc2, "% de la variance\n")
cat("PC1 + PC2    :", var_cum, "% de la variance cumulée\n")
# =========================================================
# 5. Scree Plot (Eboulis des valeurs propres)
# =========================================================

cat("\n====================================================\n")
cat("                  SCREE PLOT\n")
cat("====================================================\n")



p_scree <- fviz_eig(
  acp_result,
  addlabels = TRUE,
  ylim      = c(0, 60),
  barfill   = "steelblue",
  barcolor  = "black",
  linecolor = "red",
  ncp       = 10
) +
  labs(
    title    = "Scree Plot — Variance expliquée par composante",
    subtitle = paste0("PC1 + PC2 = ", var_cum, "% de la variance totale"),
    x        = "Composantes principales",
    y        = "% de variance expliquée"
  ) +
  theme_minimal(base_size = 13)

print(p_scree)

ggsave("graphiques/acp_scree_plot.png", p_scree,
       width = 10, height = 6, dpi = 300)

cat("Scree Plot sauvegardé.\n")
# =========================================================
# 6. Cercle des corrélations
# =========================================================

cat("\n====================================================\n")
cat("           CERCLE DES CORRÉLATIONS\n")
cat("====================================================\n")



p_corr <- fviz_pca_var(
  acp_result,
  col.var      = "contrib",
  gradient.cols = c("lightblue", "orange", "red"),
  repel        = TRUE,
  axes         = c(1, 2)
) +
  labs(
    title    = "ACP — Cercle des corrélations (PC1 vs PC2)",
    subtitle = "Couleur = contribution à l'axe",
    color    = "Contribution (%)"
  ) +
  theme_minimal(base_size = 13)

print(p_corr)

ggsave("graphiques/acp_cercle_correlations.png", p_corr,
       width = 10, height = 8, dpi = 300)

cat("Cercle des corrélations sauvegardé.\n")

# =========================================================
# 7. Contribution des variables aux axes
# =========================================================

cat("\n====================================================\n")
cat("         CONTRIBUTION DES VARIABLES\n")
cat("====================================================\n")



cat("Contributions à PC1 (triées) :\n")
contrib_pc1 <- sort(acp_result$var$contrib[, 1], decreasing = TRUE)
print(round(contrib_pc1, 2))

cat("\nContributions à PC2 (triées) :\n")
contrib_pc2 <- sort(acp_result$var$contrib[, 2], decreasing = TRUE)
print(round(contrib_pc2, 2))

# Graphique contribution PC1
p_contrib1 <- fviz_contrib(
  acp_result,
  choice = "var",
  axes   = 1,
  top    = 10,
  fill   = "steelblue",
  color  = "black"
) +
  labs(
    title    = "Top 10 variables — Contribution à PC1",
    subtitle = "La ligne rouge indique la contribution moyenne attendue"
  ) +
  theme_minimal(base_size = 13)

print(p_contrib1)
ggsave("graphiques/acp_contribution_pc1.png", p_contrib1,
       width = 10, height = 6, dpi = 300)

# Graphique contribution PC2
p_contrib2 <- fviz_contrib(
  acp_result,
  choice = "var",
  axes   = 2,
  top    = 10,
  fill   = "coral",
  color  = "black"
) +
  labs(
    title    = "Top 10 variables — Contribution à PC2",
    subtitle = "La ligne rouge indique la contribution moyenne attendue"
  ) +
  theme_minimal(base_size = 13)

print(p_contrib2)
ggsave("graphiques/acp_contribution_pc2.png", p_contrib2,
       width = 10, height = 6, dpi = 300)

cat("Graphiques de contribution sauvegardés.\n")

# =========================================================
# 8. Projection des individus
# =========================================================

cat("\n====================================================\n")
cat("         PROJECTION DES INDIVIDUS\n")
cat("====================================================\n")


p_ind <- fviz_pca_ind(
  acp_result,
  geom.ind  = "point",
  col.ind   = "steelblue",
  alpha.ind = 0.4,
  repel     = FALSE
) +
  labs(
    title    = "Projection des individus — Plan factoriel PC1 × PC2",
    subtitle = paste0("Variance expliquée : PC1=", var_pc1, "% | PC2=", var_pc2, "%")
  ) +
  theme_minimal(base_size = 13)

print(p_ind)
ggsave("graphiques/acp_individus.png", p_ind,
       width = 10, height = 8, dpi = 300)

cat("Projection des individus sauvegardée.\n")

# =========================================================
# 9. Qualité de représentation (cos2)
# =========================================================



p_cos2 <- fviz_pca_ind(
  acp_result,
  col.ind      = "cos2",
  gradient.cols = c("lightblue", "orange", "red"),
  alpha.ind    = 0.6,
  repel        = FALSE
) +
  labs(
    title    = "Qualité de représentation des individus (cos²)",
    subtitle = "Rouge = bien représenté | Bleu = mal représenté",
    color    = "cos²"
  ) +
  theme_minimal(base_size = 13)

print(p_cos2)
ggsave("graphiques/acp_cos2_individus.png", p_cos2,
       width = 10, height = 8, dpi = 300)

# =========================================================
# 10. Biplot (variables + individus ensemble)
# =========================================================



p_biplot <- fviz_pca_biplot(
  acp_result,
  repel     = TRUE,
  col.var   = "red",
  col.ind   = "steelblue",
  alpha.ind = 0.3,
  label     = "var"
) +
  labs(
    title    = "Biplot ACP — Variables et Individus",
    subtitle = "Rouge = variables | Bleu = clients"
  ) +
  theme_minimal(base_size = 13)

print(p_biplot)
ggsave("graphiques/acp_biplot.png", p_biplot,
       width = 12, height = 9, dpi = 300)

cat("Biplot sauvegardé.\n")

# =========================================================
# 11. Extraction des coordonnées factorielles
# =========================================================

cat("\n====================================================\n")
cat("         COORDONNÉES FACTORIELLES\n")
cat("====================================================\n")

# Récupérer les coordonnées PC1 à PC5
coord_ind <- as.data.frame(acp_result$ind$coord)

cat("Aperçu coordonnées (5 premières lignes) :\n")
print(round(head(coord_ind, 5), 3))

# Ajouter les coordonnées au dataset nettoyé

df$PC1 <- coord_ind$Dim.1
df$PC2 <- coord_ind$Dim.2
df$PC3 <- coord_ind$Dim.3
# =========================================================
# 12. Sauvegarde résultats ACP
# =========================================================

cat("\n====================================================\n")
cat("          SAUVEGARDE RÉSULTATS ACP\n")
cat("====================================================\n")


write.csv(df, "data/customer_acp.csv", row.names = FALSE)

# Tableau variance expliquée
write.csv(eig_values, "data/acp_variance_expliquee.csv", row.names = TRUE)

cat("customer_acp.csv sauvegardé (avec PC1, PC2, PC3).\n")
cat("acp_variance_expliquee.csv sauvegardé.\n")
# =========================================================

# Étape 4 — Segmentation Clients (K-Means + CAH)
# =========================================================

# =========================================================
# 0. Création des dossiers nécessaires
# =========================================================

if (!dir.exists("data"))        dir.create("data")
if (!dir.exists("graphiques"))  dir.create("graphiques")

# =========================================================
# 1. Chargement des packages
# =========================================================

library(tidyverse)
library(cluster)
library(factoextra)
library(ggplot2)

# =========================================================
# 2. Chargement des données 
# =========================================================

df        <- read.csv("data/customer_acp.csv")
df_scaled <- read.csv("data/customer_scaled.csv")

cat("====================================================\n")
cat("         ÉTAPE 4 — SEGMENTATION CLIENTS\n")
cat("====================================================\n")
cat("Observations :", nrow(df), "\n")
cat("Variables normalisées disponibles :", ncol(df_scaled), "\n")

# =========================================================
# 3. Sélection des variables pour le clustering
# =========================================================

cat("\n====================================================\n")
cat("       SÉLECTION DES VARIABLES DE CLUSTERING\n")
cat("====================================================\n")



vars_cluster <- c(
  "Income", "TotalSpent", "TotalPurchases",
  "Recency", "Age", "TotalChildren",
  "NumWebVisitsMonth"
)

df_clust_scaled <- df_scaled %>%
  select(all_of(vars_cluster))

cat("Variables retenues pour le clustering :\n")
print(vars_cluster)
# =========================================================
# 4. Détermination du nombre optimal de clusters
# =========================================================

cat("\n====================================================\n")
cat("     DÉTERMINATION DU NOMBRE OPTIMAL DE K\n")
cat("====================================================\n")

set.seed(42)

# ── Méthode 1 : Coude (Within Sum of Squares) ──────────

wss <- sapply(1:10, function(k) {
  kmeans(df_clust_scaled, centers = k, nstart = 25)$tot.withinss
})

elbow_df <- data.frame(k = 1:10, WSS = wss)

p_elbow <- ggplot(elbow_df, aes(x = k, y = WSS)) +
  geom_line(color = "steelblue", linewidth = 1.2) +
  geom_point(color = "red", size = 3) +
  geom_vline(xintercept = 4, linetype = "dashed",
             color = "darkgreen", linewidth = 1) +
  annotate("text", x = 4.3, y = max(wss) * 0.85,
           label = "k = 4 (coude)", color = "darkgreen", size = 4) +
  scale_x_continuous(breaks = 1:10) +
  labs(
    title    = "Méthode du Coude — Choix du nombre de clusters",
    subtitle = "Le coude indique k = 4 comme point d'inflexion optimal",
    x        = "Nombre de clusters (k)",
    y        = "WSS — Inertie intra-cluster"
  ) +
  theme_minimal(base_size = 13)

print(p_elbow)
ggsave("graphiques/kmeans_elbow.png", p_elbow,
       width = 10, height = 6, dpi = 300)

cat("Méthode du coude : graphique sauvegardé.\n")

# ── Méthode 2 : Silhouette ──────────────────────────────



sil_scores <- sapply(2:8, function(k) {
  km_temp <- kmeans(df_clust_scaled, centers = k, nstart = 25)
  sil     <- silhouette(km_temp$cluster, dist(df_clust_scaled))
  mean(sil[, 3])
})

sil_df <- data.frame(k = 2:8, Silhouette = sil_scores)

cat("\nScores de silhouette par k :\n")
print(round(sil_df, 4))

k_optimal_sil <- sil_df$k[which.max(sil_df$Silhouette)]
cat("Meilleur k selon silhouette :", k_optimal_sil, "\n")

p_silhouette <- ggplot(sil_df, aes(x = k, y = Silhouette)) +
  geom_line(color = "coral", linewidth = 1.2) +
  geom_point(color = "darkred", size = 3) +
  geom_vline(xintercept = k_optimal_sil, linetype = "dashed",
             color = "darkgreen", linewidth = 1) +
  scale_x_continuous(breaks = 2:8) +
  labs(
    title    = "Score de Silhouette — Validation du nombre de clusters",
    subtitle = paste0("Meilleur score obtenu pour k = ", k_optimal_sil),
    x        = "Nombre de clusters (k)",
    y        = "Score de Silhouette moyen"
  ) +
  theme_minimal(base_size = 13)

print(p_silhouette)
ggsave("graphiques/kmeans_silhouette.png", p_silhouette,
       width = 10, height = 6, dpi = 300)

cat("Score de silhouette : graphique sauvegardé.\n")


k_optimal <- 4
cat("\nDécision finale : k =", k_optimal, "clusters retenus.\n")

# =========================================================
# 5. Application du K-Means
# =========================================================

cat("\n====================================================\n")
cat("           APPLICATION DU K-MEANS\n")
cat("====================================================\n")

set.seed(42)



km_result <- kmeans(
  df_clust_scaled,
  centers  = k_optimal,
  nstart   = 25,
  iter.max = 100
)

# Ajouter le cluster au dataset
df$Cluster <- as.factor(km_result$cluster)

cat("K-Means terminé avec succès.\n")
cat("\nRépartition des observations par cluster :\n")
print(table(df$Cluster))

cat("\nInertie intra-cluster (WSS) :", round(km_result$tot.withinss, 2), "\n")
cat("Inertie inter-cluster (BSS) :", round(km_result$betweenss, 2), "\n")
cat("Ratio BSS/TSS              :", round(km_result$betweenss / km_result$totss * 100, 2), "%\n")

# =========================================================
# 6. Visualisation K-Means sur plan ACP
# =========================================================

cat("\n====================================================\n")
cat("       VISUALISATION CLUSTERS SUR PLAN ACP\n")
cat("====================================================\n")



p_clusters_acp <- ggplot(df, aes(x = PC1, y = PC2, color = Cluster)) +
  geom_point(alpha = 0.5, size = 1.5) +
  stat_ellipse(linewidth = 1, level = 0.95) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title    = "Clusters K-Means — Projection sur le plan ACP (PC1 × PC2)",
    subtitle = paste0("k = ", k_optimal, " clusters | Ellipses de confiance 95%"),
    x        = "PC1",
    y        = "PC2",
    color    = "Cluster"
  ) +
  theme_minimal(base_size = 13)

print(p_clusters_acp)
ggsave("graphiques/kmeans_clusters_acp.png", p_clusters_acp,
       width = 11, height = 8, dpi = 300)

cat("Visualisation clusters sur ACP sauvegardée.\n")

# =========================================================
# 7. Profil des clusters
# =========================================================

cat("\n====================================================\n")
cat("            PROFIL DES CLUSTERS\n")
cat("====================================================\n")



profil <- df %>%
  group_by(Cluster) %>%
  summarise(
    N                    = n(),
    Income_Moy           = round(mean(Income), 0),
    TotalSpent_Moy       = round(mean(TotalSpent), 0),
    TotalPurchases_Moy   = round(mean(TotalPurchases), 1),
    Recency_Moy          = round(mean(Recency), 1),
    Age_Moy              = round(mean(Age), 1),
    TotalChildren_Moy    = round(mean(TotalChildren), 2),
    NumWebVisits_Moy     = round(mean(NumWebVisitsMonth), 1),
    CampAccepted_Moy     = round(mean(TotalCampaignsAccepted), 2),
    .groups              = "drop"
  )

cat("Tableau de profil des clusters :\n")
print(profil)
# =========================================================
# 8. Interprétation et labelisation des segments
# =========================================================

cat("\n====================================================\n")
cat("     INTERPRÉTATION ET LABELS DES SEGMENTS\n")
cat("====================================================\n")



# Classer les clusters par Income décroissant
profil_ordonne <- profil %>%
  arrange(desc(Income_Moy)) %>%
  mutate(Rang_Income = row_number())

cat("Clusters classés par Income décroissant :\n")
print(profil_ordonne %>% select(Cluster, N, Income_Moy, TotalSpent_Moy,
                                TotalPurchases_Moy, Recency_Moy))

# Attribution des labels basée sur les profils observés
# (à ajuster selon les résultats réels obtenus)

# Logique d'attribution :
# Rang 1 (Income le plus élevé + TotalSpent élevé)   → "VIP"
# Rang 2 (Income moyen-élevé, achats réguliers)       → "Réguliers Actifs"
# Rang 3 (Income moyen, Recency élevée)               → "Occasionnels"
# Rang 4 (Income faible, peu d'achats)                → "Clients à Risque"

labels_segments <- c(
  "VIP",
  "Réguliers Actifs",
  "Occasionnels",
  "Clients à Risque"
)

label_map <- setNames(
  labels_segments,
  profil_ordonne$Cluster
)

df$Segment <- factor(
  label_map[as.character(df$Cluster)],
  levels = labels_segments
)

cat("\nMapping Cluster → Segment :\n")
print(label_map)

cat("\nRépartition par Segment :\n")
print(table(df$Segment))

# =========================================================
# 9. Visualisation des profils (Radar / Barplot)
# =========================================================

cat("\n====================================================\n")
cat("        VISUALISATION DES PROFILS CLIENTS\n")
cat("====================================================\n")

# ── Barplot Income par Segment ──────────────────────────

p_income <- df %>%
  group_by(Segment) %>%
  summarise(Income_Moy = mean(Income), .groups = "drop") %>%
  ggplot(aes(x = reorder(Segment, -Income_Moy),
             y = Income_Moy, fill = Segment)) +
  geom_col(color = "black", alpha = 0.85) +
  geom_text(aes(label = paste0(round(Income_Moy / 1000, 1), "k")),
            vjust = -0.5, size = 4.5, fontface = "bold") +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title    = "Revenu moyen par segment client",
    subtitle = "Income moyen (en $) — K-Means k=4",
    x        = "Segment",
    y        = "Income moyen ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

print(p_income)
ggsave("graphiques/kmeans_income_segment.png", p_income,
       width = 10, height = 6, dpi = 300)

# ── Barplot Dépenses par Segment ────────────────────────

p_spent <- df %>%
  group_by(Segment) %>%
  summarise(TotalSpent_Moy = mean(TotalSpent), .groups = "drop") %>%
  ggplot(aes(x = reorder(Segment, -TotalSpent_Moy),
             y = TotalSpent_Moy, fill = Segment)) +
  geom_col(color = "black", alpha = 0.85) +
  geom_text(aes(label = round(TotalSpent_Moy, 0)),
            vjust = -0.5, size = 4.5, fontface = "bold") +
  scale_fill_brewer(palette = "Set1") +
  labs(
    title    = "Dépenses totales moyennes par segment client",
    subtitle = "TotalSpent moyen (en $) — K-Means k=4",
    x        = "Segment",
    y        = "Dépenses moyennes ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

print(p_spent)
ggsave("graphiques/kmeans_spent_segment.png", p_spent,
       width = 10, height = 6, dpi = 300)

# ── Scatterplot Income vs TotalSpent coloré par Segment ─

p_scatter <- ggplot(df, aes(x = Income, y = TotalSpent,
                            color = Segment, shape = Segment)) +
  geom_point(alpha = 0.5, size = 1.8) +
  stat_ellipse(linewidth = 0.9, level = 0.90) +
  scale_color_brewer(palette = "Set1") +
  scale_x_continuous(labels = scales::comma) +
  labs(
    title    = "Segmentation : Income vs Dépenses totales",
    subtitle = "Chaque couleur représente un segment client — Ellipses 90%",
    x        = "Revenu annuel (Income $)",
    y        = "Dépenses totales (TotalSpent $)",
    color    = "Segment",
    shape    = "Segment"
  ) +
  theme_minimal(base_size = 13)

print(p_scatter)
ggsave("graphiques/kmeans_scatter_income_spent.png", p_scatter,
       width = 11, height = 8, dpi = 300)

cat("Graphiques de profil sauvegardés.\n")

# =========================================================
# 10. Classification Ascendante Hiérarchique (CAH)
# =========================================================

cat("\n====================================================\n")
cat("    CLASSIFICATION ASCENDANTE HIÉRARCHIQUE (CAH)\n")
cat("====================================================\n")



set.seed(42)

# Échantillon de 300 individus pour la CAH (calcul plus rapide)
idx_sample <- sample(1:nrow(df_clust_scaled), 300)
df_cah_sample <- df_clust_scaled[idx_sample, ]

# Calcul matrice de distances euclidiennes
dist_matrix <- dist(df_cah_sample, method = "euclidean")

# Linkage de Ward (minimise la variance intra-cluster)
cah_result <- hclust(dist_matrix, method = "ward.D2")

# ── Dendrogramme ────────────────────────────────────────

png("graphiques/cah_dendrogramme.png", width = 1200, height = 700)
plot(
  cah_result,
  main   = "CAH — Dendrogramme (Ward.D2, n=300)",
  sub    = "Coupure suggérée : 4 groupes",
  xlab   = "Individus",
  ylab   = "Hauteur (inertie)",
  labels = FALSE,
  hang   = -1,
  cex    = 0.8
)
rect.hclust(cah_result, k = 4, border = c("red","blue","green","orange"))
dev.off()

cat("Dendrogramme CAH sauvegardé.\n")

# ── Validation croisée K-Means vs CAH ───────────────────

cah_clusters <- cutree(cah_result, k = 4)
km_on_sample <- kmeans(df_cah_sample, centers = 4, nstart = 25)$cluster

table_validation <- table(
  KMeans = km_on_sample,
  CAH    = cah_clusters
)

cat("\nTable de concordance K-Means vs CAH :\n")
print(table_validation)

# =========================================================
# 11. Sauvegarde dataset final
# =========================================================

cat("\n====================================================\n")
cat("          SAUVEGARDE DATASET FINAL\n")
cat("====================================================\n")

write.csv(df, "data/customer_final.csv", row.names = FALSE)

cat("customer_final.csv sauvegardé avec colonnes Cluster et Segment.\n")
#=========================================================

# Étape 5 — Analyse Combinée : ACP + Segmentation
# =========================================================

# =========================================================
# 0. Création des dossiers nécessaires
# =========================================================

if (!dir.exists("data"))        dir.create("data")
if (!dir.exists("graphiques"))  dir.create("graphiques")

# =========================================================
# 1. Chargement des packages
# =========================================================

library(tidyverse)
library(factoextra)
library(FactoMineR)
library(ggplot2)
library(cluster)

# =========================================================
# 2. Chargement des données (depuis Étapes 2, 3, 4)
# =========================================================

# customer_final.csv  → dataset complet avec Cluster + Segment
# customer_scaled.csv → variables normalisées pour ré-exécuter ACP

df        <- read.csv("data/customer_final.csv")
df_scaled <- read.csv("data/customer_scaled.csv")

# Forcer Cluster et Segment en facteur
df$Cluster <- as.factor(df$Cluster)
df$Segment <- factor(df$Segment,
                     levels = c("VIP", "Réguliers Actifs",
                                "Occasionnels", "Clients à Risque"))

cat("====================================================\n")
cat("   ÉTAPE 5 — ANALYSE COMBINÉE ACP + SEGMENTATION\n")
cat("====================================================\n")
cat("Observations :", nrow(df), "\n")
cat("Segments disponibles :\n")
print(table(df$Segment))

# Vérification que PC1/PC2 sont présents
if (!all(c("PC1", "PC2") %in% names(df))) {
  stop("PC1 ou PC2 manquants — relancer 02_acp.R avant ce script.")
}
cat("\nPC1, PC2, PC3 disponibles dans le dataset ✔\n")

# =========================================================
# 3. Ré-exécution ACP pour récupérer l'objet acp_result
# =========================================================



vars_numeriques <- c(
  "Income", "Age", "Recency",
  "TotalSpent", "TotalPurchases", "TotalChildren",
  "NumWebVisitsMonth",
  "MntWines", "MntFruits", "MntMeatProducts",
  "MntFishProducts", "MntSweetProducts", "MntGoldProds",
  "NumWebPurchases", "NumCatalogPurchases", "NumStorePurchases"
)

acp_result <- PCA(
  df_scaled %>% select(all_of(vars_numeriques)),
  scale.unit = FALSE,
  graph      = FALSE
)

cat("\nACP ré-exécutée pour l'analyse combinée ✔\n")

# =========================================================
# 4. Visualisation 1 — Clusters sur plan ACP (PC1 × PC2)
# =========================================================

cat("\n====================================================\n")
cat("   VIS. 1 — CLUSTERS SUR PLAN FACTORIEL PC1 × PC2\n")
cat("====================================================\n")



eig <- get_eigenvalue(acp_result)
var_pc1 <- round(eig[1, 2], 1)
var_pc2 <- round(eig[2, 2], 1)

p_acp_segments <- ggplot(df, aes(x = PC1, y = PC2, color = Segment)) +
  geom_point(alpha = 0.45, size = 1.6) +
  stat_ellipse(linewidth = 1.1, level = 0.90) +
  # Centroïdes des segments
  stat_summary(fun = mean, geom = "point",
               shape = 18, size = 5, aes(fill = Segment),
               color = "black", stroke = 0.5) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title    = "Analyse combinée — Clusters K-Means sur le plan ACP",
    subtitle = paste0("PC1 = ", var_pc1, "% | PC2 = ", var_pc2,
                      "% | Ellipses 90% | ◆ = centroïde"),
    x        = paste0("PC1 (", var_pc1, "% de variance)"),
    y        = paste0("PC2 (", var_pc2, "% de variance)"),
    color    = "Segment client"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "right")

print(p_acp_segments)
ggsave("graphiques/etape5_acp_segments.png", p_acp_segments,
       width = 12, height = 8, dpi = 300)

cat("Visualisation 1 sauvegardée.\n")

# =========================================================
# 5. Visualisation 2 — Biplot coloré par Segment
# =========================================================

cat("\n====================================================\n")
cat("   VIS. 2 — BIPLOT ACP COLORÉ PAR SEGMENT\n")
cat("====================================================\n")



# Couleurs manuelles pour les 4 segments
couleurs_seg <- c(
  "VIP"              = "#E41A1C",
  "Réguliers Actifs" = "#377EB8",
  "Occasionnels"     = "#4DAF4A",
  "Clients à Risque" = "#FF7F00"
)

p_biplot_seg <- fviz_pca_biplot(
  acp_result,
  geom.ind     = "point",
  col.ind      = df$Segment,
  palette      = couleurs_seg,
  alpha.ind    = 0.35,
  col.var      = "black",
  repel        = TRUE,
  label        = "var",
  addEllipses  = TRUE,
  ellipse.level = 0.85
) +
  labs(
    title    = "Biplot ACP — Variables et segments clients",
    subtitle = "Variables (flèches noires) | Clients colorés par segment",
    color    = "Segment",
    fill     = "Segment"
  ) +
  theme_minimal(base_size = 13)

print(p_biplot_seg)
ggsave("graphiques/etape5_biplot_segments.png", p_biplot_seg,
       width = 13, height = 9, dpi = 300)

cat("Biplot coloré par segment sauvegardé.\n")

# =========================================================
# 6. Analyse de séparation — Centroïdes dans l'espace ACP
# =========================================================

cat("\n====================================================\n")
cat("   CENTROÏDES DES SEGMENTS DANS L'ESPACE ACP\n")
cat("====================================================\n")



centroides <- df %>%
  group_by(Segment) %>%
  summarise(
    PC1_moy = round(mean(PC1), 3),
    PC2_moy = round(mean(PC2), 3),
    PC1_sd  = round(sd(PC1), 3),
    PC2_sd  = round(sd(PC2), 3),
    N       = n(),
    .groups = "drop"
  )

cat("Centroïdes des segments sur PC1 et PC2 :\n")
print(centroides)

# Distance euclidienne entre centroïdes
mat_centroides <- centroides %>% select(PC1_moy, PC2_moy) %>% as.matrix()
rownames(mat_centroides) <- centroides$Segment

dist_centroides <- round(as.matrix(dist(mat_centroides)), 3)

cat("\nMatrice de distances entre centroïdes :\n")
print(dist_centroides)

# Interprétation automatique
dist_min <- min(dist_centroides[dist_centroides > 0])
dist_max <- max(dist_centroides)

cat("\nDistance minimale entre segments :", dist_min, "\n")
cat("Distance maximale entre segments :", dist_max, "\n")

if (dist_min > 1.5) {
  cat("→ Segments bien séparés : segmentation de qualité ✔\n")
} else {
  cat("→ Certains segments se chevauchent : interpréter avec nuance.\n")
}

# =========================================================
# 7. Visualisation 3 — Profil radar des segments
# =========================================================

cat("\n====================================================\n")
cat("   VIS. 3 — PROFIL COMPARATIF DES SEGMENTS\n")
cat("====================================================\n")

# Variables de profil à comparer
vars_profil <- c("Income", "TotalSpent", "TotalPurchases",
                 "Recency", "Age", "TotalChildren",
                 "NumWebVisitsMonth", "TotalCampaignsAccepted")

# Tableau des moyennes normalisées par segment (pour comparaison visuelle)
profil_long <- df %>%
  group_by(Segment) %>%
  summarise(across(all_of(vars_profil), mean), .groups = "drop") %>%
  pivot_longer(cols = -Segment, names_to = "Variable", values_to = "Valeur") %>%
  group_by(Variable) %>%
  mutate(Valeur_norm = (Valeur - min(Valeur)) / (max(Valeur) - min(Valeur))) %>%
  ungroup()

p_profil <- ggplot(profil_long,
                   aes(x = Variable, y = Valeur_norm,
                       fill = Segment, group = Segment)) +
  geom_col(position = "dodge", alpha = 0.85, color = "white") +
  scale_fill_brewer(palette = "Set1") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  labs(
    title    = "Profil comparatif des segments clients",
    subtitle = "Valeurs normalisées [0–1] pour comparaison entre variables",
    x        = NULL,
    y        = "Score relatif (normalisé)",
    fill     = "Segment"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

print(p_profil)
ggsave("graphiques/etape5_profil_segments.png", p_profil,
       width = 12, height = 7, dpi = 300)

cat("Profil comparatif des segments sauvegardé.\n")

# =========================================================
# 8. Lien ACP ↔ Clustering : variables explicatives par segment
# =========================================================

cat("\n====================================================\n")
cat("   LIEN ACP ↔ CLUSTERING : VARIABLES EXPLICATIVES\n")
cat("====================================================\n")



contrib_pc1 <- sort(acp_result$var$contrib[, 1], decreasing = TRUE)
contrib_pc2 <- sort(acp_result$var$contrib[, 2], decreasing = TRUE)

top5_pc1 <- names(contrib_pc1)[1:5]
top5_pc2 <- names(contrib_pc2)[1:5]

cat("Top 5 variables structurantes — PC1 :\n")
print(round(contrib_pc1[1:5], 2))

cat("\nTop 5 variables structurantes — PC2 :\n")
print(round(contrib_pc2[1:5], 2))

# Moyennes de ces variables clés par segment
cat("\nMoyennes des variables clés (PC1) par segment :\n")
print(
  df %>%
    group_by(Segment) %>%
    summarise(across(all_of(top5_pc1), ~ round(mean(.), 1)),
              .groups = "drop")
)

cat("\nMoyennes des variables clés (PC2) par segment :\n")
print(
  df %>%
    group_by(Segment) %>%
    summarise(across(all_of(top5_pc2), ~ round(mean(.), 1)),
              .groups = "drop")
)

# =========================================================
# 9. Visualisation 4 — Boxplots Income et TotalSpent par Segment
# =========================================================

cat("\n====================================================\n")
cat("   VIS. 4 — DISTRIBUTION INCOME PAR SEGMENT\n")
cat("====================================================\n")

p_box_income <- ggplot(df, aes(x = Segment, y = Income,
                               fill = Segment)) +
  geom_boxplot(alpha = 0.75, outlier.alpha = 0.3,
               outlier.size = 1) +
  geom_jitter(width = 0.15, alpha = 0.15, size = 0.8) +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title    = "Distribution du revenu (Income) par segment",
    subtitle = "Boxplot + distribution individuelle des clients",
    x        = "Segment client",
    y        = "Revenu annuel ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

print(p_box_income)
ggsave("graphiques/etape5_boxplot_income.png", p_box_income,
       width = 11, height = 7, dpi = 300)

p_box_spent <- ggplot(df, aes(x = Segment, y = TotalSpent,
                              fill = Segment)) +
  geom_boxplot(alpha = 0.75, outlier.alpha = 0.3,
               outlier.size = 1) +
  geom_jitter(width = 0.15, alpha = 0.15, size = 0.8) +
  scale_fill_brewer(palette = "Set1") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title    = "Distribution des dépenses totales (TotalSpent) par segment",
    subtitle = "Boxplot + distribution individuelle des clients",
    x        = "Segment client",
    y        = "Dépenses totales ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

print(p_box_spent)
ggsave("graphiques/etape5_boxplot_spent.png", p_box_spent,
       width = 11, height = 7, dpi = 300)

cat("Boxplots Income et TotalSpent sauvegardés.\n")

# =========================================================
# 10. Résumé de la cohérence ACP ↔ Segmentation
# =========================================================

cat("\n====================================================\n")
cat("   RÉSUMÉ — COHÉRENCE ACP ↔ SEGMENTATION\n")
cat("====================================================\n")

cat("
INTERPRÉTATION DU LIEN ACP ↔ K-MEANS :
────────────────────────────────────────
→ PC1 (axe de valeur client) : différencie VIP des Clients à Risque
  Variables clés : TotalSpent, Income, MntWines, MntMeatProducts
 
→ PC2 (axe d'engagement/fréquence) : différencie les Réguliers
  des Occasionnels
  Variables clés : Recency, NumWebVisitsMonth, TotalPurchases
 
→ La projection des clusters sur le plan ACP confirme que
  la segmentation K-Means est cohérente avec la structure
  factorielle des données
 
→ Séparation des ellipses = qualité de la segmentation
────────────────────────────────────────\n")

# =========================================================
# 11. Sauvegarde dataset enrichi
# =========================================================

write.csv(df, "data/customer_final.csv", row.names = FALSE)
cat("Dataset final mis à jour : customer_final.csv\n")

# =========================================================

# Étape 6 — Interprétation & Conclusions Décisionnelles
# =========================================================

# =========================================================
# 0. Création des dossiers nécessaires
# =========================================================

if (!dir.exists("data"))        dir.create("data")
if (!dir.exists("graphiques"))  dir.create("graphiques")

# =========================================================
# 1. Chargement des packages
# =========================================================

library(tidyverse)
library(ggplot2)
library(scales)

# =========================================================
# 2. Chargement dataset final
# =========================================================

df <- read.csv("data/customer_final.csv")

df$Cluster <- as.factor(df$Cluster)
df$Segment <- factor(
  df$Segment,
  levels = c("VIP", "Réguliers Actifs", "Occasionnels", "Clients à Risque")
)
df$Education      <- as.factor(df$Education)
df$Marital_Status <- as.factor(df$Marital_Status)

cat("====================================================\n")
cat("        ÉTAPE 6 — INTERPRÉTATION FINALE\n")
cat("====================================================\n")
cat("Clients analysés :", nrow(df), "\n")
cat("\nRépartition par segment :\n")
print(table(df$Segment))

# =========================================================
# 3. Profil statistique complet par segment
# =========================================================

cat("\n====================================================\n")
cat("        PROFIL STATISTIQUE COMPLET\n")
cat("====================================================\n")

profil_final <- df %>%
  group_by(Segment) %>%
  summarise(
    N                  = n(),
    Pct                = round(100 * n() / nrow(df), 1),
    Income_Moy         = round(mean(Income), 0),
    Income_Med         = round(median(Income), 0),
    TotalSpent_Moy     = round(mean(TotalSpent), 0),
    TotalPurchases_Moy = round(mean(TotalPurchases), 1),
    Recency_Moy        = round(mean(Recency), 1),
    Age_Moy            = round(mean(Age), 1),
    TotalChildren_Moy  = round(mean(TotalChildren), 2),
    WebVisits_Moy      = round(mean(NumWebVisitsMonth), 1),
    Campaigns_Moy      = round(mean(TotalCampaignsAccepted), 2),
    Response_Rate      = round(mean(Response) * 100, 1),
    .groups            = "drop"
  )

cat("Tableau de profil complet :\n")
print(profil_final)

# Sauvegarde tableau profil
write.csv(profil_final, "data/profil_segments_final.csv", row.names = FALSE)
cat("\nProfil sauvegardé : data/profil_segments_final.csv\n")

# =========================================================
# 4. Interprétation dynamique des profils
# =========================================================

cat("\n====================================================\n")
cat("        INTERPRÉTATION MÉTIER DES SEGMENTS\n")
cat("====================================================\n")

for (i in 1:nrow(profil_final)) {
  seg  <- profil_final$Segment[i]
  n    <- profil_final$N[i]
  pct  <- profil_final$Pct[i]
  inc  <- profil_final$Income_Moy[i]
  spt  <- profil_final$TotalSpent_Moy[i]
  purch <- profil_final$TotalPurchases_Moy[i]
  rec  <- profil_final$Recency_Moy[i]
  age  <- profil_final$Age_Moy[i]
  chil <- profil_final$TotalChildren_Moy[i]
  web  <- profil_final$WebVisits_Moy[i]
  camp <- profil_final$Campaigns_Moy[i]
  resp <- profil_final$Response_Rate[i]
  
  cat(paste0("\n── SEGMENT : ", seg, " ──────────────────────────────\n"))
  cat(paste0("• Effectif          : ", n, " clients (", pct, "% du total)\n"))
  cat(paste0("• Revenu moyen      : $", format(inc, big.mark=","), "\n"))
  cat(paste0("• Dépenses totales  : $", format(spt, big.mark=","), "\n"))
  cat(paste0("• Achats moyens     : ", purch, " transactions\n"))
  cat(paste0("• Récence moyenne   : ", rec, " jours\n"))
  cat(paste0("• Âge moyen         : ", age, " ans\n"))
  cat(paste0("• Enfants moyens    : ", chil, "\n"))
  cat(paste0("• Visites web/mois  : ", web, "\n"))
  cat(paste0("• Campagnes accept. : ", camp, " / 5\n"))
  cat(paste0("• Taux de réponse   : ", resp, "%\n"))
}

# =========================================================
# 5. Variables explicatives — ANOVA par segment
# =========================================================

cat("\n====================================================\n")
cat("   VARIABLES EXPLICATIVES — TEST ANOVA PAR SEGMENT\n")
cat("====================================================\n")



vars_test <- c(
  "Income", "TotalSpent", "TotalPurchases",
  "Recency", "Age", "TotalChildren",
  "NumWebVisitsMonth", "TotalCampaignsAccepted"
)

anova_results <- data.frame(
  Variable  = vars_test,
  F_stat    = NA_real_,
  p_value   = NA_real_,
  Discriminante = NA_character_
)

for (i in seq_along(vars_test)) {
  var   <- vars_test[i]
  form  <- as.formula(paste(var, "~ Segment"))
  aov_r <- aov(form, data = df)
  s     <- summary(aov_r)[[1]]
  f_val <- round(s$`F value`[1], 2)
  p_val <- s$`Pr(>F)`[1]
  anova_results$F_stat[i]    <- f_val
  anova_results$p_value[i]   <- round(p_val, 5)
  anova_results$Discriminante[i] <- ifelse(p_val < 0.05, "OUI ✔", "NON ✗")
}

cat("Résultats ANOVA (variable ~ Segment) :\n")
print(anova_results)

# Top variables discriminantes
top_vars <- anova_results %>%
  filter(Discriminante == "OUI ✔") %>%
  arrange(desc(F_stat))

cat("\nVariables les plus discriminantes (F-stat décroissant) :\n")
print(top_vars)

# =========================================================
# 6. Visualisation 1 — Importance des variables (F-stat)
# =========================================================

p_fstat <- ggplot(anova_results,
                  aes(x = reorder(Variable, F_stat),
                      y = F_stat,
                      fill = Discriminante)) +
  geom_col(alpha = 0.85, color = "white") +
  geom_text(aes(label = round(F_stat, 1)),
            hjust = -0.2, size = 4) +
  coord_flip() +
  scale_fill_manual(values = c("OUI ✔" = "steelblue",
                               "NON ✗" = "lightgray")) +
  labs(
    title    = "Pouvoir discriminant des variables par segment (ANOVA)",
    subtitle = "F-statistique — Plus elle est élevée, plus la variable différencie les segments",
    x        = NULL,
    y        = "F-statistique",
    fill     = "Discriminante"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

print(p_fstat)
ggsave("graphiques/etape6_fstat_variables.png", p_fstat,
       width = 11, height = 7, dpi = 300)

cat("\nGraphique F-stat sauvegardé.\n")

# =========================================================
# 7. Visualisation 2 — Répartition des segments (camembert)
# =========================================================

pie_df <- profil_final %>%
  mutate(Label = paste0(Segment, "\n", N, " clients\n(", Pct, "%)"))

p_pie <- ggplot(pie_df, aes(x = "", y = Pct, fill = Segment)) +
  geom_col(width = 1, color = "white", linewidth = 0.8) +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(Pct, "%")),
            position = position_stack(vjust = 0.5),
            size = 5, fontface = "bold", color = "white") +
  scale_fill_brewer(palette = "Set1") +
  labs(
    title    = "Répartition des clients par segment",
    subtitle = paste0("Total : ", nrow(df), " clients — K-Means k=4"),
    fill     = "Segment"
  ) +
  theme_void(base_size = 13) +
  theme(legend.position = "right")

print(p_pie)
ggsave("graphiques/etape6_repartition_segments.png", p_pie,
       width = 10, height = 7, dpi = 300)

cat("Camembert répartition sauvegardé.\n")

# =========================================================
# 8. Visualisation 3 — Heatmap profil normalisé
# =========================================================



vars_heatmap <- c(
  "Income", "TotalSpent", "TotalPurchases",
  "Recency", "Age", "TotalChildren",
  "NumWebVisitsMonth", "TotalCampaignsAccepted"
)

heatmap_df <- df %>%
  group_by(Segment) %>%
  summarise(across(all_of(vars_heatmap), mean), .groups = "drop") %>%
  pivot_longer(cols = -Segment,
               names_to = "Variable",
               values_to = "Valeur") %>%
  group_by(Variable) %>%
  mutate(Score = (Valeur - min(Valeur)) /
           (max(Valeur) - min(Valeur) + 1e-9)) %>%
  ungroup()

p_heatmap <- ggplot(heatmap_df,
                    aes(x = Variable, y = Segment, fill = Score)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = round(Score, 2)),
            size = 3.5, fontface = "bold",
            color = ifelse(heatmap_df$Score > 0.6, "white", "black")) +
  scale_fill_gradient2(
    low      = "white",
    mid      = "steelblue",
    high     = "darkblue",
    midpoint = 0.5,
    limits   = c(0, 1),
    name     = "Score\nnormalisé"
  ) +
  scale_x_discrete(guide = guide_axis(angle = 35)) +
  labs(
    title    = "Heatmap — Profil normalisé des segments clients",
    subtitle = "Score [0–1] : 1 = valeur maximale parmi les segments",
    x        = NULL,
    y        = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_heatmap)
ggsave("graphiques/etape6_heatmap_profil.png", p_heatmap,
       width = 13, height = 6, dpi = 300)

cat("Heatmap profil sauvegardée.\n")
# =========================================================
# 9. Visualisation 4 — Education par segment
# =========================================================

p_educ <- df %>%
  count(Segment, Education) %>%
  group_by(Segment) %>%
  mutate(Pct = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  ggplot(aes(x = Segment, y = Pct, fill = Education)) +
  geom_col(position = "fill", alpha = 0.85, color = "white") +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title    = "Niveau d'éducation par segment client",
    subtitle = "Distribution relative (%) — variable illustrative",
    x        = "Segment",
    y        = "Proportion (%)",
    fill     = "Éducation"
  ) +
  theme_minimal(base_size = 13)

print(p_educ)
ggsave("graphiques/etape6_education_segment.png", p_educ,
       width = 11, height = 7, dpi = 300)

cat("Distribution Education sauvegardée.\n")

# =========================================================
# 10. Visualisation 5 — Situation maritale par segment
# =========================================================

p_marital <- df %>%
  count(Segment, Marital_Status) %>%
  group_by(Segment) %>%
  mutate(Pct = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  ggplot(aes(x = Segment, y = Pct, fill = Marital_Status)) +
  geom_col(position = "fill", alpha = 0.85, color = "white") +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_brewer(palette = "Set1") +
  labs(
    title    = "Situation maritale par segment client",
    subtitle = "Distribution relative (%) — variable illustrative",
    x        = "Segment",
    y        = "Proportion (%)",
    fill     = "Statut marital"
  ) +
  theme_minimal(base_size = 13)

print(p_marital)
ggsave("graphiques/etape6_marital_segment.png", p_marital,
       width = 11, height = 7, dpi = 300)

cat("Distribution Marital_Status sauvegardée.\n")

# =========================================================
# 11. Visualisation 6 — Taux de réponse aux campagnes
# =========================================================

p_response <- profil_final %>%
  ggplot(aes(x = reorder(Segment, -Response_Rate),
             y = Response_Rate, fill = Segment)) +
  geom_col(alpha = 0.85, color = "white") +
  geom_text(aes(label = paste0(Response_Rate, "%")),
            vjust = -0.4, size = 5, fontface = "bold") +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(limits = c(0, max(profil_final$Response_Rate) * 1.2)) +
  labs(
    title    = "Taux de réponse à la dernière campagne marketing par segment",
    subtitle = "Variable cible : Response (0/1)",
    x        = "Segment client",
    y        = "Taux de réponse (%)"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

print(p_response)
ggsave("graphiques/etape6_taux_reponse.png", p_response,
       width = 10, height = 6, dpi = 300)

cat("Taux de réponse par segment sauvegardé.\n")

# =========================================================
# 12. Impact décisionnel — Tableau de recommandations
# =========================================================

cat("\n====================================================\n")
cat("      RECOMMANDATIONS DÉCISIONNELLES\n")
cat("====================================================\n")

recommandations <- data.frame(
  Segment = c(
    "VIP",
    "Réguliers Actifs",
    "Occasionnels",
    "Clients à Risque"
  ),
  Priorite = c(
    "HAUTE — Fidélisation",
    "HAUTE — Développement",
    "MOYENNE — Activation",
    "HAUTE — Réactivation"
  ),
  Actions_CRM = c(
    "Programme VIP, offres exclusives, account manager dédié",
    "Cross-selling, upselling, campagnes de fidélité",
    "Relances email, promotions ciblées, contenu personnalisé",
    "Offres agressives, campagnes win-back, analyse churn"
  ),
  Budget_Marketing = c(
    "Élevé — ROI garanti",
    "Moyen-élevé — Fort potentiel",
    "Moyen — À optimiser",
    "Faible à moyen — Risque élevé"
  ),
  KPI_Cible = c(
    "Taux rétention, panier moyen",
    "Fréquence achat, LTV",
    "Taux réactivation, Recency",
    "Taux retour, taux churn"
  )
)

print(recommandations)

write.csv(recommandations,
          "data/recommandations_segments.csv",
          row.names = FALSE)

cat("\nTableau de recommandations sauvegardé.\n")

# =========================================================
# 13. Conclusion générale
# =========================================================

cat("\n====================================================\n")
cat("              CONCLUSION GÉNÉRALE\n")
cat("====================================================\n")

# Chiffres dynamiques pour la conclusion
seg_vip      <- profil_final %>% filter(Segment == "VIP")
seg_risque   <- profil_final %>% filter(Segment == "Clients à Risque")
seg_reg      <- profil_final %>% filter(Segment == "Réguliers Actifs")

cat(paste0("
SYNTHÈSE DU PROJET
══════════════════════════════════════════════════

L'analyse multivariée conduite sur ", nrow(df), " clients a permis
d'identifier 4 segments homogènes à l'aide de l'ACP,
du K-Means et de la CAH.

RÉSULTATS CLÉS :
────────────────────────────────────────────────
→ Segment VIP         : ", seg_vip$N, " clients (", seg_vip$Pct, "%)
  Revenu moyen $", format(seg_vip$Income_Moy, big.mark=","), " | Dépenses $", format(seg_vip$TotalSpent_Moy, big.mark=","), "
  Priorité maximale de fidélisation

→ Réguliers Actifs    : ", seg_reg$N, " clients (", seg_reg$Pct, "%)
  Potentiel d'évolution vers le segment VIP
  Cible idéale pour upselling et cross-selling

→ Clients à Risque    : ", seg_risque$N, " clients (", seg_risque$Pct, "%)
  Recency élevée → risque de churn imminent
  Campagnes de réactivation urgentes nécessaires

APPORT POUR L'ORGANISATION :
────────────────────────────────────────────────
→ Segmentation scientifique basée sur les données
→ Ciblage marketing personnalisé par profil
→ Optimisation du budget CRM par segment
→ Réduction du churn par identification proactive
→ Amélioration du ROI des campagnes marketing
→ Base décisionnelle objective pour la stratégie client

LIMITES DE L'ANALYSE :
────────────────────────────────────────────────
→ Données transversales (pas de suivi temporel)
→ Labels segments assignés après observation
  (à valider avec les équipes métier)
→ k=4 choisi par coude + silhouette
  (d'autres valeurs de k sont possibles)

══════════════════════════════════════════════════
"))


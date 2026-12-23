# =============================================================================
# Projet Data Exploration : lycées GT d'Île-de-France
# Résultats au bac, valeur ajoutée et profil social
# Sources : DEPP, IVAL 2025 et IPS 2024-2025
#
# Script commun : une section par partie. Ne modifiez pas la section d'un
# autre membre sans le prévenir. Le chargement des données est fait une seule
# fois ici, en haut du script. Lancer le script depuis la racine du dépôt.
# =============================================================================

# ---- Packages ----
# install.packages(c("readr", "FactoMineR", "factoextra", "ggplot2", "ggrepel", "corrplot", "cluster", "knitr"))
library(readr)
library(FactoMineR)
library(factoextra)
library(ggplot2)
library(ggrepel)
library(corrplot)
library(knitr)

set.seed(123)

# ---- Chargement des données ----
# Code généré par RStudio : Environment > Import Dataset > From Text (readr)
lycees_idf_analyse <- read_delim("datasets/lycees_idf_analyse.csv",
    delim = ";", escape_double = FALSE, trim_ws = TRUE)

# Copie de travail utilisée dans tout le script. as.data.frame() évite les
# soucis de compatibilité des tibbles avec FactoMineR.
lycees <- as.data.frame(lycees_idf_analyse)
lycees$departement <- factor(lycees$departement)
lycees$secteur     <- factor(lycees$secteur)
lycees$type_lycee  <- factor(lycees$type_lycee)

# Groupes de variables, réutilisés dans toutes les parties
qualitatives <- c("departement", "secteur", "type_lycee")
actives      <- c("ips", "ips_ecart_type", "taux_reussite",
                  "taux_mentions", "taux_acces", "effectif_total")
va           <- c("va_reussite", "va_mentions", "va_acces")

source_graph <- "Source : DEPP, IVAL 2025 et IPS 2024-2025"

# ---- Partie 1 : introduction et données ----

# 1.1 Structure du jeu de données
dim(lycees)          # 472 lycées, 14 colonnes
str(lycees)
summary(lycees)

# 1.2 Périmètre : répartition par académie et par département
academie <- ifelse(lycees$departement == "PARIS", "Paris",
            ifelse(lycees$departement %in% c("SEINE-ET-MARNE", "SEINE-SAINT-DENIS",
                                             "VAL-DE-MARNE"), "Créteil", "Versailles"))
table(academie)      # Paris 105, Créteil 170, Versailles 197
table(lycees$departement)
table(lycees$secteur)
table(lycees$type_lycee)

# Lycées exclus lors de la jointure IVAL x IPS (sur l'UAI)
ival_idf_2025 <- read_delim("datasets/ival_idf_2025.csv",
    delim = ";", escape_double = FALSE, trim_ws = TRUE)
ips_idf_2024_2025 <- read_delim("datasets/ips_idf_2024_2025.csv",
    delim = ";", escape_double = FALSE, trim_ws = TRUE)
ival <- as.data.frame(ival_idf_2025)
ips  <- as.data.frame(ips_idf_2024_2025)
c(ival = nrow(ival), ips = nrow(ips), fusion = nrow(lycees))   # 474, 516, 472
ival[!ival$UAI %in% lycees$uai, c("UAI", "Etablissement")]     # 2 lycées sans IPS GT
sum(!ips$UAI %in% ival$UAI)                                    # 44 lycées sans IVAL

# 1.3 Dictionnaire des variables (tableau 1 du rapport)
dico_variables <- data.frame(
  Variable = c("uai", "etablissement", "departement", "secteur", "type_lycee",
               actives, va),
  Type = c("identifiant", "identifiant", rep("qualitative", 3),
           rep("quantitative", 9)),
  Role = c("identifiant", "identifiant", rep("supplémentaire", 3),
           rep("active", 6), rep("supplémentaire", 3)),
  Unite = c("code", "texte", "8 modalités", "2 modalités", "2 modalités",
            "indice (France = 100)", "points d'indice", "%", "%", "%",
            "élèves", "points de %", "points de %", "points de %"),
  Description = c("Code officiel de l'établissement",
                  "Nom du lycée",
                  "Département d'Île-de-France",
                  "Public ou privé sous contrat",
                  "LEGT (général et techno.) ou LPO (polyvalent)",
                  "Indice de position sociale moyen des familles",
                  "Dispersion de l'IPS (mixité sociale interne)",
                  "Part des candidats reçus au bac",
                  "Part des candidats reçus avec mention",
                  "Probabilité d'avoir le bac dans le lycée depuis la seconde",
                  "Nombre d'élèves de la seconde à la terminale",
                  "Écart au taux de réussite attendu",
                  "Écart au taux de mentions attendu",
                  "Écart au taux d'accès attendu")
)
knitr::kable(dico_variables, col.names = c("Variable", "Type", "Rôle", "Unité", "Description"))

# 1.4 Valeurs manquantes
colSums(is.na(lycees))                          # 21, 21, 20 sur les VA, 0 ailleurs
manque_va <- !complete.cases(lycees[, va])
sum(manque_va)                                  # 21 lycées concernés
lycees_sans_va <- lycees[manque_va, c("etablissement", "departement", "secteur",
                                      "effectif_total", va)]
lycees_sans_va
table(lycees_sans_va$secteur)                   # 15 privés, 6 publics
summary(lycees_sans_va$effectif_total)          # très petits lycées (médiane 85 élèves)
# Traitement : aucune suppression ni imputation. Les VA sont supplémentaires
# dans l'ACP ; ailleurs, utiliser na.rm = TRUE ou use = "pairwise.complete.obs".

# ---- Partie 2 : analyse univariée ----

# Les listes actives, va, qualitatives et la légende source_graph sont
# définies en haut du script. On crée juste le dossier des figures.
dir.create("figures", showWarnings = FALSE)

# --- 2.1 Statistiques descriptives des 9 variables quantitatives ---

# Fonction qui calcule les indicateurs d'une variable
# (na.rm = TRUE : on ignore les valeurs manquantes des VA)
stats_une_var <- function(x) {
  c(n          = sum(!is.na(x)),
    NA_        = sum(is.na(x)),
    moyenne    = mean(x, na.rm = TRUE),
    ecart_type = sd(x, na.rm = TRUE),
    min        = min(x, na.rm = TRUE),
    Q1         = unname(quantile(x, 0.25, na.rm = TRUE)),
    mediane    = median(x, na.rm = TRUE),
    Q3         = unname(quantile(x, 0.75, na.rm = TRUE)),
    max        = max(x, na.rm = TRUE),
    etendue    = max(x, na.rm = TRUE) - min(x, na.rm = TRUE),   # max - min
    EIQ        = unname(IQR(x, na.rm = TRUE)))                  # écart interquartile Q3 - Q1
}

# On applique la fonction à chaque variable, puis on transpose (t)
# pour avoir une ligne par variable
tab_stats <- t(sapply(lycees[, c(actives, va)], stats_une_var))
tab_stats <- round(tab_stats, 1)
print(tab_stats)
write.csv2(tab_stats, "figures/p2_tableau_stats.csv")
# Dans le rapport (R Markdown) : knitr::kable(tab_stats)


# --- 2.2 Histogrammes avec densité (6 variables actives) ---

# Nombre de classes donné par la formule du cours : E[1 + 10 x log10(n) / 3]
nb_classes <- floor(1 + 10 * log10(nrow(lycees)) / 3)   # 9 classes pour n = 472

png("figures/p2_histogrammes.png", width = 2400, height = 1500, res = 250)
par(mfrow = c(2, 3), mar = c(4, 4, 3, 1), oma = c(2, 0, 0, 0))
for (v in actives) {
  x <- lycees[[v]]
  classes <- seq(min(x), max(x), length.out = nb_classes + 1)  # 9 classes de même largeur
  d <- density(x)                                              # courbe de densité
  haut <- max(hist(x, breaks = classes, plot = FALSE)$density, d$y)  # pour que tout rentre
  hist(x, freq = FALSE, breaks = classes, col = "lightsteelblue", border = "white",
       ylim = c(0, haut), main = v, xlab = v, ylab = "Densité")
  lines(d, col = "darkblue", lwd = 2)
  abline(v = mean(x), col = "red", lty = 2)       # moyenne
  abline(v = median(x), col = "darkgreen", lty = 3, lwd = 2)  # médiane
}
mtext(paste(source_graph, "| tirets rouges : moyenne, pointillés verts : médiane"),
      side = 1, outer = TRUE, cex = 0.7)
invisible(dev.off())


# --- 2.3 Boxplots (6 variables actives) ---

png("figures/p2_boxplots.png", width = 2400, height = 1500, res = 250)
par(mfrow = c(2, 3), mar = c(3, 4, 3, 1), oma = c(2, 0, 0, 0))
for (v in actives) {
  boxplot(lycees[[v]], main = v, ylab = v, col = "lightsteelblue",
          outcol = "red", pch = 19, cex = 0.6)
}
mtext(source_graph, side = 1, outer = TRUE, cex = 0.7)
invisible(dev.off())


# --- 2.4 Forme des distributions : moyenne / médiane ---

# La moyenne est sensible aux valeurs extrêmes, pas la médiane (cours) :
# moyenne < médiane : quelques valeurs basses tirent la moyenne vers le bas
# moyenne > médiane : quelques valeurs hautes tirent la moyenne vers le haut
forme <- data.frame(moyenne = sapply(lycees[, actives], mean),
                    mediane = sapply(lycees[, actives], median))
forme$ecart <- forme$moyenne - forme$mediane
print(round(forme, 1))

# Part des lycées à 100 % de réussite (effet plafond)
mean(lycees$taux_reussite == 100) * 100

# Classe modale de taux_mentions : on regarde les effectifs par classe
# pour repérer les deux modes (distribution bimodale)
h <- hist(lycees$taux_mentions, plot = FALSE,
          breaks = seq(min(lycees$taux_mentions), max(lycees$taux_mentions),
                       length.out = nb_classes + 1))
data.frame(debut_classe = round(head(h$breaks, -1)), effectif = h$counts)


# --- 2.5 Variables qualitatives : effectifs et fréquences ---

for (v in qualitatives) {
  eff  <- table(lycees[[v]])
  freq <- round(prop.table(eff) * 100, 1)
  cat("\n---", v, "---\n")
  print(cbind(Effectif = eff, `Fréquence (%)` = freq))
}


# --- 2.6 Diagrammes en barres (3 qualitatives) ---

png("figures/p2_barplots.png", width = 2700, height = 1100, res = 250)
layout(matrix(c(1, 2, 3, 3), nrow = 1))   # le département prend 2 cases
par(oma = c(1.5, 0, 0, 0))
# ordre choisi pour que le département (8 barres) soit dans la grande case
for (v in c("secteur", "type_lycee", "departement")) {
  eff <- sort(table(lycees[[v]]), decreasing = TRUE)
  # noms d'axe horizontaux pour secteur et type, verticaux pour les départements
  if (v == "departement") { par(mar = c(9, 4, 3, 1)); orient <- 2 }
  else                    { par(mar = c(4, 4, 3, 1)); orient <- 1 }
  b <- barplot(eff, main = v, ylab = "Nombre de lycées", col = "lightsteelblue",
               las = orient, ylim = c(0, max(eff) * 1.15), cex.names = 0.8)
  text(b, eff, labels = eff, pos = 3, cex = 0.8)   # effectif au-dessus des barres
}
mtext(source_graph, side = 1, outer = TRUE, cex = 0.7)
invisible(dev.off())


# --- 2.7 Lycées atypiques ---

# Valeurs extrêmes au sens du boxplot : au-delà de 1,5 x l'écart
# interquartile (Q3 - Q1) au-dessus de Q3 ou en dessous de Q1
cols <- c("etablissement", "departement", "secteur", "ips", "ips_ecart_type",
          "taux_reussite", "taux_mentions", "taux_acces", "effectif_total")
for (v in actives) {
  ext <- boxplot.stats(lycees[[v]])$out
  cat("\n====", v, ":", length(ext), "valeur(s) extrême(s) ====\n")
  if (length(ext) > 0) print(lycees[lycees[[v]] %in% ext, cols])
}

# Part des lycées très bons / très faibles en mentions
mean(lycees$taux_mentions >= 80) * 100
mean(lycees$taux_mentions <= 40) * 100

# Valeurs ajoutées les plus extrêmes
lycees[which.min(lycees$va_acces),    c("etablissement", "taux_acces", "va_acces")]
lycees[which.max(lycees$va_mentions), c("etablissement", "ips", "taux_mentions", "va_mentions")]
lycees[which.min(lycees$va_mentions), c("etablissement", "ips", "taux_mentions", "va_mentions")]

# ---- Partie 3 : analyse bivariée ----


# ---- 3.1 Matrice de corrélation ----

# Sélection des 9 variables quantitatives
vars_quanti <- c(actives, va)
donnees_quanti <- lycees[, vars_quanti]

# Calcul des corrélations de Pearson
cor_pearson <- cor(
  donnees_quanti,
  method = "pearson",
  use = "pairwise.complete.obs"
)

# Calcul des corrélations de Spearman
cor_spearman <- cor(
  donnees_quanti,
  method = "spearman",
  use = "pairwise.complete.obs"
)

# Affichage des matrices
cat("\nMatrice de Pearson\n")
print(round(cor_pearson, 2))

cat("\nMatrice de Spearman\n")
print(round(cor_spearman, 2))

# Export des matrices
write.csv2(
  round(cor_pearson, 3),
  "figures/p3_correlations_pearson.csv"
)

write.csv2(
  round(cor_spearman, 3),
  "figures/p3_correlations_spearman.csv"
)
# ---- 3.2 Nuages de points ----

# Graphique 1 : IPS et taux de mentions
p1 <- ggplot(lycees, aes(x = ips, y = taux_mentions)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(
    title = "Relation entre l'IPS et le taux de mentions",
    x = "Indice de position sociale (IPS)",
    y = "Taux de mentions (%)",
    caption = source_graph
  ) +
  theme_minimal()

# Graphique 2 : IPS et taux de réussite
p2 <- ggplot(lycees, aes(x = ips, y = taux_reussite)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(
    title = "Relation entre l'IPS et le taux de réussite",
    x = "Indice de position sociale (IPS)",
    y = "Taux de réussite (%)",
    caption = source_graph
  ) +
  theme_minimal()

# Graphique 3 : IPS et valeur ajoutée des mentions
p3 <- ggplot(lycees, aes(x = ips, y = va_mentions)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(
    title = "Relation entre l'IPS et la valeur ajoutée des mentions",
    x = "Indice de position sociale (IPS)",
    y = "Valeur ajoutée des mentions",
    caption = source_graph
  ) +
  theme_minimal()

# Affichage
print(p1)
print(p2)
print(p3)

# Enregistrement
ggsave("figures/p3_ips_mentions.png", p1, width = 8, height = 6)
ggsave("figures/p3_ips_reussite.png", p2, width = 8, height = 6)
ggsave("figures/p3_ips_va_mentions.png", p3, width = 8, height = 6)


# ---- 3.3 Comparaison selon le secteur : test de Wilcoxon ----

# Comparaison du taux de mentions entre public et privé
test_mentions_secteur <- wilcox.test(
  taux_mentions ~ secteur,
  data = lycees,
  exact = FALSE
)

print(test_mentions_secteur)
# Comparaison du taux de réussite
test_reussite_secteur <- wilcox.test(
  taux_reussite ~ secteur,
  data = lycees,
  exact = FALSE
)

print(test_reussite_secteur)

# Comparaison de la valeur ajoutée des mentions
test_va_mentions_secteur <- wilcox.test(
  va_mentions ~ secteur,
  data = lycees,
  exact = FALSE
)

print(test_va_mentions_secteur)
# Médianes par secteur
aggregate(
  cbind(taux_mentions, taux_reussite, va_mentions) ~ secteur,
  data = lycees,
  na.action = na.pass,   # sinon les lycées sans VA sont retirés de tous les calculs
  FUN = median,
  na.rm = TRUE
)
# Écart interquartile par secteur
aggregate(
  cbind(taux_mentions, taux_reussite, va_mentions) ~ secteur,
  data = lycees,
  na.action = na.pass,   # sinon les lycées sans VA sont retirés de tous les calculs
  FUN = function(x) IQR(x, na.rm = TRUE)
)
# ---- 3.4 Comparaison selon le type de lycée ----

# Taux de mentions
wilcox.test(
  taux_mentions ~ type_lycee,
  data = lycees,
  exact = FALSE
)

# Taux de réussite
wilcox.test(
  taux_reussite ~ type_lycee,
  data = lycees,
  exact = FALSE
)

# Valeur ajoutée des mentions
wilcox.test(
  va_mentions ~ type_lycee,
  data = lycees,
  exact = FALSE
)
# Médianes par type de lycée
aggregate(
  cbind(taux_mentions, taux_reussite, va_mentions) ~ type_lycee,
  data = lycees,
  na.action = na.pass,   # sinon les lycées sans VA sont retirés de tous les calculs
  FUN = median,
  na.rm = TRUE
)

# Écarts interquartiles
aggregate(
  cbind(taux_mentions, taux_reussite, va_mentions) ~ type_lycee,
  data = lycees,
  na.action = na.pass,   # sinon les lycées sans VA sont retirés de tous les calculs
  FUN = function(x) IQR(x, na.rm = TRUE)
)

# ---- 3.5 Comparaison selon le département ----

# Taux de mentions
kruskal.test(
  taux_mentions ~ departement,
  data = lycees
)

# Taux de réussite
kruskal.test(
  taux_reussite ~ departement,
  data = lycees
)

# Valeur ajoutée des mentions
kruskal.test(
  va_mentions ~ departement,
  data = lycees
)
# Médianes par département
aggregate(
  cbind(taux_mentions, taux_reussite, va_mentions) ~ departement,
  data = lycees,
  na.action = na.pass,   # sinon les lycées sans VA sont retirés de tous les calculs
  FUN = median,
  na.rm = TRUE
)

# Écarts interquartiles par département
aggregate(
  cbind(taux_mentions, taux_reussite, va_mentions) ~ departement,
  data = lycees,
  na.action = na.pass,   # sinon les lycées sans VA sont retirés de tous les calculs
  FUN = function(x) IQR(x, na.rm = TRUE)
)
# Comparaisons deux à deux : taux de mentions
pairwise.wilcox.test(
  lycees$taux_mentions,
  lycees$departement,
  p.adjust.method = "holm",
  exact = FALSE
)
#taux de réussite
pairwise.wilcox.test(
  lycees$taux_reussite,
  lycees$departement,
  p.adjust.method = "holm",
  exact = FALSE
)
#VA des mentions
pairwise.wilcox.test(
  lycees$va_mentions,
  lycees$departement,
  p.adjust.method = "holm",
  exact = FALSE
)
# ---- 3.6 Relations entre variables qualitatives ----

# Secteur et type de lycée
tab_secteur_type <- table(
  lycees$secteur,
  lycees$type_lycee
)

print(tab_secteur_type)

# Test du Chi-deux
test_chi_type <- chisq.test(tab_secteur_type)

print(test_chi_type)

# Vérification des effectifs théoriques
test_chi_type$expected
# Calcul du V de Cramér
chi <- test_chi_type$statistic
n <- sum(tab_secteur_type)

v_cramer <- sqrt(chi / n)

print(v_cramer)
# Secteur et département
tab_secteur_dept <- table(
  lycees$secteur,
  lycees$departement
)

print(tab_secteur_dept)

# Test du Chi-deux
test_chi_dept <- chisq.test(tab_secteur_dept)

print(test_chi_dept)

# Effectifs théoriques
test_chi_dept$expected
# V de Cramér : secteur et département
chi_dept <- test_chi_dept$statistic

n_dept <- sum(tab_secteur_dept)

v_cramer_dept <- sqrt(
  chi_dept /
    (n_dept * min(nrow(tab_secteur_dept) - 1,
                  ncol(tab_secteur_dept) - 1))
)

print(v_cramer_dept)
# ---- Partie 4 : ACP ----

stopifnot(all(c(actives, va, qualitatives) %in% names(lycees)))

acp_data <- lycees[, c(actives, va, qualitatives)]
rownames(acp_data) <- make.unique(
  paste0(lycees$etablissement, " (", substr(lycees$uai, 1, 3), ")")
)

cat("\nValeurs manquantes dans les variables actives :\n")
print(colSums(is.na(acp_data[, actives])))
cat("\nValeurs manquantes dans les variables supplémentaires :\n")
print(colSums(is.na(acp_data[, c(va, qualitatives)])))
stopifnot(complete.cases(acp_data[, actives]))

res.pca <- PCA(
  acp_data,
  scale.unit = TRUE,
  ncp = 5,
  quanti.sup = 7:9,
  quali.sup = 10:12,
  graph = FALSE
)

# Tableau des valeurs propres 
eig <- as.matrix(get_eigenvalue(res.pca))
print(round(eig, 2))
write.csv2(round(eig, 3), "figures/acp_valeurs_propres.csv")

fig_eboulis <- fviz_eig(
  res.pca,
  addlabels = TRUE,
  ylim = c(0, max(eig[, "variance.percent"]) * 1.15)
) +
  geom_hline(yintercept = 100 / length(actives), linetype = "dashed", color = "red") +  # inertie moyenne : 100/6
  labs(
    title = "Éboulis des valeurs propres",
    x = "Dimensions",
    y = "Pourcentage d'inertie expliquée",
    caption = source_graph
  ) +
  theme_minimal()

print(fig_eboulis)

# Nombre d'axes ayant une valeur propre supérieure à 1 (règle de Kaiser)
print(sum(eig[, "eigenvalue"] > 1))

# Variables actives
var <- get_pca_var(res.pca)
coord_var   <- var$coord
contrib_var <- var$contrib
cos2_var    <- var$cos2

write.csv2(round(coord_var, 3),   "figures/acp_coordonnees_variables.csv")
write.csv2(round(contrib_var, 3), "figures/acp_contributions_variables.csv")
write.csv2(round(cos2_var, 3),    "figures/acp_cos2_variables.csv")

# Cercles des corrélations
fig_cercle12 <- fviz_pca_var(res.pca, axes = c(1, 2), col.var = "cos2", repel = TRUE,
                             gradient.cols = c("grey60", "steelblue", "firebrick")) +
  labs(title = "Cercle des corrélations (axes 1 et 2)", caption = source_graph) + theme_minimal()

fig_cercle13 <- fviz_pca_var(res.pca, axes = c(1, 3), col.var = "cos2", repel = TRUE,
                             gradient.cols = c("grey60", "steelblue", "firebrick")) +
  labs(title = "Cercle des corrélations (axes 1 et 3)", caption = source_graph) + theme_minimal()

# Contributions & cos2
fig_contrib1 <- fviz_contrib(res.pca, choice = "var", axes = 1, top = 6) +
  labs(title = "Contribution des variables à l'axe 1", caption = source_graph)
fig_contrib2 <- fviz_contrib(res.pca, choice = "var", axes = 2, top = 6) +
  labs(title = "Contribution des variables à l'axe 2", caption = source_graph)
fig_contrib3 <- fviz_contrib(res.pca, choice = "var", axes = 3, top = 6) +
  labs(title = "Contribution des variables à l'axe 3", caption = source_graph)
fig_cos2 <- fviz_cos2(res.pca, choice = "var", axes = 1:3, top = 6) +
  labs(title = "Qualité de représentation des variables (cos2)", caption = source_graph)

# Individus
coord_ind <- res.pca$ind$coord

fig_ind_secteur <- fviz_pca_ind(
  res.pca, axes = c(1, 2), geom = "point", habillage = "secteur",
  addEllipses = TRUE, ellipse.type = "confidence", invisible = "quali"
) + labs(title = "Plan des lycées selon le secteur", caption = source_graph) + theme_minimal()

fig_ind_dep <- fviz_pca_ind(
  res.pca, axes = c(1, 2), geom = "point", habillage = "departement",
  invisible = "quali"
) + labs(title = "Plan des lycées selon le département", caption = source_graph) + theme_minimal()

marquants <- unique(unlist(lapply(1:2, function(k) {
  c(names(sort(coord_ind[, k]))[1:3],
    names(sort(coord_ind[, k], decreasing = TRUE))[1:3])
})))

tab_marquants <- data.frame(
  Etablissement = marquants,
  Dim1 = coord_ind[marquants, 1],
  Dim2 = coord_ind[marquants, 2],
  Dim3 = coord_ind[marquants, 3]
)
write.csv2(tab_marquants, "figures/acp_lycees_marquants.csv", row.names = FALSE)

df_marquants <- data.frame(Dim1 = coord_ind[marquants, 1], Dim2 = coord_ind[marquants, 2], nom = marquants)
fig_marquants <- fviz_pca_ind(res.pca, axes = c(1, 2), geom = "point", col.ind = "grey70", invisible = "quali") +
  geom_point(data = df_marquants, aes(x = Dim1, y = Dim2), colour = "firebrick", size = 2) +
  geom_text_repel(data = df_marquants, aes(x = Dim1, y = Dim2, label = nom), size = 3, max.overlaps = Inf) +
  labs(title = "Lycées les plus marquants", caption = source_graph) + theme_minimal()

# Variables supplémentaires
coord_quanti_sup <- res.pca$quanti.sup$coord
coord_quali_sup  <- res.pca$quali.sup$coord
vtest            <- res.pca$quali.sup$v.test

write.csv2(round(coord_quanti_sup, 3), "figures/acp_variables_quanti_sup.csv")
write.csv2(round(coord_quali_sup, 3),  "figures/acp_coordonnees_quali_sup.csv")
write.csv2(round(vtest, 3),            "figures/acp_vtest.csv")

description_axes <- dimdesc(res.pca, axes = 1:3, proba = 0.05)
print(description_axes)

figures_acp <- list(
  eboulis = fig_eboulis,
  cercle_12 = fig_cercle12,
  cercle_13 = fig_cercle13,
  contributions_dim1 = fig_contrib1,
  contributions_dim2 = fig_contrib2,
  contributions_dim3 = fig_contrib3,
  cos2 = fig_cos2,
  individus_secteur = fig_ind_secteur,
  individus_departement = fig_ind_dep,
  individus_marquants = fig_marquants
)

for (nom in names(figures_acp)) {
  ggsave(
    filename = paste0("figures/acp_", nom, ".png"),
    plot = figures_acp[[nom]],
    width = 9, height = 6, dpi = 300, bg = "white"
  )
}

# ---- Partie 5 : clustering ----

dir.create("figures", showWarnings = FALSE)

# --- 5.1 Axes de l'ACP utilisés pour classer ---

# On part de l'ACP de la partie 4 (res.pca). 2 axes ont une valeur propre > 1
# (critère de Kaiser), soit 75,5 % de l'inertie. HCPC() travaille sur tous les
# axes présents dans l'objet : on ne garde donc que les 2 premiers.
nb_axes <- 2
coord <- res.pca$ind$coord[, 1:nb_axes]
acp_clust <- res.pca
acp_clust$ind$coord <- coord


# --- 5.2 CAH de Ward et choix du nombre de classes ---

# nb.clust = 3 : nombre de classes fixé, justifié par les gains d'inertie et la
# silhouette ci-dessous. Le choix automatique (nb.clust = -1) donne 3 ou 4
# classes selon la version de FactoMineR, ce qui rendait le script instable.
# consol = FALSE : CAH pure, pour la comparer ensuite au k-means
res.hcpc <- HCPC(acp_clust, nb.clust = 3, consol = FALSE, graph = FALSE)
classe_cah <- res.hcpc$data.clust$clust
nb_classes_clust <- nlevels(classe_cah)
stopifnot(nb_classes_clust == 3)   # les noms de classes (5.3) supposent 3 classes
nb_classes_clust                 # 3 classes
table(classe_cah)

# Inertie intra perdue quand on passe de k à k - 1 classes
perte_inertie <- res.hcpc$call$t$inert.gain[1:9]
names(perte_inertie) <- 2:10
round(perte_inertie, 3)

# Silhouette moyenne du k-means pour 2 à 8 classes
distances <- dist(coord)
silhouette_moy <- sapply(2:8, function(k) {
  set.seed(123)
  classes <- kmeans(coord, centers = k, nstart = 25)$cluster
  mean(cluster::silhouette(classes, distances)[, "sil_width"])
})
names(silhouette_moy) <- 2:8
round(silhouette_moy, 3)

png("figures/p5_choix_classes.png", width = 2400, height = 1100, res = 250)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1), oma = c(1.5, 0, 0, 0))
barplot(perte_inertie, col = ifelse(names(perte_inertie) == nb_classes_clust,
                                    "darkblue", "lightsteelblue"),
        main = "CAH : gain d'inertie", xlab = "Nombre de classes",
        ylab = "Gain d'inertie inter-classes")
plot(2:8, silhouette_moy, type = "b", pch = 19, col = "darkblue",
     main = "k-means : silhouette moyenne", xlab = "Nombre de classes",
     ylab = "Silhouette moyenne")
abline(v = nb_classes_clust, col = "red", lty = 2)
mtext(paste(source_graph, "| choix retenu : barre foncée et tirets rouges"),
      side = 1, outer = TRUE, cex = 0.7)
invisible(dev.off())

couleurs_classes <- c("#D55E00", "#009E73", "#0072B2")

# fviz_dend() colorie les branches de gauche à droite : on remet les couleurs
# dans cet ordre pour avoir les mêmes que sur la carte des classes
arbre <- res.hcpc$call$t$tree
ordre_branches <- unique(cutree(arbre, k = nb_classes_clust)[arbre$order])
classe_branche <- sapply(ordre_branches, function(b) {
  lycees_b <- names(which(cutree(arbre, k = nb_classes_clust) == b))
  as.integer(classe_cah[match(lycees_b[1], rownames(res.hcpc$data.clust))])
})
classe_branche   # numéro de classe de chaque branche, de gauche à droite

p5_dendro <- fviz_dend(res.hcpc, show_labels = FALSE, rect = TRUE,
                       k_colors = couleurs_classes[classe_branche],
                       rect_border = "grey40", lower_rect = -0.05,
                       main = "Dendrogramme de la CAH (méthode de Ward)",
                       ylab = "Gain d'inertie") +
  labs(caption = source_graph)
ggsave("figures/p5_dendrogramme.png", p5_dendro, width = 7, height = 5, dpi = 300)


# --- 5.3 k-means et comparaison avec la CAH ---

set.seed(123)
km <- kmeans(coord, centers = nb_classes_clust, nstart = 25)

# Les numéros du k-means sont arbitraires : on renumérote par IPS moyen croissant
ordre <- order(tapply(lycees$ips, km$cluster, mean))
noms_classes <- c("1. Modestes, résultats fragiles",
                  "2. Grands lycées, mixité sociale",
                  "3. Favorisés, fortes mentions")
classe <- factor(match(km$cluster, ordre), levels = 1:3, labels = noms_classes)
table(classe)

# Part de l'inertie du plan expliquée par les classes
round(km$betweenss / km$totss * 100, 1)

# Tableau croisé CAH x k-means et part de lycées classés pareil
comparaison <- table(CAH = classe_cah, kmeans = classe)
comparaison
round(sum(diag(comparaison)) / sum(comparaison) * 100, 1)

# On garde le k-means pour la suite : ses classes sont plus compactes que
# celles de la CAH (silhouette moyenne plus élevée)
c(CAH    = mean(cluster::silhouette(as.integer(classe_cah), distances)[, "sil_width"]),
  kmeans = mean(cluster::silhouette(km$cluster, distances)[, "sil_width"]))


# --- 5.4 Carte des classes sur le plan factoriel 1-2 ---

p5_carte <- fviz_pca_ind(acp_clust, axes = c(1, 2), geom = "point",
                         habillage = classe, palette = couleurs_classes,
                         addEllipses = TRUE, ellipse.type = "convex",
                         pointsize = 1.3, invisible = "quali",
                         title = "Classes de lycées sur le plan factoriel 1-2") +
  labs(caption = source_graph) +
  theme(legend.position = "bottom", legend.title = element_blank())
ggsave("figures/p5_carte_classes.png", p5_carte, width = 7, height = 5, dpi = 300)


# --- 5.5 Profil des classes ---

# Moyennes par classe (na.rm = TRUE : valeurs manquantes des VA)
profil <- sapply(lycees[, c(actives, va)],
                 function(x) tapply(x, classe, mean, na.rm = TRUE))
profil <- round(t(rbind(profil, Ensemble = colMeans(lycees[, c(actives, va)],
                                                    na.rm = TRUE))), 1)
profil
write.csv2(profil, "figures/p5_profil_classes.csv")

# Variables les plus caractéristiques (v-test : |v| > 2 = écart significatif)
description <- catdes(data.frame(classe = classe, lycees[, actives]), num.var = 1)
description$quanti

# Les VA diffèrent-elles selon la classe ?
for (v in va) print(kruskal.test(lycees[[v]] ~ classe))


# --- 5.6 Croisement avec les variables qualitatives ---

for (v in qualitatives) {
  croise <- table(lycees[[v]], classe)
  cat("\n---", v, "---\n")
  print(croise)
  print(round(prop.table(croise, 1) * 100, 1))   # % en ligne
  print(chisq.test(croise))
}


# --- 5.7 Lycées représentatifs ---

# Les 3 lycées les plus proches du centre de leur classe
dist_centre <- sqrt(rowSums((coord - km$centers[km$cluster, ])^2))
for (cl in levels(classe)) {
  dans <- which(classe == cl)
  proches <- dans[order(dist_centre[dans])][1:3]
  cat("\n---", cl, "---\n")
  print(lycees[proches, c("etablissement", "departement", "secteur", "ips",
                          "taux_reussite", "taux_mentions", "taux_acces",
                          "effectif_total")])
}


# ---- Synthèse : test des hypothèses de départ ----

# H1. Le taux de réussite brut est fortement lié à l'IPS
cor.test(lycees$ips, lycees$taux_reussite, method = "pearson")
cor.test(lycees$ips, lycees$taux_reussite, method = "spearman", exact = FALSE)

# H2. Le privé a de meilleurs taux bruts, mais l'écart se réduit en valeur ajoutée
# Rapport de corrélation eta2 = variance inter-groupes / variance totale
eta2 <- function(x, groupe) {
  ok <- !is.na(x)
  x <- x[ok]; groupe <- groupe[ok]
  moy_groupe <- ave(x, groupe)
  sum((moy_groupe - mean(x))^2) / sum((x - mean(x))^2)
}
vars_h2 <- c("taux_mentions", "taux_reussite", va)
h2 <- t(sapply(vars_h2, function(v) {
  moy <- tapply(lycees[[v]], lycees$secteur, mean, na.rm = TRUE)
  c(moy, ecart = unname(moy["privé sous contrat"] - moy["public"]),
    eta2 = eta2(lycees[[v]], lycees$secteur))
}))
round(h2, 3)

# H3. La valeur ajoutée est peu liée à l'IPS : angle des VA avec l'axe 1
# et longueur de leur flèche sur le cercle des corrélations (plan 1-2)
coord_va <- res.pca$quanti.sup$coord[, 1:2]
data.frame(angle_axe1 = round(atan2(coord_va[, 2], coord_va[, 1]) * 180 / pi),
           longueur   = round(sqrt(rowSums(coord_va^2)), 2))

# H4. Les classes ne recoupent pas le clivage public / privé
tab_h4 <- table(lycees$secteur, classe)
test_h4 <- chisq.test(tab_h4)
test_h4
sqrt(test_h4$statistic / (sum(tab_h4) * (min(dim(tab_h4)) - 1)))   # V de Cramér
round(prop.table(tab_h4, 2) * 100, 1)                                # % par classe

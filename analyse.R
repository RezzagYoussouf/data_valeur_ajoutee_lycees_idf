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
# install.packages(c("readr", "FactoMineR", "factoextra", "ggplot2", "corrplot", "knitr"))
library(readr)
library(FactoMineR)
library(factoextra)
library(ggplot2)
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
  FUN = median,
  na.rm = TRUE
)
# Écart interquartile par secteur
aggregate(
  cbind(taux_mentions, taux_reussite, va_mentions) ~ secteur,
  data = lycees,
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
  FUN = median,
  na.rm = TRUE
)

# Écarts interquartiles
aggregate(
  cbind(taux_mentions, taux_reussite, va_mentions) ~ type_lycee,
  data = lycees,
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
  FUN = median,
  na.rm = TRUE
)

# Écarts interquartiles par département
aggregate(
  cbind(taux_mentions, taux_reussite, va_mentions) ~ departement,
  data = lycees,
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


# ---- Partie 5 : clustering ----


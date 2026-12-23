# Lycées généraux et technologiques d'Île-de-France : données du projet

Projet de groupe du module Data Exploration : analyse exploratoire sous R (analyses univariées et bivariées, ACP, CAH et k-means) des résultats des lycées GT franciliens, mis en regard de leur profil social.

## Utiliser le projet sous RStudio

1. **Ouvrir le projet** : récupérer le dépôt (*Code > Download ZIP* sur GitHub, ou `git clone`), puis double-cliquer sur `data_valeur_ajoutee_lycees_idf.Rproj`. Le répertoire de travail est alors la racine du dépôt (à vérifier avec `getwd()`).
2. **Installer les packages** (une seule fois) :
   ```r
   install.packages(c("readr", "FactoMineR", "factoextra", "ggplot2", "ggrepel", "corrplot", "cluster", "knitr"))
   ```
3. **Importer les données avec Import Dataset**, comme en TP :
   - onglet *Environment* > *Import Dataset* > *From Text (readr)...* ;
   - *Browse...* et choisir `datasets/lycees_idf_analyse.csv` ;
   - dans *Import Options*, mettre *Delimiter* sur **Semicolon** et laisser le nom `lycees_idf_analyse` ;
   - vérifier dans l'aperçu que `uai` est en *character* (les zéros en tête doivent rester), puis *Import*.

   Le code affiché dans *Code Preview* est déjà recopié en haut de `analyse.R`. Si vous le recopiez vous-même, gardez un **chemin relatif** (`datasets/...`) et non `C:/Users/...`, sinon le script ne marchera pas chez vous.
4. **Lancer le script** : ouvrir `analyse.R` et l'exécuter depuis la première ligne (*Ctrl + Maj + Entrée* pour tout lancer, *Ctrl + Entrée* ligne par ligne). Le script crée `lycees`, la copie de travail utilisée dans toutes les parties, avec `departement`, `secteur` et `type_lycee` en facteurs.

Après un redémarrage de R (*Session > Restart R*), relancez toujours le script depuis le début : les packages et `lycees` n'existent plus.

Le script réécrit les figures et les tableaux du dossier `figures/` à chaque exécution.

## Compiler le rapport

Le rapport final est `rapport/rapport_final.tex`. Il se compile avec pdflatex, en deux passes pour le sommaire et les renvois, depuis `rapport/` ou depuis la racine du dépôt : les images sont lues dans `figures/`. Sur Overleaf, importer le `.tex` avec le dossier `figures/` à côté. Le logo de l'école est attendu dans `figures/logo_cytech.png`. Relancer `analyse.R` avant de compiler pour que les figures soient à jour.

## Sources

Les deux jeux de données viennent de la DEPP (ministère de l'Éducation nationale) :

- **IVAL 2025** : indicateurs de résultat des lycées généraux et technologiques, session 2025 (fichier `fr-en-indicateurs-de-resultat-des-lycees-gt_v2.csv`).
- **IPS 2024-2025** : indices de position sociale des lycées, rentrée 2024-2025 (fichier `fr-en-ips-lycees-ap2023.csv`).

Le périmètre retenu couvre les académies de Paris, Créteil et Versailles. Les données sont gelées depuis le 17/12/2026.

## Fichiers

| Fichier | Contenu |
|---|---|
| `datasets/ival_idf_2025.csv` | Extrait IVAL : 474 lycées, session 2025 |
| `datasets/ips_idf_2024_2025.csv` | Extrait IPS : 516 lycées ayant un IPS voie GT |
| `datasets/lycees_idf_analyse.csv` | Jeu fusionné utilisé pour l'analyse : 472 lycées, 14 colonnes |
| `analyse.R` | Script R commun : toutes les analyses, figures et tableaux |
| `figures/` | Figures (PNG) et tableaux (CSV) produits par `analyse.R` |
| `rapport/rapport_final.tex` | Rapport final (LaTeX, à compiler avec pdflatex) |

Les CSV utilisent `;` comme séparateur et le point comme séparateur décimal, et sont encodés en UTF-8. L'UAI doit être lu en texte pour garder les zéros en tête. Pour le chargement, voir la section « Utiliser le projet sous RStudio » plus haut.

Le jeu fusionné provient d'une jointure sur l'UAI. Deux lycées IVAL qui n'ont pas d'IPS voie GT en sont exclus : le Lycée militaire national (0780015T) et Toulouse Lautrec (0921935D).

## Dictionnaire des variables (`datasets/lycees_idf_analyse.csv`)

Les valeurs entre parenthèses donnent le minimum, la médiane et le maximum observés dans le fichier.

### Identifiants

| Variable | Description |
|---|---|
| `uai` | Code officiel unique de l'établissement |
| `etablissement` | Nom du lycée |

### Variables qualitatives

| Variable | Modalités | Description |
|---|---|---|
| `departement` | 8 départements | Département d'Île-de-France |
| `secteur` | public (310), privé sous contrat (162) | Secteur de l'établissement |
| `type_lycee` | LEGT (301), LPO (171) | LEGT : voies générale et technologique seulement. LPO : lycée polyvalent qui a aussi une voie professionnelle |

### Variables quantitatives actives (ACP)

| Variable | Min / Médiane / Max | Description |
|---|---|---|
| `ips` | 78 / 124 / 162 | Indice de position sociale moyen des familles (référence nationale : 100). Plus la valeur est haute, plus les familles sont favorisées (cadres, enseignants). Plus elle est basse, plus elles sont modestes (ouvriers, sans emploi). La médiane de 124 montre que les lycées GT franciliens sont plutôt favorisés. |
| `ips_ecart_type` | 16 / 32 / 41 | Écart-type de l'IPS, qui mesure la mixité sociale à l'intérieur du lycée. Une valeur haute indique des familles très différentes entre elles, une valeur basse un public homogène. |
| `taux_reussite` | 65 / 96 / 100 % | Part des candidats qui ont obtenu le bac. La plupart des lycées sont proches de 100 %, donc cette variable différencie peu. |
| `taux_mentions` | 11 / 58 / 100 % | Part des candidats reçus avec une mention. C'est la variable de résultats qui varie le plus. |
| `taux_acces` | 49 / 88 / 100 % | Probabilité qu'un élève entré en seconde obtienne son bac dans ce même lycée. Un taux bas signale des redoublements, des départs ou des élèves écartés en cours de route. |
| `effectif_total` | 62 / 678 / 2575 | Nombre d'élèves de la seconde à la terminale (somme des trois effectifs), soit la taille du lycée. |

### Variables quantitatives supplémentaires (valeurs ajoutées)

| Variable | Min / Médiane / Max | Valeurs manquantes |
|---|---|---|
| `va_reussite` | -16 / 0 / +12 | 21 |
| `va_mentions` | -19 / -1 / +25 | 21 |
| `va_acces` | -30 / +2 / +13 | 20 |

Une valeur ajoutée est l'écart, en points, entre le taux réel du lycée et le taux attendu compte tenu du profil de ses élèves. Une valeur positive veut dire que le lycée fait mieux que prévu, une valeur négative qu'il fait moins bien, et 0 qu'il fait ce qui était attendu. C'est l'indicateur de « l'effet lycée ».

Les valeurs ajoutées sont calculées à partir des taux bruts. Elles feraient donc doublon en variables actives, c'est pourquoi elles sont projetées en variables supplémentaires dans l'ACP.

Exemple tiré du fichier : le lycée Maximilien Vox (Paris) a un IPS de 142, un taux de réussite de 94 % et une VA mentions de -10.

## Choix de variables

- La taille est mesurée par l'effectif total plutôt que par le nombre de présents au bac, car il couvre tout le lycée.
- Les effectifs par niveau et les présents sont retirés : ils mesurent tous la taille du lycée.
- L'académie est retirée, car elle fait doublon avec le département. La commune, trop détaillée, n'est pas conservée.

## Idée clé pour l'interprétation

Les taux bruts dépendent surtout du public accueilli (corrélation de 0,85 entre l'IPS et le taux de mentions, et de 0,75 avec le taux de réussite). Les valeurs ajoutées neutralisent cet effet et permettent de repérer les lycées qui font mieux ou moins bien qu'attendu.

# Lot Camelea ARIRI — Description, Valeurs aberrantes, Trois lois et ANOVA à la main

---

## I.1 (Tâche A1) — Statistiques descriptives par groupe

### Objectif
Caractériser la position, la dispersion et la forme des distributions du poids selon le traitement (`PlantGrowth`) et selon le régime alimentaire (`chickwts`).

### Données et méthode
* **Jeux de données :** `PlantGrowth` ($N = 30$, 3 groupes équilibrés de $n = 10$) et `chickwts` ($N = 71$, 6 régimes de $n = 10$ à $14$).
* **Indicateurs calculés (R base via `tapply` et `quantile`) :** effectif ($n$), moyenne, médiane, écart-type ($s$), minimum, quartiles ($Q_1, Q_3$), maximum, écart interquartile ($\text{IQR} = Q_3 - Q_1$), asymétrie ($\gamma_1$) et aplatissement en excès ($\gamma_2$).

### Résultats
#### 1. Jeu de données `PlantGrowth` (poids séché des plantes)

| Groupe | $n$ | Moyenne | Médiane | Écart-type | Min | $Q_1$ | $Q_3$ | Max | IQR | Asymétrie | Aplatissement |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **ctrl** | 10 | 5.032 | 5.155 | 0.583 | 4.17 | 4.550 | 5.293 | 6.11 | 0.743 | 0.231 | -1.117 |
| **trt1** | 10 | 4.661 | 4.550 | 0.794 | 3.59 | 4.207 | 4.870 | 6.03 | 0.662 | 0.474 | -1.105 |
| **trt2** | 10 | 5.526 | 5.435 | 0.443 | 4.92 | 5.268 | 5.735 | 6.31 | 0.467 | 0.485 | -1.160 |

#### 2. Jeu de données `chickwts` (poids des poussins en grammes)

| Régime (`feed`) | $n$ | Moyenne | Médiane | Écart-type | Min | $Q_1$ | $Q_3$ | Max | IQR | Asymétrie | Aplatissement |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **casein** | 12 | 323.583 | 342.0 | 64.434 | 216 | 277.25 | 370.75 | 404 | 93.50 | -0.461 | -1.374 |
| **horsebean** | 10 | 160.200 | 151.5 | 38.626 | 108 | 137.00 | 176.25 | 227 | 39.25 | 0.471 | -1.195 |
| **linseed** | 12 | 218.750 | 221.0 | 52.236 | 141 | 178.00 | 257.75 | 309 | 79.75 | 0.009 | -1.331 |
| **meatmeal** | 11 | 276.909 | 263.0 | 64.901 | 153 | 249.50 | 320.00 | 380 | 70.50 | -0.245 | -0.930 |
| **soybean** | 14 | 246.429 | 248.0 | 54.129 | 158 | 206.75 | 270.00 | 329 | 63.25 | 0.028 | -1.174 |
| **sunflower** | 12 | 328.917 | 328.0 | 48.836 | 226 | 312.75 | 340.25 | 423 | 27.50 | -0.054 | 0.059 |

*Figure associée :* `../figures/A1_boxplots_camelea.png`

### Interprétation
* **Sur `PlantGrowth` :** Le traitement `trt2` produit les poids les plus élevés (moyenne $5.526$, médiane $5.435$) avec la plus faible dispersion ($s = 0.443$, $\text{IQR} = 0.467$). À l'inverse, `trt1` présente la moyenne la plus basse ($4.661$) et la plus forte variabilité ($s = 0.794$). L'aplatissement négatif ($\approx -1.1$) sur les trois groupes traduit des distributions plus aplaties que la loi normale (platykurtiques), cohérent avec de petits effectifs ($n = 10$).
* **Sur `chickwts` :** Les régimes `sunflower` (moyenne $328.9\text{ g}$) et `casein` ($323.6\text{ g}$) assurent la meilleure croissance, tandis que `horsebean` ($160.2\text{ g}$) donne les poids les plus faibles. Le groupe `sunflower` se distingue par un cœur de distribution très concentré ($\text{IQR} = 27.5\text{ g}$) malgré un écart-type global de $48.8\text{ g}$ dû à des valeurs extrêmes.

---

## I.2 (Tâche A2) — Détection et traitement des valeurs aberrantes

### Objectif
Identifier les observations atypiques dans chaque groupe selon la règle des $1.5 \times \text{IQR}$, les comparer à la sortie de `boxplot.stats()`, et discuter de leur conservation.

### Méthode
* **Règle stricte de Tukey :** Un point est aberrant s'il sort de $[Q_1 - 1.5 \times \text{IQR} \,;\, Q_3 + 1.5 \times \text{IQR}]$.
* **Fonction R :** `boxplot.stats(x)$out`, qui s'appuie sur les charnières (*hinges*) plutôt que sur les quartiles interpolés de `quantile()`.

### Résultats

| Jeu de données | Groupe | Bornes strictes $1.5 \times \text{IQR}$ | Hors bornes IQR | Détectés par `boxplot.stats()` |
| :--- | :--- | :---: | :---: | :---: |
| **PlantGrowth** | `ctrl` | $[3.44 \,;\, 6.41]$ | Aucun | Aucun |
| **PlantGrowth** | `trt1` | $[3.21 \,;\, 5.86]$ | **5.87, 6.03** | **6.03** |
| **PlantGrowth** | `trt2` | $[4.57 \,;\, 6.44]$ | Aucun | Aucun |
| **chickwts** | `sunflower` | $[271.50 \,;\, 381.50]$ | **226, 392, 423** | **226, 392, 423** |
| **chickwts** | Autres (5 régimes) | — | Aucun | Aucun |

### Interprétation
* **Différence méthodologique (`trt1`) :** Avec `quantile()` (type 7 par défaut), $Q_3 + 1.5 \times \text{IQR} = 5.864$, ce qui classe `5.87` et `6.03` comme aberrants. `boxplot.stats()` utilise les charnières (*fivenum*), donnant une borne supérieure légèrement plus haute qui ne retient que `6.03`.
* **Effet d'un IQR étroit (`sunflower`) :** Trois poussins (`226`, `392`, `423`) sortent des moustaches car les 50 % centraux de ce groupe sont très resserrés ($\text{IQR} = 27.5$).
* **Décision méthodologique :** On **conserve toutes ces observations** dans la suite de l'étude. Il ne s'agit pas d'erreurs de saisie mais de variabilité biologique naturelle sur de petits échantillons ($n \in [10, 14]$) ; les supprimer biaiserait artificiellement la variance intra-groupe et fausserait les tests d'hypothèses.

---

## I.3 (Tâche A3) — Comparaison des trois lois (Normale, Student, Cauchy) et Loi des Grands Nombres

### Objectif
Comparer le poids des queues de distribution entre les lois $\mathcal{N}(0,1)$, Student $t(\nu)$ ($\nu \in \{1, 3, 10, 30\}$) et $\text{Cauchy}(0,1)$, et illustrer la convergence (ou non) de la moyenne empirique.

### Résultats

| Loi de probabilité | $P(|X| > 3)$ | Espérance $E[X]$ | Variance $\text{Var}(X)$ |
| :--- | :---: | :---: | :---: |
| **Normale $\mathcal{N}(0,1)$** | **0.00270** (0.27 %) | $0$ | $1$ |
| **Student $t(\nu = 30)$** | **0.00539** (0.54 %) | $0$ | $30/28 \approx 1.071$ |
| **Student $t(\nu = 10)$** | **0.01334** (1.33 %) | $0$ | $10/8 = 1.250$ |
| **Student $t(\nu = 3)$** | **0.05767** (5.77 %) | $0$ | $3/1 = 3.000$ |
| **Student $t(\nu = 1)$** | **0.20483** (20.48 %) | Non définie | Non définie |
| **Cauchy$(0,1)$** | **0.20483** (20.48 %) | Non définie | Non définie |

*Figure associée :* `../figures/A3_trois_lois_LGN.png`

### Interprétation
* **Queues lourdes et convergence vers la Normale :** La probabilité d'observer une valeur extrême ($|X| > 3$) est **75 fois plus élevée** sous une loi de Cauchy ($20.48\%$) que sous une loi Normale ($0.27\%$). Lorsque le degré de liberté $\nu$ augmente ($\nu = 1 \to 3 \to 10 \to 30$), la loi de Student se rapproche progressivement de $\mathcal{N}(0,1)$. On remarque que $t(1)$ et $\text{Cauchy}(0,1)$ sont strictement identiques.
* **Existence des moments et Loi des Grands Nombres (LGN) :** Pour une loi $t(\nu)$, le moment d'ordre $k$ n'existe que si $k < \nu$. Ainsi, pour $\nu = 1$ (Cauchy), $E[|X|] = +\infty$ : **l'espérance n'existe pas**. Sur le graphique des moyennes cumulées (`set.seed(2026)`, $n = 1000$), les moyennes de $\mathcal{N}(0,1)$ et $t(3)$ convergent vers $0$ conformément à la LGN, alors que celle de Cauchy subit des sauts brusques incessants et ne converge jamais.

---

## III.3 (Tâche A4) — Recodage de la statistique $F$ de Fisher à la main et comparaison avec `aov()`

### Objectif
Recoder manuellement la décomposition de la variance (ANOVA à un facteur), la statistique $F$ et la $p$-valeur via `pf()`, puis vérifier la concordance exacte avec `aov()`.

### Formules et résultats
On décompose la somme des carrés totale en variance inter-groupes et variance intra-groupes :
$$SC_{\text{inter}} = \sum_{i=1}^{k} n_i (\bar{y}_i - \bar{y})^2, \qquad SC_{\text{intra}} = \sum_{i=1}^{k} \sum_{j=1}^{n_i} (y_{ij} - \bar{y}_i)^2, \qquad F = \frac{SC_{\text{inter}} / (k - 1)}{SC_{\text{intra}} / (N - k)}$$

| Jeu de données | $SC_{\text{inter}}$ (ddl) | $SC_{\text{intra}}$ (ddl) | $CM_{\text{inter}}$ | $CM_{\text{intra}}$ | $F$ (à la main) | $F$ (`aov()`) | $p$-valeur (`pf` & `aov`) |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **PlantGrowth** | 3.7663 (2) | 10.4921 (27) | 1.8832 | 0.3886 | **4.846088** | **4.846088** | **0.015910** ($1.59 \times 10^{-2}$) |
| **chickwts** | 231129.16 (5) | 195556.02 (65) | 46225.83 | 3008.55 | **15.364800** | **15.364800** | **$5.94 \times 10^{-10}$** |

### Interprétation
* **Validation numérique :** Les valeurs de $F$ et les $p$-valeurs calculées manuellement coïncident exactement (jusqu'à la dernière décimale affichée) avec celles de la fonction native `aov()`.
* **Conclusion statistique (au seuil $\alpha = 0.05$) :**
  * Pour `PlantGrowth`, $p = 0.0159 < 0.05$ : on rejette $H_0$, le traitement a un effet statistiquement significatif sur le poids séché des plantes.
  * Pour `chickwts`, $p = 5.94 \times 10^{-10} \ll 0.05$ : l'effet du régime alimentaire sur le poids des poussins est très hautement significatif (plus de 54 % de la variance totale est expliquée par le facteur `feed`, $\eta^2 = 231129 / 426685 \approx 0.542$).

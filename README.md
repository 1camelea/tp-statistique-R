# 📊 TP Statistique sous R — Sujet 5 : Étude des traitements sur la croissance des plantes

**Équipe :** Camelea ARIRI, Ihssane BOUJADI, Maha EL OUADGHIRI, Oumaima EL IDRISSI *(FST Settat — MST MSD & MTE)*

Ce dépôt contient l'ensemble des scripts d'analyse statistique, des visualisations, du rapport d'équipe et de l'application web interactive **R Shiny** réalisés dans le cadre du **TP de Statistique sous R (Sujet 5)** sur les jeux de données `PlantGrowth` et `chickwts`.

## 🌐 Application Web Interactive (Démo en ligne)
* **Lien public :** [[https://shinyapps.io](https://camelea.shinyapps.io/tp-statistique-sujet5/)]([https://shinyapps.io](https://camelea.shinyapps.io/tp-statistique-sujet5/))

## 📁 Structure du dépôt
* `app/app.R` : Application interactive R Shiny
* `R/` : Scripts par lot (`lot_camelea.R`, `lot_ihssane.R`, `lot_maha.R`, `lot_oumaima.R`) et script fusionné (`main.R`)
* `figures/` : Graphiques générés haute résolution
* `rapport/` : Trame d'équipe (`modele_equipe.md`) et sections rédigées (`partie_camelea.md`, etc.)

## 👥 Répartition des tâches de l'équipe

| Membre | Fichier script | Questions |
|---|---|---|
| Camelea ARIRI | `R/lot_camelea.R` | I.1, I.2, I.3, III.3 : descriptif, valeurs aberrantes, lois, F à la main |
| Oumaima EL IDRISSI | `R/lot_X.R` | II.1, II.2, III.1 : EMV, EQM, IC, variance `1/n` vs `1/(n-1)`, Student/Welch |
| Maha EL OUADGHIRI | `R/lot_Y.R` | II.3, II.4, II.5 : noyau, ECDF, bande DKW, quantiles |
| Ihssane BOUJADI | `R/lot_Z.R` | III.2, III.4, III.5 : ANOVA, niveau réel, Kruskal-Wallis |

## 🚀 Exécution en local
```bash
git clone https://github.com
cd tp-statistique-R
Rscript -e 'shiny::runApp("app/app.R", launch.browser=TRUE)'
```

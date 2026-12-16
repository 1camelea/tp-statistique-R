# 📊 TP Statistique sous R — Sujet 5 : Étude des traitements sur la croissance des plantes

[![Application Shiny](https://shields.io)](https://shinyapps.io)
[![Langage R](https://shields.io)](https://r-project.org)

**Équipe :** Camelea ARIRI, Ihssane BOUJADI, Maha EL OUADGHIRI, Oumaima EL IDRISSI *(FST Settat — MST MSD & MTE)*

Ce dépôt contient l'ensemble des scripts d'analyse statistique, des visualisations, du rapport d'équipe et de l'application web interactive **R Shiny** réalisés dans le cadre du **TP de Statistique sous R (Sujet 5)** sur les jeux de données `PlantGrowth` et `chickwts`.

## 🌐 Application Web Interactive (Démo en ligne)
* **Lien public :** [https://shinyapps.io](https://shinyapps.io)

## 📁 Structure du dépôt
* `app/app.R` : Application interactive R Shiny
* `R/` : Scripts par lot (`lot_camelea.R`, `lot_ihssane.R`, `lot_maha.R`, `lot_oumaima.R`) et script fusionné (`main.R`)
* `figures/` : Graphiques générés haute résolution
* `rapport/` : Trame d'équipe (`modele_equipe.md`) et sections rédigées (`partie_camelea.md`, etc.)

## 👥 Répartition des tâches de l'équipe

| Membre | Fichier Script | Fichier Rapport | Périmètre d'analyse |
| :--- | :--- | :--- | :--- |
| **Camelea ARIRI** | `R/lot_camelea.R` | `rapport/partie_camelea.md` | Statistiques descriptives (A1), valeurs aberrantes (A2), lois & LGN, ANOVA à un facteur (A4) |
| **Ihssane BOUJADI** | `R/lot_ihssane.R` | `rapport/partie_ihssane.md` | Modèle normal, variance ($1/n$ vs $1/(n-1)$) et tests Student / Welch |
| **Maha EL OUADGHIRI** | `R/lot_maha.R` | `rapport/partie_maha.md` | Estimation par noyau, fonction de répartition empirique (ECDF) et bande DKW |
| **Oumaima EL IDRISSI** | `R/lot_oumaima.R` | `rapport/partie_oumaima.md` | Analyse des résidus, test non-paramétrique de Kruskal-Wallis et synthèse |

## 🚀 Exécution en local
```bash
git clone https://github.com/1camelea/tp-statistique-R.git
cd tp-statistique-R
Rscript -e 'shiny::runApp("app/app.R", launch.browser=TRUE)'
```

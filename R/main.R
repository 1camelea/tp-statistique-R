
# ==============================================================================
# TP de statistique sous R - Sujet 5 : script principal
# Equipe : Camelea ARIRI, Ihssane BOUJADI, Maha EL OUADGHIRI, Oumaima EL IDRISSI
#
# Ce script execute les quatre lots a la suite.
# A lancer depuis la RACINE du depot (le dossier qui contient R/, figures/, app/) :
#   Rscript R/main.R         ou, dans R :  source("R/main.R")
# ==============================================================================

if (!dir.exists("figures")) dir.create("figures")

lots <- c(
  camelea = "R/lot_camelea.R",   # I.1, I.2, I.3, III.3
  oumaima = "R/lot_X.R",         # II.1, II.2, III.1
  maha    = "R/lot_Y.R",         # II.3, II.4, II.5
  ihssane = "R/lot_Z.R"          # III.2, III.4, III.5
)

for (nom in names(lots)) {
  cat("\n\n##########  Lot de", nom, ":", lots[[nom]], " ##########\n")
  # Chaque lot s'execute dans son propre environnement : pas de conflit de noms
  source(lots[[nom]], local = new.env(), encoding = "UTF-8")
}

cat("\nTous les lots ont ete executes. Les figures sont dans le dossier figures/.\n")

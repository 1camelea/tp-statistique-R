# Lot Z : III.2, III.4, III.5 (R de base)
set.seed(2026)
jeux <- list(
  PlantGrowth = data.frame(poids = PlantGrowth$weight, groupe = PlantGrowth$group),
  chickwts    = data.frame(poids = chickwts$weight,    groupe = chickwts$feed)
)

# ---- III.5 : Kruskal-Wallis et Wilcoxon par paires ----
# H0 : les groupes ont la même distribution ; H1 : au moins un diffère (alpha = 0,05)
for (nom in names(jeux)) {
  d <- jeux[[nom]]
  cat("\n=====", nom, ": III.5 Kruskal-Wallis =====\n")
  print(kruskal.test(poids ~ groupe, data = d))
  cat("Wilcoxon par paires (bilatéral, p-valeurs ajustées par Holm)\n")
  print(pairwise.wilcox.test(d$poids, d$groupe,
                             p.adjust.method = "holm", exact = FALSE))
}

# ---- III.2 : ANOVA à un facteur et vérification des hypothèses ----
# H0 : toutes les moyennes sont égales ; H1 : au moins une diffère
for (nom in names(jeux)) {
  d <- jeux[[nom]]
  modele <- aov(poids ~ groupe, data = d)
  cat("\n=====", nom, ": III.2 ANOVA =====\n")
  print(summary(modele))

  cat("\nNormalité des résidus (H0 : résidus normaux)\n")
  print(shapiro.test(residuals(modele)))
  qqnorm(residuals(modele), main = paste("QQ-plot des résidus :", nom))
  qqline(residuals(modele), col = "red")

  cat("Égalité des variances (H0 : variances égales)\n")
  print(bartlett.test(poids ~ groupe, data = d))
  print(fligner.test(poids ~ groupe, data = d))

  cat("ANOVA de Welch (à utiliser si les variances sont inégales)\n")
  print(oneway.test(poids ~ groupe, data = d))
}

# ---- III.4 : niveau réel de l'ANOVA par simulation ----
# Les moyennes sont toutes égales (H0 vraie) : on compte les faux rejets
niveau <- function(n, ecart, B = 10000) {
  g <- factor(rep(seq_along(n), times = n))
  p <- replicate(B, {
    y <- rnorm(sum(n), mean = 0, sd = rep(ecart, times = n))
    oneway.test(y ~ g, var.equal = TRUE)$p.value   # même F que aov()
  })
  mean(p < 0.05)
}

cat("\n===== III.4 : simulation (patienter un peu) =====\n")
scenarios <- list(
  "Effectifs égaux, variances égales"      = list(n = c(10, 10, 10), s = c(1, 1, 1)),
  "Effectifs égaux, variances inégales"    = list(n = c(10, 10, 10), s = c(1, 2, 4)),
  "Petit groupe à grande variance"         = list(n = c(15, 10, 5),  s = c(1, 2, 4)),
  "Grand groupe à grande variance"         = list(n = c(5, 10, 15),  s = c(1, 2, 4))
)
for (nom in names(jeux)) {          # avec les effectifs et écarts-types observés
  d <- jeux[[nom]]
  scenarios[[paste("Comme", nom)]] <- list(n = as.vector(table(d$groupe)),
                                           s = as.vector(tapply(d$poids, d$groupe, sd)))
}
resultat <- sapply(scenarios, function(sc) niveau(sc$n, sc$s))
print(data.frame(niveau_reel = resultat))
barplot(resultat * 100, names.arg = seq_along(resultat),
        main = "III.4 - Niveau réel (%) par scénario", xlab = "Scénario")
abline(h = 5, col = "red", lty = 2)

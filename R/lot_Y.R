
# ==============================================================================
# TP de statistique sous R - Sujet 5
# Lot Y : Maha EL OUADGHIRI (Questions II.3, II.4, II.5)
# Traite PlantGrowth ET chickwts
# ==============================================================================
set.seed(2026)
if (!dir.exists("figures")) dir.create("figures")

jeux <- list(
  PlantGrowth = split(PlantGrowth$weight, PlantGrowth$group),
  chickwts    = split(chickwts$weight,    chickwts$feed)
)
couleurs <- c("blue", "red", "darkgreen", "orange", "purple", "brown")

# ==============================================================================
# II.3 : DENSITE PAR NOYAU - meme fenetre vs fenetre adaptee
# ==============================================================================
# Fenetre commune : regle de Silverman appliquee aux residus (x - moyenne du groupe),
# donc une echelle valable pour tous les groupes.
# Fenetre adaptee : une fenetre par groupe (Sheather-Jones, sinon Silverman).
for (nom in names(jeux)) {
  g <- jeux[[nom]]
  residus <- unlist(lapply(g, function(x) x - mean(x)))
  h_commun <- bw.nrd0(residus)
  h_adapte <- sapply(g, function(x) tryCatch(bw.SJ(x), error = function(e) bw.nrd0(x)))

  cat("\n--- II.3 :", nom, "---\n")
  cat("Fenetre commune h =", round(h_commun, 3), "\n")
  print(round(h_adapte, 3))

  d_commun <- lapply(g, density, bw = h_commun)
  d_adapte <- mapply(function(x, h) density(x, bw = h), g, h_adapte, SIMPLIFY = FALSE)

  png(paste0("figures/Y_II3_densites_", nom, ".png"), width = 1100, height = 450)
  par(mfrow = c(1, 2))
  for (cas in list(list(d_commun, "Meme fenetre"), list(d_adapte, "Fenetres adaptees"))) {
    d <- cas[[1]]
    plot(NULL, xlim = range(sapply(d, function(z) range(z$x))),
         ylim = c(0, max(sapply(d, function(z) max(z$y)))),
         main = paste(nom, ":", cas[[2]]), xlab = "Poids", ylab = "Densite")
    for (i in seq_along(d)) lines(d[[i]], col = couleurs[i], lwd = 2)
    legend("topright", legend = names(d), col = couleurs[seq_along(d)], lwd = 2, cex = 0.8)
  }
  dev.off()
}

# ==============================================================================
# II.4 : ECDF ET BANDE DKW
# ==============================================================================
# DKW : P(sup|Fn - F| > eps) <= 2 exp(-2 n eps^2)  =>  eps = sqrt(ln(2/alpha)/(2n))
dkw_eps <- function(n, alpha = 0.05) sqrt(log(2 / alpha) / (2 * n))

for (nom in names(jeux)) {
  g <- jeux[[nom]]
  xlim <- range(unlist(g))

  tab_eps <- data.frame(groupe = names(g), n = sapply(g, length),
                        epsilon = round(sapply(g, function(x) dkw_eps(length(x))), 3))
  cat("\n--- II.4 : largeur de la bande DKW,", nom, "---\n")
  print(tab_eps, row.names = FALSE)

  # Comparaison des ecdf (axe x commun)
  png(paste0("figures/Y_II4_ecdf_", nom, ".png"), width = 800, height = 500)
  plot(NULL, xlim = xlim, ylim = c(0, 1), main = paste("Comparaison des ECDF :", nom),
       xlab = "Poids", ylab = "Fn(x)")
  for (i in seq_along(g)) lines(ecdf(g[[i]]), col = couleurs[i], do.points = FALSE, verticals = TRUE)
  legend("bottomright", legend = names(g), col = couleurs[seq_along(g)], lty = 1, cex = 0.8)
  dev.off()

  # Bande DKW par groupe (meme axe x pour tous)
  png(paste0("figures/Y_II4_dkw_", nom, ".png"), width = 1100, height = 700)
  par(mfrow = c(ceiling(length(g) / 3), min(3, length(g))))
  xs <- seq(xlim[1], xlim[2], length.out = 500)
  for (i in seq_along(g)) {
    x <- g[[i]]; eps <- dkw_eps(length(x)); Fn <- ecdf(x)(xs)
    plot(xs, Fn, type = "s", ylim = c(0, 1), xlim = xlim, main = paste(nom, ":", names(g)[i]),
         xlab = "Poids", ylab = "Fn(x)")
    lines(xs, pmax(0, Fn - eps), type = "s", col = "red", lty = 2)
    lines(xs, pmin(1, Fn + eps), type = "s", col = "red", lty = 2)
  }
  dev.off()
}

# ==============================================================================
# II.5 : QUANTILES EMPIRIQUES ET IC DE LA MEDIANE
# ==============================================================================
# IC par statistiques d'ordre : [x_(k) ; x_(n+1-k)], k = plus petit entier tel que
# P(B <= k) >= alpha/2, B ~ Bin(n, 1/2).  Couverture = 1 - 2 P(B <= k-1) >= 1 - alpha.
ic_mediane <- function(x, conf = 0.95) {
  n <- length(x); alpha <- 1 - conf
  k <- qbinom(alpha / 2, n, 0.5)
  if (k < 1) return(c(inf = NA, sup = NA, couverture = NA))
  xs <- sort(x)
  c(inf = xs[k], sup = xs[n + 1 - k], couverture = 1 - 2 * pbinom(k - 1, n, 0.5))
}

for (nom in names(jeux)) {
  g <- jeux[[nom]]
  cat("\n--- II.5 : quantiles empiriques,", nom, "---\n")
  print(round(t(sapply(g, quantile, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))), 3))
  cat("\n--- II.5 : IC de la mediane (95 % nominal),", nom, "---\n")
  print(round(t(sapply(g, ic_mediane)), 4))
}

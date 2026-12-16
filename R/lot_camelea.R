# ==============================================================================
# TP de statistique sous R - Sujet 5
# Lot : Camelea ARIRI (Questions I.1, I.2, I.3, III.3 / Tâches A1 à A4)
# ==============================================================================

data("PlantGrowth")
data("chickwts")

if (!dir.exists("figures")) dir.create("figures")

# ==============================================================================
# TÂCHE A1 (I.1) : STATISTIQUES DESCRIPTIVES PAR GROUPE
# ==============================================================================

stats_completes <- function(x) {
  n <- length(x)
  m <- mean(x)
  s <- sd(x)
  q <- quantile(x, probs = c(0, 0.25, 0.5, 0.75, 1), names = FALSE)
  iqr_val <- q[4] - q[2]
  asym <- mean((x - m)^3) / (s^3)
  aplat <- mean((x - m)^4) / (s^4) - 3
  
  c(n = n, moyenne = round(m, 3), mediane = round(q[3], 3),
    ecart_type = round(s, 3), min = round(q[1], 3), Q1 = round(q[2], 3),
    Q3 = round(q[4], 3), max = round(q[5], 3), IQR = round(iqr_val, 3),
    asymetrie = round(asym, 3), aplatissement = round(aplat, 3))
}

tab_plant <- do.call(rbind, tapply(PlantGrowth$weight, PlantGrowth$group, stats_completes))
tab_chick <- do.call(rbind, tapply(chickwts$weight, chickwts$feed, stats_completes))

cat("\n--- A1. DESCRIPTIF : PlantGrowth ---\n")
print(tab_plant)

cat("\n--- A1. DESCRIPTIF : chickwts ---\n")
print(tab_chick)

png("figures/A1_boxplots_camelea.png", width = 1000, height = 500)
par(mfrow = c(1, 2))
boxplot(weight ~ group, data = PlantGrowth,
        main = "Poids des plantes selon le traitement",
        xlab = "Groupe", ylab = "Poids séché", col = c("lightgray", "lightblue", "lightgreen"))
boxplot(weight ~ feed, data = chickwts,
        main = "Poids des poussins selon le régime",
        xlab = "Régime (feed)", ylab = "Poids (g)", col = "lightyellow", las = 2)
dev.off()

# ==============================================================================
# TÂCHE A2 (I.2) : VALEURS ABERRANTES (Règle 1.5 IQR & boxplot.stats)
# ==============================================================================

detecter_aberrantes <- function(df, var_num, var_grp) {
  cat("\n--- A2. VALEURS ABERRANTES :", deparse(substitute(df)), "---\n")
  groupes <- split(df[[var_num]], df[[var_grp]])
  for (g in names(groupes)) {
    x <- groupes[[g]]
    q1 <- quantile(x, 0.25, names = FALSE)
    q3 <- quantile(x, 0.75, names = FALSE)
    iqr_v <- q3 - q1
    b_inf <- q1 - 1.5 * iqr_v
    b_sup <- q3 + 1.5 * iqr_v
    out_iqr <- x[x < b_inf | x > b_sup]
    out_box <- boxplot.stats(x)$out
    
    cat(sprintf("Groupe %-10s | Bornes IQR [%.2f ; %.2f] | Hors IQR: %s | boxplot.stats: %s\n",
                g, b_inf, b_sup,
                ifelse(length(out_iqr) == 0, "Aucun", paste(out_iqr, collapse = ", ")),
                ifelse(length(out_box) == 0, "Aucun", paste(out_box, collapse = ", "))))
  }
}

detecter_aberrantes(PlantGrowth, "weight", "group")
detecter_aberrantes(chickwts, "weight", "feed")

# ==============================================================================
# TÂCHE A3 (I.3) : TROIS LOIS (Normale, Student, Cauchy) & LGN
# ==============================================================================

cat("\n--- A3. PROBABILITÉS DE QUEUES P(|X| > 3) ---\n")
ddls <- c(1, 3, 10, 30)
prob_queues <- data.frame(
  Loi = c("Normale N(0,1)", paste0("Student (ddl=", ddls, ")"), "Cauchy(0,1)"),
  Prob_sup_3 = round(c(
    2 * pnorm(-3),
    sapply(ddls, function(df) 2 * pt(-3, df = df)),
    2 * pcauchy(-3)
  ), 5)
)
print(prob_queues)

png("figures/A3_trois_lois_LGN.png", width = 1100, height = 500)
par(mfrow = c(1, 2))

x_grid <- seq(-6, 6, length.out = 500)
plot(x_grid, dnorm(x_grid), type = "l", lwd = 2, col = "black",
     ylim = c(0, 0.42), main = "Densités : Normale, Student, Cauchy",
     xlab = "x", ylab = "Densité")
cols <- c("red", "orange", "blue", "darkgreen")
for (i in seq_along(ddls)) {
  lines(x_grid, dt(x_grid, df = ddls[i]), col = cols[i], lty = 2, lwd = 1.5)
}
lines(x_grid, dcauchy(x_grid), col = "purple", lwd = 2)
legend("topright",
       legend = c("N(0,1)", "t(1)", "t(3)", "t(10)", "t(30)", "Cauchy"),
       col = c("black", cols, "purple"), lty = c(1, 2, 2, 2, 2, 1), lwd = 1.5, cex = 0.8)

set.seed(2026)
n_sim <- 1000
idx <- 1:n_sim
mc_norm <- cumsum(rnorm(n_sim)) / idx
mc_t3   <- cumsum(rt(n_sim, df = 3)) / idx
mc_cauch <- cumsum(rcauchy(n_sim)) / idx

plot(idx, mc_cauch, type = "l", col = "purple", ylim = c(-5, 5),
     main = "Moyennes cumulées (LGN, n = 1000)",
     xlab = "Taille n", ylab = "Moyenne cumulée")
lines(idx, mc_t3, col = "orange", lwd = 1.5)
lines(idx, mc_norm, col = "black", lwd = 2)
abline(h = 0, lty = 3, col = "gray40")
legend("topright", legend = c("N(0,1)", "Student(3)", "Cauchy (pas de LGN)"),
       col = c("black", "orange", "purple"), lwd = c(2, 1.5, 1), cex = 0.8)
dev.off()

# ==============================================================================
# TÂCHE A4 (III.3) : ANOVA / STATISTIQUE F À LA MAIN vs aov()
# ==============================================================================

f_a_la_main <- function(y, groupe) {
  groupe <- as.factor(groupe)
  N <- length(y)
  k <- nlevels(groupe)
  y_bar <- mean(y)
  
  ni <- tapply(y, groupe, length)
  yi_bar <- tapply(y, groupe, mean)
  
  SC_inter <- sum(ni * (yi_bar - y_bar)^2)
  SC_intra <- sum((y - yi_bar[groupe])^2)
  
  ddl_inter <- k - 1
  ddl_intra <- N - k
  CM_inter  <- SC_inter / ddl_inter
  CM_intra  <- SC_intra / ddl_intra
  
  F_obs <- CM_inter / CM_intra
  p_val <- pf(F_obs, df1 = ddl_inter, df2 = ddl_intra, lower.tail = FALSE)
  
  cat("\n--- A4. F À LA MAIN :", deparse(substitute(y)), "---\n")
  cat(sprintf("SC_inter = %.4f (ddl = %d) | CM_inter = %.4f\n", SC_inter, ddl_inter, CM_inter))
  cat(sprintf("SC_intra = %.4f (ddl = %d) | CM_intra = %.4f\n", SC_intra, ddl_intra, CM_intra))
  cat(sprintf("F calculé = %.6f | p-valeur (pf) = %.6e\n", F_obs, p_val))
  
  res_aov <- summary(aov(y ~ groupe))[[1]]
  cat(sprintf("Vérif aov() : F = %.6f | p-valeur = %.6e\n",
              res_aov[["F value"]][1], res_aov[["Pr(>F)"]][1]))
}

f_a_la_main(PlantGrowth$weight, PlantGrowth$group)
f_a_la_main(chickwts$weight, chickwts$feed)

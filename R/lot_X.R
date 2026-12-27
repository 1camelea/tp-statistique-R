
# ==============================================================================
# TP de statistique sous R - Sujet 5
# Lot X : Oumaima EL IDRISSI (Questions II.1, II.2, III.1)
# ==============================================================================
set.seed(2026)
if (!dir.exists("figures")) dir.create("figures")

# Charger les deux jeux de données
data("PlantGrowth")
data("chickwts")

# Vérifier les données
head(PlantGrowth)
head(chickwts)

# Structure des données
str(PlantGrowth)
str(chickwts)

# Nombre d'observations par groupe
table(PlantGrowth$group)
table(chickwts$feed)




# Fonction d'estimation
estimation <- function(data, variable, groupe) {
  
  groupes <- split(data[[variable]], data[[groupe]])
  
  resultat <- lapply(groupes, function(x) {
    
    n <- length(x)
    
    # EMV de la moyenne
    mu_hat <- mean(x)
    
    # EMV de la variance (division par n)
    sigma2_hat <- mean((x - mu_hat)^2)
    
    # Intervalle de confiance à 95%
    IC <- t.test(x, conf.level = 0.95)$conf.int
    
    data.frame(
      n = n,
      Moyenne = mu_hat,
      Mediane = median(x),
      Variance_EMV = sigma2_hat,
      IC_inf = IC[1],
      IC_sup = IC[2]
    )
  })
  
  do.call(rbind, resultat)
}

# Application
X1_PlantGrowth <- estimation(
  PlantGrowth, "weight", "group"
)

X1_chickwts <- estimation(
  chickwts, "weight", "feed"
)

X1_PlantGrowth
X1_chickwts





set.seed(2026)

simulation_X1 <- function(x, B = 10000) {
  
  n <- length(x)
  mu <- mean(x)
  sigma <- sd(x)
  
  sim <- replicate(B, {
    echantillon <- rnorm(n, mu, sigma)
    
    c(
      Moyenne = mean(echantillon),
      Mediane = median(echantillon)
    )
  })
  
  EQM_moyenne <- mean((sim["Moyenne", ] - mu)^2)
  EQM_mediane <- mean((sim["Mediane", ] - mu)^2)
  
  data.frame(
    EQM_Moyenne = EQM_moyenne,
    EQM_Mediane = EQM_mediane
  )
}





# Calcul des deux variances
variance_comparaison <- function(x) {
  
  n <- length(x)
  
  var_n <- sum((x - mean(x))^2) / n
  
  var_n1 <- sum((x - mean(x))^2) / (n - 1)
  
  data.frame(
    n = n,
    Variance_n = var_n,
    Variance_n1 = var_n1
  )
}

# Application


# Application aux deux datasets
X2_PlantGrowth <- lapply(
  split(PlantGrowth$weight, PlantGrowth$group),
  variance_comparaison
)

X2_chickwts <- lapply(
  split(chickwts$weight, chickwts$feed),
  variance_comparaison
)

X2_PlantGrowth
X2_chickwts


set.seed(2026)

simulation_variance <- function(x, B = 10000) {
  
  n <- length(x)
  
  # Variance considérée comme vraie
 sigma2 <- var(x)
  
  sim <- replicate(B, {
    
    z <- rnorm(n, 0, sqrt(sigma2))
    
    c(
      var_n = sum((z - mean(z))^2) / n,
      var_n1 = var(z)
    )
  })
  
  estim_n <- sim["var_n", ]
  estim_n1 <- sim["var_n1", ]
  
  data.frame(
    Estimateur = c("Variance_n", "Variance_n1"),
    Biais = c(
      mean(estim_n) - sigma2,
      mean(estim_n1) - sigma2
    ),
    EQM = c(
      mean((estim_n - sigma2)^2),
      mean((estim_n1 - sigma2)^2)
    )
  )
}

# Application
simulation_variance(
  PlantGrowth$weight[PlantGrowth$group == "ctrl"]
)

simulation_variance(
  chickwts$weight[chickwts$feed == "casein"]
)


# PlantGrowth
by(PlantGrowth$weight, PlantGrowth$group, shapiro.test)

# chickwts
by(chickwts$weight, chickwts$feed, shapiro.test)


comparaison <- function(data, variable, groupe) {
  
  groupes <- split(data[[variable]], data[[groupe]])
  
  paires <- combn(names(groupes), 2, simplify = FALSE)
  
  resultats <- do.call(rbind, lapply(paires, function(p) {
    
    x <- groupes[[p[1]]]
    y <- groupes[[p[2]]]
    
    # Test de Welch
    welch <- t.test(x, y, var.equal = FALSE)
    
    # Test de Student
    student <- t.test(x, y, var.equal = TRUE)
    
    data.frame(
      Groupe1 = p[1],
      Groupe2 = p[2],
      Test = c("Welch", "Student"),
      Statistique = c(
        as.numeric(welch$statistic),
        as.numeric(student$statistic)
      ),
      ddl = c(
        as.numeric(welch$parameter),
        as.numeric(student$parameter)
      ),
      p_brute = c(
        welch$p.value,
        student$p.value
      )
    )
  }))
  
  # Correction de Holm séparément pour chaque méthode
  resultats$p_ajustee <- NA_real_
  
  for (m in unique(resultats$Test)) {
    
    i <- resultats$Test == m
    
    resultats$p_ajustee[i] <- p.adjust(
      resultats$p_brute[i],
      method = "holm"
    )
  }
  
  resultats$Decision <- ifelse(
    resultats$p_ajustee < 0.05,
    "Rejet de H0",
    "Non-rejet de H0"
  )
  
  resultats
}




# PlantGrowth : 3 comparaisons
X3_PlantGrowth <- comparaison(
  PlantGrowth, "weight", "group"
)

# chickwts : 15 comparaisons
X3_chickwts <- comparaison(
  chickwts, "weight", "feed"
)

X3_PlantGrowth
X3_chickwts



# Boxplots
boxplot(
  weight ~ group,
  data = PlantGrowth,
  main = "PlantGrowth",
  xlab = "Groupes",
  ylab = "Poids"
)
par(mar = c(7, 4, 3, 1))
boxplot(weight ~ feed, data = chickwts, las = 2,
        main = "Chickwts", xlab = "", ylab = "Poids (g)")






write.csv(X1_PlantGrowth, "X1_PlantGrowth.csv")
write.csv(X1_chickwts, "X1_chickwts.csv")

write.csv(X3_PlantGrowth, "X3_PlantGrowth.csv")
write.csv(X3_chickwts, "X3_chickwts.csv")












g_p <- split(PlantGrowth$weight, PlantGrowth$group)
g_c <- split(chickwts$weight, chickwts$feed)

# II.1 : EQM de la moyenne et de la mediane (modele normal, 10 000 simulations)
sim_p <- do.call(rbind, lapply(g_p, simulation_X1))
sim_c <- do.call(rbind, lapply(g_c, simulation_X1))
sim_p$Rapport_Med_Moy <- sim_p$EQM_Mediane / sim_p$EQM_Moyenne   # theorie : pi/2 = 1.57
sim_c$Rapport_Med_Moy <- sim_c$EQM_Mediane / sim_c$EQM_Moyenne
print(sim_p); print(sim_c)

s_p <- lapply(g_p, simulation_variance)
s_c <- lapply(g_c, simulation_variance)
s_p; s_c

# II.2 : EQM des deux estimateurs de la variance
png("figures/X_II2_EQM_variance.png", width = 1000, height = 450)
par(mfrow = c(1, 2), mar = c(7, 4, 3, 1))
barplot(sapply(s_p, function(t) t$EQM), beside = TRUE, las = 2,
        main = "EQM de la variance : PlantGrowth",
        legend.text = c("1/n", "1/(n-1)"))
barplot(sapply(s_c, function(t) t$EQM), beside = TRUE, las = 2,
        main = "EQM de la variance : chickwts",
        legend.text = c("1/n", "1/(n-1)"))
dev.off()

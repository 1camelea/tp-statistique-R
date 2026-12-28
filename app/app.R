
# ==============================================================================
# TP de statistique sous R - Sujet 5 : application R Shiny
# Equipe : Camelea ARIRI, Ihssane BOUJADI, Maha EL OUADGHIRI, Oumaima EL IDRISSI
# Application autonome (aucun fichier externe) : elle peut etre deployee telle quelle.
#   Lancer :  shiny::runApp("app")
# ==============================================================================
library(shiny)

# ------------------------------ Donnees ---------------------------------------
jeu <- function(nom) {
  if (nom == "PlantGrowth") data.frame(y = PlantGrowth$weight, g = PlantGrowth$group)
  else                      data.frame(y = chickwts$weight,    g = chickwts$feed)
}
couleurs <- c("blue", "red", "darkgreen", "orange", "purple", "brown")

# ------------------------------ Fonctions (lots) ------------------------------
# Lot Camelea : descriptif, F a la main
stats_completes <- function(x) {
  n <- length(x); m <- mean(x); s <- sd(x); s0 <- sqrt(mean((x - m)^2))
  q <- quantile(x, c(0, .25, .5, .75, 1), names = FALSE)
  c(n = n, Moyenne = m, Mediane = q[3], Ecart_type = s, Min = q[1], Q1 = q[2],
    Q3 = q[4], Max = q[5], IQR = q[4] - q[2],
    Asymetrie = mean((x - m)^3) / s0^3, Aplatissement = mean((x - m)^4) / s0^4 - 3)
}
f_a_la_main <- function(y, g) {
  g <- as.factor(g); N <- length(y); k <- nlevels(g); yb <- mean(y)
  ni <- tapply(y, g, length); mi <- tapply(y, g, mean)
  SCinter <- sum(ni * (mi - yb)^2); SCintra <- sum((y - mi[g])^2)
  Fobs <- (SCinter / (k - 1)) / (SCintra / (N - k))
  list(N = N, k = k, SCinter = SCinter, SCintra = SCintra, F = Fobs,
       p = pf(Fobs, k - 1, N - k, lower.tail = FALSE))
}
# Lot Y : DKW, IC de la mediane
dkw_eps <- function(n, alpha = 0.05) sqrt(log(2 / alpha) / (2 * n))
ic_mediane <- function(x, conf = 0.95) {
  n <- length(x); k <- qbinom((1 - conf) / 2, n, 0.5)
  if (k < 1) return(c(inf = NA, sup = NA, couverture = NA))
  xs <- sort(x)
  c(inf = xs[k], sup = xs[n + 1 - k], couverture = 1 - 2 * pbinom(k - 1, n, 0.5))
}
# Lot Z : niveau reel de l'ANOVA
niveau_anova <- function(n, ecart, B) {
  g <- factor(rep(seq_along(n), times = n)); s <- rep(ecart, times = n)
  mean(replicate(B, oneway.test(rnorm(sum(n), 0, s) ~ g, var.equal = TRUE)$p.value) < 0.05)
}

# ------------------------------ Interface -------------------------------------
ui <- fluidPage(
  titlePanel("TP de Statistique sous R \u2014 Sujet 5 (FST Settat)"),
  sidebarLayout(
    sidebarPanel(width = 3,
      selectInput("jeu", "Jeu de donn\u00e9es :",
                  c("PlantGrowth (Poids des plantes)" = "PlantGrowth",
                    "chickwts (Poids des poussins)"   = "chickwts")),
      hr(),
      helpText("\u00c9quipe : Camelea ARIRI, Ihssane BOUJADI, Maha EL OUADGHIRI, Oumaima EL IDRISSI"),
      helpText("Niveau de confiance 95 % (\u03b1 = 0,05). Graine fix\u00e9e : set.seed(2026).")),
    mainPanel(width = 9, tabsetPanel(
      # ---------------- Description (Camelea) ----------------
      tabPanel("Description",
        h3("Statistiques descriptives par groupe (I.1)"), tableOutput("t_desc"),
        h3("Valeurs aberrantes (I.2)"), plotOutput("p_box", height = 380),
        tableOutput("t_out")),
      # ---------------- Lois (Camelea) ----------------
      tabPanel("Lois",
        h3("Queues lourdes et loi des grands nombres (I.3)"),
        fluidRow(column(6, sliderInput("nu", "Degr\u00e9s de libert\u00e9 Student (\u03bd) :", 1, 30, 3, step = 1)),
                 column(6, sliderInput("nlgn", "Taille n pour la LGN :", 100, 5000, 1000, step = 100))),
        fluidRow(column(6, plotOutput("p_dens")), column(6, plotOutput("p_lgn"))),
        h4("Probabilit\u00e9s de queue P(|X| > 3)"), tableOutput("t_queue")),
      # ---------------- Estimation (Oumaima, lot X) ----------------
      tabPanel("Estimation",
        h3("Mod\u00e8le normal par groupe : EMV et intervalle de confiance (II.1)"),
        tableOutput("t_emv"),
        h3("Moyenne ou m\u00e9diane ? EQM par simulation (II.1)"),
        fluidRow(column(4, sliderInput("B1", "Nombre de simulations :", 500, 10000, 2000, step = 500))),
        tableOutput("t_eqm1"),
        h3("Variance : 1/n (biais\u00e9) vs 1/(n-1) (non biais\u00e9) (II.2)"),
        tableOutput("t_var")),
      # ---------------- Densite / ecdf (Maha, lot Y) ----------------
      tabPanel("Densit\u00e9/ecdf",
        h3("Densit\u00e9 par noyau (II.3)"),
        fluidRow(column(5, sliderInput("hmult", "Multiplicateur de fen\u00eatre :", 0.3, 3, 1, step = 0.1))),
        fluidRow(column(6, plotOutput("p_k1")), column(6, plotOutput("p_k2"))),
        h3("ECDF et bande DKW (II.4)"),
        fluidRow(column(6, plotOutput("p_ecdf")),
                 column(6, uiOutput("ui_grp"), plotOutput("p_dkw"))),
        tableOutput("t_eps"),
        h3("Quantiles empiriques et IC de la m\u00e9diane (II.5)"),
        tableOutput("t_quant"), tableOutput("t_icmed")),
      # ---------------- Tests ----------------
      tabPanel("Tests",
        h3("Student / Welch par paires (III.1)"),
        helpText("p-valeurs ajust\u00e9es par la m\u00e9thode de Holm. H0 : \u00e9galit\u00e9 des moyennes (bilat\u00e9ral)."),
        verbatimTextOutput("o_welch"),
        h3("ANOVA \u00e0 un facteur (III.2)"), verbatimTextOutput("o_aov"),
        fluidRow(column(6, plotOutput("p_qq")), column(6, verbatimTextOutput("o_hyp"))),
        h3("Statistique F \u00e0 la main vs aov() (III.3)"), verbatimTextOutput("o_fmain"),
        h3("Niveau r\u00e9el de l'ANOVA par simulation (III.4)"),
        fluidRow(column(4, sliderInput("B4", "Nombre de simulations :", 500, 5000, 1000, step = 500)),
                 column(3, actionButton("go4", "Lancer la simulation"))),
        tableOutput("t_niveau"), plotOutput("p_niveau", height = 300),
        h3("Kruskal-Wallis et Wilcoxon par paires (III.5)"), verbatimTextOutput("o_kw"))
    ))))

# ------------------------------ Serveur ---------------------------------------
server <- function(input, output, session) {
  d  <- reactive(jeu(input$jeu))
  gr <- reactive(split(d()$y, d()$g))

  # ---- Description
  output$t_desc <- renderTable({
    t <- do.call(rbind, lapply(gr(), stats_completes)); data.frame(Groupe = rownames(t), t)
  }, digits = 3)
  output$p_box <- renderPlot({
    par(mar = c(7, 4, 3, 1))
    boxplot(y ~ g, data = d(), col = "lightblue", las = 2, xlab = "", ylab = "Poids",
            main = paste("Poids selon le groupe :", input$jeu))
  })
  output$t_out <- renderTable({
    do.call(rbind, lapply(names(gr()), function(n) {
      x <- gr()[[n]]; q1 <- quantile(x, .25); q3 <- quantile(x, .75); i <- q3 - q1
      o <- x[x < q1 - 1.5 * i | x > q3 + 1.5 * i]
      data.frame(Groupe = n, Borne_inf = q1 - 1.5 * i, Borne_sup = q3 + 1.5 * i,
                 Hors_regle_IQR = if (length(o)) paste(o, collapse = ", ") else "Aucune",
                 boxplot_stats = if (length(boxplot.stats(x)$out)) paste(boxplot.stats(x)$out, collapse = ", ") else "Aucune")
    }))
  }, digits = 3)

  # ---- Lois
  output$p_dens <- renderPlot({
    x <- seq(-6, 6, length.out = 500)
    plot(x, dnorm(x), type = "l", lwd = 2, ylim = c(0, .42), xlab = "x", ylab = "Densit\u00e9",
         main = paste0("Densit\u00e9s : N(0,1), Student(", input$nu, "), Cauchy"))
    lines(x, dt(x, input$nu), col = "orange", lty = 2, lwd = 2)
    lines(x, dcauchy(x), col = "purple", lwd = 2)
    legend("topright", c("N(0,1)", paste0("Student(", input$nu, ")"), "Cauchy(0,1)"),
           col = c("black", "orange", "purple"), lty = c(1, 2, 1), lwd = 2)
  })
  output$p_lgn <- renderPlot({
    set.seed(2026); n <- input$nlgn; i <- 1:n
    mc <- cumsum(rcauchy(n)) / i; mt <- cumsum(rt(n, input$nu)) / i; mn <- cumsum(rnorm(n)) / i
    plot(i, mc, type = "l", col = "purple", ylim = c(-5, 5), xlab = "Taille n",
         ylab = "Moyenne cumul\u00e9e", main = paste0("Moyennes cumul\u00e9es (LGN, seed = 2026)"))
    lines(i, mt, col = "orange"); lines(i, mn, lwd = 2); abline(h = 0, lty = 3)
    legend("topright", c("N(0,1)", paste0("Student(", input$nu, ")"), "Cauchy"),
           col = c("black", "orange", "purple"), lwd = 2)
  })
  output$t_queue <- renderTable({
    data.frame(Loi = c("Normale N(0,1)", paste0("Student (ddl = ", input$nu, ")"), "Cauchy(0,1)"),
               P_abs_X_sup_3 = c(2 * pnorm(-3), 2 * pt(-3, input$nu), 2 * pcauchy(-3)))
  }, digits = 4)

  # ---- Estimation (lot X)
  output$t_emv <- renderTable({
    do.call(rbind, lapply(names(gr()), function(n) {
      x <- gr()[[n]]; m <- length(x); ic <- t.test(x)$conf.int
      data.frame(Groupe = n, n = m, EMV_moyenne = mean(x), EMV_variance = mean((x - mean(x))^2),
                 Erreur_type = sd(x) / sqrt(m), IC95_inf = ic[1], IC95_sup = ic[2])
    }))
  }, digits = 3)
  output$t_eqm1 <- renderTable({
    set.seed(2026)
    do.call(rbind, lapply(names(gr()), function(n) {
      x <- gr()[[n]]; m <- length(x); mu <- mean(x); s <- sd(x)
      r <- replicate(input$B1, { z <- rnorm(m, mu, s); c(mean(z), median(z)) })
      e1 <- mean((r[1, ] - mu)^2); e2 <- mean((r[2, ] - mu)^2)
      data.frame(Groupe = n, EQM_moyenne = e1, EQM_mediane = e2, Rapport_med_moy = e2 / e1)
    }))
  }, digits = 4)
  output$t_var <- renderTable({
    set.seed(2026)
    do.call(rbind, lapply(names(gr()), function(n) {
      x <- gr()[[n]]; m <- length(x); s2 <- var(x)
      r <- replicate(2000, { z <- rnorm(m, mean(x), sqrt(s2)); c(mean((z - mean(z))^2), var(z)) })
      data.frame(Groupe = n, Variance_1_sur_n = mean((x - mean(x))^2), Variance_1_sur_n1 = s2,
                 Biais_1n = mean(r[1, ]) - s2, Biais_1n1 = mean(r[2, ]) - s2,
                 EQM_1n = mean((r[1, ] - s2)^2), EQM_1n1 = mean((r[2, ] - s2)^2))
    }))
  }, digits = 4)

  # ---- Densite / ecdf (lot Y)
  bw_commun <- reactive(bw.nrd0(unlist(lapply(gr(), function(x) x - mean(x)))) * input$hmult)
  tracer_dens <- function(dl, titre) {
    plot(NULL, xlim = range(sapply(dl, function(z) range(z$x))), ylim = c(0, max(sapply(dl, function(z) max(z$y)))),
         xlab = "Poids", ylab = "Densit\u00e9", main = titre)
    for (i in seq_along(dl)) lines(dl[[i]], col = couleurs[i], lwd = 2)
    legend("topright", names(dl), col = couleurs[seq_along(dl)], lwd = 2, cex = .8)
  }
  output$p_k1 <- renderPlot(tracer_dens(lapply(gr(), density, bw = bw_commun()),
                                        paste0("M\u00eame fen\u00eatre (h = ", round(bw_commun(), 3), ")")))
  output$p_k2 <- renderPlot({
    h <- sapply(gr(), function(x) tryCatch(bw.SJ(x), error = function(e) bw.nrd0(x))) * input$hmult
    tracer_dens(mapply(function(x, b) density(x, bw = b), gr(), h, SIMPLIFY = FALSE), "Fen\u00eatres adapt\u00e9es (Sheather-Jones)")
  })
  output$p_ecdf <- renderPlot({
    plot(NULL, xlim = range(d()$y), ylim = c(0, 1), xlab = "Poids", ylab = "Fn(x)", main = "Comparaison des ECDF")
    for (i in seq_along(gr())) lines(ecdf(gr()[[i]]), col = couleurs[i], do.points = FALSE, verticals = TRUE)
    legend("bottomright", names(gr()), col = couleurs[seq_along(gr())], lty = 1, cex = .8)
  })
  output$ui_grp <- renderUI(selectInput("grp", "Groupe (bande DKW) :", names(gr())))
  output$p_dkw <- renderPlot({
    req(input$grp, input$grp %in% names(gr()))
    x <- gr()[[input$grp]]; eps <- dkw_eps(length(x)); xs <- seq(min(d()$y), max(d()$y), length.out = 500); Fn <- ecdf(x)(xs)
    plot(xs, Fn, type = "s", ylim = c(0, 1), xlab = "Poids", ylab = "Fn(x)",
         main = paste0("Bande DKW 95 % : ", input$grp, " (\u03b5 = ", round(eps, 3), ")"))
    lines(xs, pmax(0, Fn - eps), type = "s", col = "red", lty = 2)
    lines(xs, pmin(1, Fn + eps), type = "s", col = "red", lty = 2)
  })
  output$t_eps <- renderTable(data.frame(Groupe = names(gr()), n = sapply(gr(), length),
                                         epsilon_DKW = sapply(gr(), function(x) dkw_eps(length(x)))), digits = 3)
  output$t_quant <- renderTable({
    q <- t(sapply(gr(), quantile, probs = c(.05, .25, .5, .75, .95))); data.frame(Groupe = rownames(q), q, check.names = FALSE)
  }, digits = 3)
  output$t_icmed <- renderTable({
    q <- t(sapply(gr(), ic_mediane)); data.frame(Groupe = rownames(q), IC_inf = q[, 1], IC_sup = q[, 2], Couverture = q[, 3])
  }, digits = 4)

  # ---- Tests
  output$o_welch <- renderPrint(pairwise.t.test(d()$y, d()$g, pool.sd = FALSE, p.adjust.method = "holm"))
  mod <- reactive(aov(y ~ g, data = d()))
  output$o_aov <- renderPrint(summary(mod()))
  output$p_qq <- renderPlot({ r <- residuals(mod()); qqnorm(r, main = "QQ-plot des r\u00e9sidus"); qqline(r, col = "red") })
  output$o_hyp <- renderPrint({
    cat("Normalit\u00e9 des r\u00e9sidus (H0 : normaux)\n"); print(shapiro.test(residuals(mod())))
    cat("\nVariances (H0 : \u00e9gales)\n"); print(bartlett.test(y ~ g, data = d())); print(fligner.test(y ~ g, data = d()))
    cat("\nANOVA de Welch\n"); print(oneway.test(y ~ g, data = d()))
  })
  output$o_fmain <- renderPrint({
    r <- f_a_la_main(d()$y, d()$g); a <- summary(mod())[[1]]
    cat(sprintf("N = %d, k = %d\nSC_inter = %.4f (ddl = %d)\nSC_intra = %.4f (ddl = %d)\n",
                r$N, r$k, r$SCinter, r$k - 1, r$SCintra, r$N - r$k))
    cat(sprintf("F \u00e0 la main = %.6f | p-valeur (pf) = %.6e\n", r$F, r$p))
    cat(sprintf("aov()            = %.6f | p-valeur      = %.6e\n", a[["F value"]][1], a[["Pr(>F)"]][1]))
  })
  scen <- eventReactive(input$go4, {
    set.seed(2026)
    sc <- list("Effectifs \u00e9gaux, variances \u00e9gales"   = list(n = c(10, 10, 10), s = c(1, 1, 1)),
               "Effectifs \u00e9gaux, variances in\u00e9gales" = list(n = c(10, 10, 10), s = c(1, 2, 4)),
               "Petit groupe, grande variance"                 = list(n = c(15, 10, 5),  s = c(1, 2, 4)),
               "Grand groupe, grande variance"                 = list(n = c(5, 10, 15),  s = c(1, 2, 4)),
               "Comme PlantGrowth" = list(n = as.vector(table(PlantGrowth$group)), s = as.vector(tapply(PlantGrowth$weight, PlantGrowth$group, sd))),
               "Comme chickwts"    = list(n = as.vector(table(chickwts$feed)),     s = as.vector(tapply(chickwts$weight, chickwts$feed, sd))))
    withProgress(message = "Simulation en cours...", {
      r <- sapply(sc, function(z) { incProgress(1 / length(sc)); niveau_anova(z$n, z$s, input$B4) })
    })
    data.frame(Scenario = names(r), Niveau_reel_pct = 100 * as.numeric(r))
  })
  output$t_niveau <- renderTable(scen(), digits = 2)
  output$p_niveau <- renderPlot({
    s <- scen(); par(mar = c(4, 4, 3, 1))
    barplot(s$Niveau_reel_pct, names.arg = seq_len(nrow(s)), xlab = "Sc\u00e9nario", ylab = "%",
            main = "Niveau r\u00e9el de l'ANOVA (%)"); abline(h = 5, col = "red", lty = 2)
  })
  output$o_kw <- renderPrint({
    cat("H0 : m\u00eame distribution ; H1 : au moins un groupe diff\u00e8re\n"); print(kruskal.test(y ~ g, data = d()))
    print(pairwise.wilcox.test(d()$y, d()$g, p.adjust.method = "holm", exact = FALSE))
  })
}

shinyApp(ui, server)

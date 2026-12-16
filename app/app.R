# ==============================================================================
# Application Interactive R Shiny - TP de statistique sous R (Sujet 5)
# Base créée par Camelea ARIRI (Tâche A6)
# ==============================================================================

library(shiny)

data("PlantGrowth")
data("chickwts")

ui <- fluidPage(
  titlePanel("TP de Statistique sous R — Sujet 5 (FST Settat)"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput(
        inputId = "dataset",
        label = "Jeu de données :",
        choices = c(
          "PlantGrowth (Poids des plantes)" = "PlantGrowth",
          "chickwts (Poids des poussins)" = "chickwts"
        )
      ),
      hr(),
      conditionalPanel(
        condition = "input.onglets == 'Lois'",
        sliderInput("ddl_student", "Degrés de liberté Student (ν) :",
                    min = 1, max = 30, value = 3, step = 1),
        sliderInput("n_lgn", "Taille n pour la LGN :",
                    min = 100, max = 2000, value = 1000, step = 100)
      ),
      helpText("Équipe : Camelea ARIRI, Ihssane BOUJADI, Maha EL OUADGHIRI, Oumaima EL IDRISSI")
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "onglets",
        
        # --- ONGLET 1 : DESCRIPTION (Camelea - Tâches A1 & A2) ---
        tabPanel(
          "Description",
          br(),
          h4("Statistiques descriptives par groupe (A1)"),
          tableOutput("table_desc"),
          hr(),
          h4("Distribution et détection des valeurs aberrantes (A2)"),
          plotOutput("plot_boxplot", height = "380px"),
          verbatimTextOutput("texte_outliers")
        ),
        
        # --- ONGLET 2 : LOIS (Camelea - Tâche A3) ---
        tabPanel(
          "Lois",
          br(),
          h4("Queues lourdes & Loi des Grands Nombres : Normale, Student, Cauchy"),
          fluidRow(
            column(6, plotOutput("plot_densites", height = "360px")),
            column(6, plotOutput("plot_lgn", height = "360px"))
          ),
          br(),
          tableOutput("table_queues")
        ),
        
        # --- ONGLET 3 : ESTIMATION (À compléter - Lot X) ---
        tabPanel(
          "Estimation",
          br(),
          h4("Modèle normal & Variance (1/n vs 1/(n-1))"),
          p("Emplacement réservé pour l'intégration du Lot X (questions II.1 et II.2).")
        ),
        
        # --- ONGLET 4 : DENSITÉ / ECDF (À compléter - Lot Y) ---
        tabPanel(
          "Densité/ecdf",
          br(),
          h4("Estimation par noyau, fonction de répartition empirique et bande DKW"),
          p("Emplacement réservé pour l'intégration du Lot Y (questions II.3, II.4 et II.5).")
        ),
        
        # --- ONGLET 5 : TESTS (Camelea A4 + Lots X & Z) ---
        tabPanel(
          "Tests",
          br(),
          h4("ANOVA à un facteur : Statistique F à la main vs aov() (Camelea - A4)"),
          verbatimTextOutput("texte_anova"),
          hr(),
          p("Emplacement réservé pour les tests Student/Welch (Lot X), résidus et Kruskal-Wallis (Lot Z).")
        )
      )
    )
  )
)

server <- function(input, output) {
  
  # Récupération réactive du jeu de données choisi
  donnees_actives <- reactive({
    if (input$dataset == "PlantGrowth") {
      list(y = PlantGrowth$weight, grp = PlantGrowth$group,
           titre = "Poids séché des plantes selon le traitement", ylab = "Poids")
    } else {
      list(y = chickwts$weight, grp = chickwts$feed,
           titre = "Poids des poussins selon le régime alimentaire", ylab = "Poids (g)")
    }
  })
  
  # 1. Tableau descriptif (A1)
  output$table_desc <- renderTable({
    d <- donnees_actives()
    calc_stats <- function(x) {
      m <- mean(x); s <- sd(x)
      q <- quantile(x, probs = c(0, 0.25, 0.5, 0.75, 1), names = FALSE)
      c(n = length(x), Moyenne = round(m, 3), Médiane = round(q[3], 3),
        `Écart-type` = round(s, 3), Min = round(q[1], 3),
        Q1 = round(q[2], 3), Q3 = round(q[4], 3), Max = round(q[5], 3),
        IQR = round(q[4] - q[2], 3))
    }
    res <- do.call(rbind, tapply(d$y, d$grp, calc_stats))
    cbind(Groupe = rownames(res), as.data.frame(res))
  })
  
  # 2. Boxplot (A1/A2)
  output$plot_boxplot <- renderPlot({
    d <- donnees_actives()
    boxplot(d$y ~ d$grp, main = d$titre, xlab = "Groupe", ylab = d$ylab,
            col = "lightblue", border = "navy")
  })
  
  # 3. Détection des valeurs aberrantes (A2)
  output$texte_outliers <- renderPrint({
    d <- donnees_actives()
    groupes <- split(d$y, d$grp)
    cat("Détection des valeurs aberrantes (Règle 1.5 * IQR vs boxplot.stats) :\n")
    for (g in names(groupes)) {
      x <- groupes[[g]]
      q1 <- quantile(x, 0.25, names = FALSE); q3 <- quantile(x, 0.75, names = FALSE)
      b_inf <- q1 - 1.5 * (q3 - q1); b_sup <- q3 + 1.5 * (q3 - q1)
      out_iqr <- x[x < b_inf | x > b_sup]
      out_box <- boxplot.stats(x)$out
      cat(sprintf("- %-10s | Bornes [%.2f ; %.2f] | Hors IQR: %s | boxplot.stats: %s\n",
                  g, b_inf, b_sup,
                  ifelse(length(out_iqr) == 0, "Aucun", paste(out_iqr, collapse = ", ")),
                  ifelse(length(out_box) == 0, "Aucun", paste(out_box, collapse = ", "))))
    }
  })
  
  # 4. Graphique des densités (A3)
  output$plot_densites <- renderPlot({
    nu <- input$ddl_student
    x <- seq(-6, 6, length.out = 400)
    plot(x, dnorm(x), type = "l", lwd = 2, col = "black", ylim = c(0, 0.42),
         main = paste0("Densités : N(0,1), Student(ν=", nu, "), Cauchy"),
         xlab = "x", ylab = "Densité")
    lines(x, dt(x, df = nu), col = "darkorange", lwd = 2, lty = 2)
    lines(x, dcauchy(x), col = "purple", lwd = 2)
    legend("topright", legend = c("N(0,1)", paste0("Student(", nu, ")"), "Cauchy(0,1)"),
           col = c("black", "darkorange", "purple"), lty = c(1, 2, 1), lwd = 2)
  })
  
  # 5. Graphique LGN (A3)
  output$plot_lgn <- renderPlot({
    nu <- input$ddl_student
    n_sim <- input$n_lgn
    set.seed(2026)
    idx <- 1:n_sim
    mc_norm <- cumsum(rnorm(n_sim)) / idx
    mc_t    <- cumsum(rt(n_sim, df = nu)) / idx
    mc_cauch <- cumsum(rcauchy(n_sim)) / idx
    
    plot(idx, mc_cauch, type = "l", col = "purple", ylim = c(-5, 5),
         main = "Moyennes cumulées (LGN, seed = 2026)",
         xlab = "Taille n", ylab = "Moyenne cumulée")
    lines(idx, mc_t, col = "darkorange", lwd = 1.5)
    lines(idx, mc_norm, col = "black", lwd = 2)
    abline(h = 0, lty = 3, col = "gray40")
    legend("topright", legend = c("N(0,1)", paste0("Student(", nu, ")"), "Cauchy"),
           col = c("black", "darkorange", "purple"), lwd = c(2, 1.5, 1))
  })
  
  # 6. Probabilités de queues P(|X| > 3) (A3)
  output$table_queues <- renderTable({
    nu <- input$ddl_student
    data.frame(
      Loi = c("Normale N(0,1)", paste0("Student (ddl = ", nu, ")"), "Cauchy(0,1)"),
      `P(|X| > 3)` = round(c(2 * pnorm(-3), 2 * pt(-3, df = nu), 2 * pcauchy(-3)), 5),
      check.names = FALSE
    )
  })
  
  # 7. ANOVA F à la main (A4)
  output$texte_anova <- renderPrint({
    d <- donnees_actives()
    y <- d$y; groupe <- as.factor(d$grp)
    N <- length(y); k <- nlevels(groupe); y_bar <- mean(y)
    ni <- tapply(y, groupe, length); yi_bar <- tapply(y, groupe, mean)
    SC_inter <- sum(ni * (yi_bar - y_bar)^2)
    SC_intra <- sum((y - yi_bar[groupe])^2)
    CM_inter <- SC_inter / (k - 1)
    CM_intra <- SC_intra / (N - k)
    F_obs <- CM_inter / CM_intra
    p_val <- pf(F_obs, df1 = k - 1, df2 = N - k, lower.tail = FALSE)
    
    cat(sprintf("Jeu de données : %s (N = %d, k = %d groupes)\n", input$dataset, N, k))
    cat(sprintf("SC_inter = %.4f (ddl = %d) | CM_inter = %.4f\n", SC_inter, k - 1, CM_inter))
    cat(sprintf("SC_intra = %.4f (ddl = %d) | CM_intra = %.4f\n", SC_intra, N - k, CM_intra))
    cat(sprintf("F calculé à la main = %.6f | p-valeur (pf) = %.6e\n", F_obs, p_val))
  })
}

shinyApp(ui = ui, server = server)

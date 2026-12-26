# app.R
library(shiny)
library(bslib)
library(bsicons)
library(ggplot2)
library(scales)

ui <- page_sidebar(
  title = "Muestreo de Aceptación: Clásico vs. Bayesiano",
  fillable = FALSE,
  theme = bs_theme(
    bootswatch = "flatly",
    primary = "#2c3e50",
    secondary = "#18bc9c",
    font_scale = 0.85
  ),
  
  # Cargar CSS correctamente dentro de page_sidebar
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),
  
  sidebar = sidebar(
    width = 320,
    h5("1. Requisitos de Calidad"),
    sliderInput("aql", "AQL (Nivel de Calidad Aceptable):",
                min = 0.005, max = 0.10, value = 0.01, step = 0.005),
    sliderInput("rql", "RQL / LTPD (Calidad Límite de Rechazo):",
                min = 0.02, max = 0.25, value = 0.05, step = 0.005),
    sliderInput("alpha", "Riesgo del Productor (α):",
                min = 0.01, max = 0.15, value = 0.05, step = 0.01),
    sliderInput("beta_r", "Riesgo del Consumidor (β):",
                min = 0.01, max = 0.25, value = 0.10, step = 0.01),
    
    hr(),
    h5("2. Histórico del Proveedor (A Priori)"),
    radioButtons(
      "modo_prior", "Modo de ingreso:",
      choices = c(
        "Parámetros Beta (a, b)" = "manual",
        "Conteo histórico de lotes" = "historico",
        "Nivel de confianza (Cpk)" = "cpk"
      ),
      selected = "manual"
    ),
    
    conditionalPanel(
      condition = "input.modo_prior == 'manual'",
      numericInput("a_param", "Parámetro a (defectuosos previos):", value = 1.5, min = 0.5, step = 0.5),
      numericInput("b_param", "Parámetro b (conformes previos):", value = 73.5, min = 1, step = 1)
    ),
    conditionalPanel(
      condition = "input.modo_prior == 'historico'",
      numericInput("def_hist", "Unidades defectuosas observadas:", value = 2, min = 0, step = 1),
      numericInput("insp_hist", "Total unidades inspeccionadas:", value = 120, min = 10, step = 10)
    ),
    conditionalPanel(
      condition = "input.modo_prior == 'cpk'",
      selectInput(
        "nivel_cpk", "Clasificación histórica del proveedor:",
        choices = c(
          "Bajo (Cpk < 1.33 — Media ~4%)" = "bajo",
          "Medio (1.33 <= Cpk < 1.67 — Media ~2%)" = "medio",
          "Alto (Cpk >= 1.67 — Media ~1%)" = "alto"
        ),
        selected = "medio"
      )
    )
  ),
  
  navset_card_underline(
    nav_panel(
      "Resumen y Curvas OC",
      layout_columns(
        fill = FALSE,
        value_box(
          title = "Plan Clásico (n, c)",
          value = textOutput("kpi_clasico"),
          showcase = bs_icon("box-seam"),
          theme = "primary"
        ),
        value_box(
          title = "Plan Bayesiano (n, c)",
          value = textOutput("kpi_bayes"),
          showcase = bs_icon("shield-check"),
          theme = "success"
        ),
        value_box(
          title = "Ahorro en Muestreo",
          value = textOutput("kpi_ahorro"),
          showcase = bs_icon("graph-down-arrow"),
          theme = "info"
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Contraste de Curvas de Operación"),
        plotOutput("plot_oc", height = "460px")
      ),
      card(
        card_header("Tabla Comparativa de Desempeño"),
        tableOutput("tabla_comp")
      )
    ),
    
    nav_panel(
      "Perfil del Proveedor (A Priori)",
      card(
        full_screen = TRUE,
        card_header("Distribución Beta del Proveedor"),
        plotOutput("plot_prior", height = "460px")
      ),
      card(
        card_header("Resumen Probabilístico Histórico"),
        tableOutput("tabla_prior")
      )
    ),
    
    nav_panel(
      "Detalles y Teoría",
      withMathJax(),
      card(
        card_header("Fundamento Metodológico"),
        p("Esta herramienta contrasta el diseño frecuentista tradicional de dos puntos frente a un enfoque Bayesiano Beta-Binomial que capitaliza el desempeño histórico del proveedor."),
        h5("1. Enfoque Clásico (Frecuentista)"),
        p("Busca el menor tamaño de muestra \\(n\\) y número de aceptación \\(c\\) tales que:"),
        p("$$1 - P_a(\\text{AQL}) \\le \\alpha \\quad \\text{y} \\quad P_a(\\text{RQL}) \\le \\beta$$"),
        h5("2. Enfoque Bayesiano (Riesgo Promedio Condicional)"),
        p("Modela la proporción de defectuosos del proveedor como una variable aleatoria \\(p \\sim \\text{Beta}(a, b)\\) y controla los riesgos esperados condicionales sobre las regiones de calidad aceptable y de rechazo:"),
        p("$$\\alpha_B(n,c) = \\frac{\\int_0^{\\text{AQL}} (1 - P_a(p))\\, f(p)\\, dp}{\\int_0^{\\text{AQL}} f(p)\\, dp} \\le \\alpha, \\qquad \\beta_B(n,c) = \\frac{\\int_{\\text{RQL}}^{1} P_a(p)\\, f(p)\\, dp}{\\int_{\\text{RQL}}^{1} f(p)\\, dp} \\le \\beta$$"),
        p("La evaluación se ejecuta mediante la forma cerrada exacta con funciones Beta incompletas, garantizando estabilidad numérica y respuesta instantánea.")
      )
    )
  )
)

server <- function(input, output, session) {
  
  params_beta <- reactive({
    obtener_parametros_beta(
      modo      = input$modo_prior,
      a_manual  = input$a_param,
      b_manual  = input$b_param,
      def_hist  = input$def_hist,
      insp_hist = input$insp_hist,
      nivel_cpk = input$nivel_cpk
    )
  })
  
  resultados <- reactive({
    validate(
      need(input$aql < input$rql, "El AQL debe ser estrictamente menor que el RQL.")
    )
    pb <- params_beta()
    validate(
      need(!is.na(pb$a) && !is.na(pb$b) && pb$a > 0 && pb$b > 0, "Los parámetros a y b deben ser mayores que 0.")
    )
    
    plan_c <- calcular_plan_clasico(input$aql, input$rql, input$alpha, input$beta_r)
    validate(need(plan_c$encontrado, plan_c$mensaje))
    
    plan_b <- calcular_plan_bayesiano(input$aql, input$rql, input$alpha, input$beta_r, pb$a, pb$b)
    validate(need(plan_b$encontrado, plan_b$mensaje))
    
    list(clasico = plan_c, bayesiano = plan_b, prior = pb)
  })
  
  output$kpi_clasico <- renderText({
    res <- resultados()$clasico
    sprintf("n = %d, c = %d", res$n, res$c)
  })
  
  output$kpi_bayes <- renderText({
    res <- resultados()$bayesiano
    sprintf("n = %d, c = %d", res$n, res$c)
  })
  
  output$kpi_ahorro <- renderText({
    r <- resultados()
    diff_n <- r$clasico$n - r$bayesiano$n
    pct <- (diff_n / r$clasico$n) * 100
    sprintf("%+.1f%% (%+d uds.)", pct, diff_n)
  })
  
  output$plot_oc <- renderPlot({
    r <- resultados()
    graficar_curvas_oc(r$clasico, r$bayesiano, input$aql, input$rql, input$alpha, input$beta_r)
  })
  
  output$tabla_comp <- renderTable({
    r <- resultados()
    data.frame(
      Enfoque = c("Clásico (Frecuentista)", "Bayesiano (Beta-Binomial)"),
      `Tamaño de muestra (n)` = c(r$clasico$n, r$bayesiano$n),
      `Número de aceptación (c)` = c(r$clasico$c, r$bayesiano$c),
      `Riesgo Productor` = sprintf("%.2f%%", c(r$clasico$riesgo_prod, r$bayesiano$riesgo_prod) * 100),
      `Riesgo Consumidor` = sprintf("%.2f%%", c(r$clasico$riesgo_cons, r$bayesiano$riesgo_cons) * 100),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, width = "100%")
  
  output$plot_prior <- renderPlot({
    pb <- params_beta()
    validate(need(input$aql < input$rql, "El AQL debe ser menor que el RQL."))
    graficar_prior_beta(pb$a, pb$b, input$aql, input$rql)
  })
  
  output$tabla_prior <- renderTable({
    pb <- params_beta()
    media <- pb$a / (pb$a + pb$b)
    desv  <- sqrt((pb$a * pb$b) / ((pb$a + pb$b)^2 * (pb$a + pb$b + 1)))
    p_aql <- stats::pbeta(input$aql, pb$a, pb$b)
    p_rql <- 1 - stats::pbeta(input$rql, pb$a, pb$b)
    p_ind <- max(0, 1 - p_aql - p_rql)
    
    data.frame(
      Indicador = c(
        "Parámetros efectivos Beta(a, b)",
        "Tasa esperada de defectuosos (Media)",
        "Desviación estándar histórica",
        "Probabilidad de lote aceptable (p <= AQL)",
        "Probabilidad en zona de indiferencia",
        "Probabilidad de lote rechazable (p >= RQL)"
      ),
      Valor = c(
        sprintf("a = %.2f, b = %.2f", pb$a, pb$b),
        sprintf("%.2f%%", media * 100),
        sprintf("%.2f%%", desv * 100),
        sprintf("%.2f%%", p_aql * 100),
        sprintf("%.2f%%", p_ind * 100),
        sprintf("%.2f%%", p_rql * 100)
      ),
      check.names = FALSE
    )
  }, striped = TRUE, width = "100%")
}

shinyApp(ui = ui, server = server)
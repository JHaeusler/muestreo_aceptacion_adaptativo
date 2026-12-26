# app.R
library(shiny)
library(bslib)
library(bsicons)
library(ggplot2)
library(scales)
library(readxl)
library(pdftools)
library(tesseract)

ui <- page_sidebar(
  title = "Muestreo de Aceptación Hipergeométrico: Clásico vs. Bayesiano",
  fillable = FALSE,
  theme = bs_theme(
    bootswatch = "flatly",
    primary = "#2c3e50",
    secondary = "#18bc9c",
    font_scale = 0.85
  ),
  
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),
  
  sidebar = sidebar(
    width = 350,
    h5("1. Parámetros del Lote y Riesgos"),
    numericInput("N_lote", "Tamaño del lote (N):", value = 1000, min = 20, max = 50000, step = 100),
    sliderInput("aql", "AQL (Calidad Aceptable):",
                min = 0.005, max = 0.10, value = 0.01, step = 0.005),
    sliderInput("ltpd", "LTPD (Calidad Límite de Rechazo):",
                min = 0.02, max = 0.25, value = 0.08, step = 0.005),
    sliderInput("alpha", "Riesgo del Productor (α):",
                min = 0.01, max = 0.15, value = 0.05, step = 0.01),
    sliderInput("beta_r", "Riesgo del Consumidor (β):",
                min = 0.01, max = 0.25, value = 0.10, step = 0.01),
    
    hr(),
    h5("2. Fuente de Información A Priori"),
    radioButtons(
      "fuente_prior",
      "Método de estimación de Beta(a, b):",
      choices = c(
        "Conocimiento de expertos (Cook, 2010)" = "cook",
        "Datos históricos de inspecciones (TTB, 2025)" = "ttb"
      ),
      selected = "cook"
    ),
    
    # ==========================================================================
    # RAMA 1: COOK (2010) — ELICITACIÓN POR PERCENTILES
    # ==========================================================================
    conditionalPanel(
      condition = "input.fuente_prior == 'cook'",
      selectInput(
        "perfil_cook",
        "Precargar perfil de referencia (opcional):",
        choices = c(
          "Personalizado (ingresar percentiles)" = "custom",
          "Excelente (p1=0.95, p2=0.9999)"       = "Excelente",
          "Bueno (p1=0.75, p2=0.95)"             = "Bueno",
          "Regular (p1=0.50, p2=0.90)"           = "Regular",
          "Malo (p1=0.25, p2=0.75)"              = "Malo",
          "Muy Malo (p1=0.10, p2=0.60)"          = "Muy Malo",
          "ZI_90 (p1=0.05, p2=0.95)"             = "ZI_90",
          "ZI_98 (p1=0.01, p2=0.99)"             = "ZI_98"
        ),
        selected = "Bueno"
      ),
      checkboxInput("vincular_aql_ltpd", "Fijar x₁ = AQL y x₂ = LTPD", value = TRUE),
      
      # Controles visibles de los dos percentiles
      tags$strong("Percentil inferior: P(p ≤ x₁) = p₁"),
      layout_columns(
        col_widths = c(6, 6),
        numericInput("cook_x1", "Valor x₁:", value = 0.01, min = 0.0001, max = 0.98, step = 0.005),
        numericInput("cook_p1", "Probabilidad p₁:", value = 0.75, min = 0.0001, max = 0.999, step = 0.05)
      ),
      tags$strong("Percentil superior: P(p ≤ x₂) = p₂"),
      layout_columns(
        col_widths = c(6, 6),
        numericInput("cook_x2", "Valor x₂:", value = 0.08, min = 0.001, max = 0.999, step = 0.005),
        numericInput("cook_p2", "Probabilidad p₂:", value = 0.95, min = 0.001, max = 0.9999, step = 0.01)
      )
    ),
    
    # ==========================================================================
    # RAMA 2: TTB (2025) — BUSCADOR DE ARCHIVOS (EXCEL / CSV / PDF + OCR)
    # ==========================================================================
    conditionalPanel(
      condition = "input.fuente_prior == 'ttb'",
      fileInput(
        "archivo_datos",
        "Cargar registros (Excel, CSV o PDF):",
        buttonLabel = "Buscar...",
        placeholder = "Ningún archivo seleccionado",
        accept = c(".xlsx", ".xls", ".csv", ".txt", ".pdf")
      ),
      
      # Controles dinámicos según el tipo de archivo cargado (Excel/CSV o PDF/OCR)
      uiOutput("controles_archivo_ttb"),
      
      # Hiperparámetros de la previa bivariada TTB (2025)
      tags$strong("Hiperparámetros TTB φ = (a₀, b₀, c₀, d₀)"),
      layout_columns(
        col_widths = c(6, 6),
        numericInput("ttb_a0", "a₀:", value = 2, min = 0.1, step = 0.5),
        numericInput("ttb_b0", "b₀:", value = 2, min = 0.1, step = 0.5)
      ),
      layout_columns(
        col_widths = c(6, 6),
        numericInput("ttb_c0", "c₀:", value = 2, min = 0.1, step = 0.5),
        numericInput("ttb_d0", "d₀:", value = 2, min = 0.1, step = 0.5)
      ),
      
      actionButton(
        "btn_correr_ttb",
        "Estimar Beta(a, b) con MCMC TTB",
        class = "btn-success w-100 mt-1",
        icon = icon("play")
      )
    )
  ),
  
  navset_card_underline(
    nav_panel(
      "Resumen y Curvas OC",
      layout_columns(
        fill = FALSE,
        value_box(
          title = "Plan Clásico Hipergeométrico",
          value = textOutput("kpi_clasico"),
          showcase = bs_icon("box-seam"),
          theme = "primary"
        ),
        value_box(
          title = "Plan Bayesiano Hipergeométrico",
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
        card_header("Contraste de Curvas de Operación (OC)"),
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
        card_header("Distribución Beta(a, b) Estimada"),
        plotOutput("plot_prior", height = "420px")
      ),
      card(
        card_header("Resumen de Estimación A Priori"),
        tableOutput("tabla_prior")
      ),
      uiOutput("bloque_diagnostico_ttb")
    ),
    
    nav_panel(
      "Detalles y Teoría",
      withMathJax(),
      card(
        card_header("Fundamento Metodológico"),
        h5("1. Muestreo Hipergeométrico en Lote Finito (N)"),
        p("Dado un lote finito de tamaño \\(N\\) con \\(D\\) unidades defectuosas, la probabilidad de aceptar el lote al inspeccionar \\(n\\) unidades sin reemplazo y aceptar con hasta \\(c\\) defectuosas es:"),
        p("$$P_a(D) = \\sum_{x=0}^{c} \\frac{\\binom{D}{x}\\binom{N-D}{n-x}}{\\binom{N}{n}}$$"),
        h5("2. Elicitación por Percentiles — Cook (2010)"),
        p("Cuando no existen registros históricos \\(\\hat{p}\\), los parámetros \\((a, b)\\) de \\(\\text{Beta}(a, b)\\) se calculan satisfaciendo dos condiciones de percentiles \\(P(p \\le x_1) = p_1\\) y \\(P(p \\le x_2) = p_2\\):"),
        p("$$\\min_{a,b > 0} \\; \\left[F_{\\text{Beta}}(x_1; a, b) - p_1\\right]^2 + \\left[F_{\\text{Beta}}(x_2; a, b) - p_2\\right]^2$$"),
        h5("3. Estimación Con Datos — TTB (2025)"),
        p("A partir de registros históricos \\(\\hat{p}_1, \\dots, \\hat{p}_m\\) cargados desde Excel, CSV o PDF (texto nativo / OCR), se estiman \\((a, b)\\) mediante MCMC (Metropolis-Hastings) con la previa bivariada de Torres Ome, Tovar Cuevas y Bran Cardona (2025):"),
        p("$$f(a, b \\mid \\phi) \\propto a^{a_0 - 1} b^{b_0 - 1} (a + b)^{d_0 - (a_0 + b_0)} (a + b + 1)^{-(c_0 + d_0)}$$")
      )
    )
  )
)

server <- function(input, output, session) {
  
  # ============================================================================
  # A. SINCRONIZACIÓN DE PERCENTILES EN COOK (2010)
  # ============================================================================
  observeEvent(list(input$aql, input$ltpd, input$vincular_aql_ltpd), {
    if (isTRUE(input$vincular_aql_ltpd)) {
      updateNumericInput(session, "cook_x1", value = input$aql)
      updateNumericInput(session, "cook_x2", value = input$ltpd)
    }
  })
  
  observeEvent(input$perfil_cook, {
    if (input$perfil_cook != "custom") {
      perf <- perfiles_cook[[input$perfil_cook]]
      updateNumericInput(session, "cook_p1", value = unname(perf["p1"]))
      updateNumericInput(session, "cook_p2", value = unname(1 - perf["p2_cola"]))
    }
  })
  
  # ============================================================================
  # B. LECTURA DE ARCHIVOS (EXCEL / CSV / PDF + OCR) PARA TTB (2025)
  # ============================================================================
  info_archivo <- reactive({
    req(input$archivo_datos)
    ruta <- input$archivo_datos$datapath
    nombre <- input$archivo_datos$name
    ext <- tolower(tools::file_ext(nombre))
    list(ruta = ruta, nombre = nombre, ext = ext)
  })
  
  hojas_excel <- reactive({
    arch <- info_archivo()
    if (arch$ext %in% c("xlsx", "xls")) {
      return(readxl::excel_sheets(arch$ruta))
    }
    NULL
  })
  
  # Contenido leído del archivo
  lectura_archivo <- reactive({
    arch <- info_archivo()
    
    if (arch$ext %in% c("xlsx", "xls", "csv", "txt")) {
      hoja_sel <- if (!is.null(input$hoja_excel) && arch$ext %in% c("xlsx", "xls")) input$hoja_excel else 1
      return(leer_tabular_registros(arch$ruta, arch$ext, hoja = hoja_sel))
    }
    
    if (arch$ext == "pdf") {
      forzar <- isTRUE(input$forzar_ocr_pdf)
      withProgress(message = if (forzar) "Ejecutando OCR sobre el PDF..." else "Leyendo archivo PDF...", value = 0.4, {
        res <- leer_pdf_registros(arch$ruta, forzar_ocr = forzar)
        incProgress(0.6)
        return(res)
      })
    }
    
    NULL
  })
  
  # Controles dinámicos en el sidebar según el tipo de archivo cargado
  output$controles_archivo_ttb <- renderUI({
    if (is.null(input$archivo_datos)) {
      return(
        tags$div(
          class = "alert alert-info py-2 px-2 mb-2",
          style = "font-size: 0.78rem;",
          "Sube un archivo Excel (.xlsx/.xls), CSV o PDF (digital o escaneado con OCR) con los registros históricos de inspección."
        )
      )
    }
    
    arch <- info_archivo()
    lec <- lectura_archivo()
    req(!is.null(lec))
    
    if (lec$tipo == "tabular") {
      cols <- names(lec$df)
      tagList(
        if (arch$ext %in% c("xlsx", "xls")) {
          selectInput("hoja_excel", "Hoja de Excel:", choices = hojas_excel(), selected = input$hoja_excel)
        },
        radioButtons(
          "modo_col_tabla", "Estructura del archivo:",
          choices = c(
            "Columna directa de p̂" = "columna_p",
            "Calcular p̂ = Defectuosos / Muestra" = "d_sobre_n"
          ),
          selected = if (!is.null(input$modo_col_tabla)) input$modo_col_tabla else "columna_p"
        ),
        conditionalPanel(
          condition = "input.modo_col_tabla == 'columna_p'",
          selectInput("col_p_sel", "Columna con p̂:", choices = cols),
          checkboxInput("p_en_porcentaje", "Los valores están en porcentaje (ej. 2.5 = 2.5%)", value = FALSE)
        ),
        conditionalPanel(
          condition = "input.modo_col_tabla == 'd_sobre_n'",
          selectInput("col_d_sel", "Columna de defectuosos (d):", choices = cols),
          selectInput("col_n_sel", "Columna tamaño muestra (n):", choices = cols, selected = cols[min(2, length(cols))])
        ),
        uiOutput("resumen_lectura_archivo")
      )
    } else if (lec$tipo == "pdf") {
      vals_txt <- paste(round(lec$p_hat, 5), collapse = ", ")
      tagList(
        tags$div(
          class = "alert alert-secondary py-1 px-2 mb-2",
          style = "font-size: 0.78rem;",
          sprintf("PDF de %d pág. — Método: %s — Detectados: %d valores.",
                  lec$paginas, if (lec$uso_ocr) "OCR (escaneado)" else "Texto digital", length(lec$p_hat))
        ),
        checkboxInput("forzar_ocr_pdf", "Forzar lectura OCR (si el PDF es imagen/escaneado)", value = isTRUE(input$forzar_ocr_pdf)),
        textAreaInput(
          "p_hat_pdf_edit",
          "Proporciones p̂ extraídas (editable para limpiar ruido):",
          value = vals_txt,
          rows = 3
        )
      )
    }
  })
  
  # Vector final de p_hat extraído del archivo
  vector_p_hat_archivo <- reactive({
    req(input$archivo_datos)
    lec <- lectura_archivo()
    req(!is.null(lec))
    
    if (lec$tipo == "tabular") {
      modo <- if (!is.null(input$modo_col_tabla)) input$modo_col_tabla else "columna_p"
      return(extraer_p_hat_tabular(
        df = lec$df,
        modo = modo,
        col_p = input$col_p_sel,
        col_d = input$col_d_sel,
        col_n = input$col_n_sel,
        en_porcentaje = isTRUE(input$p_en_porcentaje)
      ))
    }
    
    if (lec$tipo == "pdf") {
      txt <- if (!is.null(input$p_hat_pdf_edit)) input$p_hat_pdf_edit else ""
      tokens <- unlist(strsplit(txt, "[,;\\s\\n]+"))
      tokens <- tokens[nzchar(tokens)]
      vals <- suppressWarnings(as.numeric(gsub(",", ".", tokens)))
      return(vals[!is.na(vals) & vals >= 0 & vals <= 1])
    }
    
    numeric(0)
  })
  
  output$resumen_lectura_archivo <- renderUI({
    vals <- vector_p_hat_archivo()
    if (length(vals) == 0) {
      return(tags$div(class = "text-danger mb-2", style = "font-size: 0.78rem;", "No se encontraron valores válidos de p̂ en [0, 1]."))
    }
    tags$div(
      class = "alert alert-success py-1 px-2 mb-2",
      style = "font-size: 0.78rem;",
      sprintf("Listo: %d observaciones válidas (media p̂ = %.2f%%).", length(vals), mean(vals) * 100)
    )
  })
  
  # ============================================================================
  # C. EJECUCIÓN DEL MCMC TTB (2025)
  # ============================================================================
  res_ttb <- reactiveVal(NULL)
  
  observeEvent(input$btn_correr_ttb, {
    if (is.null(input$archivo_datos)) {
      res_ttb(list(ok = FALSE, mensaje = "Primero debes cargar un archivo Excel, CSV o PDF con los datos históricos."))
      return()
    }
    datos <- vector_p_hat_archivo()
    phi <- c(input$ttb_a0, input$ttb_b0, input$ttb_c0, input$ttb_d0)
    withProgress(message = "Ejecutando MCMC (TTB 2025)...", value = 0.35, {
      est <- estimar_beta_ttb(datos_crudos = datos, phi = phi, n_samples = 3000, burn_in = 1000, thinning = 2)
      incProgress(0.65)
      res_ttb(est)
    })
  })
  
  # ============================================================================
  # D. PARÁMETROS EFECTIVOS BETA(a, b) Y CÁLCULO DE PLANES HIPERGEOMÉTRICOS
  # ============================================================================
  params_beta <- reactive({
    validate(
      need(!is.na(input$N_lote) && input$N_lote >= 20, "El tamaño de lote N debe ser al menos 20."),
      need(input$aql < input$ltpd, "El AQL debe ser estrictamente menor que el LTPD.")
    )
    
    if (input$fuente_prior == "cook") {
      x1 <- if (isTRUE(input$vincular_aql_ltpd)) input$aql else input$cook_x1
      x2 <- if (isTRUE(input$vincular_aql_ltpd)) input$ltpd else input$cook_x2
      p1 <- input$cook_p1
      p2 <- input$cook_p2
      
      validate(
        need(!is.na(x1) && !is.na(x2) && !is.na(p1) && !is.na(p2), "Completa todos los valores de los percentiles.")
      )
      
      est <- elicit_cook_beta(x1 = x1, p1 = p1, x2 = x2, p2 = p2)
      validate(need(est$ok, est$mensaje))
      
      etiq <- sprintf("Cook (2010) — Percentiles P(p ≤ %.3f)=%.3f, P(p ≤ %.3f)=%.4f", x1, p1, x2, p2)
      return(list(a = est$a, b = est$b, metodo = etiq, detalle = est))
    } else {
      est <- res_ttb()
      validate(need(!is.null(est), "Carga tu archivo (Excel, CSV o PDF) y haz clic en 'Estimar Beta(a, b) con MCMC TTB'."))
      validate(need(est$ok, est$mensaje))
      nombre_arch <- if (!is.null(input$archivo_datos)) input$archivo_datos$name else "Archivo"
      return(list(a = est$a, b = est$b, metodo = paste0("TTB (2025) — ", nombre_arch), detalle = est))
    }
  })
  
  resultados <- reactive({
    pb <- params_beta()
    N <- as.integer(input$N_lote)
    
    plan_c <- calcular_plan_clasico_hiper(N, input$aql, input$ltpd, input$alpha, input$beta_r)
    validate(need(plan_c$encontrado, plan_c$mensaje))
    
    plan_b <- calcular_plan_bayesiano_hiper(N, input$aql, input$ltpd, input$alpha, input$beta_r, pb$a, pb$b)
    validate(need(plan_b$encontrado, plan_b$mensaje))
    
    list(clasico = plan_c, bayesiano = plan_b, prior = pb, N = N)
  })
  
  # ============================================================================
  # E. SALIDAS (KPIs, GRÁFICOS Y TABLAS)
  # ============================================================================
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
    graficar_curvas_oc_hiper(r$clasico, r$bayesiano, r$N, input$aql, input$ltpd, input$alpha, input$beta_r)
  })
  
  output$tabla_comp <- renderTable({
    r <- resultados()
    data.frame(
      Enfoque = c("Clásico (Hipergeométrico)", "Bayesiano (Beta-Binomial-Hipergeométrico)"),
      `Lote (N)` = c(r$N, r$N),
      `Muestra (n)` = c(r$clasico$n, r$bayesiano$n),
      `Aceptación (c)` = c(r$clasico$c, r$bayesiano$c),
      `Riesgo Productor` = sprintf("%.2f%%", c(r$clasico$riesgo_prod, r$bayesiano$riesgo_prod) * 100),
      `Riesgo Consumidor` = sprintf("%.2f%%", c(r$clasico$riesgo_cons, r$bayesiano$riesgo_cons) * 100),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, width = "100%")
  
  output$plot_prior <- renderPlot({
    pb <- params_beta()
    graficar_prior_beta(pb$a, pb$b, input$aql, input$ltpd)
  })
  
  output$tabla_prior <- renderTable({
    pb <- params_beta()
    media <- pb$a / (pb$a + pb$b)
    desv  <- sqrt((pb$a * pb$b) / ((pb$a + pb$b)^2 * (pb$a + pb$b + 1)))
    p_aql <- stats::pbeta(input$aql, pb$a, pb$b)
    p_ltpd <- 1 - stats::pbeta(input$ltpd, pb$a, pb$b)
    p_ind <- max(0, 1 - p_aql - p_ltpd)
    
    filas_ind <- c(
      "Método de estimación",
      "Parámetros estimados Beta(a, b)",
      "Media esperada de defectuosos E[p]",
      "Desviación estándar histórica",
      "Probabilidad P(p <= AQL)",
      "Probabilidad en Zona de Indiferencia",
      "Probabilidad P(p >= LTPD)"
    )
    filas_val <- c(
      pb$metodo,
      sprintf("a = %.4f,  b = %.4f", pb$a, pb$b),
      sprintf("%.2f%%", media * 100),
      sprintf("%.2f%%", desv * 100),
      sprintf("%.2f%%", p_aql * 100),
      sprintf("%.2f%%", p_ind * 100),
      sprintf("%.2f%%", p_ltpd * 100)
    )
    
    if (input$fuente_prior == "ttb") {
      filas_ind <- c(filas_ind, "Observaciones p̂ usadas", "Tasa de aceptación MCMC")
      filas_val <- c(
        filas_val,
        as.character(pb$detalle$n_obs),
        sprintf("%.1f%%", pb$detalle$tasa_aceptacion * 100)
      )
    }
    
    data.frame(Indicador = filas_ind, Valor = filas_val, check.names = FALSE)
  }, striped = TRUE, width = "100%")
  
  output$bloque_diagnostico_ttb <- renderUI({
    req(input$fuente_prior == "ttb")
    est <- res_ttb()
    req(!is.null(est), est$ok)
    card(
      full_screen = TRUE,
      card_header("Diagnóstico de Cadenas MCMC — TTB (2025)"),
      plotOutput("plot_trazas_ttb", height = "300px")
    )
  })
  
  output$plot_trazas_ttb <- renderPlot({
    est <- res_ttb()
    req(!is.null(est), est$ok)
    graficar_trazas_ttb(est$cadena)
  })
}

shinyApp(ui = ui, server = server)
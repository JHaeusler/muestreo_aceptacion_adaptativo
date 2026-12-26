# R/motor_estadistico.R
# Motor de cálculo para muestreo de aceptación: Clásico (Binomial) vs. Bayesiano (Beta-Binomial)

# 1. Plan Clásico Frecuentista (Exacto Binomial)
calcular_plan_clasico <- function(aql, rql, alpha, beta_r, n_max = 1500) {
  for (n in 1:n_max) {
    c_val <- stats::qbinom(1 - alpha, size = n, prob = aql)
    while (c_val < n && stats::pbinom(c_val, size = n, prob = aql) < 1 - alpha - 1e-12) {
      c_val <- c_val + 1
    }
    riesgo_cons <- stats::pbinom(c_val, size = n, prob = rql)
    if (riesgo_cons <= beta_r + 1e-12) {
      riesgo_prod <- 1 - stats::pbinom(c_val, size = n, prob = aql)
      return(list(
        encontrado = TRUE,
        n = n,
        c = c_val,
        riesgo_prod = riesgo_prod,
        riesgo_cons = riesgo_cons
      ))
    }
  }
  list(encontrado = FALSE, mensaje = "No se encontró plan clásico en el rango n <= 1500.")
}

# 2. Integral analítica exacta: \int_u^v P_a(p; n, c) * f_Beta(p; a, b) dp
integral_pa_beta <- function(n, c_val, a, b, u, v) {
  x <- 0:c_val
  log_w <- lchoose(n, x) + lbeta(a + x, b + n - x) - lbeta(a, b)
  w <- exp(log_w)
  sum(w * (stats::pbeta(v, a + x, b + n - x) - stats::pbeta(u, a + x, b + n - x)))
}

# 3. Plan Bayesiano (Riesgos Promedio Condicionales con a priori Beta(a, b))
calcular_plan_bayesiano <- function(aql, rql, alpha, beta_r, a, b, n_max = 1500) {
  p_bueno <- stats::pbeta(aql, a, b)
  p_malo  <- 1 - stats::pbeta(rql, a, b)
  
  if (p_bueno < 1e-10 || p_malo < 1e-10) {
    return(list(
      encontrado = FALSE,
      mensaje = "La distribución a priori concentra casi 0% de probabilidad en la zona AQL o RQL. Ajusta los parámetros (a, b)."
    ))
  }
  
  for (n in 1:n_max) {
    for (c_val in 0:n) {
      # Riesgo esperado del consumidor condicional a lote malo (p >= RQL)
      riesgo_cons <- integral_pa_beta(n, c_val, a, b, rql, 1) / p_malo
      if (riesgo_cons > beta_r + 1e-12) {
        break # Al aumentar c, el riesgo del consumidor solo crece
      }
      
      # Riesgo esperado del productor condicional a lote bueno (p <= AQL)
      acc_bueno <- integral_pa_beta(n, c_val, a, b, 0, aql)
      riesgo_prod <- 1 - (acc_bueno / p_bueno)
      
      if (riesgo_prod <= alpha + 1e-12) {
        return(list(
          encontrado = TRUE,
          n = n,
          c = c_val,
          riesgo_prod = riesgo_prod,
          riesgo_cons = riesgo_cons,
          p_bueno = p_bueno,
          p_malo = p_malo
        ))
      }
    }
  }
  list(encontrado = FALSE, mensaje = "No se encontró plan bayesiano en el rango n <= 1500.")
}

# 4. Asistente de conversión según fuente de información (Expertos vs. Datos de inspecciones)
obtener_parametros_beta <- function(fuente, metodo_experto, metodo_datos,
                                    a_manual, b_manual, nivel_cpk,
                                    def_hist, insp_hist) {
  if (fuente == "expertos") {
    if (metodo_experto == "manual") {
      return(list(a = a_manual, b = b_manual, origen = "Conocimiento de expertos (parámetros directos)"))
    }
    if (metodo_experto == "cpk") {
      params <- switch(
        nivel_cpk,
        "bajo"  = list(a = 2,   b = 48),
        "medio" = list(a = 1.5, b = 73.5),
        "alto"  = list(a = 1,   b = 99),
        list(a = 1.5, b = 73.5)
      )
      params$origen <- "Conocimiento de expertos (nivel de confianza Cpk)"
      return(params)
    }
  }
  
  if (fuente == "datos") {
    if (metodo_datos == "acumulado") {
      return(list(
        a = 1 + def_hist,
        b = 1 + max(0, insp_hist - def_hist),
        origen = "Datos de inspecciones (conteo acumulado)"
      ))
    }
  }
  
  list(a = 1.5, b = 73.5, origen = "Por defecto")
}
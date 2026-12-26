# R/motor_estadistico.R
# Motor de muestreo de aceptación Hipergeométrico (Clásico vs. Bayesiano)
# Elicitación sin datos: Cook (2010) | Estimación con datos: TTB (2025)

# ==============================================================================
# 1. ELICITACIÓN SIN DATOS: MÉTODO DE COOK (2010)
# ==============================================================================
perfiles_cook <- list(
  "Excelente" = c(p1 = 0.95, p2_cola = 1e-4),
  "Bueno"     = c(p1 = 0.75, p2_cola = 0.05),
  "Regular"   = c(p1 = 0.50, p2_cola = 0.10),
  "Malo"      = c(p1 = 0.25, p2_cola = 0.25),
  "Muy Malo"  = c(p1 = 0.10, p2_cola = 0.40),
  "ZI_90"     = c(p1 = 0.05, p2_cola = 0.05),
  "ZI_98"     = c(p1 = 0.01, p2_cola = 0.01)
)

elicit_cook_beta <- function(x1, p1, x2, p2) {
  if (x1 <= 0 || x2 >= 1 || x1 >= x2) {
    return(list(ok = FALSE, mensaje = "Se requiere 0 < x1 < x2 < 1."))
  }
  if (p1 <= 0 || p2 >= 1 || p1 >= p2) {
    return(list(ok = FALSE, mensaje = "Los cuantiles deben cumplir 0 < p1 < p2 < 1."))
  }
  
  obj <- function(theta) {
    a <- exp(theta[1])
    b <- exp(theta[2])
    (stats::pbeta(x1, a, b) - p1)^2 + (stats::pbeta(x2, a, b) - p2)^2
  }
  
  inicios <- list(log(c(1, 20)), log(c(2, 50)), log(c(0.5, 5)), log(c(5, 100)))
  mejor <- NULL
  for (ini in inicios) {
    res <- stats::optim(
      par = ini, fn = obj, method = "Nelder-Mead",
      control = list(maxit = 5000, reltol = 1e-13)
    )
    if (is.null(mejor) || res$value < mejor$value) {
      mejor <- res
    }
  }
  
  a_est <- exp(mejor$par[1])
  b_est <- exp(mejor$par[2])
  
  list(
    ok = TRUE,
    a = a_est,
    b = b_est,
    error_ajuste = mejor$value,
    p1_logrado = stats::pbeta(x1, a_est, b_est),
    p2_logrado = stats::pbeta(x2, a_est, b_est)
  )
}

# ==============================================================================
# 2. ESTIMACIÓN CON DATOS: MCMC CON A PRIORI BIVARIADA TTB (2025)
# ==============================================================================
valores_iniciales_mom <- function(x_data) {
  m <- mean(x_data)
  v <- stats::var(x_data)
  if (is.na(v) || v <= 0) return(c(1, 10))
  k <- (m * (1 - m) / v) - 1
  a0 <- m * k
  b0 <- (1 - m) * k
  if (is.na(a0) || is.na(b0) || a0 <= 0 || b0 <= 0) return(c(1, 10))
  c(a0, b0)
}

log_post_ttb <- function(params, x_data, phi) {
  a <- params[1]
  b <- params[2]
  if (a <= 0 || b <= 0 || a > 1e4 || b > 1e4) return(-Inf)
  
  n <- length(x_data)
  log_lik <- n * (lgamma(a + b) - lgamma(a) - lgamma(b)) +
    (a - 1) * sum(log(x_data)) + (b - 1) * sum(log(1 - x_data))
  
  a0 <- phi[1]; b0 <- phi[2]; c0 <- phi[3]; d0 <- phi[4]
  log_prior <- (a0 - 1) * log(a) + (b0 - 1) * log(b) +
    (d0 - (a0 + b0)) * log(a + b) - (c0 + d0) * log(a + b + 1)
  
  log_lik + log_prior
}

estimar_beta_ttb <- function(datos_crudos, phi = c(2, 2, 2, 2),
                             n_samples = 3000, burn_in = 1000, thinning = 2,
                             sdlog = 0.25, semilla = 123) {
  x_limpio <- as.numeric(stats::na.omit(datos_crudos))
  if (length(x_limpio) < 3) {
    return(list(ok = FALSE, mensaje = "Ingresa al menos 3 proporciones históricas (p̂) entre 0 y 1."))
  }
  if (any(x_limpio < 0 | x_limpio > 1)) {
    return(list(ok = FALSE, mensaje = "Todas las proporciones históricas p̂ deben estar entre 0 y 1."))
  }
  
  x_data <- pmax(pmin(x_limpio, 1 - 1e-5), 1e-5)
  set.seed(semilla)
  
  curr <- valores_iniciales_mom(x_data)
  curr_lp <- log_post_ttb(curr, x_data, phi)
  
  total_iter <- burn_in + n_samples * thinning
  cadena <- matrix(NA_real_, nrow = n_samples, ncol = 2)
  aceptados <- 0L
  
  for (i in seq_len(total_iter)) {
    prop <- stats::rlnorm(2, meanlog = log(curr), sdlog = sdlog)
    prop_lp <- log_post_ttb(prop, x_data, phi)
    
    log_q_ratio <- sum(log(prop) - log(curr))
    log_r <- (prop_lp - curr_lp) + log_q_ratio
    
    if (!is.na(log_r) && !is.nan(log_r) && log(stats::runif(1)) < min(0, log_r)) {
      curr <- prop
      curr_lp <- prop_lp
      aceptados <- aceptados + 1L
    }
    
    if (i > burn_in && ((i - burn_in) %% thinning == 0L)) {
      cadena[(i - burn_in) / thinning, ] <- curr
    }
  }
  
  colnames(cadena) <- c("a", "b")
  list(
    ok = TRUE,
    a = mean(cadena[, 1]),
    b = mean(cadena[, 2]),
    tasa_aceptacion = aceptados / total_iter,
    n_obs = length(x_data),
    media_muestral = mean(x_data),
    cadena = cadena
  )
}

# ==============================================================================
# 3. PLAN CLÁSICO HIPERGEOMÉTRICO (LOTE FINITO N)
# ==============================================================================
calcular_plan_clasico_hiper <- function(N, aql, ltpd, alpha, beta_r) {
  N <- as.integer(N)
  D0 <- as.integer(round(N * aql))
  D1 <- as.integer(round(N * ltpd))
  
  if (D0 >= D1) {
    return(list(encontrado = FALSE, mensaje = "Para este N, round(N*AQL) >= round(N*LTPD). Aumenta N o separa AQL y LTPD."))
  }
  
  for (n in seq_len(N)) {
    c_max <- min(n, D0)
    pa_0_vec <- stats::phyper(0:c_max, m = D0, n = N - D0, k = n)
    idx <- which(1 - pa_0_vec <= alpha + 1e-12)
    if (length(idx) == 0L) next
    
    c_val <- idx[1] - 1L
    riesgo_cons <- stats::phyper(c_val, m = D1, n = N - D1, k = n)
    
    if (riesgo_cons <= beta_r + 1e-12) {
      riesgo_prod <- 1 - pa_0_vec[idx[1]]
      return(list(
        encontrado = TRUE,
        N = N, n = n, c = c_val,
        D0 = D0, D1 = D1,
        riesgo_prod = riesgo_prod,
        riesgo_cons = riesgo_cons
      ))
    }
  }
  
  list(encontrado = FALSE, mensaje = "No existe plan hipergeométrico clásico que cumpla los riesgos para este N.")
}

# ==============================================================================
# 4. PLAN BAYESIANO BETA-BINOMIAL-HIPERGEOMÉTRICO (LOTE FINITO N)
# ==============================================================================
dbetabinom_vec <- function(k, N, a, b) {
  log_p <- lchoose(N, k) + lbeta(a + k, b + N - k) - lbeta(a, b)
  exp(log_p)
}

calcular_plan_bayesiano_hiper <- function(N, aql, ltpd, alpha, beta_r, a, b) {
  N <- as.integer(N)
  D0 <- as.integer(round(N * aql))
  D1 <- as.integer(round(N * ltpd))
  
  if (D0 >= D1) {
    return(list(encontrado = FALSE, mensaje = "Para este N, los defectuosos en AQL y LTPD coinciden."))
  }
  
  k_all <- 0:N
  pD <- dbetabinom_vec(k_all, N, a, b)
  
  idx_bueno <- which(k_all <= D0)
  idx_malo  <- which(k_all >= D1)
  
  p_bueno <- sum(pD[idx_bueno])
  p_malo  <- sum(pD[idx_malo])
  
  if (p_bueno < 1e-10 || p_malo < 1e-10) {
    return(list(
      encontrado = FALSE,
      mensaje = "La distribución a priori concentra casi 0% de masa en D <= D0 o D >= D1. Ajusta los percentiles o parámetros."
    ))
  }
  
  k_bueno <- k_all[idx_bueno]
  w_bueno <- pD[idx_bueno] / p_bueno
  
  k_malo <- k_all[idx_malo]
  w_malo <- pD[idx_malo] / p_malo
  
  for (n in seq_len(N)) {
    for (c_val in 0:min(n, D1)) {
      riesgo_cons <- sum(stats::phyper(c_val, m = k_malo, n = N - k_malo, k = n) * w_malo)
      if (riesgo_cons > beta_r + 1e-12) {
        break
      }
      
      riesgo_prod <- sum((1 - stats::phyper(c_val, m = k_bueno, n = N - k_bueno, k = n)) * w_bueno)
      
      if (riesgo_prod <= alpha + 1e-12) {
        return(list(
          encontrado = TRUE,
          N = N, n = n, c = c_val,
          D0 = D0, D1 = D1,
          riesgo_prod = riesgo_prod,
          riesgo_cons = riesgo_cons,
          p_bueno = p_bueno,
          p_malo = p_malo
        ))
      }
    }
  }
  
  list(encontrado = FALSE, mensaje = "No se encontró plan bayesiano hipergeométrico para este tamaño de lote N.")
}
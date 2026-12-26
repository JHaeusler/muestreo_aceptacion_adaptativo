# R/until_plots.R
library(ggplot2)
library(scales)

# Gráfico 1: Curvas OC Hipergeométricas (Clásico vs. Bayesiano)
graficar_curvas_oc_hiper <- function(plan_c, plan_b, N, aql, ltpd, alpha, beta_r) {
  D_max <- min(N, max(ceiling(N * ltpd * 2.2), ceiling(N * 0.12), 20L))
  D_seq <- 0:D_max
  p_seq <- D_seq / N
  
  df_oc <- rbind(
    data.frame(
      p = p_seq,
      Pa = stats::phyper(plan_c$c, m = D_seq, n = N - D_seq, k = plan_c$n),
      Plan = sprintf("Clásico Hipergeométrico (n=%d, c=%d)", plan_c$n, plan_c$c)
    ),
    data.frame(
      p = p_seq,
      Pa = stats::phyper(plan_b$c, m = D_seq, n = N - D_seq, k = plan_b$n),
      Plan = sprintf("Bayesiano Hipergeométrico (n=%d, c=%d)", plan_b$n, plan_b$c)
    )
  )
  
  ggplot(df_oc, aes(x = p, y = Pa, color = Plan, linetype = Plan)) +
    geom_line(linewidth = 1.1) +
    geom_vline(xintercept = aql, linetype = "dotted", color = "#1b7837", linewidth = 0.8) +
    geom_vline(xintercept = ltpd, linetype = "dotted", color = "#c51b7d", linewidth = 0.8) +
    geom_hline(yintercept = 1 - alpha, linetype = "dashed", color = "gray50", linewidth = 0.5) +
    geom_hline(yintercept = beta_r, linetype = "dashed", color = "gray50", linewidth = 0.5) +
    annotate("text", x = aql, y = 0.05, label = "AQL", color = "#1b7837", hjust = -0.2, fontface = "bold", size = 3) +
    annotate("text", x = ltpd, y = 0.05, label = "LTPD", color = "#c51b7d", hjust = -0.2, fontface = "bold", size = 3) +
    scale_x_continuous(labels = percent_format(accuracy = 0.5)) +
    scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
    scale_color_manual(values = c("#2c3e50", "#18bc9c")) +
    labs(
      title = sprintf("Curvas de Operación (OC) — Distribución Hipergeométrica (N = %d)", N),
      subtitle = "Probabilidad de aceptación del lote en función de la fracción defectuosa real (D/N)",
      x = "Proporción real de defectuosos en el lote (p = D/N)",
      y = "Probabilidad de aceptación P(Aceptar)",
      color = NULL,
      linetype = NULL
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "top")
}

# Gráfico 2: Distribución a priori Beta(a, b) del proveedor
graficar_prior_beta <- function(a, b, aql, ltpd) {
  q99 <- tryCatch(stats::qbeta(0.99, a, b), error = function(e) 0.20)
  p_max <- min(1, max(ltpd * 2.2, q99, 0.12))
  p_seq <- seq(1e-4, p_max, length.out = 400)
  
  dens <- stats::dbeta(p_seq, a, b)
  y_techo <- stats::quantile(dens[is.finite(dens)], 0.98, na.rm = TRUE)
  dens_plot <- pmin(dens, y_techo * 1.15)
  
  df_prior <- data.frame(
    p = p_seq,
    densidad = dens_plot,
    Zona = ifelse(
      p_seq <= aql, "Zona Aceptable (p <= AQL)",
      ifelse(p_seq >= ltpd, "Zona de Rechazo (p >= LTPD)", "Zona de Indiferencia")
    )
  )
  
  df_prior$Zona <- factor(
    df_prior$Zona,
    levels = c("Zona Aceptable (p <= AQL)", "Zona de Indiferencia", "Zona de Rechazo (p >= LTPD)")
  )
  
  media_p <- a / (a + b)
  
  ggplot(df_prior, aes(x = p, y = densidad, fill = Zona)) +
    geom_area(alpha = 0.75) +
    geom_line(color = "#2c3e50", linewidth = 0.7) +
    geom_vline(xintercept = media_p, linetype = "dashed", color = "#2c3e50", linewidth = 0.8) +
    annotate(
      "text", x = media_p, y = max(df_prior$densidad, na.rm = TRUE) * 0.90,
      label = sprintf("Media = %.2f%%", media_p * 100),
      hjust = -0.1, fontface = "bold", color = "#2c3e50", size = 3
    ) +
    scale_x_continuous(labels = percent_format(accuracy = 0.5)) +
    scale_fill_manual(values = c("#18bc9c", "#f39c12", "#e74c3c")) +
    labs(
      title = sprintf("Distribución A Priori Estimada: Beta(a = %.4f, b = %.4f)", a, b),
      subtitle = "Distribución sobre la fracción defectuosa del proveedor por zonas de calidad",
      x = "Proporción de defectuosos (p)",
      y = "Densidad de probabilidad",
      fill = NULL
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "top")
}

# Gráfico 3: Diagnóstico de trazas MCMC para TTB (2025)
graficar_trazas_ttb <- function(cadena) {
  n_it <- nrow(cadena)
  df_traza <- rbind(
    data.frame(Iteracion = seq_len(n_it), Valor = cadena[, 1], Parametro = "Parámetro a"),
    data.frame(Iteracion = seq_len(n_it), Valor = cadena[, 2], Parametro = "Parámetro b")
  )
  
  ggplot(df_traza, aes(x = Iteracion, y = Valor, color = Parametro)) +
    geom_line(alpha = 0.75, linewidth = 0.4) +
    facet_wrap(~Parametro, scales = "free_y", ncol = 2) +
    scale_color_manual(values = c("#2c3e50", "#18bc9c")) +
    labs(
      title = "Diagnóstico de Convergencia MCMC — A Priori Bivariada TTB (2025)",
      subtitle = "Trazas post burn-in de las cadenas generadas para (a, b)",
      x = "Iteración retenida",
      y = "Valor muestreado"
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "none")
}
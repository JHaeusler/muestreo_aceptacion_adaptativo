# R/utils_plots.R
library(ggplot2)
library(scales)

# Gráfico 1: Curvas Características de Operación (OC) Clásico vs. Bayesiano
graficar_curvas_oc <- function(plan_c, plan_b, aql, rql, alpha, beta_r) {
  p_max <- min(1, max(rql * 2.5, 0.12))
  p_seq <- seq(0, p_max, length.out = 300)
  
  df_oc <- rbind(
    data.frame(
      p = p_seq,
      Pa = stats::pbinom(plan_c$c, size = plan_c$n, prob = p_seq),
      Plan = sprintf("Clásico (n=%d, c=%d)", plan_c$n, plan_c$c)
    ),
    data.frame(
      p = p_seq,
      Pa = stats::pbinom(plan_b$c, size = plan_b$n, prob = p_seq),
      Plan = sprintf("Bayesiano (n=%d, c=%d)", plan_b$n, plan_b$c)
    )
  )
  
  ggplot(df_oc, aes(x = p, y = Pa, color = Plan, linetype = Plan)) +
    geom_line(linewidth = 1.2) +
    geom_vline(xintercept = aql, linetype = "dotted", color = "#1b7837", linewidth = 0.8) +
    geom_vline(xintercept = rql, linetype = "dotted", color = "#c51b7d", linewidth = 0.8) +
    geom_hline(yintercept = 1 - alpha, linetype = "dashed", color = "gray50", linewidth = 0.6) +
    geom_hline(yintercept = beta_r, linetype = "dashed", color = "gray50", linewidth = 0.6) +
    annotate("text", size = 3, x = aql, y = 0.05, label = "AQL", color = "#1b7837", hjust = -0.2, fontface = "bold") +
    annotate("text", size = 3, x = rql, y = 0.05, label = "RQL", color = "#c51b7d", hjust = -0.2, fontface = "bold") +
    scale_x_continuous(labels = percent_format(accuracy = 0.5)) +
    scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
    scale_color_manual(values = c("#2c3e50", "#18bc9c")) +
    labs(
      title = "Comparación de Curvas de Operación (OC)",
      subtitle = "Probabilidad de aceptación del lote en función de la proporción real de defectuosos (p)",
      x = "Proporción real de defectuosos (p)",
      y = "Probabilidad de aceptación P(Aceptar)",
      color = NULL,
      linetype = NULL
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "top")
}

# Gráfico 2: Distribución a priori del proveedor por zonas de calidad
graficar_prior_beta <- function(a, b, aql, rql) {
  p_max <- min(1, max(rql * 2.5, stats::qbeta(0.995, a, b), 0.12))
  p_seq <- seq(0.0001, p_max, length.out = 400)
  
  df_prior <- data.frame(
    p = p_seq,
    densidad = stats::dbeta(p_seq, a, b),
    Zona = ifelse(
      p_seq <= aql, "Zona Aceptable (p <= AQL)",
      ifelse(p_seq >= rql, "Zona de Rechazo (p >= RQL)", "Zona de Indiferencia")
    )
  )
  
  df_prior$Zona <- factor(
    df_prior$Zona,
    levels = c("Zona Aceptable (p <= AQL)", "Zona de Indiferencia", "Zona de Rechazo (p >= RQL)")
  )
  
  media_p <- a / (a + b)
  
  ggplot(df_prior, aes(x = p, y = densidad, fill = Zona)) +
    geom_area(alpha = 0.75) +
    geom_line(color = "#2c3e50", linewidth = 0.8) +
    geom_vline(xintercept = media_p, linetype = "dashed", color = "#2c3e50", linewidth = 0.9) +
    annotate(size = 3,
      "text",
      x = media_p,
      y = max(df_prior$densidad) * 0.92,
      label = sprintf("Media = %.2f%%", media_p * 100),
      hjust = -0.1,
      fontface = "bold",
      color = "#2c3e50"
    ) +
    scale_x_continuous(labels = percent_format(accuracy = 0.5)) +
    scale_fill_manual(values = c("#18bc9c", "#f39c12", "#e74c3c")) +
    labs(
      title = sprintf("Distribución A Priori del Proveedor: Beta(a = %.1f, b = %.1f)", a, b),
      subtitle = "Creencia histórica sobre la tasa de defectuosos del proveedor antes de inspeccionar el lote",
      x = "Proporción de defectuosos (p)",
      y = "Densidad de probabilidad",
      fill = NULL
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "top")
}
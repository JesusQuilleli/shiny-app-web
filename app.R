# ==============================================================================
# StatDecide — Asistente de Pruebas de Hipótesis para la Toma de Decisiones
# Autor: Jesús Quilelli (IUNAV)
# Descripción: Aplicación web interactiva en R Shiny con bslib y ggplot2 para
#              evaluar pruebas de hipótesis (Z proporción, Z media y t media)
#              y apoyar la toma de decisiones basada en evidencia estadística.
# ==============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(bsicons)

# ------------------------------------------------------------------------------
# 1. Catálogo de casos precargados
# ------------------------------------------------------------------------------
CASOS_EJEMPLO <- list(
  caso1 = list(
    etiqueta    = "Caso 1: Encuesta fiscal (Proporción, bilateral)",
    prueba      = "z_prop",
    alternativa = "two.sided",
    alpha       = "0.01",
    n           = 745,
    x           = 589,
    p0          = 0.75,
    contexto    = paste(
      "Una firma consultora afirma que el 75% de los contribuyentes aprueba la reforma fiscal.",
      "En una encuesta a 745 personas, 589 manifestaron estar a favor (α = 0.01, bilateral)."
    ),
    unidad      = "proporción de aprobación",
    accion_rechazar = "Ajustar las proyecciones y comunicar que el respaldo ciudadano difiere significativamente del 75% estimado.",
    accion_mantener = "Mantener el supuesto de referencia del 75% de aprobación; la diferencia observada puede deberse al azar muestral."
  ),
  caso2 = list(
    etiqueta    = "Caso 2: Precisión de polígrafo (Proporción, cola izq.)",
    prueba      = "z_prop",
    alternativa = "less",
    alpha       = "0.05",
    n           = 98,
    x           = 74,
    p0          = 0.80,
    contexto    = paste(
      "Se evalúa si la precisión de un sistema de polígrafo está por debajo del estándar mínimo del 80%.",
      "En 98 pruebas controladas se obtuvieron 74 aciertos (α = 0.05, cola izquierda)."
    ),
    unidad      = "tasa de precisión",
    accion_rechazar = "Suspender o recalibrar el protocolo del polígrafo, pues existe evidencia de que su precisión es inferior al 80%.",
    accion_mantener = "No existe evidencia estadística suficiente para afirmar que la precisión del polígrafo sea menor al 80%."
  ),
  caso3 = list(
    etiqueta    = "Caso 3: Conteo de glóbulos rojos (Media Z, cola izq.)",
    prueba      = "z_mean",
    alternativa = "less",
    alpha       = "0.01",
    n           = 50,
    xbar        = 5.23,
    sigma       = 0.54,
    mu0         = 5.40,
    contexto    = paste(
      "Un laboratorio clínico evalúa si el conteo medio de glóbulos rojos en un grupo (n = 50, x̄ = 5.23 millones/μL)",
      "es menor al valor de referencia poblacional μ₀ = 5.40 con σ conocida = 0.54 (α = 0.01, cola izquierda)."
    ),
    unidad      = "conteo medio (millones/μL)",
    accion_rechazar = "Activar alerta clínica: la media del grupo es significativamente inferior al umbral saludable de 5.40.",
    accion_mantener = "No hay evidencia suficiente al nivel α = 0.01 para concluir que la media clínica esté por debajo de 5.40."
  ),
  caso4 = list(
    etiqueta    = "Caso 4: Control de calidad / Lote piloto (Media t, bilateral)",
    prueba      = "t_mean",
    alternativa = "two.sided",
    alpha       = "0.05",
    n           = 20,
    xbar        = 493.8,
    s           = 9.5,
    mu0         = 500.0,
    contexto    = paste(
      "Una línea de envasado debe llenar paquetes con un peso medio objetivo de 500 g.",
      "En una muestra piloto de n = 20 unidades se registró x̄ = 493.8 g y s = 9.5 g (σ desconocida, α = 0.05, bilateral)."
    ),
    unidad      = "peso neto medio (g)",
    accion_rechazar = "Detener y recalibrar la llenadora de inmediato: el peso medio se desvía significativamente de los 500 g especificados.",
    accion_mantener = "Continuar la operación normal; el peso promedio observado es estadísticamente compatible con la meta de 500 g."
  ),
  personalizado = list(
    etiqueta = "Personalizado (ingresar datos propios)",
    contexto = "Modo libre: seleccione el tipo de prueba, ingrese sus propios datos muestrales y elija la hipótesis alternativa."
  )
)

# ------------------------------------------------------------------------------
# 2. Motor de cálculo estadístico (funciones puras y verificables)
# ------------------------------------------------------------------------------
evaluar_hipotesis <- function(prueba, alternativa, alpha, params) {
  stopifnot(prueba %in% c("z_prop", "z_mean", "t_mean"))
  stopifnot(alternativa %in% c("two.sided", "less", "greater"))

  conf_level <- 1 - alpha
  simbolo_alt <- switch(alternativa, two.sided = "≠", less = "<", greater = ">")
  simbolo_h0  <- switch(alternativa, two.sided = "=", less = "≥", greater = "≤")
  etiqueta_alt <- switch(
    alternativa,
    two.sided = "Bilateral (≠)",
    less      = "Cola izquierda (<)",
    greater   = "Cola derecha (>)"
  )

  if (prueba == "z_prop") {
    n  <- params$n
    x  <- params$x
    p0 <- params$p0

    estimador <- x / n
    se        <- sqrt(p0 * (1 - p0) / n)
    se_ic     <- sqrt(estimador * (1 - estimador) / n)
    stat      <- (estimador - p0) / se
    dist_tipo <- "normal"
    stat_nom  <- "Z"
    df        <- NA_real_

    z_ic  <- qnorm(1 - alpha / 2)
    ic_inf <- max(0, estimador - z_ic * se_ic)
    ic_sup <- min(1, estimador + z_ic * se_ic)

    if (alternativa == "two.sided") {
      crit      <- qnorm(1 - alpha / 2)
      crit_txt  <- sprintf("±%.4f", crit)
      p_value   <- 2 * pnorm(-abs(stat))
      rechazar  <- abs(stat) > crit
      regla_txt <- sprintf("|Z| = %.4f %s %.4f", abs(stat), ifelse(rechazar, ">", "≤"), crit)
    } else if (alternativa == "less") {
      crit      <- qnorm(alpha)
      crit_txt  <- sprintf("%.4f", crit)
      p_value   <- pnorm(stat)
      rechazar  <- stat < crit
      regla_txt <- sprintf("Z = %.4f %s %.4f", stat, ifelse(rechazar, "<", "≥"), crit)
    } else {
      crit      <- qnorm(1 - alpha)
      crit_txt  <- sprintf("%.4f", crit)
      p_value   <- pnorm(stat, lower.tail = FALSE)
      rechazar  <- stat > crit
      regla_txt <- sprintf("Z = %.4f %s %.4f", stat, ifelse(rechazar, ">", "≤"), crit)
    }

    h0_txt <- sprintf("H₀: p %s %.4f", simbolo_h0, p0)
    h1_txt <- sprintf("H₁: p %s %.4f", simbolo_alt, p0)

    np0   <- n * p0
    nq0   <- n * (1 - p0)
    supuesto_ok <- (np0 >= 5 && nq0 >= 5)
    supuesto_txt <- sprintf(
      "Normalidad aproximada: n·p₀ = %.2f y n·(1 − p₀) = %.2f (%s el criterio ≥ 5).",
      np0, nq0, ifelse(supuesto_ok, "cumple", "NO cumple")
    )

    prop_check <- tryCatch(
      suppressWarnings(prop.test(
        x = x, n = n, p = p0,
        alternative = alternativa,
        conf.level = conf_level,
        correct = FALSE
      )),
      error = function(e) NULL
    )

    param_nombre   <- "p (proporción)"
    param_hip      <- p0
    estimador_nom  <- "p̂ (proporción muestral)"
    formula_se     <- sprintf("SE = √[ p₀(1 − p₀) / n ] = √[ %.4f × %.4f / %d ] = %.6f", p0, 1 - p0, n, se)
    formula_stat   <- sprintf("Z = (p̂ − p₀) / SE = (%.6f − %.4f) / %.6f = %.4f", estimador, p0, se, stat)
    codigo_r       <- sprintf(
      paste(
        "# Prueba Z para una proporción (verificación reproducible en R)",
        "n <- %d; x <- %d; p0 <- %.4f; alpha <- %.2f",
        "p_hat <- x / n",
        "se <- sqrt(p0 * (1 - p0) / n)",
        "z_stat <- (p_hat - p0) / se",
        "prop.test(x = x, n = n, p = p0, alternative = \"%s\", conf.level = %.2f, correct = FALSE)",
        sep = "\n"
      ),
      n, x, p0, alpha, alternativa, conf_level
    )

  } else if (prueba == "z_mean") {
    n     <- params$n
    xbar  <- params$xbar
    sigma <- params$sigma
    mu0   <- params$mu0

    estimador <- xbar
    se        <- sigma / sqrt(n)
    stat      <- (xbar - mu0) / se
    dist_tipo <- "normal"
    stat_nom  <- "Z"
    df        <- NA_real_

    z_ic   <- qnorm(1 - alpha / 2)
    ic_inf <- xbar - z_ic * se
    ic_sup <- xbar + z_ic * se

    if (alternativa == "two.sided") {
      crit      <- qnorm(1 - alpha / 2)
      crit_txt  <- sprintf("±%.4f", crit)
      p_value   <- 2 * pnorm(-abs(stat))
      rechazar  <- abs(stat) > crit
      regla_txt <- sprintf("|Z| = %.4f %s %.4f", abs(stat), ifelse(rechazar, ">", "≤"), crit)
    } else if (alternativa == "less") {
      crit      <- qnorm(alpha)
      crit_txt  <- sprintf("%.4f", crit)
      p_value   <- pnorm(stat)
      rechazar  <- stat < crit
      regla_txt <- sprintf("Z = %.4f %s %.4f", stat, ifelse(rechazar, "<", "≥"), crit)
    } else {
      crit      <- qnorm(1 - alpha)
      crit_txt  <- sprintf("%.4f", crit)
      p_value   <- pnorm(stat, lower.tail = FALSE)
      rechazar  <- stat > crit
      regla_txt <- sprintf("Z = %.4f %s %.4f", stat, ifelse(rechazar, ">", "≤"), crit)
    }

    h0_txt <- sprintf("H₀: μ %s %.4f", simbolo_h0, mu0)
    h1_txt <- sprintf("H₁: μ %s %.4f", simbolo_alt, mu0)

    supuesto_ok <- (n >= 30)
    supuesto_txt <- if (supuesto_ok) {
      sprintf("Desviación poblacional σ = %.4f conocida y n = %d ≥ 30 (Teorema del Límite Central aplicable).", sigma, n)
    } else {
      sprintf("Desviación poblacional σ = %.4f conocida, pero n = %d < 30: se requiere asumir normalidad en la población.", sigma, n)
    }

    prop_check    <- NULL
    param_nombre  <- "μ (media poblacional)"
    param_hip     <- mu0
    estimador_nom <- "x̄ (media muestral)"
    formula_se    <- sprintf("SE = σ / √n = %.4f / √%d = %.6f", sigma, n, se)
    formula_stat  <- sprintf("Z = (x̄ − μ₀) / SE = (%.4f − %.4f) / %.6f = %.4f", xbar, mu0, se, stat)
    codigo_r      <- sprintf(
      paste(
        "# Prueba Z para la media con σ conocida (código reproducible en R)",
        "n <- %d; x_bar <- %.4f; sigma <- %.4f; mu0 <- %.4f; alpha <- %.2f",
        "se <- sigma / sqrt(n)",
        "z_stat <- (x_bar - mu0) / se",
        "p_value <- %s",
        "c(Z = z_stat, p_value = p_value)",
        sep = "\n"
      ),
      n, xbar, sigma, mu0, alpha,
      switch(
        alternativa,
        two.sided = "2 * pnorm(-abs(z_stat))",
        less      = "pnorm(z_stat)",
        greater   = "pnorm(z_stat, lower.tail = FALSE)"
      )
    )

  } else {
    # Prueba t para la media (sigma desconocida)
    n    <- params$n
    xbar <- params$xbar
    s    <- params$s
    mu0  <- params$mu0

    df        <- n - 1
    estimador <- xbar
    se        <- s / sqrt(n)
    stat      <- (xbar - mu0) / se
    dist_tipo <- "t"
    stat_nom  <- "t"

    t_ic   <- qt(1 - alpha / 2, df = df)
    ic_inf <- xbar - t_ic * se
    ic_sup <- xbar + t_ic * se

    if (alternativa == "two.sided") {
      crit      <- qt(1 - alpha / 2, df = df)
      crit_txt  <- sprintf("±%.4f", crit)
      p_value   <- 2 * pt(-abs(stat), df = df)
      rechazar  <- abs(stat) > crit
      regla_txt <- sprintf("|t| = %.4f %s %.4f", abs(stat), ifelse(rechazar, ">", "≤"), crit)
    } else if (alternativa == "less") {
      crit      <- qt(alpha, df = df)
      crit_txt  <- sprintf("%.4f", crit)
      p_value   <- pt(stat, df = df)
      rechazar  <- stat < crit
      regla_txt <- sprintf("t = %.4f %s %.4f", stat, ifelse(rechazar, "<", "≥"), crit)
    } else {
      crit      <- qt(1 - alpha, df = df)
      crit_txt  <- sprintf("%.4f", crit)
      p_value   <- pt(stat, df = df, lower.tail = FALSE)
      rechazar  <- stat > crit
      regla_txt <- sprintf("t = %.4f %s %.4f", stat, ifelse(rechazar, ">", "≤"), crit)
    }

    h0_txt <- sprintf("H₀: μ %s %.4f", simbolo_h0, mu0)
    h1_txt <- sprintf("H₁: μ %s %.4f", simbolo_alt, mu0)

    supuesto_ok <- (n >= 30)
    supuesto_txt <- if (supuesto_ok) {
      sprintf("Desviación σ desconocida (estimada con s = %.4f), gl = %d y n = %d ≥ 30 (robusto por TLC).", s, df, n)
    } else {
      sprintf("Muestra pequeña (n = %d < 30, gl = %d): la prueba t es apropiada asumiendo población aproximadamente normal sin atípicos extremos.", n, df)
    }

    prop_check    <- NULL
    param_nombre  <- "μ (media poblacional)"
    param_hip     <- mu0
    estimador_nom <- "x̄ (media muestral)"
    formula_se    <- sprintf("SE = s / √n = %.4f / √%d = %.6f", s, n, se)
    formula_stat  <- sprintf("t = (x̄ − μ₀) / SE = (%.4f − %.4f) / %.6f = %.4f  (gl = %d)", xbar, mu0, se, stat, df)
    codigo_r      <- sprintf(
      paste(
        "# Prueba t para la media con σ desconocida (código reproducible en R)",
        "n <- %d; x_bar <- %.4f; s <- %.4f; mu0 <- %.4f; alpha <- %.2f",
        "df <- n - 1",
        "se <- s / sqrt(n)",
        "t_stat <- (x_bar - mu0) / se",
        "p_value <- %s",
        "c(t = t_stat, df = df, p_value = p_value)",
        sep = "\n"
      ),
      n, xbar, s, mu0, alpha,
      switch(
        alternativa,
        two.sided = "2 * pt(-abs(t_stat), df = df)",
        less      = "pt(t_stat, df = df)",
        greater   = "pt(t_stat, df = df, lower.tail = FALSE)"
      )
    )
  }

  decision_titulo <- ifelse(rechazar, "RECHAZAR H₀", "NO RECHAZAR H₀")
  p_comp_txt <- sprintf("p = %.6f %s α = %.2f", p_value, ifelse(p_value < alpha, "<", "≥"), alpha)

  list(
    prueba          = prueba,
    prueba_nombre   = switch(
      prueba,
      z_prop = "Prueba Z para una Proporción",
      z_mean = "Prueba Z para la Media (σ conocida)",
      t_mean = "Prueba t para la Media (σ desconocida)"
    ),
    alternativa     = alternativa,
    etiqueta_alt    = etiqueta_alt,
    alpha           = alpha,
    conf_level      = conf_level,
    n               = params$n,
    estimador       = estimador,
    estimador_nom   = estimador_nom,
    param_nombre    = param_nombre,
    param_hip       = param_hip,
    se              = se,
    stat            = stat,
    stat_nom        = stat_nom,
    dist_tipo       = dist_tipo,
    df              = df,
    crit            = crit,
    crit_txt        = crit_txt,
    p_value         = p_value,
    rechazar        = rechazar,
    decision_titulo = decision_titulo,
    regla_txt       = regla_txt,
    p_comp_txt      = p_comp_txt,
    h0_txt          = h0_txt,
    h1_txt          = h1_txt,
    ic_inf          = ic_inf,
    ic_sup          = ic_sup,
    supuesto_ok     = supuesto_ok,
    supuesto_txt    = supuesto_txt,
    formula_se      = formula_se,
    formula_stat    = formula_stat,
    prop_check      = prop_check,
    codigo_r        = codigo_r
  )
}

# ------------------------------------------------------------------------------
# 3. Generador de gráfica estadística en ggplot2
# ------------------------------------------------------------------------------
graficar_distribucion <- function(res) {
  dens_fn <- if (res$dist_tipo == "normal") {
    function(x) dnorm(x)
  } else {
    function(x) dt(x, df = res$df)
  }

  # Rango dinámico para garantizar que tanto críticos como el estadístico sean visibles
  max_crit <- abs(res$crit)
  limite_x <- max(4.0, ceiling(max(abs(res$stat), max_crit) + 0.85))
  limite_x <- min(limite_x, 12) # evitar compresión extrema si el estadístico es enorme

  x_grid <- seq(-limite_x, limite_x, length.out = 1400)
  df_curva <- data.frame(x = x_grid, y = dens_fn(x_grid))
  y_max <- max(df_curva$y)

  # Construir polígonos de región de rechazo y no rechazo
  p <- ggplot(df_curva, aes(x = x, y = y)) +
    geom_hline(yintercept = 0, color = "#64748B", linewidth = 0.45)

  if (res$alternativa == "two.sided") {
    df_izq <- subset(df_curva, x <= -res$crit)
    df_der <- subset(df_curva, x >=  res$crit)
    df_mid <- subset(df_curva, x >= -res$crit & x <= res$crit)

    p <- p +
      geom_area(data = df_mid, aes(fill = "Zona de no rechazo"), alpha = 0.30) +
      geom_area(data = df_izq, aes(fill = "Región de rechazo"), alpha = 0.38) +
      geom_area(data = df_der, aes(fill = "Región de rechazo"), alpha = 0.38) +
      geom_vline(xintercept = c(-res$crit, res$crit), color = "#B42318",
                 linetype = "dashed", linewidth = 0.85)
  } else if (res$alternativa == "less") {
    df_rej <- subset(df_curva, x <= res$crit)
    df_ok  <- subset(df_curva, x >= res$crit)

    p <- p +
      geom_area(data = df_ok,  aes(fill = "Zona de no rechazo"), alpha = 0.30) +
      geom_area(data = df_rej, aes(fill = "Región de rechazo"), alpha = 0.38) +
      geom_vline(xintercept = res$crit, color = "#B42318",
                 linetype = "dashed", linewidth = 0.85)
  } else {
    df_rej <- subset(df_curva, x >= res$crit)
    df_ok  <- subset(df_curva, x <= res$crit)

    p <- p +
      geom_area(data = df_ok,  aes(fill = "Zona de no rechazo"), alpha = 0.30) +
      geom_area(data = df_rej, aes(fill = "Región de rechazo"), alpha = 0.38) +
      geom_vline(xintercept = res$crit, color = "#B42318",
                 linetype = "dashed", linewidth = 0.85)
  }

  # Curva principal
  p <- p + geom_line(color = "#0F2B46", linewidth = 1.15)

  # Estadístico observado (si excede limite_x, se clampa con indicador visual)
  stat_plot <- max(-limite_x + 0.15, min(limite_x - 0.15, res$stat))
  stat_fuera <- abs(res$stat) > (limite_x - 0.15)
  color_stat <- ifelse(res$rechazar, "#D97706", "#0284C7")

  p <- p +
    geom_vline(xintercept = stat_plot, color = color_stat, linewidth = 1.25) +
    geom_point(
      data = data.frame(x = stat_plot, y = dens_fn(stat_plot)),
      aes(x = x, y = y),
      color = color_stat, fill = "white", shape = 21, size = 3.6, stroke = 1.5
    )

  # Posicionamiento inteligente de etiquetas para evitar solapamientos
  offset_x <- limite_x * 0.03

  if (res$alternativa == "two.sided") {
    p <- p +
      annotate("label",
        x = -res$crit - offset_x, y = y_max * 0.32,
        label = sprintf("-%s_crit\n%.4f", tolower(res$stat_nom), -res$crit),
        hjust = 1, size = 3.2, fontface = "bold",
        color = "#991B1B", fill = "#FEF2F2"
      ) +
      annotate("label",
        x = res$crit + offset_x, y = y_max * 0.32,
        label = sprintf("+%s_crit\n%.4f", tolower(res$stat_nom), res$crit),
        hjust = 0, size = 3.2, fontface = "bold",
        color = "#991B1B", fill = "#FEF2F2"
      )
  } else {
    lado_crit <- if (res$alternativa == "less") -1 else 1
    p <- p +
      annotate("label",
        x = res$crit + lado_crit * offset_x, y = y_max * 0.34,
        label = sprintf("%s_crit\n%.4f", tolower(res$stat_nom), res$crit),
        hjust = ifelse(lado_crit < 0, 1, 0), size = 3.2, fontface = "bold",
        color = "#991B1B", fill = "#FEF2F2"
      )
  }

  # Etiqueta del estadístico observado colocada en zona despejada
  hjust_stat <- ifelse(stat_plot >= 0, 1, 0)
  x_lbl_stat <- stat_plot + ifelse(stat_plot >= 0, -offset_x, offset_x)
  lbl_stat <- sprintf(
    "%s = %.4f%s\np-value = %.6f",
    res$stat_nom, res$stat,
    ifelse(stat_fuera, " (fuera de escala)", ""),
    res$p_value
  )

  p <- p +
    annotate("label",
      x = x_lbl_stat, y = y_max * 0.78,
      label = lbl_stat,
      hjust = hjust_stat, size = 3.4, fontface = "bold",
      color = "#0F2B46",
      fill = ifelse(res$rechazar, "#FFFBEB", "#F0F9FF")
    )

  # Evitar subíndices Unicode (₀/₁) en dispositivos gráficos donde faltan glifos
  limpiar_plot_txt <- function(txt) {
    txt <- gsub("\u2080", "0", txt, fixed = TRUE)
    txt <- gsub("\u2081", "1", txt, fixed = TRUE)
    txt
  }

  dist_label <- if (res$dist_tipo == "normal") {
    "Distribución Normal Estándar Z ~ N(0, 1)"
  } else {
    sprintf("Distribución t de Student (gl = %d)", res$df)
  }

  eje_x <- if (res$dist_tipo == "normal") {
    "Estadístico Z ~ N(0, 1)"
  } else {
    sprintf("Estadístico t ~ t(gl = %d)", res$df)
  }

  p +
    scale_fill_manual(
      name = NULL,
      values = c("Región de rechazo" = "#DC2626", "Zona de no rechazo" = "#93C5FD")
    ) +
    coord_cartesian(xlim = c(-limite_x, limite_x), ylim = c(0, y_max * 1.14), expand = FALSE) +
    labs(
      title    = sprintf("%s — %s (α = %.2f)", res$prueba_nombre, res$etiqueta_alt, res$alpha),
      subtitle = limpiar_plot_txt(sprintf("%s  |  %s  |  Decisión: %s", res$regla_txt, res$p_comp_txt, res$decision_titulo)),
      x        = eje_x,
      y        = "Densidad de probabilidad",
      caption  = limpiar_plot_txt(sprintf("%s  •  Hipótesis: %s  vs.  %s", dist_label, res$h0_txt, res$h1_txt))
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title       = element_text(face = "bold", color = "#0F2B46", size = 14, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#334155", size = 11, margin = margin(b = 10)),
      plot.caption     = element_text(color = "#64748B", size = 9.5, hjust = 0, margin = margin(t = 10)),
      axis.title       = element_text(face = "bold", color = "#1E293B", size = 11),
      axis.text        = element_text(color = "#475569"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.4),
      legend.position  = "top",
      legend.justification = "left",
      legend.text      = element_text(color = "#334155", size = 10.5),
      plot.background  = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin      = margin(12, 16, 10, 12)
    )
}

# ------------------------------------------------------------------------------
# 4. Tema visual (azul marino corporativo, claro y moderno)
# ------------------------------------------------------------------------------
tema_statdecide <- bs_theme(
  version   = 5,
  bootswatch = "flatly",
  primary   = "#0F2B46",
  secondary = "#1D4E89",
  success   = "#157347",
  danger    = "#B42318",
  warning   = "#B54708",
  info      = "#0369A1",
  bg        = "#F8FAFC",
  fg        = "#102A43",
  base_font = font_collection("Inter", "Segoe UI", "Roboto", "sans-serif"),
  heading_font = font_collection("Plus Jakarta Sans", "Segoe UI", "sans-serif"),
  code_font = font_collection("JetBrains Mono", "Consolas", "monospace")
)

css_personalizado <- "
  .navbar, .bslib-page-title {
    background: linear-gradient(90deg, #0B1F33 0%, #153E66 100%) !important;
    color: #FFFFFF !important;
  }
  .sidebar {
    background-color: #FFFFFF !important;
    border-right: 1px solid #E2E8F0 !important;
  }
  .sidebar-section-title {
    font-size: 0.76rem;
    font-weight: 700;
    letter-spacing: 0.06em;
    text-transform: uppercase;
    color: #1D4E89;
    margin-top: 0.35rem;
    margin-bottom: 0.5rem;
    border-bottom: 1px solid #E2E8F0;
    padding-bottom: 0.25rem;
  }
  .verdict-banner {
    border-radius: 12px;
    padding: 1.1rem 1.35rem;
    margin-bottom: 1rem;
    border-left: 6px solid;
    box-shadow: 0 2px 8px rgba(15, 43, 70, 0.06);
  }
  .verdict-reject {
    background: linear-gradient(135deg, #FEF2F2 0%, #FFF7ED 100%);
    border-left-color: #B42318;
    border-top: 1px solid #FECACA;
    border-right: 1px solid #FECACA;
    border-bottom: 1px solid #FECACA;
  }
  .verdict-keep {
    background: linear-gradient(135deg, #ECFDF5 0%, #F0FDF4 100%);
    border-left-color: #157347;
    border-top: 1px solid #A7F3D0;
    border-right: 1px solid #A7F3D0;
    border-bottom: 1px solid #A7F3D0;
  }
  .verdict-badge {
    display: inline-flex;
    align-items: center;
    gap: 0.45rem;
    font-size: 0.85rem;
    font-weight: 700;
    letter-spacing: 0.04em;
    padding: 0.3rem 0.75rem;
    border-radius: 999px;
    margin-bottom: 0.45rem;
  }
  .badge-reject { background-color: #B42318; color: #FFFFFF; }
  .badge-keep   { background-color: #157347; color: #FFFFFF; }
  .verdict-hyp {
    font-family: 'JetBrains Mono', Consolas, monospace;
    font-size: 0.88rem;
    color: #334155;
    background: rgba(255,255,255,0.75);
    padding: 0.25rem 0.6rem;
    border-radius: 6px;
    display: inline-block;
    margin-left: 0.5rem;
  }
  .caso-contexto {
    font-size: 0.83rem;
    color: #334155;
    background-color: #F1F5F9;
    border-left: 3px solid #1D4E89;
    padding: 0.55rem 0.75rem;
    border-radius: 6px;
    margin-bottom: 0.75rem;
  }
  .step-card {
    background: #FFFFFF;
    border: 1px solid #E2E8F0;
    border-radius: 10px;
    padding: 0.95rem 1.15rem;
    margin-bottom: 0.85rem;
  }
  .step-num {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    width: 24px;
    height: 24px;
    border-radius: 50%;
    background: #0F2B46;
    color: #FFFFFF;
    font-size: 0.8rem;
    font-weight: 700;
    margin-right: 0.45rem;
  }
  .formula-box {
    font-family: 'JetBrains Mono', Consolas, monospace;
    font-size: 0.88rem;
    background: #F8FAFC;
    border: 1px solid #CBD5E1;
    border-radius: 6px;
    padding: 0.55rem 0.8rem;
    margin-top: 0.35rem;
    color: #0F2B46;
    overflow-x: auto;
  }
  .bslib-value-box .value-box-title {
    font-size: 0.82rem !important;
    font-weight: 600 !important;
    opacity: 0.92;
  }
  .bslib-value-box .value-box-value {
    font-size: 1.55rem !important;
    font-weight: 700 !important;
  }
  pre.code-verify {
    background: #0F172A;
    color: #E2E8F0;
    padding: 0.9rem 1rem;
    border-radius: 8px;
    font-size: 0.83rem;
    overflow-x: auto;
  }
"

# ------------------------------------------------------------------------------
# 5. Interfaz de Usuario (UI)
# ------------------------------------------------------------------------------
ui <- page_sidebar(
  title = tags$div(
    class = "d-flex align-items-center gap-2",
    bs_icon("bar-chart-line-fill", size = "1.25rem"),
    tags$span(
      tags$strong("StatDecide"),
      tags$span("— Asistente de Pruebas de Hipótesis para la Toma de Decisiones",
                class = "fw-normal ms-1 d-none d-md-inline",
                style = "opacity: 0.92; font-size: 0.96rem;")
    )
  ),
  window_title = "StatDecide — Pruebas de Hipótesis",
  theme = tema_statdecide,
  fillable = FALSE,

  tags$head(tags$style(HTML(css_personalizado))),

  sidebar = sidebar(
    width = 345,
    open = "always",

    div(class = "sidebar-section-title", bs_icon("lightning-charge-fill"), " 1. Casos precargados"),
    selectInput(
      inputId = "caso_preset",
      label   = "Seleccione un caso de demostración:",
      choices = c(
        "Caso 1: Encuesta fiscal (n=745, α=0.01)"        = "caso1",
        "Caso 2: Precisión de polígrafo (n=98, α=0.05)"  = "caso2",
        "Caso 3: Glóbulos rojos (n=50, σ=0.54, α=0.01)"  = "caso3",
        "Caso 4: Control de calidad (n=20, t, α=0.05)"   = "caso4",
        "Personalizado (ingresar datos propios)"         = "personalizado"
      ),
      selected = "caso1"
    ),
    uiOutput("caja_contexto_caso"),

    div(class = "sidebar-section-title", bs_icon("sliders"), " 2. Configuración de la prueba"),
    selectInput(
      inputId = "tipo_prueba",
      label   = "Tipo de prueba de decisión:",
      choices = c(
        "Prueba Z para una Proporción"          = "z_prop",
        "Prueba Z para la Media (σ conocida)"   = "z_mean",
        "Prueba t para la Media (σ desconocida)" = "t_mean"
      ),
      selected = "z_prop"
    ),

    # Inputs dinámicos por tipo de prueba (conditionalPanel evita race conditions)
    conditionalPanel(
      condition = "input.tipo_prueba == 'z_prop'",
      layout_columns(
        col_widths = c(6, 6),
        numericInput("n_prop", "Tamaño muestra (n):", value = 745, min = 2, step = 1),
        numericInput("x_prop", "Éxitos (x):", value = 589, min = 0, step = 1)
      ),
      numericInput("p0_prop", "Proporción hipotética (p₀):", value = 0.75, min = 0.001, max = 0.999, step = 0.01)
    ),

    conditionalPanel(
      condition = "input.tipo_prueba == 'z_mean'",
      layout_columns(
        col_widths = c(6, 6),
        numericInput("n_zm", "Tamaño muestra (n):", value = 50, min = 1, step = 1),
        numericInput("xbar_zm", "Media muestral (x̄):", value = 5.23, step = 0.01)
      ),
      layout_columns(
        col_widths = c(6, 6),
        numericInput("sigma_zm", "Desv. poblac. (σ):", value = 0.54, min = 0.0001, step = 0.01),
        numericInput("mu0_zm", "Media hipot. (μ₀):", value = 5.40, step = 0.01)
      )
    ),

    conditionalPanel(
      condition = "input.tipo_prueba == 't_mean'",
      layout_columns(
        col_widths = c(6, 6),
        numericInput("n_tm", "Tamaño muestra (n):", value = 20, min = 2, step = 1),
        numericInput("xbar_tm", "Media muestral (x̄):", value = 493.8, step = 0.1)
      ),
      layout_columns(
        col_widths = c(6, 6),
        numericInput("s_tm", "Desv. muestral (s):", value = 9.5, min = 0.0001, step = 0.1),
        numericInput("mu0_tm", "Media hipot. (μ₀):", value = 500.0, step = 0.1)
      )
    ),

    radioButtons(
      inputId  = "alternativa",
      label    = "Hipótesis alternativa (H₁):",
      choices  = c(
        "Bilateral (≠)"      = "two.sided",
        "Cola izquierda (<)" = "less",
        "Cola derecha (>)"   = "greater"
      ),
      selected = "two.sided"
    ),

    radioButtons(
      inputId  = "alpha",
      label    = "Nivel de significancia (α):",
      choices  = c(
        "0.01 (99%)" = "0.01",
        "0.05 (95%)" = "0.05",
        "0.10 (90%)" = "0.10"
      ),
      selected = "0.01",
      inline   = TRUE
    ),

    div(class = "sidebar-section-title mt-2", bs_icon("download"), " 3. Exportar decisión"),
    layout_columns(
      col_widths = c(6, 6),
      downloadButton("descargar_txt", "Resumen .TXT", class = "btn-primary btn-sm w-100"),
      downloadButton("descargar_csv", "Tabla .CSV",   class = "btn-outline-primary btn-sm w-100")
    ),
    tags$div(
      class = "text-muted mt-3 pt-2 border-top",
      style = "font-size: 0.78rem;",
      tags$strong("Proyecto Final Universitario"), tags$br(),
      "Jesús Quilelli • IUNAV"
    )
  ),

  # Panel principal con pestañas navset_card_tab
  navset_card_tab(
    id = "tabs_principales",
    full_screen = TRUE,

    # Pestaña 1: Decisión y Gráfica
    nav_panel(
      title = "Decisión y Gráfica",
      icon  = bs_icon("check2-circle"),

      uiOutput("banner_decision"),
      uiOutput("cajas_valor"),
      card(
        class = "mt-3 border-0 shadow-sm",
        card_header(
          class = "bg-white fw-semibold d-flex justify-content-between align-items-center",
          tags$span(bs_icon("graph-up"), " Distribución del estadístico y región de rechazo"),
          uiOutput("chip_distribucion")
        ),
        card_body(
          plotOutput("grafica_hipotesis", height = "430px")
        )
      )
    ),

    # Pestaña 2: Desarrollo Paso a Paso y Verificación R
    nav_panel(
      title = "Desarrollo Paso a Paso",
      icon  = bs_icon("list-ol"),
      uiOutput("panel_paso_a_paso")
    ),

    # Pestaña 3: Guía de Uso y Acerca de
    nav_panel(
      title = "Guía y Acerca de",
      icon  = bs_icon("book"),
      layout_columns(
        col_widths = c(7, 5),
        card(
          class = "border-0 shadow-sm",
          card_header(class = "bg-white fw-semibold", bs_icon("compass"), " ¿Qué prueba estadística debo elegir?"),
          card_body(
            tags$table(
              class = "table table-sm table-hover align-middle mb-3",
              tags$thead(
                class = "table-light",
                tags$tr(
                  tags$th("Prueba"),
                  tags$th("Variable de interés"),
                  tags$th("Cuándo usarla")
                )
              ),
              tags$tbody(
                tags$tr(
                  tags$td(tags$strong("Z de Proporción")),
                  tags$td("Tasa o porcentaje (p)"),
                  tags$td("Encuestas, tasas de aprobación, defectos; n·p₀ ≥ 5 y n(1−p₀) ≥ 5.")
                ),
                tags$tr(
                  tags$td(tags$strong("Z de Media (σ conocida)")),
                  tags$td("Promedio numérico (μ)"),
                  tags$td("Procesos históricos con desviación poblacional σ conocida.")
                ),
                tags$tr(
                  tags$td(tags$strong("t de Media (σ desconocida)")),
                  tags$td("Promedio numérico (μ)"),
                  tags$td("Muestras pequeñas o cuando solo se conoce la desviación muestral s.")
                )
              )
            ),
            tags$h6(class = "fw-bold text-primary mt-3", "Interpretación práctica del Valor-p y Errores"),
            tags$ul(
              class = "mb-0",
              tags$li(tags$strong("Regla del Valor-p: "), "Si p < α, la evidencia muestral es suficientemente improbable bajo H₀ → ", tags$strong("Rechazar H₀.")),
              tags$li(tags$strong("Error Tipo I (α): "), "Probabilidad de rechazar H₀ siendo verdadera (falsa alarma). Es el riesgo máximo que usted fija en el panel lateral."),
              tags$li(tags$strong("Error Tipo II (β): "), "Probabilidad de no rechazar H₀ cuando en realidad es falsa (oportunidad o falla no detectada).")
            )
          )
        ),
        card(
          class = "border-0 shadow-sm",
          card_header(class = "bg-white fw-semibold", bs_icon("mortarboard-fill"), " Ficha del Proyecto"),
          card_body(
            tags$h5(class = "fw-bold text-primary mb-1", "StatDecide"),
            tags$p(class = "text-muted mb-3", "Asistente Interactivo de Pruebas de Hipótesis para la Toma de Decisiones"),
            tags$dl(
              class = "row mb-0",
              tags$dt(class = "col-sm-4 text-muted", "Autor"),
              tags$dd(class = "col-sm-8 fw-semibold", "Jesús Quilelli"),
              tags$dt(class = "col-sm-4 text-muted", "Institución"),
              tags$dd(class = "col-sm-8", "IUNAV"),
              tags$dt(class = "col-sm-4 text-muted", "Tecnología"),
              tags$dd(class = "col-sm-8", "R, Shiny, bslib (Bootstrap 5), ggplot2"),
              tags$dt(class = "col-sm-4 text-muted", "Propósito"),
              tags$dd(class = "col-sm-8", "Transformar cálculos inferenciales en decisiones claras, trazables y reproducibles.")
            )
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------------------------
# 6. Lógica del Servidor (Server)
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  # Rellenar controles automáticamente al seleccionar un caso precargado
  observeEvent(input$caso_preset, {
    caso_id <- input$caso_preset
    if (is.null(caso_id) || caso_id == "personalizado") return()

    c_data <- CASOS_EJEMPLO[[caso_id]]
    updateSelectInput(session, "tipo_prueba", selected = c_data$prueba)
    updateRadioButtons(session, "alternativa", selected = c_data$alternativa)
    updateRadioButtons(session, "alpha", selected = c_data$alpha)

    if (c_data$prueba == "z_prop") {
      updateNumericInput(session, "n_prop",  value = c_data$n)
      updateNumericInput(session, "x_prop",  value = c_data$x)
      updateNumericInput(session, "p0_prop", value = c_data$p0)
    } else if (c_data$prueba == "z_mean") {
      updateNumericInput(session, "n_zm",     value = c_data$n)
      updateNumericInput(session, "xbar_zm",  value = c_data$xbar)
      updateNumericInput(session, "sigma_zm", value = c_data$sigma)
      updateNumericInput(session, "mu0_zm",   value = c_data$mu0)
    } else if (c_data$prueba == "t_mean") {
      updateNumericInput(session, "n_tm",    value = c_data$n)
      updateNumericInput(session, "xbar_tm", value = c_data$xbar)
      updateNumericInput(session, "s_tm",    value = c_data$s)
      updateNumericInput(session, "mu0_tm",  value = c_data$mu0)
    }
  }, ignoreInit = TRUE)

  # Contexto del caso seleccionado en el panel lateral
  output$caja_contexto_caso <- renderUI({
    caso <- CASOS_EJEMPLO[[input$caso_preset]]
    if (is.null(caso)) return(NULL)
    div(class = "caso-contexto", caso$contexto)
  })

  # Cálculo reactivo central con validación estricta de entradas
  resultado <- reactive({
    prueba <- input$tipo_prueba
    alt    <- input$alternativa
    alpha  <- as.numeric(input$alpha)

    validate(
      need(!is.na(alpha) && alpha > 0 && alpha < 1, "Seleccione un nivel de significancia α válido.")
    )

    if (prueba == "z_prop") {
      n  <- input$n_prop
      x  <- input$x_prop
      p0 <- input$p0_prop

      validate(
        need(!is.na(n) && n >= 2 && n == floor(n), "El tamaño de muestra (n) debe ser un número entero mayor o igual a 2."),
        need(!is.na(x) && x >= 0 && x <= n && x == floor(x), "El número de éxitos (x) debe ser un entero entre 0 y n."),
        need(!is.na(p0) && p0 > 0 && p0 < 1, "La proporción hipotética (p₀) debe estar estrictamente entre 0 y 1.")
      )
      params <- list(n = n, x = x, p0 = p0)

    } else if (prueba == "z_mean") {
      n     <- input$n_zm
      xbar  <- input$xbar_zm
      sigma <- input$sigma_zm
      mu0   <- input$mu0_zm

      validate(
        need(!is.na(n) && n >= 1 && n == floor(n), "El tamaño de muestra (n) debe ser un entero positivo."),
        need(!is.na(xbar), "Ingrese una media muestral (x̄) válida."),
        need(!is.na(sigma) && sigma > 0, "La desviación poblacional (σ) debe ser estrictamente mayor que 0."),
        need(!is.na(mu0), "Ingrese una media hipotética (μ₀) válida.")
      )
      params <- list(n = n, xbar = xbar, sigma = sigma, mu0 = mu0)

    } else {
      n    <- input$n_tm
      xbar <- input$xbar_tm
      s    <- input$s_tm
      mu0  <- input$mu0_tm

      validate(
        need(!is.na(n) && n >= 2 && n == floor(n), "Para la prueba t, el tamaño de muestra (n) debe ser un entero mayor o igual a 2."),
        need(!is.na(xbar), "Ingrese una media muestral (x̄) válida."),
        need(!is.na(s) && s > 0, "La desviación muestral (s) debe ser estrictamente mayor que 0."),
        need(!is.na(mu0), "Ingrese una media hipotética (μ₀) válida.")
      )
      params <- list(n = n, xbar = xbar, s = s, mu0 = mu0)
    }

    evaluar_hipotesis(prueba = prueba, alternativa = alt, alpha = alpha, params = params)
  })

  # Explicación orientada a la toma de decisiones en lenguaje humano
  explicacion_humana <- reactive({
    res <- resultado()
    caso <- CASOS_EJEMPLO[[input$caso_preset]]
    es_caso_activo <- !is.null(caso) && !is.null(caso$prueba) && (caso$prueba == res$prueba)

    frase_estadistica <- if (res$rechazar) {
      sprintf(
        "Con un nivel de significancia α = %.2f (%.0f%% de confianza), existe evidencia estadística suficiente para rechazar %s y respaldar %s (p = %.6f < %.2f).",
        res$alpha, res$conf_level * 100, res$h0_txt, res$h1_txt, res$p_value, res$alpha
      )
    } else {
      sprintf(
        "Con un nivel de significancia α = %.2f (%.0f%% de confianza), NO existe evidencia estadística suficiente para rechazar %s (p = %.6f ≥ %.2f).",
        res$alpha, res$conf_level * 100, res$h0_txt, res$p_value, res$alpha
      )
    }

    recomendacion <- if (es_caso_activo) {
      if (res$rechazar) caso$accion_rechazar else caso$accion_mantener
    } else if (res$rechazar) {
      "Recomendación operativa: la diferencia observada difícilmente se explica solo por azar muestral; se justifica tomar una acción correctiva o actualizar el supuesto de referencia."
    } else {
      "Recomendación operativa: la variación observada entra dentro del margen esperado por azar muestral; se sugiere mantener la política o parámetro actual (o recolectar más datos si se requiere mayor potencia)."
    }

    list(estadistica = frase_estadistica, recomendacion = recomendacion)
  })

  # Banner destacado de veredicto
  output$banner_decision <- renderUI({
    res <- resultado()
    exp <- explicacion_humana()

    clase_banner <- if (res$rechazar) "verdict-banner verdict-reject" else "verdict-banner verdict-keep"
    clase_badge  <- if (res$rechazar) "verdict-badge badge-reject"    else "verdict-badge badge-keep"
    icono        <- if (res$rechazar) bs_icon("exclamation-triangle-fill") else bs_icon("check-circle-fill")

    div(
      class = clase_banner,
      div(
        class = "d-flex flex-wrap align-items-center justify-content-between",
        div(
          span(class = clase_badge, icono, res$decision_titulo),
          span(class = "verdict-hyp", paste(res$h0_txt, " vs. ", res$h1_txt))
        ),
        tags$small(class = "text-muted fw-semibold", paste(res$regla_txt, " • ", res$p_comp_txt))
      ),
      tags$p(class = "mb-1 mt-2", style = "font-size: 0.96rem; color: #1E293B;", exp$estadistica),
      tags$p(class = "mb-0 fw-semibold", style = "font-size: 0.94rem; color: #0F2B46;",
             bs_icon("lightbulb-fill", class = "me-1"), exp$recomendacion)
    )
  })

  # 4 cajas de valor (bslib::value_box)
  output$cajas_valor <- renderUI({
    res <- resultado()

    sub_stat <- if (res$dist_tipo == "t") {
      sprintf("Distribución t (gl = %d)", res$df)
    } else {
      sprintf("Estimador = %.4f", res$estimador)
    }

    sub_crit <- switch(
      res$alternativa,
      two.sided = sprintf("Dos colas (α/2 = %.3f c/u)", res$alpha / 2),
      less      = sprintf("Cola izquierda (α = %.2f)", res$alpha),
      greater   = sprintf("Cola derecha (α = %.2f)", res$alpha)
    )

    tema_p <- if (res$rechazar) "danger" else "success"
    sub_p  <- ifelse(res$rechazar, sprintf("Menor que α = %.2f", res$alpha), sprintf("Mayor o igual a α = %.2f", res$alpha))

    layout_column_wrap(
      width = 1 / 4,
      fill  = FALSE,
      value_box(
        title    = sprintf("Estadístico %s", res$stat_nom),
        value    = sprintf("%.4f", res$stat),
        showcase = bs_icon("calculator"),
        theme    = "primary",
        tags$small(sub_stat)
      ),
      value_box(
        title    = "Valor crítico",
        value    = res$crit_txt,
        showcase = bs_icon("rulers"),
        theme    = "secondary",
        tags$small(sub_crit)
      ),
      value_box(
        title    = "Valor-p (p-value)",
        value    = ifelse(res$p_value < 0.000001, "< 0.000001", sprintf("%.6f", res$p_value)),
        showcase = bs_icon("bullseye"),
        theme    = tema_p,
        tags$small(sub_p)
      ),
      value_box(
        title    = "Nivel de confianza",
        value    = sprintf("%.0f%%", res$conf_level * 100),
        showcase = bs_icon("shield-check"),
        theme    = "info",
        tags$small(sprintf("Significancia α = %.2f", res$alpha))
      )
    )
  })

  output$chip_distribucion <- renderUI({
    res <- resultado()
    texto <- if (res$dist_tipo == "normal") "Z ~ N(0, 1)" else sprintf("t ~ t(gl = %d)", res$df)
    tags$span(class = "badge text-bg-light border text-primary", texto)
  })

  # Gráfica principal
  output$grafica_hipotesis <- renderPlot({
    graficar_distribucion(resultado())
  }, res = 115)

  # Pestaña 2: Desarrollo paso a paso + verificación reproducible
  output$panel_paso_a_paso <- renderUI({
    res <- resultado()

    bloque_prop_check <- if (!is.null(res$prop_check)) {
      div(
        class = "mt-2 p-2 rounded border bg-light",
        tags$strong("Verificación cruzada con ", tags$code("prop.test(..., correct = FALSE)"), ": "),
        sprintf(
          "χ² = %.4f (Z² = %.4f), p-value = %.6f, IC Wilson (%.0f%%) = [%.4f, %.4f].",
          as.numeric(res$prop_check$statistic),
          res$stat^2,
          res$prop_check$p.value,
          res$conf_level * 100,
          res$prop_check$conf.int[1],
          res$prop_check$conf.int[2]
        )
      )
    } else {
      NULL
    }

    alerta_supuesto <- if (res$supuesto_ok) {
      tags$span(class = "badge text-bg-success ms-2", "Condición verificada")
    } else {
      tags$span(class = "badge text-bg-warning ms-2", "Precaución metodológica")
    }

    tagList(
      div(
        class = "step-card",
        tags$h6(class = "fw-bold mb-2", span(class = "step-num", "1"), "Planteamiento de hipótesis y parámetros"),
        tags$p(class = "mb-1", tags$strong("Prueba seleccionada: "), res$prueba_nombre, " (", res$etiqueta_alt, ")."),
        tags$p(class = "mb-0",
          tags$strong("Hipótesis nula: "), tags$code(res$h0_txt),
          tags$span("   |   "),
          tags$strong("Hipótesis alternativa: "), tags$code(res$h1_txt),
          tags$span("   |   "),
          tags$strong("Nivel α: "), tags$code(sprintf("%.2f", res$alpha))
        )
      ),
      div(
        class = "step-card",
        tags$h6(class = "fw-bold mb-2", span(class = "step-num", "2"), "Verificación de supuestos", alerta_supuesto),
        tags$p(class = "mb-0", res$supuesto_txt)
      ),
      div(
        class = "step-card",
        tags$h6(class = "fw-bold mb-2", span(class = "step-num", "3"), "Estimador puntual, error estándar y estadístico"),
        tags$p(class = "mb-1",
          tags$strong(res$estimador_nom, ": "), sprintf("%.6f", res$estimador),
          tags$span("  (n = ", res$n, ")")
        ),
        div(class = "formula-box", res$formula_se),
        div(class = "formula-box", res$formula_stat)
      ),
      div(
        class = "step-card",
        tags$h6(class = "fw-bold mb-2", span(class = "step-num", "4"), "Regla de decisión e intervalo de confianza"),
        tags$ul(
          class = "mb-1",
          tags$li(tags$strong("Enfoque del valor crítico: "), res$regla_txt, " → ", tags$strong(res$decision_titulo)),
          tags$li(tags$strong("Enfoque del valor-p: "), res$p_comp_txt, " → ", tags$strong(res$decision_titulo)),
          tags$li(
            tags$strong(sprintf("Intervalo de confianza bilateral (%.0f%%): ", res$conf_level * 100)),
            sprintf("[%.4f, %.4f]", res$ic_inf, res$ic_sup)
          )
        ),
        bloque_prop_check
      ),
      div(
        class = "step-card",
        tags$h6(class = "fw-bold mb-2", span(class = "step-num", "5"), "Código R reproducible"),
        tags$pre(class = "code-verify mb-0", res$codigo_r)
      )
    )
  })

  limpiar_export_txt <- function(txt) {
    txt <- gsub("\u2080", "0", txt, fixed = TRUE)
    txt <- gsub("\u2081", "1", txt, fixed = TRUE)
    txt <- gsub("\u2212", "-", txt, fixed = TRUE)
    txt
  }

  # Descarga de resumen ejecutivo (.txt)
  output$descargar_txt <- downloadHandler(
    filename = function() {
      sprintf("StatDecide_resumen_%s_%s.txt", input$tipo_prueba, format(Sys.Date(), "%Y%m%d"))
    },
    content = function(file) {
      res <- resultado()
      exp <- explicacion_humana()

      lineas <- c(
        "======================================================================",
        "  StatDecide — Resumen de Prueba de Hipótesis y Toma de Decisiones",
        "  Autor de la aplicación: Jesús Quilelli (IUNAV)",
        sprintf("  Fecha de generación   : %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
        "======================================================================",
        "",
        sprintf("Prueba estadística      : %s", res$prueba_nombre),
        sprintf("Tipo de cola            : %s", res$etiqueta_alt),
        sprintf("Hipótesis nula (H0)     : %s", limpiar_export_txt(res$h0_txt)),
        sprintf("Hipótesis alterna (H1)  : %s", limpiar_export_txt(res$h1_txt)),
        sprintf("Tamaño de muestra (n)   : %d", res$n),
        sprintf("Estimador muestral      : %.6f (%s)", res$estimador, res$estimador_nom),
        sprintf("Error estándar (SE)     : %.6f", res$se),
        sprintf("Estadístico (%s)         : %.4f%s", res$stat_nom, res$stat,
                ifelse(is.na(res$df), "", sprintf(" (gl = %d)", res$df))),
        sprintf("Valor crítico           : %s", res$crit_txt),
        sprintf("Valor-p (p-value)       : %.6f", res$p_value),
        sprintf("Nivel de significancia  : %.2f (Confianza %.0f%%)", res$alpha, res$conf_level * 100),
        sprintf("IC bilateral (%.0f%%)      : [%.4f, %.4f]", res$conf_level * 100, res$ic_inf, res$ic_sup),
        "",
        "----------------------------------------------------------------------",
        sprintf("VEREDICTO ESTADÍSTICO   : %s", limpiar_export_txt(res$decision_titulo)),
        "----------------------------------------------------------------------",
        paste("Interpretación :", limpiar_export_txt(exp$estadistica)),
        paste("Recomendación  :", limpiar_export_txt(exp$recomendacion)),
        paste("Supuestos      :", limpiar_export_txt(res$supuesto_txt)),
        "======================================================================"
      )
      writeLines(lineas, con = file, useBytes = TRUE)
    }
  )

  # Descarga de tabla estructurada (.csv)
  output$descargar_csv <- downloadHandler(
    filename = function() {
      sprintf("StatDecide_resultados_%s_%s.csv", input$tipo_prueba, format(Sys.Date(), "%Y%m%d"))
    },
    content = function(file) {
      res <- resultado()
      exp <- explicacion_humana()

      tabla <- data.frame(
        Fecha                = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        Prueba               = res$prueba_nombre,
        Alternativa          = res$etiqueta_alt,
        H0                   = limpiar_export_txt(res$h0_txt),
        H1                   = limpiar_export_txt(res$h1_txt),
        n                    = res$n,
        Estimador_Muestral   = round(res$estimador, 6),
        Parametro_Hipotetico = res$param_hip,
        Error_Estandar       = round(res$se, 6),
        Estadistico          = sprintf("%s = %.4f", res$stat_nom, res$stat),
        Grados_Libertad      = ifelse(is.na(res$df), "", res$df),
        Valor_Critico        = res$crit_txt,
        Valor_p              = round(res$p_value, 6),
        Alpha                = res$alpha,
        Confianza            = res$conf_level,
        IC_Inferior          = round(res$ic_inf, 4),
        IC_Superior          = round(res$ic_sup, 4),
        Decision             = limpiar_export_txt(res$decision_titulo),
        Recomendacion        = limpiar_export_txt(exp$recomendacion),
        stringsAsFactors     = FALSE
      )
      write.csv(tabla, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
}

# ------------------------------------------------------------------------------
# 7. Lanzar aplicación
# ------------------------------------------------------------------------------
shinyApp(ui = ui, server = server)

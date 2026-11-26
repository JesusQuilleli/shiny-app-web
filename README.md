# StatDecide — Asistente de Pruebas de Hipótesis para la Toma de Decisiones

Aplicación web interactiva desarrollada en **R Shiny** con diseño moderno (**`bslib` / Bootstrap 5**) y visualizaciones estadísticas de alta precisión (**`ggplot2`**), orientada a facilitar la evaluación de pruebas de hipótesis y traducir resultados estadísticos en decisiones claras y fundamentadas.

> **Aplicación en vivo (shinyapps.io):** [https://jquilelli-iunav.shinyapps.io/statdecide/](https://jquilelli-iunav.shinyapps.io/statdecide/)

---

## Características principales

- **Tres pruebas de hipótesis fundamentales:**
  1. **Prueba Z para una Proporción** (encuestas, tasas de aprobación, control de defectos).
  2. **Prueba Z para la Media ($\sigma$ conocida)** (control de calidad histórico, parámetros clínicos).
  3. **Prueba t para la Media ($\sigma$ desconocida)** (muestras pequeñas o varianza poblacional desconocida).
- **Casos de demostración precargados:**
  - *Caso 1:* Encuesta fiscal ($n=745,\; x=589,\; p_0=0.75,\; \alpha=0.01$, bilateral).
  - *Caso 2:* Precisión de polígrafo ($n=98,\; x=74,\; p_0=0.80,\; \alpha=0.05$, cola izquierda).
  - *Caso 3:* Conteo de glóbulos rojos ($n=50,\; \bar{x}=5.23,\; \sigma=0.54,\; \mu_0=5.40,\; \alpha=0.01$, cola izquierda).
  - *Caso 4:* Control de calidad / Lote piloto ($n=20,\; \bar{x}=493.8,\; s=9.5,\; \mu_0=500,\; \alpha=0.05$, bilateral).
  - *Modo personalizado:* ingreso libre de datos propios.
- **Veredicto inmediato y orientado a decisiones:** banner destacado (**RECHAZAR H₀** / **NO RECHAZAR H₀**), explicación en lenguaje humano y 4 tarjetas de métricas clave (estadístico, valor crítico, valor-p y nivel de confianza).
- **Visualización estadística interactiva:** curva de densidad Normal estándar o t-Student con sombreado de la región de rechazo, líneas críticas y ubicación exacta del estadístico observado.
- **Desarrollo paso a paso y reproducibilidad:** verificación de supuestos, fórmulas paso a paso, intervalo de confianza, comprobación cruzada con `prop.test(..., correct = FALSE)` y bloque de código R reproducible.
- **Exportación de reportes:** descarga directa del resumen ejecutivo en `.txt` y tabla estructurada en `.csv`.

---

## Estructura del proyecto

```text
shiny-toma-decisiones/
├── app.R        # Aplicación completa (UI con bslib + lógica estadística y gráficas)
├── README.md    # Documentación del proyecto
└── .gitignore   # Exclusión de archivos temporales de R y carpeta rsconnect/
```

---

## Requisitos y ejecución local

### 1. Instalar dependencias en R

```r
install.packages(c("shiny", "bslib", "ggplot2", "bsicons", "rsconnect"))
```

### 2. Ejecutar la aplicación localmente

Desde R o RStudio, posicionado dentro de la carpeta `shiny-toma-decisiones`:

```r
shiny::runApp()
```

---

## Despliegue en shinyapps.io

1. Configurar la cuenta de shinyapps.io en R (solo una vez):

```r
rsconnect::setAccountInfo(
  name   = "TU_USUARIO",
  token  = "TU_TOKEN",
  secret = "TU_SECRET"
)
```

2. Publicar la aplicación:

```r
rsconnect::deployApp(
  appDir   = ".",
  appFiles = c("app.R"),
  appName  = "statdecide",
  appTitle = "StatDecide - Asistente de Pruebas de Hipotesis"
)
```

---

## Autor

- **Jesús Quilelli**
- **Institución:** Instituto Universitario Adventista de Venezuela (**IUNAV**)
- **Tipo de proyecto:** Proyecto Final Universitario — Estadística e Inferencia para la Toma de Decisiones

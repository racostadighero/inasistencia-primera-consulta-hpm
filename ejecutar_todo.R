# =============================================================================
# ejecutar_todo.R
# Corre el análisis completo en orden, sin Quarto. Con Quarto, renderiza
# analisis.qmd (cuaderno) y presentacion/presentacion.qmd (charla).
# =============================================================================

scripts <- c("R/01_preparar_base.R",
             "R/02_descriptivo.R",
             "R/03_modelo.R",
             "R/04_territorio.R",
             "R/05_lluvia.R",
             "R/06_servicios.R")

for (s in scripts) {
  cat("\n==>", s, "\n")
  source(s, local = new.env(), encoding = "UTF-8")
}
cat("\nListo. Resultados en salidas/tablas y salidas/figuras.\n")

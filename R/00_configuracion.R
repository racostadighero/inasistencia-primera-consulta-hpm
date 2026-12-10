# =============================================================================
# 00_configuracion.R
# Paquetes, rutas y funciones comunes. Lo cargan todos los demás scripts.
# =============================================================================

paquetes <- c("readxl", "dplyr", "tidyr", "ggplot2", "lme4", "sf")
faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan) > 0) {
  stop("Instala primero: install.packages(c(", paste0('"', faltan, '"', collapse = ", "), "))")
}
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2)
})

# --- Rutas -------------------------------------------------------------------
RUTA_BASE      <- "datos/privados/Base_HPM_USS_anonimizada_limpia.xlsx"
RUTA_ANALISIS  <- "datos/privados/base_analisis.rds"      # se genera en 01
RUTA_POBREZA   <- "datos/publicos/pobreza_comunal_los_lagos.csv"
RUTA_MAPA      <- "datos/publicos/mapa_comunas_los_lagos.rds"
DIR_FIG        <- "salidas/figuras"
DIR_TAB        <- "salidas/tablas"
dir.create(DIR_FIG, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_TAB, showWarnings = FALSE, recursive = TRUE)

# Centro de Puerto Montt (Plaza de Armas, aproximado): referencia para la distancia
REF_PUERTO_MONTT <- c(lon = -72.942, lat = -41.471)

# --- Funciones ---------------------------------------------------------------

# Quita tildes y mayúsculas para unir comunas escritas de distinta forma
normalizar_comuna <- function(x) {
  # chartr en vez de iconv: en macOS, iconv convierte "é" en "'e" y rompe
  # los cruces por comuna (p. ej., CHAITEN quedaba como CHAIT'EN).
  x <- chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", x)
  toupper(trimws(gsub("\\s+", " ", x)))
}

# Proporción con intervalo de confianza de Wilson (95%)
prop_ic <- function(eventos, n, z = 1.96) {
  p <- eventos / n
  centro <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  margen <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  data.frame(p = p, ic_inf = centro - margen, ic_sup = centro + margen)
}

# Tabla de inasistencia por una o más variables
tabla_nsp <- function(d, ...) {
  d |>
    group_by(...) |>
    summarise(citas = n(), inasistencias = sum(nsp), .groups = "drop") |>
    mutate(ic = prop_ic(inasistencias, citas)) |>
    tidyr::unpack(ic) |>
    mutate(across(c(p, ic_inf, ic_sup), ~ round(100 * .x, 1))) |>
    rename(pct_nsp = p)
}

# Números con coma decimal
fmt <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")

# Estilo gráfico común: sobrio, con una sola tinta de acento
COLOR_ACENTO <- "#2C6E91"
COLOR_GRIS   <- "#8A9BA3"
tema <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(color = "grey35"),
        plot.caption = element_text(color = "grey45", size = 9, hjust = 0),
        plot.title.position = "plot", plot.caption.position = "plot")
FUENTE <- "Fuente: base simulada con tendencias reales, Hospital de Puerto Montt (ene-jun 2026). Solo primeras consultas."

guardar <- function(grafico, nombre, ancho = 9, alto = 5.5) {
  ggsave(file.path(DIR_FIG, paste0(nombre, ".png")), grafico,
         width = ancho, height = alto, dpi = 300, bg = "white")
}

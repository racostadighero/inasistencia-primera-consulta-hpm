# =============================================================================
# 01_preparar_base.R
# Lee la base, selecciona las primeras consultas y crea las variables de análisis.
# Salida: datos/privados/base_analisis.rds (no se publica)
#         salidas/tablas/01_flujo_seleccion.csv
# =============================================================================

source("R/00_configuracion.R")

if (!file.exists(RUTA_BASE)) stop("No está la base. Ver datos/privados/LEEME.md")
d <- readxl::read_excel(RUTA_BASE, sheet = "datos")

# --- Selección ---------------------------------------------------------------
# La base trae TIPO INGRESO = NUEVO, pero mezcla tipos de atención. Las filas
# CONTROL (92% de inasistencia) y las teleconsultas (100%) reflejan cómo se
# registran, no cómo se comportan los pacientes. Por eso se analizan solo las
# primeras consultas (Tipo Atención = NUEVA), que es además el tema de la charla.
flujo <- data.frame(
  paso = c("Base completa (TIPO INGRESO = NUEVO)", "Tipo Atención = NUEVA"),
  citas = c(nrow(d), sum(d$`Tipo Atención` == "NUEVA", na.rm = TRUE)),
  pct_nsp = c(round(100 * mean(d$ASISTENCIA == "NSP"), 1),
              round(100 * mean(d$ASISTENCIA[d$`Tipo Atención` %in% "NUEVA"] == "NSP"), 1))
)
write.csv(flujo, file.path(DIR_TAB, "01_flujo_seleccion.csv"), row.names = FALSE)

d <- d |> filter(`Tipo Atención` == "NUEVA")

# --- Variables ---------------------------------------------------------------
prov_llanquihue <- c("PUERTO VARAS", "CALBUCO", "FRUTILLAR", "LLANQUIHUE",
                     "LOS MUERMOS", "MAULLIN", "FRESIA", "COCHAMO")
prov_chiloe <- c("ANCUD", "CASTRO", "QUELLON", "DALCAHUE", "CHONCHI", "QUEMCHI",
                 "QUEILEN", "QUINCHAO", "CURACO DE VELEZ", "PUQUELDON")
prov_palena <- c("HUALAIHUE", "CHAITEN", "FUTALEUFU", "PALENA")
prov_osorno <- c("OSORNO", "PUERTO OCTAY", "PURRANQUE", "PUYEHUE", "RIO NEGRO",
                 "SAN JUAN DE LA COSTA", "SAN PABLO")

prev <- toupper(d$prevision)

d <- d |>
  mutate(
    nsp = as.integer(ASISTENCIA == "NSP"),
    tramo_fonasa = case_when(
      grepl("FONASA A", prev) ~ "A",
      grepl("FONASA B", prev) ~ "B",
      grepl("FONASA C", prev) ~ "C",
      grepl("FONASA D", prev) ~ "D",
      TRUE ~ "Otra o sin dato"),
    tramo_fonasa = factor(tramo_fonasa, levels = c("D", "C", "B", "A", "Otra o sin dato")),
    grupo_edad = cut(edad_anhos, c(-1, 14, 29, 44, 59, 74, Inf),
                     labels = c("0-14", "15-29", "30-44", "45-59", "60-74", "75+")),
    grupo_edad = relevel(grupo_edad, ref = "45-59"),
    sexo = factor(sexo, levels = c("F", "M"), labels = c("Mujer", "Hombre")),
    comuna_norm = normalizar_comuna(comuna),
    territorio = case_when(
      is.na(comuna) ~ "Sin dato",
      comuna_norm == "PUERTO MONTT" ~ "Puerto Montt",
      comuna_norm %in% prov_llanquihue ~ "Resto prov. Llanquihue",
      comuna_norm %in% prov_chiloe ~ "Chiloé",
      comuna_norm %in% prov_palena ~ "Palena",
      comuna_norm %in% prov_osorno ~ "Osorno",
      TRUE ~ "Fuera de la región"),
    territorio = factor(territorio, levels = c("Puerto Montt", "Resto prov. Llanquihue",
                                               "Chiloé", "Palena", "Osorno",
                                               "Fuera de la región", "Sin dato")),
    # Servicio de salud según la comuna de residencia
    servicio_salud = factor(case_when(
      territorio %in% c("Puerto Montt", "Resto prov. Llanquihue", "Palena") ~ "SS Reloncaví",
      territorio == "Chiloé" ~ "SS Chiloé",
      territorio == "Osorno" ~ "SS Osorno",
      territorio == "Sin dato" ~ "Sin dato",
      TRUE ~ "Fuera de la región"),
      levels = c("SS Reloncaví", "SS Chiloé", "SS Osorno", "Fuera de la región", "Sin dato")),
    especialidad = especialidad_rem,
    fecha_cita = as.Date(dplyr::coalesce(`Fecha Citación`, `FECHA REGISTRO DE LA ATENCIÓN`))
  ) |>
  select(nsp, tramo_fonasa, grupo_edad, edad_anhos, sexo, comuna, comuna_norm,
         territorio, servicio_salud, especialidad, fecha_cita)

# Unifica especialidades escritas con distinta mayúscula
# (p. ej., "Medicina familiar" y "Medicina Familiar"): se conserva la forma
# más frecuente.
d <- d |>
  mutate(clave_esp = tolower(especialidad)) |>
  group_by(clave_esp) |>
  mutate(especialidad = names(which.max(table(especialidad)))) |>
  ungroup() |>
  select(-clave_esp)

saveRDS(d, RUTA_ANALISIS)
cat("Primeras consultas:", nrow(d), "| inasistencia:", round(100 * mean(d$nsp), 1), "%\n")

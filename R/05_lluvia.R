# =============================================================================
# 05_lluvia.R  ·  ANÁLISIS EXPLORATORIO
# ¿La lluvia del día de la cita afecta a todos por igual?
#
# Entrada: datos/publicos/precipitacion_estaciones_2026.csv
#   Tres columnas: fecha (AAAA-MM-DD), estacion y precipitacion_mm.
#   Fuente: Dirección Meteorológica de Chile (climatologia.meteochile.gob.cl),
#   precipitación diaria de enero a junio de 2026. CR2MET aún no cubre 2026.
#   Estaciones (producto "Agua caída diaria", red DMC): El Tepual (410005),
#   Mocopulli (420014), Alto Palena (430004) y Cañal Bajo (400009). "s/p" = 0 mm.
#   La DMC no publica Chaitén ni Futaleufú en este producto: Chaitén usa
#   Mocopulli (al otro lado del golfo), Hualaihué usa El Tepual y Futaleufú y
#   Palena usan Alto Palena. Ver la tabla ESTACION_COMUNA, abajo.
#
# Limitaciones: cuatro estaciones representan de forma aproximada la lluvia de
# comunas extensas, y el período (enero a junio) no incluye el invierno más
# lluvioso.
# Salida: salidas/tablas/05_*.csv y salidas/figuras/05_*.png
# =============================================================================

source("R/00_configuracion.R")
RUTA_LLUVIA <- "datos/publicos/precipitacion_estaciones_2026.csv"

# Estación de referencia para cada comuna (nombres como en la columna 'estacion')
ESTACION_COMUNA <- c(
  "PUERTO MONTT" = "El Tepual", "PUERTO VARAS" = "El Tepual", "CALBUCO" = "El Tepual",
  "FRUTILLAR" = "El Tepual", "LLANQUIHUE" = "El Tepual", "LOS MUERMOS" = "El Tepual",
  "MAULLIN" = "El Tepual", "FRESIA" = "El Tepual", "COCHAMO" = "El Tepual",
  "ANCUD" = "Mocopulli", "CASTRO" = "Mocopulli", "QUELLON" = "Mocopulli",
  "DALCAHUE" = "Mocopulli", "CHONCHI" = "Mocopulli", "QUEMCHI" = "Mocopulli",
  "QUEILEN" = "Mocopulli", "QUINCHAO" = "Mocopulli", "CURACO DE VELEZ" = "Mocopulli",
  "PUQUELDON" = "Mocopulli",
  "CHAITEN" = "Mocopulli", "HUALAIHUE" = "El Tepual",
  "FUTALEUFU" = "Alto Palena", "PALENA" = "Alto Palena",
  "OSORNO" = "Cañal Bajo", "PURRANQUE" = "Cañal Bajo", "RIO NEGRO" = "Cañal Bajo",
  "SAN PABLO" = "Cañal Bajo", "PUERTO OCTAY" = "Cañal Bajo", "PUYEHUE" = "Cañal Bajo",
  "SAN JUAN DE LA COSTA" = "Cañal Bajo")
if (!file.exists(RUTA_LLUVIA)) {
  message("Falta ", RUTA_LLUVIA, ": se omite el análisis de lluvia (ver datos/publicos/LEEME.md).")
} else {

lluvia <- read.csv(RUTA_LLUVIA, fileEncoding = "UTF-8") |>
  transmute(fecha_cita = as.Date(fecha), estacion = trimws(estacion),
            mm = as.numeric(precipitacion_mm))

faltan_est <- setdiff(unique(ESTACION_COMUNA), unique(lluvia$estacion))
if (length(faltan_est) > 0)
  warning("Estaciones sin datos (sus comunas quedan fuera): ", paste(faltan_est, collapse = ", "))

d <- readRDS(RUTA_ANALISIS) |>
  mutate(estacion = unname(ESTACION_COMUNA[comuna_norm])) |>
  inner_join(lluvia, by = c("fecha_cita", "estacion")) |>
  mutate(
    lluvia = cut(mm, c(-Inf, 1, 10, Inf), right = FALSE,
                 labels = c("Seco (<1 mm)", "Lluvia (1-10 mm)", "Lluvia intensa (10+ mm)")),
    zona = case_when(territorio == "Puerto Montt" ~ "Puerto Montt",
                     territorio == "Resto prov. Llanquihue" ~ "Resto prov. Llanquihue",
                     territorio %in% c("Chiloé", "Palena") ~ "Chiloé y Palena",
                     TRUE ~ NA_character_),
    zona = factor(zona, levels = c("Puerto Montt", "Resto prov. Llanquihue", "Chiloé y Palena"))
  ) |>
  filter(!is.na(zona))

cat("Citas con dato de lluvia:", nrow(d), "| días:", n_distinct(d$fecha_cita), "\n")
print(table(distinct(d, estacion, fecha_cita, lluvia)[, c("estacion", "lluvia")]))

t_ll <- tabla_nsp(d, zona, lluvia)
write.csv(t_ll, file.path(DIR_TAB, "05_nsp_lluvia_zona.csv"), row.names = FALSE)

g <- ggplot(t_ll, aes(x = lluvia, y = pct_nsp, group = zona)) +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0, color = COLOR_GRIS,
                position = position_dodge(width = 0.45)) +
  geom_line(aes(color = zona), position = position_dodge(width = 0.45), linewidth = 0.8) +
  geom_point(aes(color = zona), size = 3, position = position_dodge(width = 0.45)) +
  scale_color_manual(values = c("Puerto Montt" = "#B9C6CC", "Resto prov. Llanquihue" = COLOR_GRIS,
                                "Chiloé y Palena" = COLOR_ACENTO), name = NULL) +
  scale_y_continuous(labels = function(y) paste0(fmt(y, 0), "%"), limits = c(0, NA)) +
  labs(x = "Agua caída el día de la cita (estación más cercana a la comuna)", y = "Inasistencia",
       title = "La lluvia suma poco; la distancia pesa más",
       subtitle = "Análisis exploratorio: inasistencia según lluvia del día y zona de residencia",
       caption = paste(FUENTE, "Lluvia: DMC, cuatro estaciones de la región.")) +
  tema + theme(legend.position = "top", panel.grid.major.y = element_line(color = "grey92"))
guardar(g, "05_nsp_lluvia_zona")

# Modelo: ¿el efecto de la lluvia intensa cambia según la zona? (interacción)
d$lluvia_intensa <- as.integer(d$mm >= 10)
m <- lme4::glmer(nsp ~ lluvia_intensa * zona + tramo_fonasa + grupo_edad + sexo +
                   (1 | especialidad) + (1 | estacion:fecha_cita),
                 data = d, family = binomial,
                 control = lme4::glmerControl(optimizer = "bobyqa"))
co <- summary(m)$coefficients
or <- data.frame(termino = rownames(co), OR = round(exp(co[, 1]), 2),
                 ic_inf = round(exp(co[, 1] - 1.96 * co[, 2]), 2),
                 ic_sup = round(exp(co[, 1] + 1.96 * co[, 2]), 2),
                 p = signif(co[, 4], 2), row.names = NULL) |>
  filter(grepl("lluvia", termino))
write.csv(or, file.path(DIR_TAB, "05_modelo_lluvia_or.csv"), row.names = FALSE)
print(or)
cat("Lectura: 'lluvia_intensa' es el efecto en Puerto Montt; las interacciones dicen cuánto cambia en cada zona.\n")
}

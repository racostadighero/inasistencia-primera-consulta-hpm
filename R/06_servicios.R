# =============================================================================
# 06_servicios.R
# ¿Quién usa la oferta de primera consulta del Hospital de Puerto Montt?
# Compara a los pacientes según el servicio de salud de su comuna de residencia:
#   - SS del Reloncaví: provincias de Llanquihue y Palena
#   - SS de Chiloé:     provincia de Chiloé
#   - SS de Osorno:     provincia de Osorno
#
# Entrada pública: datos/publicos/poblacion_los_lagos_total.csv (Censo 2024,
# INE; copia del repositorio datos-los-lagos).
#
# Advertencias:
#   - La base cubre un semestre (enero a junio de 2026). Las tasas son de
#     consultas nuevas por 10.000 habitantes en ese semestre.
#   - Se usa la población total, no la población FONASA: las tasas son
#     comparables entre servicios, pero no miden cobertura exacta.
#   - Chiloé y Osorno tienen sus propios hospitales de especialidad. Lo que se
#     ve aquí es cuánto dependen del Hospital de Puerto Montt (derivación),
#     no cuánta especialidad reciben en total.
# =============================================================================

source("R/00_configuracion.R")
d <- readRDS(RUTA_ANALISIS)

RUTA_POBLACION <- "datos/publicos/poblacion_los_lagos_total.csv"
origen <- "../datos-los-lagos/datos/procesados/poblacion_los_lagos_total.csv"
if (!file.exists(RUTA_POBLACION) && file.exists(origen)) file.copy(origen, RUTA_POBLACION)

NIVELES_SS <- c("SS Reloncaví", "SS Chiloé", "SS Osorno")
COLORES_SS <- c("SS Reloncaví" = COLOR_ACENTO, "SS Chiloé" = "#C9822B", "SS Osorno" = "#6B8E4E")

servicio_de <- function(codigo) {
  prov <- codigo %/% 100
  factor(dplyr::case_when(prov %in% c(101, 104) ~ "SS Reloncaví",
                          prov == 102 ~ "SS Chiloé",
                          prov == 103 ~ "SS Osorno"), levels = NIVELES_SS)
}

poblacion <- read.csv(RUTA_POBLACION, fileEncoding = "UTF-8") |>
  transmute(comuna_norm = normalizar_comuna(nombre_comuna),
            servicio = servicio_de(codigo_comuna),
            poblacion = poblacion_base)

# La columna servicio_salud se crea en 01_preparar_base.R a partir de la
# comuna de residencia. Aquí se dejan solo los tres servicios de la región.
d_ss <- d |>
  filter(servicio_salud %in% NIVELES_SS) |>
  mutate(servicio = factor(servicio_salud, levels = NIVELES_SS))
pob_ss <- poblacion |> group_by(servicio) |> summarise(poblacion = sum(poblacion))

# --- 1. Resumen por servicio -------------------------------------------------
t_ss <- tabla_nsp(d_ss, servicio) |>
  left_join(pob_ss, by = "servicio") |>
  mutate(pct_citas = round(100 * citas / sum(citas), 1),
         tasa_10mil = round(1e4 * citas / poblacion, 1)) |>
  relocate(poblacion, pct_citas, tasa_10mil, .after = citas)
write.csv(t_ss, "salidas/tablas/06_servicios_resumen.csv", row.names = FALSE)

# --- 2. Uso por especialidad y servicio --------------------------------------
t_esp <- d_ss |>
  count(especialidad, servicio, name = "citas", .drop = FALSE) |>
  left_join(pob_ss, by = "servicio") |>
  group_by(especialidad) |>
  mutate(total_esp = sum(citas),
         pct_fuera_reloncavi = round(100 * sum(citas[servicio != "SS Reloncaví"]) / total_esp, 1)) |>
  ungroup() |>
  mutate(tasa_10mil = round(1e4 * citas / poblacion, 2))
write.csv(t_esp, "salidas/tablas/06_servicios_especialidad.csv", row.names = FALSE)

# Versión ancha: una fila por especialidad, una columna de citas por servicio
t_esp_ancha <- t_esp |>
  select(especialidad, servicio, citas) |>
  tidyr::pivot_wider(names_from = servicio, values_from = citas) |>
  left_join(distinct(t_esp, especialidad, total = total_esp, pct_fuera_reloncavi), by = "especialidad") |>
  arrange(desc(total))
write.csv(t_esp_ancha, "salidas/tablas/06_oferta_especialidad_servicio.csv", row.names = FALSE)

# Especialidades que más atienden a pacientes de Chiloé y Osorno
# (mínimo 100 consultas para que el porcentaje sea estable)
t_deriv <- t_esp |>
  distinct(especialidad, total_esp, pct_fuera_reloncavi) |>
  filter(total_esp >= 100) |>
  arrange(desc(pct_fuera_reloncavi))
write.csv(t_deriv, "salidas/tablas/06_especialidades_derivacion.csv", row.names = FALSE)

# --- 3. Inasistencia por servicio y especialidad -----------------------------
# Solo celdas con al menos 30 citas; el resto se omite por inestable.
t_nsp_esp <- tabla_nsp(d_ss, especialidad, servicio) |> filter(citas >= 30)
write.csv(t_nsp_esp, "salidas/tablas/06_nsp_servicio_especialidad.csv", row.names = FALSE)

# --- 4. Modelo: ¿difiere la inasistencia por servicio, a igual especialidad? -
# Mismo ajuste que 03_modelo.R, con el servicio en lugar del territorio.
m_ss <- lme4::glmer(nsp ~ servicio + tramo_fonasa + grupo_edad + sexo + (1 | especialidad),
                    data = d_ss, family = binomial,
                    control = lme4::glmerControl(optimizer = "bobyqa"))
ic_ss <- confint(m_ss, parm = "beta_", method = "Wald")
or_ss <- data.frame(termino = rownames(ic_ss),
                    or = round(exp(lme4::fixef(m_ss)), 2),
                    ic_inf = round(exp(ic_ss[, 1]), 2),
                    ic_sup = round(exp(ic_ss[, 2]), 2)) |>
  filter(grepl("^servicio", termino))
write.csv(or_ss, "salidas/tablas/06_modelo_servicio_or.csv", row.names = FALSE)

# --- Figuras -----------------------------------------------------------------
# A. Inasistencia por servicio
g_nsp <- ggplot(t_ss, aes(x = pct_nsp, y = forcats::fct_rev(servicio), colour = servicio)) +
  geom_errorbarh(aes(xmin = ic_inf, xmax = ic_sup), height = 0.15, linewidth = 0.8) +
  geom_point(size = 3.5) +
  geom_text(aes(label = paste0(fmt(pct_nsp), " %  (n = ", trimws(format(citas, big.mark = ".")), ")")),
            vjust = -1.2, size = 3.6, show.legend = FALSE) +
  scale_colour_manual(values = COLORES_SS, guide = "none") +
  scale_x_continuous(labels = \(x) paste0(fmt(x, 0), " %"), limits = c(0, NA)) +
  labs(title = "Chiloé y Osorno faltan lo mismo que el Reloncaví",
       subtitle = "Inasistencia a la primera consulta en el Hospital de Puerto Montt según servicio de salud de residencia",
       x = "Inasistencia (IC 95 %)", y = NULL, caption = FUENTE) +
  tema
guardar(g_nsp, "06_nsp_servicio", alto = 4)

# B. Uso de la oferta por especialidad: % de primeras consultas por servicio
# Incluye a los pacientes de fuera de la región ("Otros SS"). Cada barra suma
# 100 %; se muestran porcentajes y no tasas, porque "Otros SS" no tiene una
# población de referencia comparable.
NIVELES_4 <- c(NIVELES_SS, "Otros SS")
COLORES_4 <- c(COLORES_SS, "Otros SS" = COLOR_GRIS)
top_esp <- t_deriv |> slice_max(total_esp, n = 15) |> pull(especialidad)
t_esp4 <- d |>
  filter(servicio_salud != "Sin dato", especialidad %in% top_esp) |>
  mutate(servicio = factor(ifelse(servicio_salud == "Fuera de la región", "Otros SS",
                                  as.character(servicio_salud)), levels = NIVELES_4)) |>
  count(especialidad, servicio, name = "citas") |>
  group_by(especialidad) |> mutate(total = sum(citas)) |> ungroup()
write.csv(t_esp4, "salidas/tablas/06_oferta_especialidad_4servicios.csv", row.names = FALSE)

t_pct <- t_esp4 |>
  group_by(especialidad) |>
  mutate(pct = 100 * citas / sum(citas),
         pct_reloncavi = sum(pct[servicio == "SS Reloncaví"])) |>
  ungroup() |>
  mutate(especialidad = forcats::fct_reorder(especialidad, -pct_reloncavi),
         etiqueta = ifelse(pct >= 8, paste0(fmt(pct, 0), " %"), ""))

g_tasa <- ggplot(t_pct, aes(x = pct, y = especialidad, fill = servicio)) +
  geom_col(width = 0.7, position = position_fill(reverse = TRUE)) +
  geom_text(aes(x = pct / 100, label = etiqueta), position = position_fill(reverse = TRUE, vjust = 0.5),
            colour = "white", size = 3.2) +
  geom_text(data = distinct(t_pct, especialidad, total),
            aes(x = 1.01, y = especialidad, label = paste0("n = ", trimws(format(total, big.mark = ".")))),
            inherit.aes = FALSE, hjust = 0, size = 3.1, colour = COLOR_GRIS) +
  scale_fill_manual(values = COLORES_4, name = NULL) +
  scale_x_continuous(labels = \(x) paste0(fmt(100 * x, 0), " %"), breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = c(0, 0.1))) +
  coord_cartesian(clip = "off") +
  labs(title = "La oferta del hospital la usa sobre todo el Reloncaví",
       subtitle = "% de primeras consultas según servicio de residencia, ene-jun 2026 (15 especialidades con más citas)",
       x = "% de las primeras consultas de cada especialidad", y = NULL, caption = FUENTE) +
  tema + theme(legend.position = "top", panel.grid.major.y = element_blank())
guardar(g_tasa, "06_tasa_servicio_especialidad", ancho = 10, alto = 6.5)

# C. Especialidades con más pacientes de otros servicios
g_deriv <- t_deriv |>
  slice_max(pct_fuera_reloncavi, n = 12) |>
  mutate(especialidad = forcats::fct_reorder(especialidad, pct_fuera_reloncavi)) |>
  ggplot(aes(x = pct_fuera_reloncavi, y = especialidad)) +
  geom_col(fill = COLOR_ACENTO, width = 0.65) +
  geom_text(aes(label = paste0(fmt(pct_fuera_reloncavi), " %")), hjust = -0.15, size = 3.5) +
  scale_x_continuous(labels = \(x) paste0(fmt(x, 0), " %"), expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Donde el hospital es referente para toda la región",
       subtitle = "Porcentaje de primeras consultas de pacientes de Chiloé y Osorno (especialidades con 100 citas o más)",
       x = NULL, y = NULL, caption = FUENTE) +
  tema
guardar(g_deriv, "06_especialidades_derivacion", alto = 5.5)

message("06_servicios.R listo")

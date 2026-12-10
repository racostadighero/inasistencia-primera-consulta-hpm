# =============================================================================
# 02_descriptivo.R
# Inasistencia según tramo de FONASA, edad, sexo, territorio y especialidad.
# Salida: salidas/tablas/02_*.csv y salidas/figuras/02_*.png
# =============================================================================

source("R/00_configuracion.R")
d <- readRDS(RUTA_ANALISIS)
global <- round(100 * mean(d$nsp), 1)

# --- Tablas ------------------------------------------------------------------
t_fonasa  <- tabla_nsp(d, tramo_fonasa)
t_edad    <- tabla_nsp(d, grupo_edad) |> arrange(grupo_edad)
t_sexo    <- tabla_nsp(d, sexo)
t_terr    <- tabla_nsp(d, territorio)
t_esp     <- tabla_nsp(d, especialidad) |> filter(citas >= 200) |> arrange(desc(pct_nsp))

write.csv(t_fonasa, file.path(DIR_TAB, "02_nsp_tramo_fonasa.csv"), row.names = FALSE)
write.csv(t_edad,   file.path(DIR_TAB, "02_nsp_edad.csv"),         row.names = FALSE)
write.csv(t_sexo,   file.path(DIR_TAB, "02_nsp_sexo.csv"),         row.names = FALSE)
write.csv(t_terr,   file.path(DIR_TAB, "02_nsp_territorio.csv"),   row.names = FALSE)
write.csv(t_esp,    file.path(DIR_TAB, "02_nsp_especialidad.csv"), row.names = FALSE)

# --- Gráfico tipo: puntos con intervalo y línea de referencia ----------------
grafico_puntos <- function(t, var, titulo, subtitulo, destacar = NULL) {
  t <- t |> mutate(etiqueta = .data[[var]],
                   destacado = etiqueta %in% destacar)
  ggplot(t, aes(x = pct_nsp, y = etiqueta)) +
    geom_vline(xintercept = global, linetype = "dashed", color = "grey60") +
    annotate("text", x = global, y = Inf, label = paste0("Total ", fmt(global), "%"),
             vjust = 1.2, hjust = -0.05, size = 3.4, color = "grey40") +
    geom_errorbarh(aes(xmin = ic_inf, xmax = ic_sup), height = 0, color = COLOR_GRIS) +
    geom_point(aes(color = destacado), size = 3.2, show.legend = FALSE) +
    geom_text(aes(label = paste0(fmt(pct_nsp), "%")), nudge_y = 0.32, size = 3.5, color = "grey20") +
    scale_color_manual(values = c(`FALSE` = COLOR_GRIS, `TRUE` = COLOR_ACENTO)) +
    scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA)) +
    labs(x = "Inasistencia a la primera consulta (IC 95%)", y = NULL,
         title = titulo, subtitle = subtitulo, caption = FUENTE) +
    tema
}

g1 <- grafico_puntos(t_fonasa |> mutate(tramo_fonasa = factor(tramo_fonasa, levels = rev(levels(tramo_fonasa)))),
                     "tramo_fonasa",
                     "A menor ingreso, más inasistencia",
                     "Inasistencia según tramo de FONASA (A = menores ingresos)",
                     destacar = "A")
guardar(g1, "02_nsp_tramo_fonasa")

g2 <- grafico_puntos(t_terr |> mutate(territorio = factor(territorio, levels = rev(levels(territorio)))),
                     "territorio",
                     "Palena casi duplica la inasistencia de Puerto Montt",
                     "Inasistencia según territorio de residencia",
                     destacar = "Palena")
guardar(g2, "02_nsp_territorio")

g3 <- grafico_puntos(t_edad |> mutate(grupo_edad = factor(grupo_edad, levels = c("0-14", "15-29", "30-44", "45-59", "60-74", "75+"))),
                     "grupo_edad",
                     "Niños y jóvenes faltan más",
                     "Inasistencia según grupo de edad (años)",
                     destacar = c("0-14", "15-29"))
guardar(g3, "02_nsp_edad")

g4 <- grafico_puntos(t_esp |> mutate(especialidad = factor(especialidad, levels = rev(especialidad))),
                     "especialidad",
                     "La inasistencia cambia mucho entre especialidades",
                     "Especialidades con 200 o más primeras consultas",
                     destacar = head(t_esp$especialidad, 3)) +
  theme(axis.text.y = element_text(size = 9.5))
guardar(g4, "02_nsp_especialidad", alto = 9)

cat("Tablas y gráficos descriptivos listos.\n")

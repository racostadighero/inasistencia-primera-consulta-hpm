# =============================================================================
# 03_modelo.R
# Regresión logística de efectos mixtos: inasistencia según tramo de FONASA,
# edad, sexo y territorio, con un intercepto aleatorio por especialidad.
#
# Por qué efectos mixtos: la inasistencia varía mucho entre especialidades y
# algunas casi no tienen inasistencias. Un modelo con una variable por
# especialidad no converge bien; el intercepto aleatorio absorbe esa variación.
# Salida: salidas/tablas/03_modelo_or.csv y salidas/figuras/03_modelo_or.png
# =============================================================================

source("R/00_configuracion.R")
d <- readRDS(RUTA_ANALISIS) |>
  filter(territorio != "Sin dato") |>
  droplevels()

m <- lme4::glmer(
  nsp ~ tramo_fonasa + grupo_edad + sexo + territorio + (1 | especialidad),
  data = d, family = binomial,
  control = lme4::glmerControl(optimizer = "bobyqa")
)

# OR con IC 95% de Wald
co <- summary(m)$coefficients
or <- data.frame(
  termino = rownames(co),
  OR      = exp(co[, "Estimate"]),
  ic_inf  = exp(co[, "Estimate"] - 1.96 * co[, "Std. Error"]),
  ic_sup  = exp(co[, "Estimate"] + 1.96 * co[, "Std. Error"]),
  p       = co[, "Pr(>|z|)"],
  row.names = NULL
) |>
  filter(termino != "(Intercept)") |>
  mutate(
    grupo = case_when(grepl("^tramo", termino) ~ "Tramo FONASA (ref.: D)",
                      grepl("^grupo_edad", termino) ~ "Edad (ref.: 45-59)",
                      grepl("^sexo", termino) ~ "Sexo (ref.: mujer)",
                      TRUE ~ "Territorio (ref.: Puerto Montt)"),
    categoria = sub("^(tramo_fonasa|grupo_edad|sexo|territorio)", "", termino),
    across(c(OR, ic_inf, ic_sup), ~ round(.x, 2)),
    p = signif(p, 2)
  )
write.csv(or, file.path(DIR_TAB, "03_modelo_or.csv"), row.names = FALSE)

var_esp <- as.data.frame(lme4::VarCorr(m))$vcov[1]
cat("Varianza entre especialidades (escala logit):", round(var_esp, 2), "\n")
cat("Citas en el modelo:", nrow(d), "\n")

# --- Gráfico de OR ------------------------------------------------------------
or$categoria <- factor(or$categoria, levels = rev(unique(or$categoria)))
or$grupo <- factor(or$grupo, levels = c("Tramo FONASA (ref.: D)", "Territorio (ref.: Puerto Montt)",
                                        "Edad (ref.: 45-59)", "Sexo (ref.: mujer)"))
or$destacado <- or$ic_inf > 1 & or$OR >= 1.25

g <- ggplot(or, aes(x = OR, y = categoria)) +
  geom_vline(xintercept = 1, color = "grey55") +
  geom_errorbarh(aes(xmin = ic_inf, xmax = ic_sup), height = 0, color = COLOR_GRIS) +
  geom_point(aes(color = destacado), size = 3, show.legend = FALSE) +
  geom_text(aes(label = fmt(OR, 2)), nudge_y = 0.35, size = 3.3, color = "grey20") +
  scale_color_manual(values = c(`FALSE` = COLOR_GRIS, `TRUE` = COLOR_ACENTO)) +
  scale_x_log10(breaks = c(0.5, 0.75, 1, 1.5, 2, 3), labels = function(x) fmt(x, 2)) +
  facet_grid(grupo ~ ., scales = "free_y", space = "free_y", switch = "y") +
  labs(x = "Odds ratio de inasistencia (escala logarítmica, IC 95%)", y = NULL,
       title = "Menor ingreso, distancia y juventud aumentan la inasistencia",
       subtitle = "Modelo logístico de efectos mixtos, ajustado por especialidad",
       caption = FUENTE) +
  tema +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, face = "bold", hjust = 1),
        panel.spacing = unit(0.8, "lines"))
guardar(g, "03_modelo_or", alto = 7)

cat("Modelo listo.\n")

# =============================================================================
# 04_territorio.R
# Capa territorial: inasistencia por comuna, pobreza comunal y distancia a
# Puerto Montt. Incluye un mapa y un modelo multinivel (persona + comuna).
#
# Entradas públicas (datos/publicos/):
#   - pobreza_comunal_los_lagos.csv: estimaciones oficiales de pobreza comunal
#     2024 (Observatorio Social, MDSF, método de áreas pequeñas). No se usa el
#     microdato CASEN porque no es representativo a nivel comunal.
#   - mapa_comunas_los_lagos.rds: límites comunales (objeto sf). Si no está,
#     se usa el paquete chilemapas.
#
# Advertencia: cruzar datos de personas con datos de comunas permite describir
# territorios, no atribuir a cada persona la pobreza de su comuna (falacia
# ecológica). Por eso el modelo final incluye ambos niveles a la vez.
# =============================================================================

source("R/00_configuracion.R")
library(sf)
d <- readRDS(RUTA_ANALISIS)

# --- Insumos públicos --------------------------------------------------------
# Si no están en datos/publicos/, se copian desde el repositorio hermano
# datos-los-lagos (mismo origen: proyecto CECAN).
origen <- "../datos-los-lagos/datos/procesados"
if (!file.exists(RUTA_POBREZA) && file.exists(file.path(origen, "pobreza_casen_los_lagos.csv")))
  file.copy(file.path(origen, "pobreza_casen_los_lagos.csv"), RUTA_POBREZA)
if (!file.exists(RUTA_MAPA) && file.exists(file.path(origen, "mapa_comunas_los_lagos.rds")))
  file.copy(file.path(origen, "mapa_comunas_los_lagos.rds"), RUTA_MAPA)
pobreza <- read.csv(RUTA_POBREZA, fileEncoding = "UTF-8")
names(pobreza) <- tolower(names(pobreza))
pobreza <- pobreza |>
  transmute(codigo_comuna = as.integer(codigo_comuna),
            comuna_norm = normalizar_comuna(nombre_comuna),
            pobreza_ingresos = tasa_pobreza_ingresos,
            pobreza_multidim = tasa_pobreza_multidimensional) |>
  # Las tasas vienen como proporción (0,13): se pasan a porcentaje (13)
  mutate(across(c(pobreza_ingresos, pobreza_multidim),
                \(x) if (max(x, na.rm = TRUE) <= 1) 100 * x else x))

if (file.exists(RUTA_MAPA)) {
  mapa <- readRDS(RUTA_MAPA)
} else if (requireNamespace("chilemapas", quietly = TRUE)) {
  mapa <- chilemapas::mapa_comunas |> dplyr::filter(codigo_region == "10")
} else {
  stop("Falta el mapa: agrega datos/publicos/mapa_comunas_los_lagos.rds o instala chilemapas")
}
mapa <- sf::st_as_sf(mapa)
mapa$codigo_comuna <- as.integer(mapa$codigo_comuna)
mapa <- mapa |> select(codigo_comuna, geometry)

# Distancia en línea recta desde el interior de cada comuna al centro de
# Puerto Montt. No es tiempo de viaje: no refleja barcazas ni caminos.
mapa_utm <- sf::st_transform(mapa, 32718)
ref <- sf::st_sfc(sf::st_point(REF_PUERTO_MONTT[c("lon", "lat")]), crs = 4326) |>
  sf::st_transform(32718)
mapa$distancia_km <- as.numeric(sf::st_distance(sf::st_point_on_surface(mapa_utm), ref)) / 1000

territorio_comunal <- sf::st_drop_geometry(mapa) |>
  left_join(pobreza, by = "codigo_comuna")

# --- Inasistencia por comuna (solo residentes de la región) ------------------
t_com <- d |>
  inner_join(territorio_comunal, by = "comuna_norm") |>
  tabla_nsp(codigo_comuna, comuna_norm) |>
  left_join(territorio_comunal |> select(-comuna_norm), by = "codigo_comuna") |>
  arrange(desc(pct_nsp))

sin_cruce <- setdiff(unique(d$comuna_norm[d$territorio %in% c("Puerto Montt", "Resto prov. Llanquihue",
                                                               "Chiloé", "Palena", "Osorno")]),
                     territorio_comunal$comuna_norm)
if (length(sin_cruce) > 0) warning("Comunas sin cruce con el mapa: ", paste(sin_cruce, collapse = ", "))

write.csv(t_com |> mutate(distancia_km = round(distancia_km)),
          file.path(DIR_TAB, "04_nsp_comuna.csv"), row.names = FALSE)

t_com50 <- t_com |> filter(citas >= 50)
cor_dist <- cov.wt(cbind(t_com50$pct_nsp, t_com50$distancia_km), wt = t_com50$citas, cor = TRUE)$cor[1, 2]
cor_pob  <- cov.wt(cbind(t_com50$pct_nsp, t_com50$pobreza_multidim), wt = t_com50$citas, cor = TRUE)$cor[1, 2]
cat("Correlación ponderada (comunas con 50+ citas): distancia", round(cor_dist, 2),
    "| pobreza multidimensional", round(cor_pob, 2), "\n")

# --- Mapa --------------------------------------------------------------------
mapa_nsp <- mapa |>
  left_join(t_com |> select(codigo_comuna, comuna_norm, citas, pct_nsp), by = "codigo_comuna") |>
  mutate(pct_mapa = ifelse(!is.na(citas) & citas >= 50, pct_nsp, NA))

etiquetas <- mapa_nsp |>
  filter(!is.na(pct_mapa) & pct_mapa >= 18 | comuna_norm == "PUERTO MONTT") |>
  sf::st_transform(32718) |>
  sf::st_point_on_surface() |>
  sf::st_transform(sf::st_crs(mapa)) |>
  mutate(texto = paste0(tools::toTitleCase(tolower(comuna_norm)), "\n", fmt(pct_mapa), "%"))

g_mapa <- ggplot(mapa_nsp) +
  geom_sf(aes(fill = pct_mapa), color = "white", linewidth = 0.25) +
  geom_sf_text(data = etiquetas, aes(label = texto), size = 3, lineheight = 0.9, color = "grey15") +
  scale_fill_gradient(low = "#DCE8EE", high = COLOR_ACENTO, na.value = "grey90",
                      name = "Inasistencia (%)", labels = function(x) fmt(x, 0)) +
  labs(title = "La inasistencia crece hacia el sur y la cordillera",
       subtitle = "Primeras consultas por comuna de residencia (gris: menos de 50 citas)",
       caption = FUENTE, x = NULL, y = NULL) +
  tema + theme(axis.text = element_blank(), panel.grid = element_blank(),
               legend.position = "right")
guardar(g_mapa, "04_mapa_nsp_comuna", ancho = 7.5, alto = 9)

# --- Dispersión: distancia y pobreza ----------------------------------------
dispersion <- function(var, xlab, titulo, archivo) {
  t <- t_com50 |> mutate(x = .data[[var]],
                         nombre = tools::toTitleCase(tolower(comuna_norm)),
                         etiqueta = ifelse(pct_nsp >= 16 | nombre == "Puerto Montt", nombre, NA))
  g <- ggplot(t, aes(x = x, y = pct_nsp)) +
    geom_smooth(method = "lm", formula = y ~ x, mapping = aes(weight = citas),
                se = FALSE, color = "grey65", linewidth = 0.7, linetype = "dashed") +
    geom_point(aes(size = citas), color = COLOR_ACENTO, alpha = 0.75) +
    geom_text(aes(label = etiqueta), nudge_y = 0.9, size = 3.3, color = "grey20", na.rm = TRUE) +
    scale_size_area(max_size = 12, name = "Citas") +
    scale_y_continuous(labels = function(y) paste0(fmt(y, 0), "%")) +
    labs(x = xlab, y = "Inasistencia", title = titulo,
         subtitle = "Comunas de la región con 50 o más primeras consultas; tamaño = número de citas",
         caption = FUENTE) +
    tema + theme(panel.grid.major.y = element_line(color = "grey92"))
  guardar(g, archivo)
}
dispersion("distancia_km", "Distancia en línea recta al centro de Puerto Montt (km)",
           "Mientras más lejos de Puerto Montt, más inasistencia", "04_nsp_distancia")
dispersion("pobreza_multidim", "Pobreza multidimensional comunal 2024 (%)",
           "La pobreza de la comuna no explica la inasistencia", "04_nsp_pobreza")

# --- Modelo multinivel: persona y comuna -------------------------------------
dm <- d |>
  inner_join(territorio_comunal, by = "comuna_norm") |>
  filter(!is.na(pobreza_multidim)) |>
  mutate(distancia_100km = distancia_km / 100,
         pobreza_10pp = pobreza_multidim / 10)

m2 <- lme4::glmer(
  nsp ~ tramo_fonasa + grupo_edad + sexo + distancia_100km + pobreza_10pp +
    (1 | especialidad) + (1 | comuna_norm),
  data = dm, family = binomial,
  control = lme4::glmerControl(optimizer = "bobyqa")
)
co <- summary(m2)$coefficients
or2 <- data.frame(termino = rownames(co),
                  OR = round(exp(co[, 1]), 2),
                  ic_inf = round(exp(co[, 1] - 1.96 * co[, 2]), 2),
                  ic_sup = round(exp(co[, 1] + 1.96 * co[, 2]), 2),
                  p = signif(co[, 4], 2), row.names = NULL) |>
  filter(termino != "(Intercept)")
write.csv(or2, file.path(DIR_TAB, "04_modelo_multinivel_or.csv"), row.names = FALSE)
print(or2[or2$termino %in% c("distancia_100km", "pobreza_10pp", "tramo_fonasaA", "tramo_fonasaB"), ])

cat("Capa territorial lista.\n")

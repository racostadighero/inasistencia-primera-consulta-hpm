# ¿Quién pierde su primera consulta de especialidad?

**Inasistencia y equidad en la atención ambulatoria del Hospital de Puerto Montt**

Charla magistral | Jornada de Vinculación con el Medio | Departamento de Salud Pública, Universidad San Sebastián. 

Roberto Acosta Dighero

---

Este repositorio contiene el código y la presentación de la charla. Cualquier persona puede revisar cómo se obtuvo cada cifra y reutilizar el análisis con sus propios datos.

**La base de datos no se publica.** Es una base simulada con tendencias reales, construida a partir de registros de atención del Hospital de Puerto Montt (enero a junio de 2026). Aun despersonalizada, contiene registros individuales. Las cifras de la charla deben leerse como un ejercicio metodológico, no como indicadores oficiales del hospital.

## La pregunta

¿La inasistencia a la primera consulta de especialidad se distribuye igual en toda la población, o la concentran algunos grupos según su nivel de ingresos, su territorio o su edad?

## Qué hace cada script

| Script | Qué hace | Salidas |
|---|---|---|
| `R/00_configuracion.R` | Paquetes, rutas, funciones y estilo de gráficos | — |
| `R/01_preparar_base.R` | Selecciona las primeras consultas y crea las variables | `01_flujo_seleccion.csv` |
| `R/02_descriptivo.R` | Inasistencia por tramo de FONASA, territorio, edad, sexo y especialidad | `02_*.csv`, `02_*.png` |
| `R/03_modelo.R` | Regresión logística de efectos mixtos (intercepto aleatorio por especialidad) | `03_modelo_or.csv`, `03_modelo_or.png` |
| `R/04_territorio.R` | Mapa por comuna, pobreza comunal, distancia a Puerto Montt y modelo multinivel | `04_*.csv`, `04_*.png` |
| `R/06_servicios.R` | Uso de la oferta de primera consulta e inasistencia según servicio de salud de residencia (Reloncaví, Chiloé, Osorno) | `06_*.csv`, `06_*.png` |
| `R/05_lluvia.R` | Exploratorio: inasistencia según la lluvia del día de la cita y la zona de residencia | `05_*.csv`, `05_*.png` |
| `analisis.qmd` | Cuaderno Quarto que corre todo lo anterior y muestra los resultados | `analisis.html` |

## Cómo reproducirlo

1. Instala R (4.3 o superior) y RStudio.
2. Instala Quarto (incluido en RStudio reciente) y los paquetes:
   ```r
   install.packages(c("readxl", "dplyr", "tidyr", "ggplot2", "lme4", "sf", "knitr", "rmarkdown"))
   ```
3. Abre `inasistencia-primera-consulta-hpm.Rproj`.
4. Copia la base en `datos/privados/` (ver `datos/privados/LEEME.md`).
5. Renderiza `analisis.qmd` (botón *Render* de RStudio). Sin Quarto, ejecuta `ejecutar_todo.R`.

Para usar el código con otra base, basta con que tenga las mismas columnas que lee `R/01_preparar_base.R`.

## Decisiones de análisis

- **Solo primeras consultas.** La base completa (36.866 citas) mezcla tipos de atención. Las citas marcadas como control tienen 92 % de inasistencia y las teleconsultas 100 %, lo que refleja la forma de registro y no el comportamiento de los pacientes. Se analizan las 26.535 primeras consultas (13 % de inasistencia).
- **Especialidades unificadas.** Nombres que solo difieren en mayúsculas (por ejemplo, "Medicina familiar" y "Medicina Familiar") se agrupan en uno: quedan 48 especialidades.
- **Servicios de salud.** Cada paciente se asigna al servicio de su comuna: Reloncaví (provincias de Llanquihue y Palena), Chiloé u Osorno. Como Chiloé y Osorno tienen hospitales propios, el análisis mide cuánto usan la oferta del Hospital de Puerto Montt, no su acceso total a especialistas.
- **"Derivación pertinente" no se usa como predictor**: la pertinencia parece evaluarse solo cuando el paciente asiste.
- **Tramo de FONASA** como aproximación al nivel de ingresos de cada persona (A = menores ingresos).
- **Efectos mixtos por especialidad**: la inasistencia varía mucho entre especialidades y algunas casi no tienen inasistencias.
- **Pobreza comunal**: estimaciones oficiales de áreas pequeñas del Ministerio de Desarrollo Social (2024), no el microdato CASEN, que no es representativo por comuna.
- **Lluvia (exploratorio)**: precipitación diaria de cuatro estaciones de la Dirección Meteorológica (cada comuna usa la más cercana; Chaitén y Futaleufú no tienen estación publicada), cruzada con la fecha de cada cita. CR2MET aún no cubre 2026. El período (enero a junio) no incluye el invierno más lluvioso.
- **Distancia**: en línea recta al centro de Puerto Montt. No es tiempo de viaje y no refleja barcazas ni caminos.
- **Falacia ecológica**: que una comuna pobre falte más no significa que cada persona pobre falte más. Por eso el modelo final incluye a la vez el tramo de FONASA (persona) y la pobreza comunal (territorio).

## Lo que estos datos no permiten ver

El tiempo de espera desde la derivación, el canal y la anticipación de la citación, la escolaridad y la pertenencia a pueblos originarios. Son, probablemente, parte importante de la explicación.

## Presentación

La charla está en `presentacion/presentacion_inasistencia_hpm.pdf`.

## Qué se publica y qué no

Este repositorio sigue el principio de reproducibilidad: publica el código y los datos públicos, no los resultados intermedios.

- **Se publica:** el código en R y Quarto, los datos públicos (`datos/publicos/`) y la presentación en PDF.
- **No se publica:** la base del hospital (`datos/privados/`), ni las tablas, figuras o informes HTML calculados a partir de ella (`salidas/`, `analisis.html`).

Quien tenga la misma base, o datos reales del hospital con las mismas columnas, puede dejarla en `datos/privados/`, ejecutar `ejecutar_todo.R` y obtener los mismos resultados.

## Fuentes públicas

- Observatorio Social, Ministerio de Desarrollo Social y Familia. Estimaciones de pobreza comunal 2024 (método de áreas pequeñas): https://observatorio.ministeriodesarrollosocial.gob.cl/pobreza-comunal
- Límites comunales: paquete R `chilemapas` (Censo 2017).
- Población comunal: Censo 2024 (INE), usada para las tasas por servicio de salud.
- Precipitación diaria: Dirección Meteorológica de Chile, producto "Agua caída diaria", estaciones El Tepual (410005), Mocopulli (420014), Alto Palena (430004) y Cañal Bajo (400009). Descargado el 8 de diciembre de 2026.

## Licencia

Código: MIT. Figuras y presentación: CC BY 4.0.

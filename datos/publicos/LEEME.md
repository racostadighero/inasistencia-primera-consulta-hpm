# Datos públicos

- `pobreza_comunal_los_lagos.csv`: pobreza por ingresos, pobreza multidimensional e inseguridad alimentaria por comuna, 2024. Fuente: Observatorio Social, MDSF (estimaciones de áreas pequeñas).
- `mapa_comunas_los_lagos.rds`: límites comunales de la Región de Los Lagos (objeto `sf`), derivados del paquete `chilemapas`.
- `precipitacion_estaciones_2026.csv`: precipitación diaria de enero a junio de 2026 (Dirección Meteorológica de Chile, producto "Agua caída diaria", climatologia.meteochile.gob.cl), estaciones El Tepual (410005), Mocopulli (420014), Alto Palena (430004) y Cañal Bajo (400009). Descargado el 8 de diciembre de 2026. "s/p" (sin precipitación) se registró como 0 mm; 3 días de Alto Palena sin dato quedan vacíos. CR2MET no se usa porque aún no cubre 2026.

Si `pobreza_comunal_los_lagos.csv` o `mapa_comunas_los_lagos.rds` no están, `R/04_territorio.R` los copia desde `../datos-los-lagos/datos/procesados/`.

- `poblacion_los_lagos_total.csv`: población comunal del Censo 2024 (INE), copiada del repositorio `datos-los-lagos`. Se usa en `R/06_servicios.R` para calcular tasas por servicio de salud.

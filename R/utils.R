#' Utilidades transversales del proyecto Madrid HLI.
#'
#' Funciones de apoyo: rutas, paletas, helpers de descarga y normalización.

# CRS proyectado oficial para España peninsular (ETRS89 / UTM zona 30N).
CRS_METRICO <- 25830L
CRS_GEOGRAFICO <- 4326L

# Bounding box aproximada del término municipal de Madrid (lat/lon WGS84).
MADRID_BBOX <- c(xmin = -3.89, ymin = 40.31, xmax = -3.52, ymax = 40.56)

#' Devuelve la URL de un proveedor público de tiles SIN api key.
#'
#' Decisión: los HTML interactivos publicados en GitHub Pages NO deben
#' incluir API keys personales (la key quedaría expuesta en cleartext en
#' cada `urlTemplate`). Se usa el Mapa Base de España del IGN (WMTS), sin
#' registro ni clave. Licencia CC BY 4.0 scne.es, con reconocimiento visible
#' en el mapa (GetCapabilities, <AccessConstraints>, consultado 2026-12-25).
#' Hasta 2026-12 se usaba CARTO, que pasó a servir la tesela
#' "API KEY REQUIRED" a las peticiones sin clave.
basemap_tiles <- function(style = "gris") {
  capa <- switch(style,
    gris  = "IGNBase-gris",
    color = "IGNBaseTodo",
    "IGNBase-gris"
  )
  paste0(
    "https://www.ign.es/wmts/ign-base?layer=", capa,
    "&style=default&tilematrixset=GoogleMapsCompatible",
    "&Service=WMTS&Request=GetTile&Version=1.0.0&Format=image/jpeg",
    "&TileMatrix={z}&TileCol={x}&TileRow={y}"
  )
}

basemap_attribution <- function() {
  paste0(
    'Mapa base: <a href="https://www.scne.es/">CC BY 4.0 scne.es</a> | ',
    'Datos: &copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a>'
  )
}

# Compatibilidad con scripts antiguos: alias que NO mete API key.
maptiler_tiles <- function(style = "streets-v2") basemap_tiles("gris")
maptiler_key   <- function() ""

#' Configura pandoc apuntando al binario embebido en Quarto.
#' Necesario para `htmlwidgets::saveWidget(selfcontained = TRUE)` en Windows
#' cuando no hay un Pandoc instalado en el sistema.
configurar_pandoc <- function() {
  rutas <- c(
    file.path(Sys.getenv("LOCALAPPDATA"), "Programs/Quarto/bin/tools/pandoc.exe"),
    file.path(Sys.getenv("LOCALAPPDATA"), "Programs/Quarto/bin/tools/x86_64/pandoc.exe"),
    file.path(Sys.getenv("ProgramFiles"), "RStudio/bin/quarto/bin/tools/pandoc.exe")
  )
  pandoc <- rutas[file.exists(rutas)][1]
  if (is.na(pandoc)) {
    warning("No se encontró pandoc.exe; saveWidget(selfcontained=TRUE) puede fallar.")
    return(invisible(NULL))
  }
  Sys.setenv(RSTUDIO_PANDOC = dirname(pandoc))
  invisible(pandoc)
}

#' Pesos del HLI v1 — fuente única de verdad. Los consume R/07_agregacion_barrios.R.
#' Si en el futuro se calibran (renta ponderada, AHP, etc.) se cambia aquí.
PESOS_HLI <- c(comida = 0.25, deporte = 0.25, parques = 0.25, fastfood = 0.25)

#' Normaliza un raster o vector numérico al rango [0, 1].
normalizar_01 <- function(x, invertir = FALSE) {
  rng <- range(x, na.rm = TRUE)
  if (diff(rng) == 0) return(x * 0)
  z <- (x - rng[1]) / diff(rng)
  if (invertir) z <- 1 - z
  z
}

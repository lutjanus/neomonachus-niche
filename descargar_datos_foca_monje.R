# =============================================================================
# descargar_datos_foca_monje.R
# Descarga los registros y las capas ambientales para modelar el nicho de la
# foca monje del Caribe (Neomonachus tropicalis) en el presente histórico,
# el Holoceno medio (6 ka) y el Último Máximo Glacial (21 ka).
#
# Adaptado del flujo de refugios climáticos de Balaenidae.
# Uso:  setwd("carpeta_del_proyecto"); source("descargar_datos_foca_monje.R", echo = TRUE)
# Al final genera datos_foca_monje.zip
# =============================================================================

# ---- 0. Configuración --------------------------------------------------------
EXT   <- c(xmin = -100, xmax = -55, ymin = 5, ymax = 33)   # Golfo de México + Caribe + Bahamas
DIR   <- "datos"
dir.create(file.path(DIR, "registros"), recursive = TRUE, showWarnings = FALSE)
for (d in c("presente", "marspec/presente", "marspec/6ka", "marspec/21ka"))
  dir.create(file.path(DIR, "capas", d), recursive = TRUE, showWarnings = FALSE)

pkgs <- c("terra", "rgbif", "robis", "data.table", "remotes")
nuevos <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(nuevos)) install.packages(nuevos)
if (!requireNamespace("biooracler", quietly = TRUE))
  remotes::install_github("bio-oracle/biooracler")
if (!requireNamespace("sdmpredictors", quietly = TRUE))
  try(remotes::install_github("lifewatch/sdmpredictors"))
library(terra); library(data.table)

ok    <- function(...) message("ok    ", ...)
falla <- function(...) message("FALLÓ ", ...)
nombres <- c("Neomonachus tropicalis", "Monachus tropicalis")

# ---- 1. Registros: GBIF ------------------------------------------------------
reg <- list()
for (sp in nombres) {
  r <- tryCatch({
    key <- rgbif::name_backbone(name = sp)$usageKey
    x <- rgbif::occ_search(taxonKey = key, limit = 5000, hasCoordinate = TRUE)$data
    if (is.null(x) || !nrow(x)) NULL else data.table(
      fuente = "GBIF", id = as.character(x$key),
      lon = x$decimalLongitude, lat = x$decimalLatitude,
      tipo = tolower(x$basisOfRecord),
      anio = suppressWarnings(as.integer(x$year)),
      edad_ap = NA_real_, edad_min_ap = NA_real_, edad_max_ap = NA_real_,
      incertidumbre_km = suppressWarnings(as.numeric(x$coordinateUncertaintyInMeters)) / 1000,
      notas = paste(x$institutionCode, x$locality))
  }, error = function(e) { falla("GBIF ", sp, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) { reg[[paste0("gbif_", sp)]] <- r; ok("GBIF ", sp, ": ", nrow(r)) }
}

# ---- 2. Registros: OBIS ------------------------------------------------------
for (sp in nombres) {
  r <- tryCatch({
    x <- robis::occurrence(scientificname = sp)
    if (!nrow(x)) NULL else data.table(
      fuente = "OBIS", id = as.character(x$id),
      lon = x$decimalLongitude, lat = x$decimalLatitude,
      tipo = tolower(if ("basisOfRecord" %in% names(x)) x$basisOfRecord else NA),
      anio = suppressWarnings(as.integer(if ("date_year" %in% names(x)) x$date_year else NA)),
      edad_ap = NA_real_, edad_min_ap = NA_real_, edad_max_ap = NA_real_,
      incertidumbre_km = NA_real_, notas = if ("locality" %in% names(x)) x$locality else "")
  }, error = function(e) { falla("OBIS ", sp, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) { reg[[paste0("obis_", sp)]] <- r; ok("OBIS ", sp, ": ", nrow(r)) }
}

# ---- 3. Registros: Paleobiology Database (fósiles) ---------------------------
r <- tryCatch({
  u <- paste0("https://paleobiodb.org/data1.2/occs/list.csv?",
              "base_name=Neomonachus,Monachus%20tropicalis&show=coords,loc")
  x <- fread(u)
  x <- x[grepl("tropicalis", accepted_name)]   # excluye la foca de Hawái
  data.table(fuente = "PBDB", id = as.character(x$occurrence_no),
             lon = x$lng, lat = x$lat, tipo = "fosil", anio = NA_integer_,
             edad_min_ap = x$min_ma * 1e6, edad_max_ap = x$max_ma * 1e6,
             edad_ap = (x$min_ma + x$max_ma) / 2 * 1e6,
             incertidumbre_km = NA_real_,
             notas = paste(x$early_interval, x$late_interval))
}, error = function(e) { falla("PBDB: ", conditionMessage(e)); NULL })
if (!is.null(r)) { reg$pbdb <- r; ok("PBDB: ", nrow(r)) }

todo <- rbindlist(reg, fill = TRUE)
fwrite(todo, file.path(DIR, "registros", "registros_bases.csv"))
ok("registros de bases: ", nrow(todo))

# Plantilla para la compilación de literatura (históricos y arqueológicos).
# Llénala a mano: es la fuente principal de registros para esta especie.
plantilla <- file.path(DIR, "registros", "registros_literatura.csv")
if (!file.exists(plantilla)) fwrite(data.table(
  fuente = "McClenachan_Cooper_2008", id = "ej1", lon = -82.87, lat = 24.63,
  tipo = "historico", anio = 1513L, edad_ap = NA, edad_min_ap = NA, edad_max_ap = NA,
  incertidumbre_km = 5, notas = "EJEMPLO: Dry Tortugas, Ponce de León. Borra esta fila"),
  plantilla)

# ---- 4. Capas del presente: Bio-ORACLE v3 ------------------------------------
cons <- function(t0, t1) list(time = c(t0, t1),
                              latitude = c(EXT[["ymin"]], EXT[["ymax"]]),
                              longitude = c(EXT[["xmin"]], EXT[["xmax"]]))
bo <- list(
  sst_mean  = c("thetao_baseline_2000_2019_depthsurf", "thetao_mean"),
  sst_range = c("thetao_baseline_2000_2019_depthsurf", "thetao_range"),
  sss_mean  = c("so_baseline_2000_2019_depthsurf",     "so_mean"))
for (v in names(bo)) tryCatch({
  x <- biooracler::download_layers(bo[[v]][1], bo[[v]][2],
         cons("2000-01-01T00:00:00Z", "2010-01-01T00:00:00Z"), fmt = "raster")
  x <- if (nlyr(x) > 1) app(x, mean, na.rm = TRUE) else x      # promedio de las dos décadas
  writeRaster(x, file.path(DIR, "capas", "presente", paste0(v, ".tif")), overwrite = TRUE)
  ok("Bio-ORACLE ", v)
}, error = function(e) falla("Bio-ORACLE ", v, ": ", conditionMessage(e)))

terr <- c(bathy = "bathymetry_mean", slope = "slope")
for (v in names(terr)) tryCatch({
  x <- biooracler::download_layers("terrain_characteristics", terr[[v]],
         cons("1970-01-01T00:00:00Z", "1970-01-01T00:00:00Z"), fmt = "raster")
  writeRaster(x[[1]], file.path(DIR, "capas", "presente", paste0(v, ".tif")), overwrite = TRUE)
  ok("Bio-ORACLE ", v)
}, error = function(e) falla("Bio-ORACLE ", v, ": ", conditionMessage(e)))

# ---- 5. MARSPEC presente y Paleo-MARSPEC (6 ka y 21 ka) ----------------------
# Se usan solo para calcular el cambio (delta) respecto al presente.
ms_vars <- c(sst_mean = "sst_mean", sst_range = "sst_range", sss_mean = "sss_mean")
e <- ext(EXT[["xmin"]], EXT[["xmax"]], EXT[["ymin"]], EXT[["ymax"]])
guardar <- function(code, carpeta, v) {
  x <- sdmpredictors::load_layers(code, datadir = file.path(DIR, "cache_sdmpredictors"))
  x <- crop(rast(x), e)
  writeRaster(x, file.path(DIR, "capas", "marspec", carpeta, paste0(v, ".tif")), overwrite = TRUE)
  ok("MARSPEC ", carpeta, " ", v, " (", code, ")")
}
tryCatch({
  pres  <- sdmpredictors::list_layers(datasets = "MARSPEC")$layer_code
  paleo <- sdmpredictors::list_layers_paleo(datasets = "MARSPEC")
  for (v in names(ms_vars)) {
    p <- grep(paste0(ms_vars[[v]], "_5m$"), pres, value = TRUE)[1]
    if (is.na(p)) p <- grep(ms_vars[[v]], pres, value = TRUE)[1]
    guardar(p, "presente", v)
    for (ep in c(6, 21)) {
      cand <- grep(paste0(ms_vars[[v]], ".*_", ep, "kya"), paleo$layer_code, value = TRUE)
      if (!length(cand)) stop("no encontré la capa ", v, " a ", ep, " ka")
      # Si hay varias simulaciones (p. ej. con y sin CCSM), toma la primera y avisa
      if (length(cand) > 1) message("      varias capas para ", v, " ", ep, " ka: ",
                                    paste(cand, collapse = ", "), " -> uso ", cand[1])
      guardar(cand[1], paste0(ep, "ka"), v)
    }
  }
}, error = function(e) {
  falla("Paleo-MARSPEC automático: ", conditionMessage(e))
  message("      Descárgalo a mano de http://www.marspec.org (Paleo-MARSPEC, 5 arcmin):\n",
          "      SST media, intervalo anual de SST y SSS media para 0, 6 ka y 21 ka,\n",
          "      y guárdalos como sst_mean.tif, sst_range.tif, sss_mean.tif en\n",
          "      datos/capas/marspec/{presente,6ka,21ka}/")
})

# ---- 6. Empaquetar -----------------------------------------------------------
unlink(file.path(DIR, "cache_sdmpredictors"), recursive = TRUE)
zip("datos_foca_monje.zip", list.files(DIR, recursive = TRUE, full.names = TRUE))
message("Listo: sube datos_foca_monje.zip al chat (",
        round(file.size("datos_foca_monje.zip") / 1e6, 1), " MB)")

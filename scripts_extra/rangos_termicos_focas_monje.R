# Rangos de temperatura superficial (MARSPEC) en los registros de las tres focas monje
# Resultado: rangos_termicos_focas_monje.csv (Cuadro S3) y los valores para la Discusión 4.2.
# Corre en la carpeta del proyecto (la que contiene datos/ y resultados/).

# ---- 0. VERIFICACIÓN (antes de correr nada) ---------------------------------
# a) ¿Estás en la carpeta correcta? Debe imprimir TRUE TRUE
getwd()
file.exists("resultados/registros_calibracion.csv"); dir.exists("datos")
# b) ¿Están los paquetes? Debe imprimir sus versiones sin error
packageVersion("terra"); packageVersion("rgbif"); packageVersion("sdmpredictors")
# c) ¿Encuentra las capas globales de MARSPEC? Deben aparecer las tres
subset(sdmpredictors::list_layers(datasets = "MARSPEC"),
       layer_code %in% c("MS_biogeo13_sst_mean_5m", "MS_biogeo14_sst_min_5m", "MS_biogeo15_sst_max_5m"))[, c("layer_code", "name")]

# ---- 1. Capas globales de MARSPEC (se reutilizan si ya están descargadas) -----
library(terra); library(data.table)
options(timeout = 1800)
dir_capas <- file.path("datos", "capas", "marspec_global"); dir.create(dir_capas, recursive = TRUE, showWarnings = FALSE)
cods <- c(sst_media = "MS_biogeo13_sst_mean_5m", sst_mes_frio = "MS_biogeo14_sst_min_5m", sst_mes_calido = "MS_biogeo15_sst_max_5m")
sst <- rast(lapply(cods, function(cd) rast(sdmpredictors::load_layers(cd, datadir = dir_capas, rasterstack = FALSE)[[1]])))
names(sst) <- names(cods)
print(global(sst, range, na.rm = TRUE))   # MARSPEC trae la TSM en °C × 100 si los valores pasan de 100
if (global(sst[[1]], max, na.rm = TRUE)[1, 1] > 100) sst <- sst / 100

# ---- 2. Registros de GBIF de las especies vivas -----------------------------
bajar <- function(sp) {
  key <- rgbif::name_backbone(name = sp)$usageKey
  x <- rgbif::occ_search(taxonKey = key, limit = 10000, hasCoordinate = TRUE, hasGeospatialIssue = FALSE)$data
  x <- as.data.table(x)[, .(lon = decimalLongitude, lat = decimalLatitude, base = basisOfRecord, anio = year)]
  x <- x[!base %in% c("FOSSIL_SPECIMEN", "LIVING_SPECIMEN")]          # sin fósiles ni animales en cautiverio
  unique(x[, .(lon = round(lon, 2), lat = round(lat, 2), base, anio)])[, especie := sp]
}
reg <- rbind(bajar("Neomonachus schauinslandi"), bajar("Monachus monachus"))
car <- fread("resultados/registros_calibracion.csv")[, .(lon, lat, base = tipo, anio, especie = "Neomonachus tropicalis")]
reg <- rbind(reg, car, fill = TRUE)
print(reg[, .N, by = especie])

# ---- 3. TSM en cada registro (celda marina más cercana, hasta 15 km) ----------
pts <- vect(as.matrix(reg[, .(lon, lat)]), crs = "EPSG:4326")
v <- as.data.frame(extract(sst, pts, ID = FALSE))
na <- which(is.na(v$sst_media))                       # registros costeros que caen en tierra
if (length(na)) {
  vb <- extract(sst, buffer(pts[na], 15000), fun = mean, na.rm = TRUE, ID = FALSE)
  v[na, ] <- vb[, names(cods)]
}
reg <- cbind(reg, v)
reg <- reg[!is.na(sst_media)]
# Revisión visual: los puntos deben caer en Hawái, Mediterráneo/Atlántico NE y Caribe
plot(sst[[1]], main = "Registros"); points(reg$lon, reg$lat, pch = 20, cex = 0.4,
     col = c("red", "blue", "black")[as.integer(factor(reg$especie))])

# ---- 4. Resumen por especie ----------------------------------------------------
q <- function(x) as.list(round(quantile(x, c(0, 0.05, 0.5, 0.95, 1)), 1))
res <- reg[, c(n = .N,
               setNames(q(sst_media),      paste0("media_", c("min", "p05", "mediana", "p95", "max"))),
               setNames(q(sst_mes_frio),   paste0("frio_",  c("min", "p05", "mediana", "p95", "max"))),
               setNames(q(sst_mes_calido), paste0("calido_", c("min", "p05", "mediana", "p95", "max")))),
           by = especie]
print(res)
fwrite(res, "rangos_termicos_focas_monje.csv")
fwrite(reg, "registros_tsm_focas_monje.csv")

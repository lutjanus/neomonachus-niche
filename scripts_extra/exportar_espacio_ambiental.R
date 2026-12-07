# Exports the environmental-space tables used by video_elipsoide.py (Video S1).
# Run from the repository folder after elipsoide_foca_monje.R.
library(terra); library(data.table)
R <- "resultados"; out <- "fig_bin"; dir.create(out, showWarnings = FALSE); set.seed(2026)
el <- readRDS(file.path(R, "elipsoide.rds")); vars <- el$vars
M <- vect(file.path(R, "M.gpkg"))
bg <- rbindlist(lapply(c("presente","6ka","21ka"), function(p) {
  v <- as.data.frame(mask(crop(rast(file.path(R, paste0("capas_", p, ".tif")))[[vars]], M), M), na.rm = TRUE)
  v <- v[sample(nrow(v), min(5000, nrow(v))), ]; data.table(periodo = p, v) }))
fwrite(bg, file.path(out, "espacio_fondo.csv"))
cal <- fread(file.path(R, "registros_calibracion.csv"))
occ <- data.table(tipo = cal$tipo, as.data.frame(extract(rast(file.path(R, "capas_presente.tif"))[[vars]], as.matrix(cal[, .(lon, lat)]))))
fwrite(na.omit(occ), file.path(out, "espacio_presencias.csv"))
fwrite(data.table(var = vars, mu = el$mu, el$S), file.path(out, "elipsoide.csv"))

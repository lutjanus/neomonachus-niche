# =============================================================================
# modelo_foca_monje.R
# Nicho de la foca monje del Caribe (Neomonachus tropicalis):
#   calibración con registros históricos (1494-1952) y arqueológicos tardíos,
#   proyección al Holoceno medio (6 ka) y al Último Máximo Glacial (21 ka),
#   validación independiente con fósiles fechados, MESS y refugios.
#
# Adaptado del flujo de Balaenidae (maxnet + ENMeval 2, método delta con
# Paleo-MARSPEC, umbral p10 único, extrapolación señalada).
# Requiere: terra, ENMeval (>= 2.0), maxnet, data.table
# Uso: setwd("carpeta_con_datos/"); source("modelo_foca_monje.R", echo = TRUE)
# =============================================================================

suppressPackageStartupMessages({
  library(terra); library(data.table); library(ENMeval); library(maxnet)
})

# ---- 0. Configuración --------------------------------------------------------
CFG <- list(
  dir_datos = "datos", dir_out = "resultados",
  ext  = c(-100, -55, 5, 33),
  res  = 5 / 60,                       # 5 arcmin (~9 km), resolución de MARSPEC
  # Nivel del mar relativo al actual (m). UMG ~ -120 m; Holoceno medio en el
  # Caribe ~ -3 m (ajústalo con la curva regional que cites).
  nivel_mar = c(presente = 0, `6ka` = -3, `21ka` = -120),
  periodos  = c("presente", "6ka", "21ka"),
  punto_atlantico = c(-90, 25),        # celda en el Golfo de México para elegir la cuenca
  # Edades (años antes de 1950) que definen cada conjunto de registros
  edad_calibracion = 4000,             # registros < 4000 AP se tratan como "presente"
  edad_6ka = c(4000, 8200),            # fósiles para validar la proyección a 6 ka
  max_incert_edad = 3000,              # amplitud máxima del intervalo de edad para validar
  max_incert_km = 20,
  # Registros "Holoceno" sin fecha fina (p. ej. PBDB 0-11 700 AP): "calibracion" los
  # trata como presente (como en la tesis; solo para corridas preliminares) o "excluir"
  holoceno_indiferenciado = "excluir",
  excluir_tipos = character(),         # p. ej. "arqueologico" para un análisis de sensibilidad
  snap_km = 15,                        # mueve registros costeros a la celda marina más cercana
  thin_km = 10,
  radio_M_km = 300,                    # área accesible alrededor de los registros
  n_fondo = 10000,
  r_max = 0.7, vif_max = 10,
  prioridad = c("sst_mean", "dist_costa", "prof", "sss_mean", "sst_range", "slope"),
  fc = c("L", "LQ", "H", "LQH"), rm = c(0.5, 1, 2, 3, 4),
  tol_or = 0.05, tol_auc = 0.02,   # criterios del ensamble
  semilla = 2026
)
set.seed(CFG$semilla)
dir.create(CFG$dir_out, showWarnings = FALSE, recursive = TRUE)
msg <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)

# ---- 1. Capas ambientales ----------------------------------------------------
plantilla <- rast(ext(CFG$ext), resolution = CFG$res, crs = "EPSG:4326")
leer <- function(...) {
  f <- file.path(CFG$dir_datos, "capas", ...)
  if (!file.exists(f)) stop("Falta ", f)
  rast(f)
}
a_plantilla <- function(x, metodo = "bilinear") {
  x <- crop(x, ext(plantilla) + 1)
  if (all(res(x) < res(plantilla) * 0.9)) resample(x, plantilla, "average") else resample(x, plantilla, metodo)
}
# MARSPEC guarda SST y SSS multiplicadas por 100: se corrige si hace falta
escala <- function(x, tope) { m <- global(x, median, na.rm = TRUE)[1, 1]; if (m > tope) x / 100 else x }

f_sst <- file.path(CFG$dir_datos, "capas", "presente", "sst_mean.tif")
if (!file.exists(f_sst)) {
  warning("Falta la SST media de Bio-ORACLE: uso la de MARSPEC actual (corrida preliminar)")
  file.copy(file.path(CFG$dir_datos, "capas", "marspec", "presente", "sst_mean.tif"), f_sst)
}
pres <- list(
  sst_mean  = a_plantilla(leer("presente", "sst_mean.tif")),
  sst_range = a_plantilla(leer("presente", "sst_range.tif")),
  sss_mean  = a_plantilla(leer("presente", "sss_mean.tif")),
  bathy     = a_plantilla(leer("presente", "bathy.tif")),
  slope     = a_plantilla(leer("presente", "slope.tif")))
prof0 <- abs(pres$bathy)                         # profundidad positiva (m)
mar0  <- !is.na(pres$sst_mean) & !is.na(prof0)   # máscara marina actual
mar0  <- classify(mar0, cbind(0, NA))

# Rellena huecos costeros (celdas marinas sin dato) con la media vecina
rellenar <- function(x, mascara, pasos = 4) {
  for (i in seq_len(pasos)) x <- cover(x, focal(x, 3, mean, na.rm = TRUE))
  mask(x, mascara)
}

capas_periodo <- function(per) {
  nm <- CFG$nivel_mar[[per]]
  # Paleo-costa: la celda es tierra si la profundidad actual es menor que la bajada del mar
  prof <- prof0 + nm
  mar  <- mask(mar0, prof, maskvalues = NA)
  mar[prof <= 0] <- NA
  # Solo el océano conectado al Golfo de México y al Caribe (excluye el Pacífico)
  pa <- patches(mar, directions = 8)
  id <- extract(pa, cbind(CFG$punto_atlantico[1], CFG$punto_atlantico[2]))[1, 1]
  mar <- mask(mar, pa, maskvalues = setdiff(unique(values(pa, na.rm = TRUE)), id))
  tierra <- is.na(extend(mar, ext(plantilla)))
  dist <- distance(classify(tierra, cbind(0, NA)))  # m a la celda de tierra más cercana
  dist <- mask(dist / 1000, mar)                    # km
  v <- list()
  for (k in c("sst_mean", "sst_range", "sss_mean")) {
    base <- pres[[k]]
    if (per != "presente") {
      tope <- if (k == "sss_mean") 100 else 60
      m0 <- escala(a_plantilla(leer("marspec", "presente", paste0(k, ".tif"))), tope)
      mt <- escala(a_plantilla(leer("marspec", per,        paste0(k, ".tif"))), tope)
      delta <- rellenar(mt - m0, mar0, 8)          # cambio simulado
      base <- base + delta                          # método delta
    }
    v[[k]] <- rellenar(base, mar)
  }
  v$prof       <- mask(prof, mar)
  v$slope      <- rellenar(pres$slope, mar)
  v$dist_costa <- dist
  s <- rast(v); names(s) <- names(v)
  mask(s, mar)
}
msg("Construyendo capas por periodo")
env <- lapply(setNames(CFG$periodos, CFG$periodos), capas_periodo)
for (p in names(env)) writeRaster(env[[p]], file.path(CFG$dir_out, paste0("capas_", p, ".tif")), overwrite = TRUE)

# ---- 2. Registros ------------------------------------------------------------
lee_csv <- function(f) if (file.exists(f)) fread(f, colClasses = list(character = c("id", "notas"))) else NULL
reg <- rbindlist(list(
  lee_csv(file.path(CFG$dir_datos, "registros", "registros_bases.csv")),
  lee_csv(file.path(CFG$dir_datos, "registros", "registros_literatura.csv"))), fill = TRUE)
if (!nrow(reg)) stop("No hay registros")
reg <- reg[!grepl("EJEMPLO", notas)]
reg <- reg[!tipo %in% CFG$excluir_tipos]
reg[, `:=`(lon = as.numeric(lon), lat = as.numeric(lat))]
bitacora <- list(inicio = nrow(reg))
reg <- reg[is.finite(lon) & is.finite(lat) & !(lon == 0 & lat == 0)]
reg <- reg[lon >= CFG$ext[1] & lon <= CFG$ext[2] & lat >= CFG$ext[3] & lat <= CFG$ext[4]]
reg <- reg[is.na(incertidumbre_km) | incertidumbre_km <= CFG$max_incert_km]
reg <- reg[!grepl("living", tipo)]           # ejemplares en cautiverio
# GBIF replica la PBDB como "material_citation": se quitan para no duplicar
if (any(reg$fuente == "PBDB")) reg <- reg[!(fuente == "GBIF" & tipo == "material_citation")]
# En fósiles el año de GBIF es el de colecta, no la edad del registro
reg[grepl("fossil|fosil", tipo) & fuente %in% c("GBIF", "OBIS"), anio := NA_integer_]
reg <- unique(reg, by = c("lon", "lat", "anio", "tipo"))
bitacora$coordenadas_validas <- nrow(reg)

# Edad en años AP (1950): los registros con año calendario se convierten
reg[is.na(edad_ap) & !is.na(anio), edad_ap := 1950 - anio]
reg[, amplitud := edad_max_ap - edad_min_ap]
reg[, conjunto := fifelse(!is.na(edad_ap) & edad_ap < CFG$edad_calibracion, "calibracion",
                  fifelse(!is.na(edad_ap) & edad_ap >= CFG$edad_6ka[1] & edad_ap <= CFG$edad_6ka[2] &
                          (is.na(amplitud) | amplitud <= CFG$max_incert_edad), "valida_6ka",
                  fifelse(is.na(edad_ap) & grepl("preserved|historic|obs|museo", tipo), "calibracion",
                  fifelse(!is.na(edad_max_ap) & edad_max_ap <= 11700 & !is.na(edad_min_ap) & edad_min_ap == 0 &
                          CFG$holoceno_indiferenciado == "calibracion", "calibracion",
                          "excluido_sin_edad_util"))))]
# Dudosos, topónimos y avistamientos posteriores a 1952 (sin confirmar) no entran al modelo
reg[tipo %in% c("dudoso", "toponimo") | (!is.na(anio) & anio > 1952), conjunto := "excluido_dudoso_o_toponimo"]
bitacora$por_conjunto <- paste(reg[, .N, by = conjunto][, paste(conjunto, N, sep = ":")], collapse = ", ")

# Mueve a la celda marina más cercana (los registros de playas y cayos caen en tierra)
haversine <- function(lon1, lat1, lon2, lat2) {
  r <- pi / 180; d <- sin((lat2 - lat1) * r / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin((lon2 - lon1) * r / 2)^2
  12742 * asin(pmin(1, sqrt(d)))
}
ajustar <- function(d, mar) {
  xy <- as.data.frame(mar, xy = TRUE, na.rm = TRUE)[, 1:2]
  dentro <- !is.na(extract(mar, as.matrix(d[, .(lon, lat)]))[, 1])
  for (i in which(!dentro)) {
    c <- xy[abs(xy$x - d$lon[i]) < 0.5 & abs(xy$y - d$lat[i]) < 0.5, ]
    if (!nrow(c)) { d$lon[i] <- NA; next }
    dk <- haversine(d$lon[i], d$lat[i], c$x, c$y); j <- which.min(dk)
    if (dk[j] <= CFG$snap_km) { d$lon[i] <- c$x[j]; d$lat[i] <- c$y[j] } else d$lon[i] <- NA
  }
  d[!is.na(lon)]
}
# Una por celda y luego distancia mínima entre registros
ralear <- function(d) {
  d[, celda := cellFromXY(plantilla, as.matrix(.SD)), .SDcols = c("lon", "lat")]
  d <- d[!duplicated(celda)]
  keep <- logical(nrow(d)); idx <- sample(nrow(d))
  for (i in idx) {
    k <- which(keep)
    if (!length(k) || all(haversine(d$lon[i], d$lat[i], d$lon[k], d$lat[k]) >= CFG$thin_km)) keep[i] <- TRUE
  }
  d[keep]
}
cal <- ralear(ajustar(reg[conjunto == "calibracion"], env$presente[[1]]))
val <- if (any(reg$conjunto == "valida_6ka")) ajustar(reg[conjunto == "valida_6ka"], env$`6ka`[[1]]) else reg[0]
bitacora$calibracion <- nrow(cal); bitacora$validacion_6ka <- nrow(val)
bitacora$excluidos_sin_edad <- sum(reg$conjunto == "excluido_sin_edad_util")
fwrite(cal, file.path(CFG$dir_out, "registros_calibracion.csv"))
fwrite(val, file.path(CFG$dir_out, "registros_validacion_6ka.csv"))
msg("Registros de calibración: ", nrow(cal), " | validación 6 ka: ", nrow(val))
if (nrow(cal) < 10) stop("Menos de 10 registros de calibración: revisa la compilación de literatura")

# ---- 3. Área accesible (M) y fondo -------------------------------------------
pts <- vect(cal, geom = c("lon", "lat"), crs = "EPSG:4326")
M <- aggregate(buffer(pts, CFG$radio_M_km * 1000))
envM <- mask(crop(env$presente, M), M)
writeVector(M, file.path(CFG$dir_out, "M.gpkg"), overwrite = TRUE)
celdas <- which(!is.na(values(envM[[1]])))
bg_xy <- xyFromCell(envM, sample(celdas, min(CFG$n_fondo, length(celdas))))
bg <- data.frame(lon = bg_xy[, 1], lat = bg_xy[, 2])

# ---- 4. Selección de variables (|r| y VIF) -----------------------------------
vb <- na.omit(extract(envM, bg_xy))
orden <- c(intersect(CFG$prioridad, names(vb)), setdiff(names(vb), CFG$prioridad))
sel <- character()
for (v in orden) if (!length(sel) || all(abs(cor(vb[[v]], vb[, sel, drop = FALSE])) <= CFG$r_max)) sel <- c(sel, v)
vif <- function(d) sapply(names(d), function(v)
  if (ncol(d) < 2) 1 else 1 / (1 - summary(lm(reformulate(setdiff(names(d), v), v), d))$r.squared))
repeat { f <- vif(vb[, sel, drop = FALSE]); if (max(f) <= CFG$vif_max) break; sel <- sel[-which.max(f)] }
fwrite(data.table(variable = sel, VIF = round(vif(vb[, sel, drop = FALSE]), 2)),
       file.path(CFG$dir_out, "variables_seleccionadas.csv"))
fwrite(as.data.table(round(cor(vb), 2), keep.rownames = "variable"), file.path(CFG$dir_out, "correlaciones.csv"))
msg("Variables: ", paste(sel, collapse = ", "))

# ---- 5. Calibración con ENMeval (maxnet) -------------------------------------
part <- if (nrow(cal) >= 25) "block" else "jack"   # pocos registros: jackknife
e <- ENMevaluate(occs = as.data.frame(cal[, .(lon, lat)]), envs = envM[[sel]], bg = bg,
                 algorithm = "maxnet", partitions = part,
                 tune.args = list(fc = CFG$fc, rm = CFG$rm), quiet = TRUE)
res <- as.data.table(eval.results(e))
fwrite(res, file.path(CFG$dir_out, "calibracion_enmeval.csv"))
# Ensamble: todos los modelos con desempeño equivalente en validación, es decir, con
# OR10 <= mínima + tol_or y AUC de validación >= máxima - tol_auc (entre esos), con pesos iguales.
# (El AICc no se usa para elegir: con pocos registros favorece modelos con más omisión.)
ok_ <- res[!is.na(or.10p.avg)]
cand <- ok_[or.10p.avg <= min(or.10p.avg) + CFG$tol_or]
cand <- cand[auc.val.avg >= max(auc.val.avg) - CFG$tol_auc]
cand[, w := 1 / .N]
cand <- cand[order(-w)]
fwrite(cand, file.path(CFG$dir_out, "ensamble_modelos.csv"))
mods <- eval.models(e)[as.character(cand$tune.args)]
mejor <- data.table(tune.args = paste0(cand$tune.args, " (w=", round(cand$w, 2), ")", collapse = ", "),
                    or.10p.avg = sum(cand$w * cand$or.10p.avg), auc.val.avg = sum(cand$w * cand$auc.val.avg),
                    auc.train = sum(cand$w * cand$auc.train))
msg("Ensamble de ", length(mods), " modelos: ", mejor$tune.args, " | particiones = ", part)
pr_mod <- function(m, d) as.numeric(predict(m, d, type = "cloglog"))
pr <- function(d) Reduce(`+`, Map(function(m, w) w * pr_mod(m, d), mods, cand$w))
mod <- mods

# ---- 6. Proyección, umbral, MESS ---------------------------------------------
# Proyección de cada modelo del ensamble y promedio ponderado
pred_r <- function(s, m) predict(s[[sel]], m, fun = pr_mod, na.rm = TRUE)
miembros <- lapply(env, function(s) rast(lapply(mods, function(m) pred_r(s, m))))
idon <- lapply(miembros, function(r) if (nlyr(r) == 1) r else weighted.mean(r, cand$w))
cal_xy <- as.matrix(cal[, .(lon, lat)])
thr <- quantile(extract(idon$presente, cal_xy)[, 1], 0.10, na.rm = TRUE)
# Acuerdo entre modelos: fracción ponderada de modelos que marcan la celda como idónea (umbral p10 de cada uno)
thr_i <- sapply(seq_along(mods), function(i) quantile(extract(miembros$presente[[i]], cal_xy)[, 1], 0.10, na.rm = TRUE))
bin_i <- lapply(miembros, function(r) rast(lapply(seq_along(mods), function(i) r[[i]] >= thr_i[i])))
acuerdo <- lapply(bin_i, function(b) if (nlyr(b) == 1) b * 1 else weighted.mean(b, cand$w))
for (p in names(acuerdo)) writeRaster(acuerdo[[p]], file.path(CFG$dir_out, paste0("acuerdo_modelos_", p, ".tif")), overwrite = TRUE)
# Incertidumbre: desviación estándar de la idoneidad entre los modelos del ensamble
desv <- lapply(miembros, function(r) if (nlyr(r) == 1) r * 0 else app(r, sd))
for (p in names(desv)) writeRaster(desv[[p]], file.path(CFG$dir_out, paste0("incertidumbre_de_", p, ".tif")), overwrite = TRUE)

mess <- function(s, ref) {
  out <- lapply(names(ref), function(v) {
    r <- sort(ref[[v]]); mn <- r[1]; mx <- r[length(r)]; F <- ecdf(r)
    app(s[[v]], function(p) {
      f <- F(p) * 100
      ifelse(f == 0, (p - mn) / (mx - mn) * 100,
      ifelse(f <= 50, 2 * f, ifelse(f < 100, 2 * (100 - f), (mx - p) / (mx - mn) * 100)))
    })
  })
  min(rast(out))
}
ref <- as.data.frame(vb[, sel, drop = FALSE])
mss <- lapply(env, function(s) mess(s[[sel]], ref))
bin <- lapply(idon, function(x) x >= thr)
for (p in names(idon)) {
  writeRaster(idon[[p]], file.path(CFG$dir_out, paste0("idoneidad_", p, ".tif")), overwrite = TRUE)
  writeRaster(bin[[p]],  file.path(CFG$dir_out, paste0("binario_", p, ".tif")),   overwrite = TRUE, datatype = "INT1U")
  writeRaster(mss[[p]],  file.path(CFG$dir_out, paste0("mess_", p, ".tif")),      overwrite = TRUE)
}

# ---- 7. Métricas por periodo, persistencia y refugios ------------------------
area <- cellSize(plantilla, unit = "km")
suma <- function(x) { v <- global(x, sum, na.rm = TRUE)[1, 1]; if (is.na(v)) 0 else v }
met <- rbindlist(lapply(names(bin), function(p) {
  b <- bin[[p]]; a <- mask(area, classify(b, cbind(0, NA)))
  xy <- as.data.frame(c(b, area), xy = TRUE, na.rm = TRUE); xy <- xy[xy[[3]] == 1, ]
  data.table(periodo = p,
             area_marina_km2 = suma(mask(area, b)),
             area_idonea_km2 = suma(a),
             lat_centroide = weighted.mean(xy$y, xy$area), lon_centroide = weighted.mean(xy$x, xy$area),
             pct_idonea_extrapolada = 100 * suma(mask(area, classify(b * (mss[[p]] < 0), cbind(0, NA)))) / max(suma(a), 1e-9))
}))
met[, umbral_p10 := thr]
rango <- rbindlist(lapply(names(bin_i), function(p) {
  a <- sapply(seq_len(nlyr(bin_i[[p]])), function(i) suma(mask(area, classify(bin_i[[p]][[i]], cbind(0, NA)))))
  data.table(periodo = p, area_idonea_min_km2 = min(a), area_idonea_max_km2 = max(a))
}))
met <- merge(met, rango, by = "periodo", sort = FALSE)
fwrite(met, file.path(CFG$dir_out, "metricas_periodos.csv"))

# Persistencia: número de periodos idóneos; refugio = idóneo en los tres
alin <- lapply(bin, function(b) extend(b, plantilla))
pers <- sum(rast(lapply(alin, function(b) classify(b, cbind(NA, 0)))))
pers <- mask(pers, env$presente[[1]])
writeRaster(pers, file.path(CFG$dir_out, "persistencia.tif"), overwrite = TRUE)
ref_km2 <- suma(mask(area, classify(pers == 3, cbind(0, NA))))

# ---- 8. Validación independiente con fósiles del Holoceno medio --------------
valid <- data.table(n = nrow(val))
if (nrow(val) > 0) {
  pv <- extract(idon$`6ka`, as.matrix(val[, .(lon, lat)]))[, 1]
  aciertos <- sum(pv >= thr, na.rm = TRUE); n <- sum(!is.na(pv))
  prop_area <- met[periodo == "6ka", area_idonea_km2 / area_marina_km2]
  bt <- binom.test(aciertos, n, prop_area, alternative = "greater")
  valid <- data.table(n = n, aciertos = aciertos, tasa_acierto = aciertos / n,
                      prop_area_idonea = prop_area, p_binomial = bt$p.value)
}
fwrite(valid, file.path(CFG$dir_out, "validacion_fosiles_6ka.csv"))

# Validación independiente con topónimos ("Seal Cay", "Cayo Lobos"...), que no entran a la calibración
topo <- reg[tipo == "toponimo"]
valid_topo <- data.table(n = 0L)
if (nrow(topo) > 0) {
  topo <- ajustar(copy(topo), env$presente[[1]])
  pt <- extract(idon$presente, as.matrix(topo[, .(lon, lat)]))[, 1]
  ac <- sum(pt >= thr, na.rm = TRUE); nt <- sum(!is.na(pt))
  pa <- met[periodo == "presente", area_idonea_km2 / area_marina_km2]
  valid_topo <- data.table(n = nt, aciertos = ac, tasa_acierto = ac / nt, prop_area_idonea = pa,
                           p_binomial = binom.test(ac, nt, pa, alternative = "greater")$p.value)
}
fwrite(valid_topo, file.path(CFG$dir_out, "validacion_toponimos.csv"))

# ---- 9. Importancia (permutación) y curvas de respuesta ----------------------
auc <- function(p, a) { r <- rank(c(p, a)); (sum(r[seq_along(p)]) - length(p) * (length(p) + 1) / 2) / (length(p) * length(a)) }
occ_v <- as.data.frame(extract(envM[[sel]], as.matrix(cal[, .(lon, lat)]))); occ_v <- occ_v[complete.cases(occ_v), , drop = FALSE]
auc0 <- auc(pr(occ_v), pr(ref))
imp <- rbindlist(lapply(sel, function(v) {
  dr <- mean(replicate(10, { o <- occ_v; b <- ref; allv <- sample(c(o[[v]], b[[v]]))
    o[[v]] <- allv[seq_len(nrow(o))]; b[[v]] <- allv[-seq_len(nrow(o))]; auc0 - auc(pr(o), pr(b)) }))
  data.table(variable = v, caida_AUC = dr)
}))
imp[, importancia_pct := 100 * pmax(caida_AUC, 0) / sum(pmax(caida_AUC, 0))]
fwrite(imp[order(-importancia_pct)], file.path(CFG$dir_out, "importancia_variables.csv"))

png(file.path(CFG$dir_out, "curvas_respuesta.png"), 1800, 600 * ceiling(length(sel) / 3), res = 150)
par(mfrow = c(ceiling(length(sel) / 3), 3), mar = c(4, 4, 1, 1))
med <- as.data.frame(lapply(ref, median))
for (v in sel) {
  g <- med[rep(1, 200), , drop = FALSE]; g[[v]] <- seq(min(ref[[v]]), max(ref[[v]]), length.out = 200)
  plot(g[[v]], pr(g), type = "l", lwd = 2, xlab = v, ylab = "Idoneidad (cloglog)", ylim = c(0, 1))
  rug(occ_v[[v]])
}
dev.off()

# ---- 10. Mapas rápidos -------------------------------------------------------
png(file.path(CFG$dir_out, "mapas.png"), 2400, 1600, res = 150)
par(mfrow = c(2, 2))
for (p in names(idon)) { plot(idon[[p]], main = paste("Idoneidad", p), range = c(0, 1))
  if (p == "presente") points(cal$lon, cal$lat, pch = 20, cex = 0.6)
  if (p == "6ka" && nrow(val)) points(val$lon, val$lat, pch = 17, col = "red") }
plot(pers, main = "Persistencia (n.º de periodos idóneos)", col = hcl.colors(4, "YlGnBu", rev = TRUE))
dev.off()

png(file.path(CFG$dir_out, "acuerdo_modelos.png"), 2400, 800, res = 150)
par(mfrow = c(1, 3))
for (p in names(acuerdo)) plot(acuerdo[[p]], main = paste("Acuerdo entre modelos", p), range = c(0, 1),
                               col = hcl.colors(11, "Blues", rev = TRUE))
dev.off()

# ---- 11. Resumen -------------------------------------------------------------
resumen <- c(
  sprintf("Registros: %s", paste(names(bitacora), unlist(bitacora), sep = "=", collapse = "; ")),
  sprintf("Variables: %s", paste(sel, collapse = ", ")),
  sprintf("Ensamble: %s; particiones %s; OR10 %.3f; AUCval %.3f; AUC entrenamiento %.3f (promedios ponderados)",
          mejor$tune.args, part, mejor$or.10p.avg, mejor$auc.val.avg, mejor$auc.train),
  sprintf("Umbral p10: %.3f", thr),
  capture.output(print(met)),
  sprintf("Refugio (idóneo en los tres periodos): %.0f km2", ref_km2),
  "Validación con fósiles de 6 ka:", capture.output(print(valid)),
  "Validación con topónimos (presente):", capture.output(print(valid_topo)))
writeLines(resumen, file.path(CFG$dir_out, "resumen.txt")); cat(resumen, sep = "\n")
saveRDS(list(cfg = CFG, sel = sel, mejor = mejor, mod = mod, thr = thr), file.path(CFG$dir_out, "modelo.rds"))
msg("Listo. Resultados en ", CFG$dir_out)

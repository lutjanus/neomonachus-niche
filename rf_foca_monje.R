# =============================================================================
# rf_foca_monje.R
# Random Forest balanceado (down-sampling; Valavi et al. 2021) con los mismos
# registros, variables, área accesible (M) y bloques espaciales que el ensamble
# de MaxEnt, para comprobar que los resultados no son un efecto del algoritmo.
# Requiere haber corrido modelo_foca_monje.R (usa la carpeta resultados/).
# Paquetes: terra, data.table, ranger, ENMeval
# =============================================================================
suppressPackageStartupMessages({ library(terra); library(data.table); library(ranger); library(ENMeval) })
R <- "resultados"; OUT <- "resultados_rf"; dir.create(OUT, showWarnings = FALSE)
set.seed(2026)
periodos <- c("presente", "6ka", "21ka")
sel <- fread(file.path(R, "variables_seleccionadas.csv"))$variable          # mismas variables que MaxEnt
env <- lapply(setNames(periodos, periodos), function(p) rast(file.path(R, paste0("capas_", p, ".tif")))[[sel]])
cal <- fread(file.path(R, "registros_calibracion.csv"))
M <- vect(file.path(R, "M.gpkg"))

# ---- 1. Presencias y fondo (mismo M y mismo número de puntos que MaxEnt) -------
envM <- mask(crop(env$presente, M), M)
celdas <- which(!is.na(values(envM[[1]])))
bg_xy <- xyFromCell(envM, sample(celdas, min(10000, length(celdas))))
pr <- as.data.frame(extract(env$presente, as.matrix(cal[, .(lon, lat)]))); okp <- complete.cases(pr)
bgv <- as.data.frame(extract(envM, bg_xy)); okb <- complete.cases(bgv)
pr_xy <- as.matrix(cal[okp, .(lon, lat)]); pr <- pr[okp, ]; bgv <- bgv[okb, ]; bg_xy <- bg_xy[okb, ]
datos <- rbind(data.frame(pa = 1, pr), data.frame(pa = 0, bgv)); datos$pa <- factor(datos$pa)
np <- sum(datos$pa == "1"); nb <- sum(datos$pa == "0")

# Down-sampling: cada árbol usa tantos puntos de fondo como presencias
ajustar_rf <- function(d) {
  n1 <- sum(d$pa == "1"); n <- nrow(d)
  ranger(pa ~ ., data = d, num.trees = 1000, probability = TRUE, replace = TRUE,
         sample.fraction = c(n1 / n, n1 / n), importance = "permutation", seed = 2026)
}
pred_rf <- function(m, d) predict(m, d)$predictions[, "1"]

# ---- 2. Validación con los mismos bloques espaciales que ENMeval ---------------
bl <- get.block(as.data.frame(pr_xy), as.data.frame(bg_xy))
auc <- function(p, a) { r <- rank(c(p, a)); (sum(r[seq_along(p)]) - length(p) * (length(p) + 1) / 2) / (length(p) * length(a)) }
cv <- rbindlist(lapply(sort(unique(bl$occs.grp)), function(k) {
  tr <- rbind(data.frame(pa = 1, pr[bl$occs.grp != k, ]), data.frame(pa = 0, bgv[bl$bg.grp != k, ])); tr$pa <- factor(tr$pa)
  m <- ajustar_rf(tr)
  # umbral con predicciones fuera de bolsa (OOB): las predicciones dentro de bolsa de RF están infladas
  p_tr <- m$predictions[tr$pa == "1", "1"]; p_te <- pred_rf(m, pr[bl$occs.grp == k, ]); p_bg <- pred_rf(m, bgv[bl$bg.grp == k, ])
  data.table(bloque = k, auc_val = auc(p_te, p_bg), or10 = mean(p_te < quantile(p_tr, 0.10)))
}))
fwrite(cv, file.path(OUT, "rf_validacion_bloques.csv"))
cat(sprintf("RF: AUCval = %.3f, OR10 = %.3f (bloques espaciales)\n", mean(cv$auc_val), mean(cv$or10)))

# ---- 3. Modelo completo, proyección y umbral p10 --------------------------------
mod <- ajustar_rf(datos)
idon <- lapply(env, function(s) predict(s, mod, fun = function(m, d) pred_rf(m, d), na.rm = TRUE))
thr <- quantile(mod$predictions[datos$pa == "1", "1"], 0.10, na.rm = TRUE)   # OOB
cat("Umbral p10 (OOB):", round(thr, 3), "\n")
bin <- lapply(idon, function(x) x >= thr)
for (p in periodos) {
  writeRaster(idon[[p]], file.path(OUT, paste0("rf_idoneidad_", p, ".tif")), overwrite = TRUE)
  writeRaster(bin[[p]], file.path(OUT, paste0("rf_binario_", p, ".tif")), overwrite = TRUE, datatype = "INT1U")
}

# ---- 4. Comparación con el ensamble de MaxEnt ------------------------------------
area <- cellSize(env$presente, unit = "km")
suma <- function(x) { v <- global(x, sum, na.rm = TRUE)[1, 1]; if (is.na(v)) 0 else v }
comp <- rbindlist(lapply(periodos, function(p) {
  b_rf <- bin[[p]]; b_mx <- rast(file.path(R, paste0("binario_", p, ".tif")))
  a <- values(b_rf)[, 1] == 1; b <- values(b_mx)[, 1] == 1
  s1 <- values(idon[[p]])[, 1]; s2 <- values(rast(file.path(R, paste0("idoneidad_", p, ".tif"))))[, 1]
  k <- !is.na(s1) & !is.na(s2); D <- 1 - 0.5 * sum(abs(s1[k] / sum(s1[k]) - s2[k] / sum(s2[k])))
  data.table(periodo = p,
             area_rf_km2 = round(suma(mask(area, classify(b_rf, cbind(0, NA))))),
             area_maxent_km2 = round(suma(mask(area, classify(b_mx, cbind(0, NA))))),
             jaccard = round(sum(a & b, na.rm = TRUE) / sum(a | b, na.rm = TRUE), 2),
             schoener_D = round(D, 2),
             correlacion_spearman = round(cor(s1[k], s2[k], method = "spearman"), 2))
}))
fwrite(comp, file.path(OUT, "rf_vs_maxent.csv")); print(comp)

# Refugios (idóneo en los tres periodos) con RF
pers <- sum(rast(lapply(bin, function(b) classify(b, cbind(NA, 0)))))
pers <- mask(pers, env$presente[[1]])
writeRaster(pers, file.path(OUT, "rf_persistencia.tif"), overwrite = TRUE)
cat("Refugio RF (km2):", round(suma(mask(area, classify(pers == 3, cbind(0, NA))))), "\n")

# ---- 5. Importancia de variables y topónimos -------------------------------------
imp <- data.table(variable = names(mod$variable.importance), importancia = mod$variable.importance)
imp[, importancia_pct := round(100 * pmax(importancia, 0) / sum(pmax(importancia, 0)), 1)]
fwrite(imp[order(-importancia_pct)], file.path(OUT, "rf_importancia_variables.csv")); print(imp[order(-importancia_pct)])

lit <- fread(file.path("datos", "registros", "registros_literatura.csv"))[tipo == "toponimo"]
pt <- extract(idon$presente, as.matrix(lit[, .(lon, lat)]))[, 1]
# los topónimos que caen en tierra se buscan en la celda marina más cercana (hasta 15 km)
for (i in which(is.na(pt))) {
  e <- ext(lit$lon[i] - 0.15, lit$lon[i] + 0.15, lit$lat[i] - 0.15, lit$lat[i] + 0.15)
  v <- as.data.frame(crop(idon$presente, e), xy = TRUE, na.rm = TRUE)
  if (nrow(v)) { d <- sqrt((v$x - lit$lon[i])^2 + (v$y - lit$lat[i])^2); if (min(d) * 111 <= 15) pt[i] <- v[which.min(d), 3] }
}
ac <- sum(pt >= thr, na.rm = TRUE); nt <- sum(!is.na(pt))
pa <- comp[periodo == "presente", area_rf_km2] / suma(mask(area, env$presente[[1]]))
cat(sprintf("Topónimos en hábitat idóneo (RF): %d de %d; área idónea = %.1f %%; p binomial = %.2g\n",
            ac, nt, 100 * pa, binom.test(ac, nt, pa, alternative = "greater")$p.value))

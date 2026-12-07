# =============================================================================
# elipsoide_foca_monje.R
# Nicho climático de Neomonachus tropicalis en espacio ambiental (ENM):
# elipsoide de 95 % (método covmat, como ellipsenm) con TSM media, intervalo
# anual de TSM y salinidad media; disponibilidad de ambientes por periodo;
# proyección geográfica; truncamiento; arqueológicos vs históricos; centro del
# nicho de las colonias de McClenachan y Cooper (2008).
# Requiere haber corrido modelo_foca_monje.R (usa la carpeta resultados/).
# =============================================================================
library(terra); library(data.table)
R <- "resultados"
vars <- c("sst_mean", "sst_range", "sss_mean")
periodos <- c("presente", "6ka", "21ka")
env <- lapply(setNames(periodos, periodos), function(p) rast(file.path(R, paste0("capas_", p, ".tif")))[[vars]])
M <- vect(file.path(R, "M.gpkg"))
cal <- fread(file.path(R, "registros_calibracion.csv"))

# ---- 1. Elipsoide --------------------------------------------------------------
occ <- as.data.frame(extract(env$presente, as.matrix(cal[, .(lon, lat)])))
ok <- complete.cases(occ); occ <- occ[ok, ]; calv <- cal[ok]
mu <- colMeans(occ); S <- cov(occ); q95 <- qchisq(0.95, df = length(vars))
saveRDS(list(mu = mu, S = S, q95 = q95, vars = vars), file.path(R, "elipsoide.rds"))

# ---- 2. Ambientes disponibles por periodo (en M y en el hábitat de MaxEnt) ------
disp <- rbindlist(lapply(periodos, function(p) {
  vM <- as.data.frame(mask(crop(env[[p]], M), M), na.rm = TRUE)
  b <- rast(file.path(R, paste0("binario_", p, ".tif")))
  vH <- as.data.frame(mask(env[[p]], classify(b, cbind(0, NA))), na.rm = TRUE)
  f <- function(v) round(100 * mean(mahalanobis(v, mu, S) <= q95), 1)
  data.table(periodo = p, pct_M_en_elipsoide = f(vM), pct_habitat_maxent_en_elipsoide = f(vH),
             tsm_media_M = round(mean(vM$sst_mean), 2))
}))
fwrite(disp, file.path(R, "elipsoide_disponibilidad.csv")); print(disp)

# ---- 3. Proyección geográfica ---------------------------------------------------
for (p in periodos) {
  d2 <- app(env[[p]], function(x) { o <- rep(NA_real_, nrow(x)); k <- complete.cases(x)
    o[k] <- mahalanobis(x[k, , drop = FALSE], mu, S); o })
  writeRaster(exp(-0.5 * d2), file.path(R, paste0("elipsoide_idoneidad_", p, ".tif")), overwrite = TRUE)
  writeRaster(d2 <= q95, file.path(R, paste0("elipsoide_binario_", p, ".tif")), overwrite = TRUE, datatype = "INT1U")
}

# ---- 4. Truncamiento y registros arqueológicos ------------------------------------
vM <- as.data.frame(mask(crop(env$presente, M), M), na.rm = TRUE)
cat("% de celdas de M más frías que la presencia más fría:",
    round(100 * mean(vM$sst_mean < min(occ$sst_mean)), 1), "\n")
arq <- calv$tipo == "arqueologico"
d2_arq <- mahalanobis(occ[arq, ], colMeans(occ[!arq, ]), cov(occ[!arq, ]))
cat("Arqueológicos dentro del elipsoide de los históricos:", sum(d2_arq <= q95), "de", sum(arq), "\n")

# ---- 5. Centro del nicho de las colonias -------------------------------------------
col <- fread(file.path(R, "colonias_vs_modelo.csv"))
ce <- as.data.frame(extract(env$presente, as.matrix(col[, .(lon_m, lat_m)])))
col[, d_mahal := sqrt(mahalanobis(ce, mu, S))]
c2 <- col[colonia != "Guyana"]
print(cor.test(c2$ultima_obs, c2$d_mahal, method = "spearman", exact = FALSE))
print(cor.test(c2$ultima_obs, c2$habitat_150km_km2, method = "spearman", exact = FALSE))
fwrite(col, file.path(R, "colonias_vs_modelo.csv"))

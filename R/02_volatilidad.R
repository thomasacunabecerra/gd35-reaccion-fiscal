# 02 — Modelos GARCH(1,1) sobre el cambio diario del spread (Cuadro 2) y agregación mensual.
# Requiere 01. Sus salidas, que alimentan 03 a 06, están incluidas en datos/procesados/.
source("R/00_funciones.R")
suppressPackageStartupMessages({library(rugarch); library(FinTS); library(tseries)})

d <- read.csv("datos/privado/gd35_diario.csv"); d$fecha <- as.Date(d$fecha)
mes <- format(d$fecha, "%Y-%m")
e <- d[!is.na(d$d_spread_pb), ]; x <- e$d_spread_pb

pruebas <- suppressWarnings(c(
  adf_cambio = unname(adf.test(x)$statistic), adf_nivel = unname(adf.test(e$spread_pb)$statistic), adf_nivel_p = adf.test(e$spread_pb)$p.value,
  lb10_p = Box.test(x, 10, "Ljung-Box")$p.value, lb10_cuad = unname(Box.test(x^2, 10, "Ljung-Box")$statistic),
  arch_lm5 = unname(ArchTest(x, 5)$statistic), curtosis_exc = mean((x - mean(x))^4) / var(x)^2 - 3))
write.csv(data.frame(valor = round(pruebas, 4)), "resultados/pruebas_diarias.csv")

# El optimizador híbrido usa puntos iniciales aleatorios: rseed los fija
ajustar <- function(modelo, y) { ugarchfit(
  ugarchspec(variance.model = list(model = modelo, garchOrder = c(1, 1)),
             mean.model = list(armaOrder = c(0, 0), include.mean = TRUE), distribution.model = "std"), y, solver = "hybrid", solver.control = list(rseed = 20261102)) }

modelos <- lapply(c(sGARCH = "sGARCH", GJR = "gjrGARCH", eGARCH = "eGARCH"), ajustar, y = x)
cuadro2 <- do.call(rbind, lapply(names(modelos), function(n) {
  f <- modelos[[n]]; z <- as.numeric(residuals(f, standardize = TRUE)); r <- f@fit$robust.matcoef
  # en rugarch, alpha1 del eGARCH es el signo del shock y gamma1 su tamaño
  extra <- c(persistencia = persistence(f), vida_media = halflife(f), AIC = infocriteria(f)[1], BIC = infocriteria(f)[2],
             LB2_10_p = Box.test(z^2, 10, "Ljung-Box")$p.value, ARCH5_p = unname(ArchTest(z, 5)$p.value))
  data.frame(modelo = n, parametro = c(rownames(r), names(extra)), valor = c(r[, 1], extra), ee_robusto = c(r[, 2], rep(NA, length(extra))))
}))
write.csv(cuadro2, "resultados/cuadro2.csv", row.names = FALSE)

s <- sapply(modelos, function(f) as.numeric(sigma(f)))
write.csv(data.frame(fecha = e$fecha, s), "datos/privado/sigmas_diarias.csv", row.names = FALSE)

# Robustez: eGARCH sin las ruedas de corte de cupón atípicas de julio de 2022 y 2024
corte <- e$fecha %in% as.Date(c("2022-07-07", "2022-07-08", "2024-07-08", "2024-07-10"))
s_xc <- as.numeric(sigma(ajustar("eGARCH", x[!corte])))

# Agregados mensuales: varianza en miles de pb², spread en pb
me <- format(e$fecha, "%Y-%m"); miles <- function(v, g) tapply(v^2, g, mean) / 1000
M <- data.frame(spread_pb = tapply(d$spread_pb, mes, mean), var_egarch = miles(s[, "eGARCH"], me), var_sgarch = miles(s[, "sGARCH"], me),
                var_gjr = miles(s[, "GJR"], me), var_egarch_sincorte = miles(s_xc, me[!corte]), var_realizada = tapply(x, me, sd)^2 / 1000)
write.csv(cbind(mes = rownames(M), M), "datos/procesados/gd35_mensual.csv", row.names = FALSE)

# Insumos de la simulación (05) y de la Figura 2A
pe <- coef(modelos$eGARCH); ps <- coef(modelos$sGARCH); pg <- coef(modelos$GJR)
par <- c(omega = pe[["omega"]], signo = pe[["alpha1"]], tamano = pe[["gamma1"]], beta = pe[["beta1"]], nu = pe[["shape"]],
         spread0 = tail(d$spread_pb, 1), sigma_calma = tail(s[, "eGARCH"], 1), sigma_estres = max(s[, "eGARCH"]), sigma_muestral = sd(x),
         s_omega = ps[["omega"]], s_alpha = ps[["alpha1"]], s_beta = ps[["beta1"]],
         g_omega = pg[["omega"]], g_alpha = pg[["alpha1"]], g_gamma = pg[["gamma1"]], g_beta = pg[["beta1"]],
         spread_medio_hasta2023 = mean(d$spread_pb[d$fecha < as.Date("2024-01-01")]), spread_medio_desde2024 = mean(d$spread_pb[d$fecha >= as.Date("2024-01-01")]))
write.csv(data.frame(parametro = names(par), valor = round(par, 4)), "datos/procesados/gd35_parametros.csv", row.names = FALSE)
s1 <- s[, "eGARCH"]
write.csv(round(t(c(N = length(s1), media = mean(s1), mediana = median(s1), desv = sd(s1), min = min(s1), max = max(s1))), 4), "resultados/cuadro1_sigma.csv", row.names = FALSE)

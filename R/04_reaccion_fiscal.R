# 04 — Función de reacción fiscal (Cuadro 3), robustez (Figura 2B) y condición de acotamiento.
source("R/00_funciones.R")
suppressPackageStartupMessages(library(sandwich))
M <- read.csv("datos/procesados/base_mensual.csv"); M$fecha <- as.Date(M$fecha); M$spr <- M$spread_pb / 100
vars <- c("s", "s12", "d_fin", "d_prom", "spr", "var_egarch", "var_sgarch", "var_gjr", "var_egarch_sincorte", "var_realizada")
for (k in vars) M[[paste0(k, "_1")]] <- rezago(M[[k]])
nmes <- as.integer(format(M$fecha, "%m")); M$mes <- factor(nmes)
M$post <- as.numeric(M$fecha >= as.Date("2024-01-01")); M$jun_post <- M$post * (nmes == 6); M$dic_post <- M$post * (nmes == 12)
ventana <- M$fecha >= as.Date("2020-09-01") & M$fecha <= as.Date("2026-08-01")
base <- M[ventana & !is.na(M$var_egarch_1), ]; stopifnot(nrow(base) == 71)

preparar <- function(d, deuda = "d_fin_1", varianza = "var_egarch_1") {          # centra e interactúa
  d$dc <- d[[deuda]] - mean(d[[deuda]]); d$vc <- d[[varianza]] - mean(d[[varianza]]); d$dv <- d$dc * d$vc; d$v <- d[[varianza]]; d }

REG <- "+ mes + post + jun_post + dic_post"
F_BOHN <- paste("s ~ s_1 + dc + brecha", REG)
F_ADIT <- paste("s ~ s_1 + dc + vc + brecha + spr_1", REG)
F_PRIN <- paste("s ~ s_1 + dc + vc + dv + brecha + spr_1", REG)
F_SINR <- "s ~ s_1 + dc + vc + dv + brecha + spr_1 + mes"
clave <- c("s_1", "dc", "vc", "dv", "brecha", "spr_1", "post", "jun_post", "dic_post")

# MCO con Newey-West. chica = FALSE: distribución normal (Cuadro 3); chica = TRUE: ajuste n/(n-k) y t de Student
estimar <- function(f, d, rez = 3, chica = FALSE) {
  o <- lm(as.formula(f), d); V <- NeweyWest(o, lag = rez, prewhite = FALSE, adjust = chica); b <- coef(o); ee <- sqrt(diag(V)); t <- abs(b / ee)
  r <- list(o = o, V = V, b = b, ee = ee, p = if (chica) 2 * pt(-t, o$df.residual) else 2 * pnorm(-t))
  if ("dv" %in% names(b)) {
    u <- quantile(d$v, c(.1, .9)); a <- unname(diff(u))
    r$drho <- c(est = b[["dv"]] * a, inf = (b[["dv"]] - 1.96 * ee[["dv"]]) * a, sup = (b[["dv"]] + 1.96 * ee[["dv"]]) * a)
    r$rho_p <- b[["dc"]] + b[["dv"]] * (u - mean(d$v)); r$conj <- wald(r, c("vc", "dv")) }
  r }
wald <- function(r, k, chica = FALSE) { w <- drop(t(r$b[k]) %*% solve(r$V[k, k]) %*% r$b[k])
  if (chica) 1 - pf(w / length(k), length(k), r$o$df.residual) else 1 - pchisq(w, length(k)) }

d1 <- preparar(base); d5 <- preparar(base, "d_prom_1")
espec <- list(`1_Bohn` = list(F_BOHN, d1), `2_Aditiva` = list(F_ADIT, d1), `3_Principal` = list(F_PRIN, d1), `4_Sin_regimen` = list(F_SINR, d1), `5_d_prom` = list(F_PRIN, d5))
fila <- function(n) { r <- estimar(espec[[n]][[1]], espec[[n]][[2]]); q <- estimar(espec[[n]][[1]], espec[[n]][[2]], chica = TRUE); k <- intersect(clave, names(r$b))
  a <- data.frame(columna = n, termino = k, coef = r$b[k], ee = r$ee[k], p = r$p[k], p_muestra_chica = q$p[k])
  x <- c(R2_aj = summary(r$o)$adj.r.squared, LB12_p = Box.test(resid(r$o), 12, "Ljung-Box")$p.value, N = nobs(r$o))
  if (!is.null(r$drho)) x <- c(x, rho_P10 = r$rho_p[[1]], rho_P90 = r$rho_p[[2]], conjunta_p = r$conj)
  rbind(a, data.frame(columna = n, termino = names(x), coef = x, ee = NA, p = NA, p_muestra_chica = NA)) }
write.csv(do.call(rbind, lapply(names(espec), fila)), "resultados/cuadro3.csv", row.names = FALSE)

# Respuesta de largo plazo de la columna (1), método delta
r1 <- estimar(F_BOHN, d1); psi <- r1$b[["s_1"]]; rho <- r1$b[["dc"]]; lp <- rho / (1 - psi)
gr <- c(1 / (1 - psi), rho / (1 - psi)^2); k <- c("dc", "s_1"); ee <- sqrt(drop(t(gr) %*% r1$V[k, k] %*% gr))
r3 <- estimar(F_PRIN, d1); r3c <- estimar(F_PRIN, d1, chica = TRUE)

# Meses x régimen
f0 <- sub("\\+ jun_post \\+ dic_post", "", F_PRIN); for (j in 2:12) d1[[paste0("mp", j)]] <- d1$post * (d1$mes == j)
f_todos <- paste(f0, "+", paste0("mp", 2:12, collapse = " + ")); rt <- estimar(f_todos, d1)

# Fragilidad de la respuesta a la deuda y otras especificaciones citadas en el texto
sin <- function(f, fechas, ...) estimar(f, preparar(base[!base$fecha %in% as.Date(fechas), ], ...))
F_NSPR <- sub("\\+ spr_1 ", "", F_PRIN)
F12 <- "s12 ~ dc + vc + dv + brecha + spr_1 + post"
r12 <- estimar(F12, d1, 12); r12l <- estimar(paste(F12, "+ s12_1"), d1, 12)
sd_ <- "s ~ s_1 + vc + brecha + mes"; con_d <- estimar(paste(sd_, "+ post + jun_post + dic_post"), d1); sin_d <- estimar(sd_, d1)
v <- function(r, k) c(coef = r$b[[k]], p = r$p[[k]])
texto <- rbind(
  largo_plazo_col1 = c(lp, NA), largo_plazo_ic_inf = c(lp - 1.96 * ee, NA), largo_plazo_ic_sup = c(lp + 1.96 * ee, NA),
  drho_col3 = c(r3$drho[["est"]], NA), drho_ic_inf = c(r3$drho[["inf"]], NA), drho_ic_sup = c(r3$drho[["sup"]], NA),
  gamma_ic_inf = c(r3$b[["dv"]] - 1.96 * r3$ee[["dv"]], NA), gamma_ic_sup = c(r3$b[["dv"]] + 1.96 * r3$ee[["dv"]], NA),
  aguinaldo_conjunta = c(NA, wald(r3, c("jun_post", "dic_post"))), aguinaldo_conjunta_muestra_chica = c(NA, wald(r3c, c("jun_post", "dic_post"), TRUE)),
  meses_x_regimen_todos = c(NA, wald(rt, paste0("mp", 2:12))), meses_x_regimen_resto = c(NA, wald(rt, paste0("mp", c(2:5, 7:11)))),
  rho_sin_spread_con_volatilidad = v(estimar(F_NSPR, d1), "dc"),
  rho_col1_sin_ene2024 = v(sin(F_BOHN, "2024-01-01"), "dc"), rho_col1_d_prom = v(estimar(F_BOHN, d5), "dc"),
  gamma_sin_jul_ago_2026 = v(sin(F_PRIN, c("2026-07-01", "2026-08-01")), "dv"),
  theta_con_regimen = v(con_d, "vc"), theta_sin_regimen = v(sin_d, "vc"),
  gamma_dep12m = v(r12, "dv"), rho_dep12m = v(r12, "dc"), gamma_dep12m_con_rezago = v(r12l, "dv"),
  corr_vol_s_hasta2023 = c(with(base[base$post == 0, ], cor(s, var_egarch_1)), NA), corr_vol_s_desde2024 = c(with(base[base$post == 1, ], cor(s, var_egarch_1)), NA),
  s_medio_hasta2023 = c(mean(base$s[base$post == 0]), NA), s_medio_desde2024 = c(mean(base$s[base$post == 1]), NA),
  var_media_hasta2023 = c(mean(base$var_egarch[base$post == 0]), NA), var_media_desde2024 = c(mean(base$var_egarch[base$post == 1]), NA))
colnames(texto) <- c("valor", "p"); write.csv(texto, "resultados/cifras_seccion5.csv")

# Magnitud que predice el modelo calibrado (ecuación 8), en las unidades del Cuadro 3
gamma_modelo <- function(omega, lam_mensual, n = 21) { m1 <- (1 + .05 / 12) / (1 + .04 / 12); 12 / m1 * (omega * lam_mensual)^2 * n * 1e-8 / 144 * 1000 }
gm <- c(calibrado = gamma_modelo(.21, 1 / 84), cota = gamma_modelo(1, 1)); gm["ee_sobre_cota"] <- r3$ee[["dv"]] / gm[["cota"]]
write.csv(data.frame(valor = gm), "resultados/gamma_modelo.csv")

# Figura 2B: cambio de la respuesta a la deuda entre P10 y P90 de la varianza
rob <- list(`Principal (eGARCH)` = r3, sGARCH = estimar(F_PRIN, preparar(base, varianza = "var_sgarch_1")), `GJR-GARCH` = estimar(F_PRIN, preparar(base, varianza = "var_gjr_1")),
  `Varianza realizada` = estimar(F_PRIN, preparar(base, varianza = "var_realizada_1")), `eGARCH sin días de corte` = estimar(F_PRIN, preparar(base, varianza = "var_egarch_sincorte_1")),
  `Sin control de régimen` = estimar(F_SINR, d1), `Deuda a TC promedio` = estimar(F_PRIN, d5), `Sin nivel del spread` = estimar(F_NSPR, d1),
  `Sin sep.–nov. 2025` = sin(F_PRIN, c("2025-09-01", "2025-10-01", "2025-11-01")), `HAC con 6 rezagos` = estimar(F_PRIN, d1, 6),
  `Meses × régimen (11)` = rt, `Aguinaldo sin cambio` = estimar(f0, d1))
R <- t(sapply(rob, `[[`, "drho")); write.csv(R, "resultados/figura2B.csv"); stopifnot(all(R[, "est"] < 0), all(R[, "inf"] < 0 & R[, "sup"] > 0))

# Condición de acotamiento con tasa y crecimiento implícitos (González y Hernández, 2023), en %
D <- M$deuda_usd * M$tc_fin; t <- match(as.Date(c("2021-12-01", "2022-12-01", "2023-12-01", "2024-12-01", "2025-12-01", "2026-09-01")), M$fecha)
r_i <- vapply(t, function(i) sum(M$intereses[(i - 11):i]) / D[i - 12], 0); g_i <- M$d_fin[t - 12] / (M$d_fin[t] + M$fin12[t]) - 1
term <- 100 * (r_i - g_i) / (1 + g_i)
write.csv(data.frame(periodo = format(M$fecha[t], "%Y-%m"), r_implicita = 100 * r_i, g_implicito = 100 * g_i, termino = term, rho_lp = 100 * lp, cumple = 100 * lp > term), "resultados/acotamiento.csv", row.names = FALSE)

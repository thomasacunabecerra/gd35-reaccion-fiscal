# 05 — Simulación de la deuda a 5 años (Cuadro 4 y Figuras 2C y 2D). Usa los parámetros de 02.
source("R/00_funciones.R")
P <- read.csv("datos/procesados/gd35_parametros.csv"); P <- as.list(setNames(P$valor, P$parametro))
d0 <- 70.66; omega <- 0.21; lambda <- 1 / 7; cupon0 <- 0.04; ust <- 0.05; g <- 0.04; r_of <- 0.04; piso <- 150
MESES <- 60; RUEDAS <- 21; N <- 20000; SEMILLA <- 20261226
# E|z| de una t de Student estandarizada con nu grados de libertad
nu <- P$nu; Ez <- 2 * sqrt(nu - 2) * gamma((nu + 1) / 2) / ((nu - 1) * gamma(nu / 2) * sqrt(pi))

# Spread mensual promedio (MESES x N). Todos los escenarios usan los mismos shocks z.
simular <- function(tipo, sigma0, asimetria = TRUE, semilla = SEMILLA) {
  set.seed(semilla); S <- matrix(0, MESES, N); lv <- rep(2 * log(sigma0), N); acum <- rep(P$spread0, N)
  for (t in seq_len(MESES * RUEDAS)) {
    z <- rt(N, nu) * sqrt((nu - 2) / nu)
    acum <- acum + (if (tipo == "egarch") exp(lv / 2) else sigma0) * z
    if (tipo == "egarch") lv <- P$omega + (if (asimetria) P$signo else 0) * z + P$tamano * (abs(z) - Ez) + P$beta * lv
    m <- (t - 1) %/% RUEDAS + 1; S[m, ] <- S[m, ] + pmax(acum, piso) / RUEDAS
  }
  S }
deuda <- function(S, sup) {                                        # sup: superávit primario, % del PIB anual
  D <- matrix(d0, MESES + 1, ncol(S)); r <- rep(cupon0, ncol(S))
  for (t in seq_len(MESES)) { r <- r + lambda / 12 * (ust + S[t, ] / 1e4 - r)
    D[t + 1, ] <- D[t, ] * (1 + (omega * r + (1 - omega) * r_of) / 12) / (1 + g / 12) - sup / 12 }
  D }
requerido <- function(S, q = .9) uniroot(function(x) quantile(deuda(S, x)[MESES + 1, ], q) - d0, c(-5, 15), tol = 1e-6)$root

fila <- function(S) { D <- deuda(S, 0)[MESES + 1, ]; c(requerido = requerido(S), mediana = median(D), P90 = unname(quantile(D, .9)), spread_P10 = unname(quantile(S[MESES, ], .1)), spread_P90 = unname(quantile(S[MESES, ], .9))) }
fijo <- matrix(P$spread0, MESES, 2)
cte <- simular("constante", P$sigma_muestral); calma <- simular("egarch", P$sigma_calma); estres <- simular("egarch", P$sigma_estres)
C4 <- rbind(sin_incertidumbre = fila(fijo), sigma_constante = fila(cte), egarch_calma = fila(calma), egarch_estres = fila(estres))
write.csv(round(C4, 4), "resultados/cuadro4.csv")

# Comprobaciones: asimetría anulada y variación entre semillas
otras <- sapply(1:4, function(k) c(sigma_constante = requerido(simular("constante", P$sigma_muestral, semilla = k)), egarch_calma = requerido(simular("egarch", P$sigma_calma, semilla = k)), egarch_estres = requerido(simular("egarch", P$sigma_estres, semilla = k))))
colnames(otras) <- paste0("semilla_", 1:4); write.csv(round(otras, 4), "resultados/simulacion_semillas.csv")
sinasim <- c(egarch_calma = requerido(simular("egarch", P$sigma_calma, FALSE)), egarch_estres = requerido(simular("egarch", P$sigma_estres, FALSE)))
write.csv(round(cbind(con_asimetria = C4[names(sinasim), "requerido"], sin_asimetria = sinasim), 4), "resultados/simulacion_asimetria.csv")

# Figura 2C (abanico con el superávit del escenario sin incertidumbre) y 2D (según volatilidad inicial)
ab <- function(S) t(apply(deuda(S, C4["sin_incertidumbre", "requerido"]), 1, quantile, c(.1, .5, .9)))
A <- cbind(0:MESES, ab(calma), ab(estres)); colnames(A) <- c("mes", paste0("calma_", c("P10", "P50", "P90")), paste0("estres_", c("P10", "P50", "P90"))); write.csv(A, "resultados/figura2C.csv", row.names = FALSE)
gr <- c(10, 15, 20, 30, 45, 60, 80, 100, 130, 160, 200)
write.csv(data.frame(sigma0 = gr, requerido = sapply(gr, function(s) requerido(simular("egarch", s)))), "resultados/figura2D.csv", row.names = FALSE)
print(round(C4, 2))

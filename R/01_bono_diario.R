# 01 — Serie diaria del GD35: interés corrido, TIR, duración modificada y spread.
# Requiere datos/crudos/gd35d_precios.xls, que no se distribuye (ver README).
source("R/00_funciones.R")

leer_precios <- function(ruta) {              # archivo HTML con extensión .xls
  h  <- paste(readLines(ruta, warn = FALSE), collapse = "\n")
  td <- regmatches(h, gregexpr('<td class="ta[cr]">[^<]*</td>', h))[[1]]
  m  <- matrix(gsub(",", "", gsub("<[^>]+>", "", td)), ncol = 8, byrow = TRUE)
  p  <- data.frame(fecha = as.Date(m[, 1], "%m/%d/%Y"), cierre = as.numeric(m[, 5]))
  p  <- p[p$cierre > 0, ]
  p[order(p$fecha), ]
}

dias_360 <- function(a, b) {                  # convención 30/360
  a <- as.POSIXlt(a); b <- as.POSIXlt(b)
  d1 <- pmin(a$mday, 30); d2 <- ifelse(b$mday == 31 & d1 == 30, 30, b$mday)
  360 * (b$year - a$year) + 30 * (b$mon - a$mon) + d2 - d1
}

# Flujos por 100 de valor nominal (Decreto 676/2020, Anexo II)
pago   <- as.Date(c("2021-07-09", as.vector(t(outer(2022:2035, c("-01-09", "-07-09"), paste0)))))
inicio <- c(as.Date("2020-09-04"), head(pago, -1))
escalon <- as.Date(c("2020-09-04", "2021-07-09", "2022-07-09", "2023-07-09", "2024-07-09", "2027-07-09", "2028-07-09"))
tasa   <- c(0.125, 1.125, 1.5, 3.625, 4.125, 4.75, 5)[findInterval(inicio, escalon)] / 100
amort  <- ifelse(pago >= as.Date("2031-01-09"), 10, 0)
residual <- 100 - c(0, head(cumsum(amort), -1))
flujo  <- residual * tasa * dias_360(inicio, pago) / 360 + amort

# Liquidación T+2 hasta el 24/05/2024 y T+1 desde el 27/05/2024 (días de semana, sin feriados)
liquidacion <- function(d) {
  n <- if (d >= as.Date("2024-05-27")) 1 else 2
  while (n > 0) { d <- d + 1; if (!format(d, "%u") %in% c("6", "7")) n <- n - 1 }
  d
}

tir_y_duracion <- function(precio, liq) {
  k <- pago > liq; t <- as.numeric(pago[k] - liq) / 365; f <- flujo[k]
  y <- uniroot(function(y) sum(f / (1 + y)^t) - precio, c(-0.5, 5), tol = 1e-13)$root
  va <- f / (1 + y)^t
  c(tir = y, dur_mod = sum(t * va) / sum(va) / (1 + y))
}

p <- leer_precios(RUTA_PRECIOS)
stopifnot(!anyDuplicated(p$fecha))
p$liq <- as.Date(vapply(seq_len(nrow(p)), function(i) as.numeric(liquidacion(p$fecha[i])), 0), origin = "1970-01-01")
z <- mapply(tir_y_duracion, p$cierre, p$liq)
p$tir <- z["tir", ]; p$dur_mod <- z["dur_mod", ]

ust <- read.csv("datos/crudos/fred_dgs10.csv"); ust <- ust[!is.na(ust$DGS10), ]
p$ust10 <- ust$DGS10[findInterval(p$fecha, as.Date(ust$observation_date))] / 100   # último dato disponible
p$spread_pb   <- (p$tir - p$ust10) * 1e4
p$d_spread_pb <- c(NA, diff(p$spread_pb))
write.csv(p, "datos/privado/gd35_diario.csv", row.names = FALSE)

desc <- function(x) { x <- x[!is.na(x)]; c(N = length(x), media = mean(x), mediana = median(x), desv = sd(x), min = min(x), max = max(x)) }
tab <- rbind(precio_sucio = desc(p$cierre), tir_pct = desc(100 * p$tir), dur_mod = desc(p$dur_mod),
             spread_pb = desc(p$spread_pb), d_spread_pb = desc(p$d_spread_pb))
write.csv(round(tab, 4), "resultados/cuadro1_panelA.csv")

# Control: al 30/10/2026 (paridad 66,99 %) BYMA informa TIR 13,06 % y duración modificada 4,57
s <- as.Date("2026-10-30"); i <- which(inicio <= s & pago > s)
vt <- residual[i] * (1 + tasa[i] * dias_360(inicio[i], s) / 360)
cat("Control TIR/duración al 30/10/2026:", round(tir_y_duracion(0.6699 * vt, s), 4), "\n")

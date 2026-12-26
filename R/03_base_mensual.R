# 03 — Base mensual: resultado primario, deuda, PIB, tipo de cambio y brecha del producto.
source("R/00_funciones.R")
suppressPackageStartupMessages(library(readxl))
leer <- function(...) as.data.frame(suppressMessages(read_excel(..., col_names = FALSE, col_types = "text")))
meses <- seq(as.Date("2019-01-01"), as.Date("2026-09-01"), by = "month"); clave <- as.character(meses)
M <- data.frame(fecha = meses)

# Deuda (Secretaría de Finanzas, millones de USD): los meses están en columnas
nom <- c(ene = 1, feb = 2, mar = 3, abr = 4, may = 5, jun = 6, jul = 7, ago = 8, sep = 9, oct = 10, nov = 11, dic = 12)
a_mes <- function(x) {
  if (is.na(x)) return(NA_character_)
  if (grepl("^[0-9]{5}$", x)) return(as.character(primer_dia(as.Date(as.numeric(x), origin = "1899-12-30"))))
  m <- regmatches(tolower(x), regexec("^([a-z]{3})-([0-9]{2})", tolower(x)))[[1]]
  if (length(m) && m[2] %in% names(nom)) sprintf("20%s-%02d-01", m[3], nom[m[2]]) else NA_character_
}
fila_deuda <- function(hoja, patron) {
  d <- leer("datos/crudos/deuda_boletin_mensual_2026-09.xlsx", hoja)
  enc <- which(apply(d[1:25, ], 1, function(r) any(r == "43466", na.rm = TRUE)))[1]      # 43466 = enero de 2019
  f <- vapply(unlist(d[enc, ]), a_mes, ""); j <- which(!is.na(f))
  rot <- apply(d[, 1:3], 1, function(r) paste(r[!is.na(r) & !grepl("^-?[0-9.]+$", r)], collapse = " "))
  i <- which(grepl(patron, rot) & seq_along(rot) > enc)[1]
  setNames(as.numeric(unlist(d[i, j])), f[j])[clave]
}
M$deuda_usd     <- fila_deuda("A.1", "A- DEUDA BRUTA")
M$deuda_ley_ext <- fila_deuda("A.2", "II- LEGISLACI.N EXTRANJERA")
M$deuda_me      <- fila_deuda("A.3", "^Moneda extranjera")

# Resultado fiscal (Secretaría de Hacienda, base caja, millones de pesos)
h <- read.csv("datos/crudos/hacienda_imig.csv"); 
serie <- function(k) { x <- h[h$concepto_codigo == k, ]; stopifnot(!anyDuplicated(x$fecha)); x$valor_millones_pesos[match(clave, x$fecha)] }
primario <- serie("RESULTADO_PRIMARIO"); M$financiero <- serie("RESULTADO_FINANCIERO"); M$intereses <- serie("Intereses_netos")
stopifnot(!anyNA(primario), !anyNA(M$financiero), !anyNA(M$intereses))
# Extraordinarios: excedente de rentas por emisión primaria (2022), recursos de ene-2026 y DEG del FMI (sep-2021).
# El rubro solo existe en los meses en que se informó; en el resto es cero, no un faltante.
e <- h[grepl("^Rentas por emisi|^Recursos extraordinarios", h$concepto_codigo), ]
extra <- tapply(e$valor_millones_pesos, e$fecha, sum)[clave]; extra[is.na(extra)] <- 0
extra[clave == "2021-09-01"] <- extra[clave == "2021-09-01"] + 427000
M$primario <- primario - as.numeric(extra)

# PIB nominal trimestral anualizado (INDEC). Jul-sep de 2026 repite el II trimestre, último publicado.
q <- read.csv("datos/crudos/indec_pib_nominal.csv")
M$pib <- q$pib_nominal_anualizado[findInterval(meses, as.Date(q$fecha))]; M$pib12 <- movil12(M$pib)

# Tipo de cambio mayorista (BCRA, Com. A 3500)
tc <- leer("datos/crudos/bcra_com3500.xls", 1)[, 1:2]; tc <- tc[grepl("^[0-9]{5}$", tc[, 1]) & !is.na(tc[, 2]), ]
g <- as.character(primer_dia(as.Date(as.numeric(tc[, 1]), origin = "1899-12-30"))); v <- as.numeric(tc[, 2])
M$tc_fin  <- as.numeric(tapply(v, g, function(x) tail(x, 1))[clave]); M$tc_prom <- as.numeric(tapply(v, g, mean)[clave])

M$s       <- 100 * M$primario / (M$pib / 12)                                  # mensual anualizado, % del PIB
M$s12     <- 100 * movil12(M$primario, sum) / M$pib12
M$int12   <- 100 * movil12(M$intereses, sum) / M$pib12
M$fin12   <- 100 * movil12(M$financiero, sum) / M$pib12
M$d_fin   <- 100 * M$deuda_usd * M$tc_fin / M$pib12                           # convención oficial
M$d_prom  <- 100 * M$deuda_usd / (M$pib12 / movil12(M$tc_prom))               # PIB en USD a TC promedio

# Brecha del producto: HP (lambda = 129.600) sobre el log del EMAE desestacionalizado por INDEC
em <- leer("datos/crudos/indec_emae.xls", 1); anio <- NA; f <- character(); y <- numeric()
nm <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre")
for (t in seq_len(nrow(em))) {
  if (!is.na(em[t, 1]) && grepl("^[0-9]{4}", em[t, 1])) anio <- substr(em[t, 1], 1, 4)
  k <- match(tolower(gsub("[* ]", "", em[t, 2])), nm)
  if (!is.na(anio) && !is.na(k) && !is.na(em[t, 3])) { f <- c(f, sprintf("%s-%02d-01", anio, k)); y <- c(y, log(as.numeric(em[t, 5]))) }
}
n <- length(y); D <- diff(diag(n), differences = 2)
brecha <- 100 * (y - solve(diag(n) + 129600 * crossprod(D), y)); M$brecha <- brecha[match(clave, f)]

b <- read.csv("datos/procesados/gd35_mensual.csv")
M <- cbind(M, b[match(substr(clave, 1, 7), b$mes), -1])
write.csv(M, "datos/procesados/base_mensual.csv", row.names = FALSE)

desc <- function(x) c(N = length(x), media = mean(x), mediana = median(x), desv = sd(x), min = min(x), max = max(x))
w <- meses >= as.Date("2020-09-01") & meses <= as.Date("2026-08-01")
tab <- t(sapply(M[w, c("s", "s12", "d_fin", "d_prom", "int12", "spread_pb", "var_egarch", "brecha")], desc))
write.csv(round(tab, 4), "resultados/cuadro1_panelB.csv")
otros <- c(me_pct = mean((100 * M$deuda_me / M$deuda_usd)[w]), ley_ext_pct = mean((100 * M$deuda_ley_ext / M$deuda_usd)[w]))
an <- substr(clave, 1, 4); anual <- 100 * tapply(M$primario, an, sum) / tapply(M$pib, an, mean)
write.csv(data.frame(valor = round(c(otros, setNames(anual, paste0("primario_", names(anual)))), 3)), "resultados/datos_del_texto.csv")

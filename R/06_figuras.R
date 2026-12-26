# 06 — Figuras 1 y 2. La Figura 1 usa la serie diaria: sin el archivo de precios se conserva la versión incluida.
source("R/00_funciones.R")
AZ <- "#1F3B5C"; RO <- "#A23B2A"; GR <- "#8C8C8C"; VE <- "#3C7A52"
abrir <- function(archivo, alto) { png(archivo, width = 6.3, height = alto, units = "in", res = 300, type = "cairo", family = "serif", pointsize = 8.5) }
titulo <- function(x) mtext(x, side = 3, line = 0.5, adj = 0, font = 2, cex = 1)
num <- function(x) format(x, decimal.mark = ",", trim = TRUE)
M <- read.csv("datos/procesados/base_mensual.csv"); M$fecha <- as.Date(M$fecha)

if (HAY_PRECIOS) {
  d <- read.csv("datos/privado/gd35_diario.csv"); d$fecha <- as.Date(d$fecha); s <- read.csv("datos/privado/sigmas_diarias.csv"); s$fecha <- as.Date(s$fecha)
  abrir("tex/figuras/figura1.png", 4.7); par(mfrow = c(2, 1), mar = c(2.2, 3.9, 1.8, 3.4), mgp = c(2.7, 0.5, 0), tcl = -0.25, las = 1, bty = "n", lwd = 0.8)
  lim <- as.Date(c("2020-08-01", "2026-12-31")); anios <- seq(as.Date("2021-01-01"), as.Date("2027-01-01"), "year")
  plot(d$fecha, d$spread_pb, type = "n", ylim = c(0, 3000), xlim = lim, xaxt = "n", xlab = "", ylab = "Puntos básicos", xaxs = "i", yaxs = "i")
  k <- 3000 / 420; polygon(c(s$fecha, rev(s$fecha)), c(s$eGARCH * k, rep(0, nrow(s))), col = adjustcolor(RO, 0.35), border = NA)
  ev <- as.Date(c("2022-07-02", "2023-08-13", "2023-11-19", "2025-09-07", "2025-10-26")); segments(ev, 0, ev, 3000, col = GR, lty = 3)
  for (i in 1:5) text(ev[i] + c(-15, -15, 15, -15, 15)[i], 2980, c("Renuncia\nGuzmán", "PASO", "Balotaje", "Elección\nPBA", "Legislativas")[i], adj = c(c(1, 1, 0, 1, 0)[i], 1), cex = 0.75, col = "#444444")
  lines(d$fecha, d$spread_pb, col = AZ, lwd = 1.1)
  axis(1, at = anios, labels = format(anios, "%Y")); axis(4, at = seq(0, 400, 100) * k, labels = seq(0, 400, 100), col = RO, col.axis = RO); mtext("pb diarios", 4, line = 2.1, las = 0, col = RO)
  legend(as.Date("2023-12-15"), 2600, c("Spread sobre UST 10 años (eje izq.)", expression(hat(sigma)[t] ~ "eGARCH(1,1)-" * italic(t) ~ "(eje der.)")), col = c(AZ, adjustcolor(RO, 0.35)), lwd = c(1.3, 6), bty = "n", cex = 0.85)
  titulo("A. Spread del GD35 y volatilidad condicional diaria (15/09/2020–01/10/2026)")
  m <- M[M$fecha >= as.Date("2019-12-01"), ]; k <- 13 / 155; e <- function(x) (x - 20) * k - 7.5
  plot(m$fecha, m$s12, type = "n", ylim = c(-7.5, 5.5), xlim = as.Date(c("2019-08-15", "2026-12-31")), xaxt = "n", xlab = "", ylab = "% del PIB", xaxs = "i", yaxs = "i")
  rect(as.Date("2024-01-01"), -7.5, max(m$fecha), 5.5, col = "#EDEDED", border = NA); abline(h = 0, col = GR)
  lines(m$fecha, m$s12, col = VE, lwd = 1.9); lines(m$fecha, e(m$d_fin), col = AZ, lwd = 1.3); lines(m$fecha, e(m$d_prom), col = AZ, lwd = 1.3, lty = 2)
  axis(1, at = seq(as.Date("2020-01-01"), as.Date("2026-01-01"), "year"), labels = 2020:2026); axis(4, at = e(c(50, 100, 150)), labels = c(50, 100, 150)); mtext("% del PIB", 4, line = 2.1, las = 0)
  text(as.Date("2024-02-15"), -6.9, "Régimen 2024–2026", adj = 0, cex = 0.8, col = "#555555")
  legend("topleft", c("Resultado primario s/extraord., 12 meses (eje izq.)", "Deuda/PIB, TC de fin de mes (eje der.)", "Deuda/PIB, TC promedio 12 m (eje der.)"), col = c(VE, AZ, AZ), lty = c(1, 1, 2), lwd = c(1.9, 1.3, 1.3), bty = "n", cex = 0.8)
  titulo("B. Resultado primario y deuda bruta según la convención cambiaria (dic-2019–sep-2026)"); invisible(dev.off())
} else message("Sin archivo de precios: se conserva tex/figuras/figura1.png")

p <- read.csv("datos/procesados/gd35_parametros.csv"); p <- as.list(setNames(p$valor, p$parametro))
C4 <- read.csv("resultados/cuadro4.csv", row.names = 1); B <- read.csv("resultados/figura2B.csv", row.names = 1)
A <- read.csv("resultados/figura2C.csv"); S <- read.csv("resultados/figura2D.csv")
abrir("tex/figuras/figura2.png", 4.8); par(mfrow = c(2, 2), mgp = c(2.1, 0.5, 0), tcl = -0.25, las = 1, bty = "l", lwd = 0.8)
par(mar = c(3.4, 3.4, 2, 1)); x <- seq(-150, 150); v <- p$sigma_muestral^2
plot(x, sqrt(p$g_omega + (p$g_alpha + p$g_gamma * (x < 0)) * x^2 + p$g_beta * v), type = "l", col = RO, lwd = 1.9, ylim = c(30, 104), xlab = "Shock (pb): compresión < 0 < suba", ylab = expression(sigma[t] ~ "(pb diarios)"))
lines(x, sqrt(p$s_omega + p$s_alpha * x^2 + p$s_beta * v), col = GR, lty = 2, lwd = 1.5); abline(v = 0, col = GR)
legend("top", c("sGARCH (simétrico)", "GJR-GARCH (asimétrico)"), col = c(GR, RO), lty = c(2, 1), lwd = 1.6, bg = "white", box.col = NA, cex = 0.8); titulo("A. Curva de impacto de noticias")
par(mar = c(3.4, 8.2, 2, 0.6)); y <- rev(seq_len(nrow(B)))
plot(B$est, y, xlim = c(-0.2, 0.11), pch = 16, col = AZ, cex = 0.9, yaxt = "n", xaxt = "n", ylab = "", xlab = expression(Delta * hat(rho) ~ "entre P10 y P90 de" ~ bar(sigma)^2 * ", IC 95 %"))
segments(B$inf, y, B$sup, y, col = AZ, lwd = ifelse(y == max(y), 2.4, 1.3)); abline(v = 0, col = GR); axis(1, at = c(-.2, -.1, 0, .1), labels = c("−0,2", "−0,1", "0", "0,1"))
axis(2, at = y[-1], labels = rownames(B)[-1], cex.axis = 0.78); axis(2, at = y[1], labels = rownames(B)[1], cex.axis = 0.78, font = 2); titulo("B. Cambio en la respuesta a la deuda")
par(mar = c(3.4, 3.4, 2, 1)); a <- A$mes / 12
plot(a, A$calma_P50, type = "n", ylim = c(69.5, 74), xlab = "Años", ylab = "Deuda/PIB (%)")
polygon(c(a, rev(a)), c(A$estres_P10, rev(A$estres_P90)), col = adjustcolor(RO, .18), border = NA); polygon(c(a, rev(a)), c(A$calma_P10, rev(A$calma_P90)), col = adjustcolor(AZ, .22), border = NA)
abline(h = 70.66, col = GR, lty = 3); lines(a, A$calma_P50, col = AZ, lwd = 1.7); lines(a, A$estres_P50, col = RO, lwd = 1.7)
legend("topleft", c(expression("Calma (" * sigma[0] ~ "actual)"), expression("Estrés (" * sigma[0] ~ "= máx. 2025)")), col = c(AZ, RO), lwd = 1.7, bty = "n", cex = 0.8); titulo("C. Deuda simulada (mediana y P10–P90)")
par(mar = c(3.4, 4, 2, 0.6)); r <- C4$requerido
plot(S$sigma0, S$requerido, type = "o", pch = 16, col = RO, lwd = 1.7, ylim = c(0.25, 1), yaxt = "n", xlab = expression("Volatilidad inicial" ~ sigma[0] ~ "(pb diarios)"), ylab = "Superávit primario (% PIB)")
axis(2, at = seq(.4, 1, .2), labels = num(seq(.4, 1, .2))); abline(h = r[2], col = AZ, lty = 2, lwd = 1.5); abline(h = r[1], col = GR, lty = 3, lwd = 1.5)
legend(90, 0.62, c(expression("eGARCH, según" ~ sigma[0]), expression(sigma ~ "constante"), "Sin incertidumbre"), col = c(RO, AZ, GR), lty = c(1, 2, 3), pch = c(16, NA, NA), lwd = 1.6, bty = "n", cex = 0.8); titulo("D. Superávit que estabiliza la deuda (P90)")
invisible(dev.off())

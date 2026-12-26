# 00 — Rutas y funciones comunes. Todos los scripts se corren desde la raíz del repositorio.
RUTA_PRECIOS  <- "datos/crudos/gd35d_precios.xls"
HAY_PRECIOS   <- file.exists(RUTA_PRECIOS)
if (HAY_PRECIOS) dir.create("datos/privado", showWarnings = FALSE, recursive = TRUE)
dir.create("resultados", showWarnings = FALSE)
dir.create("tex/figuras", showWarnings = FALSE, recursive = TRUE)

primer_dia <- function(f) as.Date(format(f, "%Y-%m-01"))
rezago     <- function(x) c(NA, head(x, -1))
movil12    <- function(x, fun = mean) vapply(seq_along(x), function(t) if (t < 12) NA_real_ else fun(x[(t - 11):t]), 0)

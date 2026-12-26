# Reproduce todos los resultados. Uso, desde la raíz del repositorio:  Rscript reproducir.R
faltan <- setdiff(c("readxl", "sandwich"), rownames(installed.packages()))
if (length(faltan)) stop("Instalar antes: install.packages(c(", paste0('"', faltan, '"', collapse = ", "), "))")
source("R/00_funciones.R")
pasos <- c(if (HAY_PRECIOS) c("01_bono_diario.R", "02_volatilidad.R"), "03_base_mensual.R", "04_reaccion_fiscal.R", "05_simulacion.R", "06_figuras.R")
if (!HAY_PRECIOS) message("Sin datos/crudos/gd35d_precios.xls: se parte de datos/procesados/ y se saltean 01 y 02.")
for (p in pasos) { message("-> ", p); source(file.path("R", p), encoding = "UTF-8", local = new.env()) }
if (nzchar(Sys.which("pdflatex"))) { message("-> PDF"); ant <- setwd("tex")
  for (i in 1:2) system2("pdflatex", c("-interaction=nonstopmode", "monografia.tex"), stdout = FALSE, stderr = FALSE)
  unlink(c("monografia.aux", "monografia.log", "monografia.out")); setwd(ant) } else message("Sin pdflatex: no se recompila el PDF.")
message("Listo: ver resultados/ y tex/monografia.pdf")

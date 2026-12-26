# Volatilidad del riesgo soberano y reacción fiscal en Argentina (2020–2026)

Thomas J. Acuña Becerra, FCE–UNC. Versión revisada de la monografía presentada en Política Fiscal (noviembre de 2026).

**Pregunta.** ¿La volatilidad del spread del bono GD35 cambia cuánto responde el superávit primario a la deuda? ¿Cuánto superávit adicional exige para estabilizarla?

**Resultados**
- No se detecta que la volatilidad modifique la respuesta fiscal: entre volatilidad baja y alta cambia en −0,041 (IC 95 %: −0,108 a 0,025). El modelo calibrado predice un efecto demasiado chico para detectarlo.
- La respuesta positiva a la deuda es frágil: depende de enero de 2024 y de cómo se valúa la deuda.
- La mejora fiscal desde 2024 (unos 4,5 puntos del PIB) se interpreta como un cambio de régimen.
- Estabilizar la deuda a 5 años con 90 % de probabilidad exige 0,30 % del PIB sin incertidumbre, 0,67 % en calma y 0,86 % en estrés.

El texto está en [`tex/monografia.pdf`](tex/monografia.pdf) y las correcciones, en [`CAMBIOS.md`](CAMBIOS.md).

## Cómo reproducirlo

```
Rscript reproducir.R
```

Requiere R (≥ 4.1) con `readxl` y `sandwich`. Si hay `pdflatex`, también recompila el PDF.

| Script | Qué hace |
|---|---|
| `01_bono_diario.R` | TIR, duración y spread del GD35 (requiere precios) |
| `02_volatilidad.R` | Modelos GARCH, Cuadro 2 (requiere precios) |
| `03_base_mensual.R` | Base mensual, Cuadro 1 |
| `04_reaccion_fiscal.R` | Regresiones, Cuadro 3, robustez y condición de acotamiento |
| `05_simulacion.R` | Simulación de la deuda, Cuadro 4 |
| `06_figuras.R` | Figuras 1 y 2 |

**Precios del GD35.** No se incluyen porque las condiciones de uso de la fuente no permiten redistribuirlos. Sin ellos, los scripts 01 y 02 se saltean y el resto parte de los agregados mensuales y los parámetros estimados de `datos/procesados/`. Para correr todo, descargar la serie histórica de GD35D (cierre, 15/09/2020 a 01/10/2026), guardarla como `datos/crudos/gd35d_precios.xls` e instalar `rugarch`, `FinTS` y `tseries`. El script 01 espera la tabla HTML de 8 columnas de la descarga original (fecha en formato mes/día/año y cierre en la quinta columna).

El Cuadro 2 puede diferir en los últimos decimales según la versión de `rugarch`. Se probó con R 4.3.3 y `rugarch` 1.5.6.

## Fuentes

| Archivo en `datos/crudos/` | Fuente | Condiciones |
|---|---|---|
| `deuda_boletin_mensual_2026-09.xlsx` | Secretaría de Finanzas, boletín mensual de deuda (jul–sep de 2026, preliminar) | CC BY 4.0 (argentina.gob.ar) |
| `hacienda_imig.csv` | Secretaría de Hacienda, vía [`cuentas_publicas`](https://github.com/santiagoriverti/cuentas_publicas) (versión de octubre de 2026, filas usadas) | CC BY 4.0 (argentina.gob.ar) |
| `indec_pib_nominal.csv` | INDEC, PIB a precios corrientes, vía `cuentas_publicas` | Creative Commons, citando la fuente |
| `indec_emae.xls` | INDEC, EMAE base 2004 | Creative Commons, citando la fuente |
| `bcra_com3500.xls` | Banco Central de la República Argentina (BCRA), Comunicación A 3500 | Uso informativo, educativo o académico, citando la fuente |
| `fred_dgs10.csv` | Board of Governors of the Federal Reserve System (US), H.15, serie [DGS10](https://fred.stlouisfed.org/series/DGS10), vía FRED, Federal Reserve Bank of St. Louis | Dominio público, se pide citar |

Los DEG del FMI de septiembre de 2021 se descuentan por $427.000 millones (Hacienda informó $427.401 millones).

## Licencia y asistencia de IA

El código (`R/` y `reproducir.R`) tiene licencia MIT. El texto y las figuras de la monografía no están incluidos en ella: © 2026 Thomas J. Acuña Becerra, se pueden citar con atribución. Los datos conservan las condiciones de cada fuente. Se utilizó Claude (Anthropic) en la programación, las estimaciones, la redacción y la verificación; el tema, las decisiones y la responsabilidad por el contenido son del autor.

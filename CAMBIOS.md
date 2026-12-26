# Cambios respecto de la versión presentada (noviembre de 2026)

La conclusión central no cambia: no se detecta que la volatilidad modifique la respuesta fiscal. Cambian dos conclusiones secundarias.

## Cambian una conclusión
1. **Simulación (5.4, Cuadro 4, Figura 2, conclusión 4).** El escenario de volatilidad constante usaba 31 pb diarios, por debajo del desvío muestral (40 pb). Corregido, exige 0,66 % del PIB en lugar de 0,57 %: el agrupamiento de la volatilidad casi no agrega superávit en calma (0,01 puntos) y agrega 0,20 en estrés (antes, 0,09 a 0,30). Se usan 20.000 trayectorias en lugar de 2.000, y los escenarios de calma y estrés pasan de 0,66 y 0,87 a 0,67 y 0,86 %.
2. **Respuesta a la deuda (resumen, 5.2, conclusión 2).** Se aclara que no es robusta: sin enero de 2024 baja de 0,020 a 0,013 (p = 0,074), y con la deuda a tipo de cambio promedio es −0,033 (p = 0,116).

## Cambian números o agregan información, sin alterar conclusiones
3. Se cuantifica el papel de la asimetría en la simulación: entre 0,04 y 0,05 puntos.
4. Se informan los valores p con ajuste por muestra chica (nota del Cuadro 3).
5. Se aclara que para julio–septiembre de 2026 se repite el PIB del segundo trimestre.

## Formales
6. Estaban invertidos los coeficientes de la volatilidad con y sin dummy de régimen (5.2).
7. El resumen precisa que la respuesta a la deuda depende de no controlar por el nivel del spread.
8. Se corrige la nota del Cuadro 4 sobre la varianza del escenario constante.
9. Se aclara que la persistencia de 0,999 es la cota impuesta en la estimación (5.1, Cuadro 2).
10. Se precisa que la devaluación explica 2023, no 2022 (conclusión 2).
11. La mejora de 4,5 puntos corresponde a los meses distintos de junio y diciembre.
12. Se agrega la cita de Glosten, Jagannathan y Runkle (1993).
13. Se menciona la compilación de la que se tomaron las series fiscales y del PIB (Cuadro 1).
14. Las figuras se rehicieron en R y se ampliaron.

El código, antes en R y Python, se reescribió por completo en R.

# Validación de la lectura de archivos

¿Lee bien `dr_read()` los archivos reales? Se comparó, valor por valor, con otra
lectura independiente. Fecha: diciembre de 2026, versión 1.0.0.

## Método

1. Se tomaron 222 archivos de datos abiertos de 14 países, localizados en
   data.europa.eu: 135 CSV, 53 Excel y 34 GeoJSON. La lista, con sus direcciones,
   está en [files.csv](files.csv).
2. [read.R](read.R) los leyó con `dr_read()`, sin ajustar nada a mano.
3. [compare.py](compare.py) los leyó por su cuenta en Python (`csv`, `json` y
   `openpyxl`, sin usar el paquete) y comparó cada valor.

## Resultado

| | |
|---|---|
| Archivos con datos leídos | 212 de 212 |
| Archivos sin datos (páginas de error, vacíos) | 10 |
| Valores comparados | 10 837 939 |
| Valores distintos | 3 |

Los tres valores distintos están en un archivo de los Países Bajos: R pierde una
comilla doble cuando está justo al final de una celda. No cambia ningún número.

La versión 1.2.3 ya conserva esa comilla. Se volvieron a leer los mismos archivos con
ella y con la 1.2.2: cambian 17, el de la comilla y 16 en los que ahora guarda la hora, que se perdía, o
reconoce fechas escritas con el mes delante, y los demás dan el mismo resultado.

Hay números que se pueden leer de dos maneras, como `1.234`. En ninguno de estos
archivos se interpretó uno sin que otros valores de la misma columna lo
aclarasen; cuando no se puede saber, `dr_read()` avisa y pregunta por
`decimal`.

## Límites

- La muestra no es aleatoria: son archivos encontrados con búsquedas, y algunos
  fallos que aparecieron con ellos se corrigieron antes de la medición final. El
  resultado describe estos archivos y no garantiza el de otros.
- En un archivo de Irlanda el programa de comparación no alineaba bien las filas.
  Se revisó a mano con el original, no se vieron errores de lectura y se anotó
  con 0 diferencias.
- Los archivos pueden cambiar o desaparecer de sus portales; no se copian aquí
  porque cada uno tiene su licencia.
- Los cambios hechos a propósito (quitar totales, notas, unidades) no cuentan
  como diferencias: quedan en el registro de cambios que devuelve el paquete.

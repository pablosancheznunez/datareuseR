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

# Comparación con otras herramientas

¿Se abren mejor estos archivos con `dr_read()` que con las funciones más usadas de R?
Fecha: 29 de diciembre de 2026, con datareuseR 1.2.4, R 4.6.2, readr 2.2.0 y
data.table 1.18.6.1.

**Cómo se midió.** De los 135 CSV, 122 tienen una tabla de texto; los otros 13 son
archivos ZIP o Excel con otro nombre, listas de una columna o están vacíos. Un programa
aparte ([tools_score.py](tools_score.py)) los leyó con el módulo `csv` de Python y comprobó en cada uno si
estaban todas las filas y los nombres de las columnas, si los números eran números y tenían su valor, si
los códigos conservaban los ceros («0080») y si las letras eran las correctas. Un
archivo cuenta como bien leído solo si acierta en todo.

| Archivos bien leídos, de 122 | Sin decirles nada | Con el separador, los decimales y la codificación correctos |
|---|---|---|
| `dr_read()` | 122 | no le hace falta |
| `readr::read_delim()` | 99 | 110 |
| `data.table::fread()` | 89 | 89 |
| `read.csv()` | 67 | 101 |

En la primera columna, `read.csv()` y `read_delim()` se probaron con la configuración
inglesa y con la europea, y cuenta la mejor en cada archivo.

| Dónde está la diferencia | Archivos | `dr_read()` | `read_delim()` | `fread()` | `read.csv()` |
|---|---|---|---|---|---|
| Sin ninguna de estas dificultades | 91 | 91 | 86 | 88 | 67 |
| Códigos que empiezan por cero | 12 | 12 | 12 | 0 | 0 |
| Letras de otra codificación | 13 | 13 | 0 | 0 | 0 |
| Coma decimal o puntos de millar | 6 | 6 | 1 | 0 | 0 |
| Texto sobre la tabla | 2 | 2 | 0 | 1 | 0 |
| Notas o totales debajo | 2 | 2 | 0 | 0 | 0 |

**Con archivos que el paquete no había visto.** El mismo día se descargaron otros CSV
elegidos al azar en data.europa.eu, de 25 países, y se midió la versión 1.2.4 sin corregir nada antes.
De los 142 con una tabla, y sin decirles nada, se leyeron bien del todo:

| `dr_read()` | `readr::read_delim()` | `data.table::fread()` | `read.csv()` |
|---|---|---|---|
| 124 | 94 | 84 | 68 |

Con el separador, los decimales y la codificación correctos, readr llegó a 121,
`read.csv()` a 102 y `fread()` a 85. La mayoría de los fallos de `dr_read()` fueron letras
de Europa central y del griego, que leía como si fueran occidentales. El programa que comprueba también se
equivoca en algún archivo, como uno austriaco cuyo separador no reconoce, y cuenta como fallo
que un teléfono se deje como texto. Esos errores no se han descontado.

Después se corrigieron esas letras en la versión 1.2.5, que lee bien 134 de los 142. Esa
cifra ya no es a ciegas: la que vale para comparar es 124. De los ocho restantes se han vuelto
a mirar siete a mano. En cinco el paquete lee lo que hay y quien se equivoca es el programa que comprueba, o el
archivo trae letras ya estropeadas de origen. Los otros dos tienen los nombres en dos filas: la versión 2.1.0 une los
de uno, y el otro, con una sola fila de datos, sigue mal. Los archivos, con su dirección, están en
[files_new.csv](files_new.csv), y los resultados, en [files_new_result.csv](files_new_result.csv) y
[files_new_result_expert.csv](files_new_result_expert.csv).

**Cómo hay que leer esto.**

- **La comparación favorece a `dr_read()`:** algunos de sus fallos se corrigieron con
  estos mismos archivos. El 122 de 122 no es lo que cabe esperar con otros nuevos.
- Con un archivo ordenado casi no hay diferencia, y las otras son mucho más rápidas:
  leer los 122 llevó 44 segundos a `dr_read()`, 8 a readr y 1 a data.table.
- Las otras tienen opciones que resuelven parte de esto, como `keepLeadingZeros` en
  `fread()`. La diferencia es que hay que mirar antes el archivo y saber cuál usar.
- Los números que se pueden leer de dos maneras no cuentan ni a favor ni en contra.

Para repetirla, con los archivos de [files.csv](files.csv) en una carpeta: `python tools_known.py CARPETA`,
`Rscript tools_read.R N CARPETA` con N de 0 a 5, y `python tools_score.py CARPETA`
(añade `expert` para la segunda columna). El resultado de cada archivo está en
[tools_result.csv](tools_result.csv) y [tools_result_expert.csv](tools_result_expert.csv).

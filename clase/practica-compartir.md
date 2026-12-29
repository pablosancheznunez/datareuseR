# Práctica: datos que otra persona pueda reutilizar

Dos sesiones, en grupos de dos o tres. No hace falta programar.
Los datos son inventados: préstamos de una biblioteca universitaria.

La [aplicación](https://pablosancheznunez.com/datareuseR/app/) tiene dos partes, «Reutilizar datos» y
«Compartir tus datos». Funciona en el navegador, sin instalar nada, y tarda medio minuto en abrirse.
El trabajo no se guarda solo: pulsad «Guardar para seguir después» antes de cerrar la pestaña y
conservad ese archivo, porque os hará falta en la segunda sesión.

## Lo que sabéis de los datos

Trabajáis en la biblioteca de la Universidad de Ejemplo, en Getafe. El programa de
gestión exportó los préstamos del curso, del 8 de septiembre de 2025 al 24 de junio de
2026. Cada fila es un préstamo. Las renovaciones no cuentan como préstamos nuevos.
Para dudas: datos@example.org.

| Columna | Qué es |
|---|---|
| `carne` | Número del carné de la biblioteca |
| `titulacion` | Titulación en la que estudia o trabaja la persona |
| `tipo_usuario` | 1: estudiante de grado; 2: estudiante de máster; 3: personal |
| `materia` | Materia del libro |
| `observaciones` | Lo que anotó quien atendía el mostrador |

## Sesión 1. Compartir

1. En «Compartir tus datos», pulsad «Usar el ejemplo». ¿Por qué salen en rojo las 200 personas?
2. **Proteger.** Leed los textos de `observaciones`: ¿se pueden compartir? Quitad o
   cambiad las columnas que identifican. Después probad al menos dos maneras
   distintas de reducir las figuras rojas. Apuntad en cada una cuántas personas
   son fáciles de reconocer, cuántas filas quedan y qué columnas pierden detalle.
3. **Describir.** Con lo que sabéis de los datos, escribid la descripción y el
   significado de cada columna tal como ha quedado. En «Qué tener en cuenta», decid qué
   ha cambiado la protección. Poned el periodo, el tema, el idioma y vuestros nombres
   (o unos inventados). Elegid una licencia.
4. **Descargar.** Repasad la lista y abrid los tres archivos de metadatos. Buscad el título,
   la licencia y las fechas en los tres: ¿cómo los llama cada estándar?
5. **Comparar con FAIR.** En esa misma página están los principios FAIR. ¿Cuáles dependen de vosotros y cuáles
   del repositorio? Volved a «Describir», no permitáis usos comerciales y mirad otra vez
   «Descargar»: ¿qué pasa con las estrellas y qué pasa con FAIR? Después dejad la
   licencia que prefiráis, descargad la carpeta definitiva y guardad el trabajo.

**Se entrega:** el archivo ZIP y media página que responda:

- ¿Qué decisión os ha costado más y por qué?
- ¿Quién falta ahora en los datos, o queda descrito con menos detalle?
- ¿Qué podría averiguar todavía alguien que conozca a una de esas personas?

## Sesión 2. Reutilizar

1. Intercambiad las carpetas. No habléis con quienes las prepararon.
2. Descomprimid la carpeta y leed `README.md` antes de abrir los datos. Se abre con
   cualquier editor de texto, como el Bloc de notas.
3. Abrid `datos.csv` en «Reutilizar datos» y responded:
   - ¿Qué materias se prestan más en cada titulación? En «Grupos», agrupad por
     `titulacion` y por `materia`, y resumid «Número de filas».
   - ¿Cómo cambian los préstamos a lo largo del curso? En «Evolución», elegid
     `fecha_prestamo` y «Número de filas». Fijaos en el primer mes y en el último.
   - ¿Se nota en los datos si alguien ha pedido muchos más libros que los demás?
   - En «Reglas», escribid dos que estos datos deberían cumplir según su documentación. ¿Las cumplen?
4. «Revisión» puede avisar de filas repetidas. ¿Lo son? Buscad la respuesta en el README.
5. Apuntad todo lo que no se entienda o no se pueda responder, y si se debe a la
   documentación o a la protección.
6. Devolved las notas. Cada grupo corrige su carpeta y la entrega de nuevo. Para seguir
   donde estabais, abrid en «Compartir tus datos» el archivo del trabajo guardado.

## Evaluación propuesta

| Criterio | Peso |
|---|---|
| Protección justificada, con equilibrio entre riesgo y utilidad | 35 % |
| Documentación comprensible para otro grupo | 30 % |
| Metadatos y licencia correctos | 20 % |
| Mejora tras los comentarios | 15 % |

# Material de clase

Para una asignatura de reutilización de datos. No hace falta programar: todo se hace en
una [aplicación](https://pablosancheznunez.com/datareuseR/app/), que funciona en el navegador, en español y en inglés.

| Material | Qué se aprende | Tiempo |
|---|---|---|
| [Buscar datos](buscar-datos.md) | Encontrar datos y decidir si sirven | 60 min |
| [Prácticas de reutilización](https://pablosancheznunez.com/datareuseR/clase/) | Leer, limpiar, adaptar, combinar, analizar y explicar unos datos | 7 de 45 a 60 min |
| [Marco legal](marco-legal.md) | Saber qué datos se pueden reutilizar en España | 60 min |
| [Hoja de verificación](https://pablosancheznunez.com/datareuseR/#checklist) | Valorar con pruebas si unos datos sirven para una pregunta. Incluye cómo corregirla | 60 min |

## Para el profesorado

- Las soluciones de las prácticas de reutilización son públicas: para evaluar, usa otros datos y
  otras preguntas.
- Antes del curso, puedes [probar la aplicación con personas](prueba_con_personas.md).
- Al terminar, puedes pasar un [cuestionario breve](cuestionario.md).
- Los [datos](datos) son inventados. Las prácticas salen de [practicas.Rmd](practicas.Rmd), con o sin
  soluciones:

```r
rmarkdown::render("practicas.Rmd", output_file = "practicas.html")
rmarkdown::render("practicas.Rmd", output_file = "practicas_soluciones.html", params = list(soluciones = TRUE))
```

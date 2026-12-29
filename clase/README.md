# Material de clase

Para una asignatura de reutilización de datos. No hace falta programar: todo se hace en
una [aplicación](https://pablosancheznunez.com/datareuseR/app/), con dos partes, «Reutilizar datos» y «Compartir tus datos».

| Material | Qué se aprende | Tiempo |
|---|---|---|
| [Buscar datos](buscar-datos.md) | Encontrar datos y decidir si sirven | 60 min |
| [Prácticas de reutilización](https://pablosancheznunez.com/datareuseR/clase/) | Leer, limpiar, combinar, analizar y explicar unos datos | 6 de 45 a 60 min |
| [Marco legal](marco-legal.md) | Saber qué se puede compartir y reutilizar en España | 60 min |
| [Compartir y reutilizar](practica-compartir.md) | Proteger y describir unos datos, preparar su carpeta y usar los de otro grupo | 2 sesiones |
| [Depositar](depositar.md) | Publicar los datos en un repositorio, con DOI | 45 min |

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

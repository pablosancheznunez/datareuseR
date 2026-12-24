# Material de clase

- [practicas.Rmd](practicas.Rmd): cinco prácticas en español, de 45 a 60 minutos,
  con rúbrica. Del mismo archivo salen las dos versiones:

```r
rmarkdown::render("practicas.Rmd", output_file = "practicas.html")
rmarkdown::render("practicas.Rmd", output_file = "practicas_soluciones.html", params = list(soluciones = TRUE))
```

- [datos](datos): archivos de las prácticas, inventados.
- [prueba_con_personas.md](prueba_con_personas.md): cómo probar el programa con
  usuarios antes de usarlo en un curso.

Las soluciones son públicas: tenlo en cuenta si las usas para evaluar.

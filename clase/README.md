# Material de clase

- [practicas.Rmd](practicas.Rmd): seis prácticas en español, de 45 a 60 minutos,
  con rúbrica. Del mismo archivo salen las dos versiones:

```r
rmarkdown::render("practicas.Rmd", output_file = "practicas.html")
rmarkdown::render("practicas.Rmd", output_file = "practicas_soluciones.html", params = list(soluciones = TRUE))
```

- [datos](datos): archivos de las prácticas, inventados.
- [prueba_con_personas.md](prueba_con_personas.md): cómo probar el programa con
  usuarios antes de usarlo en un curso.

Las soluciones son públicas: para evaluar, usa otros datos y otras preguntas.

Para lo que rodea al análisis (buscar datos, el marco legal, protegerlos, describirlos y
depositarlos) está el [material de datashareR](https://github.com/pablosancheznunez/datashareR/tree/main/clase).

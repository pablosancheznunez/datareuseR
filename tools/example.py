"""Writes inst/extdata/example_people.csv. Everybody in it is invented."""
import csv, random, datetime as dt
from pathlib import Path
r = random.Random(37)
first = "Lucía Hugo Martina Leo Sofía Daniel Paula Pablo Valeria Álvaro Julia Adrián Carla Mario Alba Diego Noa Bruno Irene Marcos Elena Iván Nerea Rubén Aitana Samuel Clara Javier Marta Óscar".split()
last = "García Fernández López Martínez Sánchez Pérez Gómez Ruiz Díaz Moreno Muñoz Álvarez Romero Navarro Torres Gil Serrano Blanco Molina Castro Ortega Rubio Marín Iglesias Medina".split()
degrees = [("Derecho", 46), ("Economía", 42), ("Información y Documentación", 34), ("Ingeniería Informática", 32), ("Periodismo", 26), ("Humanidades", 18), ("Estadística", 2)]
posts = ["28901", "28902", "28903", "28911", "28912", "28914", "28004", "28005", "28012", "28045"]
pw = [16, 13, 12, 15, 10, 8, 8, 7, 6, 5]
subjects = {"Derecho civil": 8, "Economía": 9, "Informática": 9, "Literatura": 9, "Historia": 7, "Estadística": 5, "Documentación": 6, "Salud mental": 3, "Religión": 3, "Política": 4, "Idiomas": 6}
remarks = ["Renovado por correo", "Devuelto con retraso", "Lomo deteriorado", "Pide prórroga por enfermedad", "Préstamo interbibliotecario"]
fold = str.maketrans("áéíóúñÁÉÍÓÚÑ", "aeiounAEIOUN")
people, cards = [], r.sample(range(10000, 99999), 200)
for i, deg in enumerate(d for d, n in degrees for _ in range(n)):
    n, a, b = r.choice(first), r.choice(last), r.choice(last)
    born = r.choice(range(2002, 2009)) if r.random() < .82 else r.choice(range(1961, 2002))
    kind = 1 if born > 2003 else r.choice([1, 2, 2, 3])
    people.append(dict(carne=f"B{cards[i]}", nombre=f"{n} {a} {b}", correo=f"{n}.{a}{i+1}@example.org".translate(fold).lower(), anio_nacimiento=born, codigo_postal=r.choices(posts, pw)[0], titulacion=deg, tipo_usuario=kind))
rows = []
weights = [r.paretovariate(1.6) for _ in people]
who = list(range(200)) + r.choices(range(200), weights, k=1300)
for w in who:
    p = people[w]
    day = dt.date(2025, 9, 8) + dt.timedelta(r.randrange(290))
    note = r.choice(remarks) if r.random() < .07 else ""
    if r.random() < .012:
        note = f"Avisar al 600 000 {r.randrange(1000):03d}"
    rows.append((day, dict(p, fecha_prestamo=day.isoformat() if r.random() < .8 else day.strftime("%d/%m/%Y"), materia=r.choices(list(subjects), list(subjects.values()))[0], observaciones=note)))
rows.sort(key=lambda x: x[0])
out = Path(__file__).parent.parent / "inst/extdata/example_people.csv"
with out.open("w", encoding="utf-8", newline="") as f:
    c = csv.DictWriter(f, rows[0][1], lineterminator="\n"); c.writeheader(); c.writerows(x for _, x in rows)
print(len(rows), "rows")

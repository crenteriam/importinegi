# Catálogo de proyectos estadísticos del INEGI

Consulta el catálogo de la Red Nacional de Metadatos del INEGI, completo
o filtrado por nombre y por año, o abre la ficha de un proyecto
estadístico, con su documentación.

## Uso

``` r
catalogo_inegi(id = NULL, buscar = NULL, year = NULL)
```

## Argumentos

- id:

  Número de identificación de un proyecto en la Red Nacional de
  Metadatos, en formato numérico (por ejemplo, `489`). Si se indica, la
  función abre la ficha del proyecto en el navegador y devuelve su
  dirección; si el número no está en el catálogo, se detiene y lo
  indica. Por omisión, la función devuelve el catálogo. Los números se
  consultan en la columna `id` del catálogo (ver ejemplos).

- buscar:

  Texto para buscar proyectos por su nombre o por su clave, sin
  distinguir mayúsculas ni acentos (por ejemplo, `"empleo"`). Si se
  escriben varias palabras, se devuelven los proyectos que las contienen
  todas. Cada palabra se busca como fragmento (`"censo"` encuentra
  también "Censos") y la eñe se respeta cuando se escribe (`"año"` no
  encuentra "Humanos"). Por omisión, no se filtra por nombre.

- year:

  Año, o vector de años, en formato numérico, para conservar solo los
  proyectos cuyo periodo incluye alguno de ellos (por ejemplo, `2020`).
  Por omisión, todos los años.

## Valor

`data.frame` con el catálogo de proyectos. Si se usa `id`, la función no
devuelve el catálogo: abre la ficha del proyecto en el navegador y
devuelve su dirección (fuera de una sesión interactiva, solo la
muestra).

El catálogo tiene una fila por proyecto y las siguientes columnas:

- `id`:

  Número de identificación único del proyecto en la Red Nacional de
  Metadatos.

- `idno`:

  Clave del proyecto, que incluye sus siglas (por ejemplo,
  `MEX-INEGI.ESD3.03-ENOE-2025-II`).

- `title`:

  Nombre del proyecto.

- `nation`:

  País.

- `authoring_entity`:

  Institución y área responsables del proyecto.

- `year_start`, `year_end`:

  Años de inicio y de fin del periodo que la Red Nacional de Metadatos
  registra para el proyecto. Puede ser más amplio que el levantamiento
  de los datos: el Censo de Población y Vivienda 2020 aparece de 2017 a
  2021.

- `created`, `changed`:

  Fecha de creación de los metadatos y fecha de su última actualización
  (clase `Date`).

- `url`:

  Dirección de la ficha del proyecto en la Red Nacional de Metadatos.

## Detalles

La Red Nacional de Metadatos es la plataforma de difusión y consulta de
los metadatos de los proyectos estadísticos del INEGI.
`catalogo_inegi()` sin argumentos devuelve la lista de proyectos, cada
uno con un número de identificación único (`id`). Con el `id` de un
proyecto, el argumento `id` abre su ficha, con el libro de códigos y los
metadatos del proyecto. Si no se conoce, el proyecto se busca en el
catálogo con `buscar` y `year` (ver ejemplos).

El catálogo tiene más de 800 proyectos, ordenados por el año en que
comenzaron, del más reciente al más antiguo. No todo lo que descarga
este paquete está ahí: la Red Nacional de Metadatos no documenta la
Encuesta Telefónica de Ocupación y Empleo, el Marco Geoestadístico ni la
Red Nacional de Caminos, ni algunas ediciones de los demás proyectos
(por ejemplo, el Censo de 1990). Lo que descarga el paquete se consulta
con
[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md).

El catálogo se descarga una sola vez por sesión de R: las consultas
siguientes, con o sin `buscar` y `year`, usan la copia que queda en
memoria. El argumento `id` no se combina con `buscar` ni con `year`. La
función requiere conexión a internet.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin conexión a internet, las bases de datos que descarga
el paquete.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta del paquete,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md),
explica la función con ejemplos. El catálogo también se puede consultar
en el [sitio de la Red Nacional de Metadatos del
INEGI](https://www.inegi.org.mx/rnm/index.php/catalog/).

## Ejemplos

``` r

if (FALSE) { # \dontrun{
# Descarga el catálogo de proyectos de la Red Nacional de Metadatos
catalogo = catalogo_inegi()

# Busca proyectos por nombre y por año
catalogo_inegi(buscar = "ocupacion y empleo", year = 2020)

# Busca proyectos por sus siglas
catalogo_inegi(buscar = "enigh")

# Abre la ficha de un proyecto con su número de identificación
catalogo_inegi(id = 489)

# Busca un proyecto y abre la ficha de uno de los encontrados
ciberacoso = catalogo_inegi(buscar = "ciberacoso")
catalogo_inegi(id = ciberacoso$id[1])
} # }
```

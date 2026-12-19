# Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México (CNGMD)

Descarga las bases de datos del Censo Nacional de Gobiernos Municipales
y Demarcaciones Territoriales de la Ciudad de México (CNGMD), de 2011 a
2025, y devuelve las tablas del tema que se indique.

## Uso

``` r
cngmd(year, modulo, tema = NULL, estado = NULL, tabla = NULL)
```

## Argumentos

- year:

  Año del levantamiento del censo en formato numérico. Es obligatorio.
  Los años disponibles son 2011, 2013, 2015, 2017, 2019, 2021, 2023 y
  2025.

- modulo:

  Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones
  son: `"ayuntamiento"`, `"administracion"`, `"catastro"`,
  `"territorio"`, `"seguridad"`, `"proteccion_civil"`, `"justicia"`,
  `"agua"` y `"residuos"`. No todos los módulos existen en todas las
  ediciones.

- tema:

  Tema del módulo en formato alfanumérico: una parte del título que le
  da el INEGI (`"comisiones"`, `"recursos humanos"`) o del nombre de su
  archivo (`"ayu_comisiones"`), sin distinguir mayúsculas ni acentos.
  Solo se puede omitir cuando el módulo tiene un solo tema.

- estado:

  Entidad federativa. Acepta el nombre (`"Jalisco"`,
  `"Ciudad de México"`), la abreviatura (`"jal"`, `"cdmx"`) o la clave
  del INEGI (`14`, `"09"`), sin distinguir mayúsculas ni acentos, y
  varias entidades a la vez. La función descarga el archivo nacional y
  conserva las filas de las entidades indicadas; las tablas sin clave
  geográfica se devuelven completas, con un aviso. Por omisión, todo el
  país.

- tabla:

  Tabla o tablas del tema que se devuelven, con el nombre que les da el
  INEGI (`"act_ayun"`, `"m1s1p3"`). Por omisión, todas. Tres valores
  devuelven la documentación del tema en lugar de sus datos: `"indice"`,
  `"catalogos"` y `"diccionario"`.

## Valor

Si no se indica `tabla`, o si se indican varias tablas, una lista con un
data.frame por tabla, cada uno con el nombre de su tabla. Si se indica
una sola tabla, un data.frame. Con `tabla = "indice"`, un data.frame con
el nombre de cada tabla y, desde la edición 2021, su contenido. Con
`tabla = "catalogos"`, una lista con los catálogos del tema. Con
`tabla = "diccionario"`, un data.frame con la descripción de las
variables de cada tabla (ediciones de 2021 en adelante). El atributo
`"fuente"` contiene la dirección del archivo descargado y, en las listas
de tablas, el atributo `"indice"` contiene el índice del tema.

## Detalles

El CNGMD es un proyecto estadístico sobre la gestión y desempeño de las
entidades gubernamentales mexicanas a nivel municipal. Antes se llamaba
Censo Nacional de Gobiernos Municipales y Delegacionales. Se levanta
cada dos años y pregunta, sobre todo, por el año anterior: la edición
2025 informa de 2024.

El censo se organiza en módulos y cada módulo, en temas. El INEGI
publica un archivo por tema, con varias tablas. Los argumentos `modulo`
y `tema` eligen el archivo, y `tabla`, las tablas que se devuelven. El
CNGMD tiene nueve módulos:

- `"ayuntamiento"`:

  Ayuntamientos y, desde 2021, alcaldías de la Ciudad de México. Todas
  las ediciones.

- `"administracion"`:

  Administración pública municipal. Todas las ediciones.

- `"catastro"`:

  Catastro municipal. Desde 2015.

- `"territorio"`:

  Planeación y gestión territorial. Desde 2017.

- `"seguridad"`:

  Seguridad pública. Todas las ediciones.

- `"proteccion_civil"`:

  Protección civil. Ediciones de 2023 y 2025; de 2015 a 2021 es un tema
  del módulo `"administracion"`.

- `"justicia"`:

  Justicia municipal y, desde 2021, justicia cívica. Todas las
  ediciones.

- `"agua"`:

  Agua potable y saneamiento. Todas las ediciones.

- `"residuos"`:

  Residuos sólidos urbanos. Todas las ediciones.

Los temas cambian de una edición a otra: el censo pasó de 17 temas en
2011 a 130 en 2025.
[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
los lista sin descargar nada, por ejemplo con
`bases_importinegi("cngmd", 2025)`. Si el texto de `tema` coincide con
varios temas del módulo o con ninguno, la función se detiene y los
muestra.

Cada tema tiene entre 1 y 38 tablas. Hasta la edición 2019 tienen
nombres cortos (`"act_ayun"`, `"com_ayun"`). Desde la edición 2021 hay
una tabla por cada pregunta del cuestionario, y su nombre indica el
módulo, la sección y la pregunta: `"m1s1p3"` es la pregunta 3 de la
sección 1 del módulo 1. Desde esa edición, cada archivo incluye un
índice que describe el contenido de cada tabla; se obtiene con
`tabla = "indice"`.

La función toma la dirección de cada archivo del registro de archivos
del INEGI que se distribuye con el paquete, descarga el archivo en una
carpeta temporal y lo lee. Usa los archivos de datos abiertos del INEGI,
en formato CSV; los módulos `"agua"` y `"residuos"` de 2011, que el
INEGI publica solo en formato DBF, se leen de ese formato. Todos los
archivos son nacionales. Requiere conexión a internet.

## Cómo unir las tablas

Las tablas de un tema se unen por la clave del municipio, que la función
devuelve como texto de 5 dígitos, con ceros a la izquierda (`"01001"`).
La columna conserva el nombre que le da el INEGI, que cambia con la
edición y con el módulo: por ejemplo, `UBIC_GEO` en 2011 y `CVEGEO` en
2025; en `"agua"` y `"residuos"` se llama `FOLIO` (o un nombre que lo
contiene) hasta 2021 y, en casi todas las tablas de 2023, `MNPIO`.

Algunas tablas tienen una fila por municipio y otras, varias (una por
comisión, por fuente de captación o por vehículo). Los catálogos se unen
por el código de la variable, que lleva el nombre de su columna.

## Contenido de las tablas

Los nombres de las columnas son los del INEGI, en mayúsculas (el INEGI
publica la mayoría en minúsculas). La mayoría de las variables están
codificadas. La función devuelve los códigos y no los sustituye por su
descripción. Casi todos los archivos incluyen un catálogo por cada
variable codificada; la mayoría lleva el nombre de su columna, en
minúsculas. `tabla = "catalogos"` los devuelve. Los nombres de los
municipios no están en las tablas, sino en uno de los catálogos.

El INEGI escribe siglas en lugar de un dato: `"NA"` (no aplica), `"NS"`,
`"ND"` (información no disponible) y, desde la edición 2017, `"NSS"` (el
informante no cuenta con elementos para responder). Algunas tablas las
escriben con palabras (`"NO APLICA"`, `"NO SE SABE"`,
`"NO IDENTIFICADO"`). La función convierte en `NA` las que significan
"no aplica" (`"NA"`, `"N/A"` y `"NO APLICA"`) y conserva las demás.
También convierte en `NA` el texto `"NULL"`, escrito con mayúsculas o
con minúsculas, que los diccionarios de datos del INEGI listan entre los
valores válidos sin definirlo. Por eso, las columnas de cantidades que
contienen `"NSS"`, `"ND"` o `"NS"` se devuelven como texto; las columnas
que solo contienen números se devuelven como número.

Algunos archivos del INEGI tienen defectos que la función no corrige. En
el tema de actividades estadísticas y geográficas de 2015, la tabla
`esta_geo` trae cada fila dos veces. En 2019, la tabla `fallpoed`
termina con un registro incompleto: la función lo advierte y conserva
esa fila.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin descargar nada, los temas de cada módulo y edición y
cuánto pesan.
[`cndhf`](https://crenteriam.github.io/importinegi/reference/cndhf.md)
para el censo de derechos humanos federal, que se usa de la misma
manera.
[`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
para la documentación del censo en la Red Nacional de Metadatos.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta
[`vignette("censos-gobierno")`](https://crenteriam.github.io/importinegi/articles/censos-gobierno.md)
explica la función con ejemplos.

## Ejemplos

``` r

# Consulta los temas del CNGMD 2025, con su módulo y el tamaño de cada descarga
temas = bases_importinegi("cngmd", 2025)

if (FALSE) { # \dontrun{
# Descarga los microdatos de la estructura de los ayuntamientos en 2011
estruct = cngmd(year = 2011, modulo = "ayuntamiento", tema = "estructura")

# Descarga las comisiones e iniciativas de los ayuntamientos en 2011 y extrae una tabla
comisiones = cngmd(year = 2011, modulo = "ayuntamiento", tema = "comisiones")
actas = comisiones$act_ayun

# Descarga una sola tabla (personas síndicas de los ayuntamientos en 2025) o dos, en una lista
sindicas = cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "m1s1p3")
tablas = cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = c("m1s1p1", "m1s1p3"))

# Descarga todas las tablas del tema, solo con los municipios de Jalisco
jalisco = cngmd(2025, "ayuntamiento", "ayuntamientos", estado = "Jalisco")

# Índice de las tablas del tema y catálogos para interpretar los códigos
indice = cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "indice")
catalogos = cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "catalogos")

# El tema también se puede indicar con el nombre de su archivo
integrantes = cngmd(2017, "ayuntamiento", "integrantes_ayuntami")

# Dirección del archivo del que salió la tabla
attr(estruct, "fuente")
} # }
```

# importinegi: Descargar y gestionar bases de datos del INEGI

El paquete de R `importinegi` fue creado para facilitar la descarga y
uso de las bases de datos públicas del INEGI. Entre otras ventajas, este
paquete permite integrar múltiples bases de datos con un identificador
único en común, consolidar los datos en diferentes niveles de agregación
(p. ej. vivienda, localidad, municipio o entidad federativa), o
automatizar la codificación de valores perdidos en el sistema de R
(`NA`).

La versión `2.0.0` permite descargar y gestionar las bases de datos de
los siguientes proyectos estadísticos del INEGI, ordenados según sus
programas de información:

- Información Demográfica y Social
  - Censo y Conteo de Población y Vivienda
  - Encuesta Intercensal
  - Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH)
  - Encuesta Nacional de Ocupación y Empleo (ENOE)
  - Encuesta Telefónica de Ocupación y Empleo (ETOE)
- Información Económica (todavía sin funciones)
- Información Geográfica, Medio Ambiente, Ordenamiento Territorial y
  Urbano
  - Marco Geoestadístico
  - Red Nacional de Caminos (RNC)
- Información de Gobierno, Seguridad Pública e Impartición de Justicia
  - Censo Nacional de Gobiernos Municipales y Demarcaciones
    Territoriales de la Ciudad de México (CNGMD)
  - Censo Nacional de Derechos Humanos Federal (CNDHF)

La versión `2.0.0` requiere R 4.1 o posterior. Las funciones de
información georreferenciada
[`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)
y
[`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)
necesitan, además, el paquete `sf`, que no se instala junto con
`importinegi`. Para instalarlo, se utiliza `install.packages("sf")`. De
la misma forma, la base `resultados` de
[`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md)
necesita el paquete `readxl`, que se instala con
`install.packages("readxl")`.

## Configuración de la sesión

Las funciones de descarga comparten cinco opciones de R, que se cambian
con [`options()`](https://rdrr.io/r/base/options.html) y se aplican a
todas las descargas de la sesión. No es necesario cambiarlas para
utilizar el paquete.

Las tres primeras controlan la conexión con el sitio del INEGI. Cuando
una descarga falla o llega incompleta, la función la repite y lo avisa
con un mensaje.

- `importinegi.intentos`: número de intentos por descarga. Por omisión,
  3.
- `importinegi.espera`: segundos de espera antes del segundo intento; la
  espera se duplica en cada intento siguiente. Por omisión, 2.
- `importinegi.timeout`: tiempo máximo de cada descarga, en segundos.
  Por omisión, 7200 (dos horas). Con una conexión lenta o con un archivo
  muy grande conviene ampliarlo.

Las otras dos controlan la copia local de las descargas. Por omisión, el
paquete no conserva los archivos descargados de una sesión de R a otra.

- `importinegi.cache`: con `TRUE`, los archivos descargados se guardan
  en una carpeta de la computadora, y las siguientes llamadas, en esa
  sesión o en otra, utilizan esa copia en lugar de descargarlos de
  nuevo. Por omisión, `FALSE`.
- `importinegi.cache_dir`: carpeta de la copia local. Por omisión, la
  carpeta que R asigna al paquete, que se consulta con
  `tools::R_user_dir("importinegi", which = "cache")`.

``` r

# Ampliar a cuatro horas el tiempo máximo de cada descarga
options(importinegi.timeout = 14400)

# Conservar las descargas entre sesiones, en una carpeta propia
options(importinegi.cache = TRUE, importinegi.cache_dir = "~/datos/inegi")
```

Las opciones duran lo que dura la sesión de R; para aplicarlas en todas
las sesiones, se escriben en el archivo `.Rprofile`. La copia local no
se actualiza sola: si el INEGI publica de nuevo un archivo, la función
sigue utilizando la copia hasta que se borra de la carpeta.

## Sintaxis

El nombre de cada función representa las palabras clave o siglas del
proyecto INEGI (por ejemplo,
[`cngmd()`](https://crenteriam.github.io/importinegi/reference/cngmd.md)
o
[`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md)).
En ocasiones, esta nomenclatura es seguida por una característica
específica del proyecto estadístico. Por ejemplo, la función
[`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md)
descarga la ENIGH de la serie Nueva construcción. En otros casos, una
sola función da acceso a todas las bases de datos del proyecto
estadístico. Por ejemplo, el Censo de Población y Vivienda se puede
acceder a través de varios tipos de bases de datos, siendo ITER una de
ellas. Todas se descargan con la función
[`cpv_censo()`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md),
que tiene un parámetro para elegir la base de datos.

En el caso de la información georreferenciada, el nombre de la función
comienza con las siglas Sistema de Información Georreferenciada (SIG).
Estas siglas son sucedidas por las siglas del proyecto geoestadístico.
Por ejemplo, la función para acceder a los datos de la Red Nacional de
Caminos es
[`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)
y la del Marco Geoestadístico,
[`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md).

Las funciones de descarga devuelven los nombres de las columnas en
mayúsculas, también cuando el INEGI los publica en minúsculas. La
excepción son las dos funciones de consulta que se describen a
continuación,
[`catalogo_inegi()`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
y
[`bases_importinegi()`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md),
cuyas columnas van en minúsculas.

### Catálogo de proyectos estadísticos

Existe una función especial,
[`catalogo_inegi()`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md),
que permite explorar el catálogo de proyectos estadísticos del INEGI,
así como la documentación completa de cada base de datos y proyecto
estadístico del INEGI. La función accede a la Red Nacional de Metadatos
(RNM), que es una plataforma de difusión y consulta de los metadatos de
cada proyecto estadístico del INEGI. La sintaxis de esta función es
sencilla. La función tiene tres parámetros, todos opcionales. Con el
número del proyecto estadístico (`id`) se consulta su documentación. En
el siguiente bloque de código, se accede (a través del navegador
predeterminado del sistema operativo) a la documentación del proyecto
estadístico “Censo Nacional de Derechos Humanos Estatal 2018” a través
de su número de proyecto estadístico.

``` r

# Accede a la documentación del Censo Nacional de Derechos Humanos Estatal 2018
catalogo_inegi(id = 443)
```

El catálogo no documenta todos los proyectos que descarga este paquete:
no incluye la ETOE, el Marco Geoestadístico ni la Red Nacional de
Caminos.

Tecleando la función
[`catalogo_inegi()`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
(sin incluir nada en el paréntesis) se puede descargar y almacenar en un
objeto de R una base de datos con el catálogo de proyectos del INEGI.
Dicha base de datos provee el número de proyecto estadístico (`id`), la
clave del proyecto (`idno`), el nombre del proyecto, los años en que se
comenzó y finalizó el levantamiento de los datos, la fecha de creación
de los metadatos en la RNM, la fecha de última actualización de los
metadatos y la dirección de su ficha (`url`). El siguiente bloque de
código ilustra la descarga de la base de datos del catálogo de proyectos
del INEGI y su almacenamiento en un objeto de R.

``` r

# Descarga y almacena el catálogo de proyectos estadísticos del INEGI
catalogoINEGI = catalogo_inegi()
```

El catálogo completo contiene más de 800 proyectos estadísticos, por lo
que la función tiene dos parámetros para acotarlo. El parámetro `buscar`
conserva los proyectos cuyo nombre o cuya clave contienen el texto
indicado, sin distinguir entre mayúsculas y minúsculas ni entre letras
con y sin acento. Si se escriben varias palabras, la función devuelve
los proyectos que las contienen todas. El parámetro `year` conserva los
proyectos cuyo periodo de levantamiento incluye el año indicado (o
alguno de los años, si se indica más de uno). Los dos parámetros se
pueden combinar. El siguiente bloque de código presenta cuatro ejemplos
de búsqueda en el catálogo.

``` r

# Proyectos de la ENOE, buscados por sus siglas
catalogo.enoe = catalogo_inegi(buscar = "enoe")

# Proyectos cuyo nombre contiene las palabras "ocupacion" y "empleo"
catalogo.empleo = catalogo_inegi(buscar = "ocupacion empleo")

# Proyectos con levantamiento de datos en 2020
catalogo.2020 = catalogo_inegi(year = 2020)

# Proyectos de ocupación y empleo con levantamiento de datos en 2020
catalogo.empleo2020 = catalogo_inegi(buscar = "ocupacion empleo", year = 2020)
```

Cuando no se conoce el número de un proyecto estadístico, se puede
buscar primero en el catálogo y utilizar después el `id` que aparece en
el resultado para consultar su documentación. En el siguiente bloque de
código se buscan los proyectos del Módulo sobre Ciberacoso, se revisan
los proyectos encontrados y se accede a la documentación de uno de
ellos.

``` r

# Busca los proyectos del Módulo sobre Ciberacoso
ciberacoso = catalogo_inegi(buscar = "ciberacoso")

# Revisa el número, el nombre y el periodo de los proyectos encontrados
ciberacoso[, c("id", "title", "year_start", "year_end")]

# Accede a la documentación de uno de los proyectos con su número
catalogo_inegi(id = ciberacoso$id[1])
```

El catálogo se descarga una sola vez por sesión de R: las consultas
posteriores, con o sin `buscar` y `year`, utilizan la copia que queda en
memoria. El parámetro `id` no se combina con `buscar` ni con `year`.

### Bases de datos disponibles

La función
[`bases_importinegi()`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
muestra las bases de datos que se pueden descargar con las funciones de
este paquete. A diferencia de
[`catalogo_inegi()`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md),
que consulta en línea todos los proyectos estadísticos que documenta el
INEGI, esta función muestra solamente lo que `importinegi` puede
descargar. La función no descarga ningún archivo ni requiere conexión a
internet.

El resultado es una base de datos con una fila por proyecto estadístico,
año y base de datos. Para cada base de datos, se indica su nombre
(`base`), que es el que se escribe en la función de descarga, su
descripción, las tablas que la componen (`tablas`), si el INEGI la
publica en un archivo nacional o solamente por entidad federativa
(`cobertura`), el formato de los archivos (`formato`) y el tamaño de la
descarga de todo el país en megabytes (`tamano_mb`). Este último dato
permite conocer el tamaño de una descarga antes de realizarla. En el
Censo Nacional de Gobiernos Municipales y en el Censo Nacional de
Derechos Humanos Federal, cada fila es un tema del censo y la columna
`modulo` indica el módulo al que pertenece. En las tres series de la
ENIGH, cada fila es una edición de la encuesta y la columna `tablas`
indica las tablas que se pueden descargar. En la ENOE, cada fila es un
trimestre: la columna `base` indica el trimestre, como se escribe en la
función de descarga (`trim1`), y la columna `descripcion` indica la
edición de la encuesta y el cuestionario de ocupación y empleo que se
aplicó (básico o ampliado). En la ETOE, cada fila es un mes: la columna
`base` indica el mes, como se escribe en la función de descarga
(`abril`), y la columna `descripcion` indica las versiones de los
ponderadores que se pueden descargar. En el Marco Geoestadístico, cada
fila es una edición: la columna `base` indica la versión de la edición,
como se escribe en el parámetro `version` de la función de descarga, y
la columna `tablas` indica las capas que se pueden descargar. En la Red
Nacional de Caminos, cada fila es una edición y la columna `tablas`
indica las capas que se pueden descargar.

La función tiene dos parámetros, ambos opcionales. El parámetro
`proyecto` limita la consulta a un proyecto estadístico y el parámetro
`year` la limita a uno o varios años. El siguiente bloque de código
presenta tres ejemplos de consulta.

``` r

# Todas las bases de datos que descarga el paquete
bases = bases_importinegi()

# Bases de datos del Censo de Población y Vivienda
bases.censo = bases_importinegi(proyecto = "cpv_censo")

# Bases de datos del Censo de Población y Vivienda 2020
bases.censo2020 = bases_importinegi(proyecto = "cpv_censo", year = 2020)
```

La información proviene del registro de archivos del INEGI que se
distribuye con el paquete, que es el mismo que utilizan las funciones de
descarga. Por lo tanto, la función muestra los archivos que existían
cuando se generó el registro; los archivos que el INEGI publique
posteriormente aparecerán al actualizar el paquete. En esta versión, la
función incluye las bases de datos del Censo y del Conteo de Población y
Vivienda, de la Encuesta Intercensal, de la ENIGH (serie tradicional,
Nueva construcción y Nueva serie), de la ENOE y de la ETOE; las
ediciones del Marco Geoestadístico y de la Red Nacional de Caminos, y
las bases de datos del Censo Nacional de Gobiernos Municipales y
Demarcaciones Territoriales de la Ciudad de México y del Censo Nacional
de Derechos Humanos Federal.

## Viñetas por familia de proyectos

Cada familia de proyectos tiene su propia viñeta, con la explicación de
sus funciones y ejemplos. Las viñetas se agrupan aquí según los
programas de información del INEGI. Desde R, cada una se abre con la
función [`vignette()`](https://rdrr.io/r/utils/vignette.html); por
ejemplo,
[`vignette("enigh")`](https://crenteriam.github.io/importinegi/articles/enigh.md).

### Información Demográfica y Social

- [Censo de Población y Vivienda, Conteo y Encuesta
  Intercensal](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.md),
  [`vignette("censo-poblacion-vivienda")`](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.md):
  funciones
  [`cpv_censo()`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md),
  [`cpv_conteo()`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)
  y
  [`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md).
- [Microdatos de la
  ENIGH](https://crenteriam.github.io/importinegi/articles/enigh.md),
  [`vignette("enigh")`](https://crenteriam.github.io/importinegi/articles/enigh.md):
  funciones
  [`enigh_tradicional()`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md),
  [`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md)
  y
  [`enigh_ns()`](https://crenteriam.github.io/importinegi/reference/enigh_ns.md).
- [Microdatos de la ENOE y la
  ETOE](https://crenteriam.github.io/importinegi/articles/enoe-etoe.md),
  [`vignette("enoe-etoe")`](https://crenteriam.github.io/importinegi/articles/enoe-etoe.md):
  funciones
  [`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md)
  y
  [`etoe()`](https://crenteriam.github.io/importinegi/reference/etoe.md).

### Información Económica

Todavía no hay funciones para los proyectos de este programa. Se
incorporarán en la versión `2.1.0` del paquete.

### Información Geográfica, Medio Ambiente, Ordenamiento Territorial y Urbano

- [Mapas de México con el Marco Geoestadístico y la Red Nacional de
  Caminos](https://crenteriam.github.io/importinegi/articles/capas-geograficas.md),
  [`vignette("capas-geograficas")`](https://crenteriam.github.io/importinegi/articles/capas-geograficas.md):
  funciones
  [`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)
  y
  [`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md).

### Información de Gobierno, Seguridad Pública e Impartición de Justicia

- [Censos Nacionales de
  Gobierno](https://crenteriam.github.io/importinegi/articles/censos-gobierno.md),
  [`vignette("censos-gobierno")`](https://crenteriam.github.io/importinegi/articles/censos-gobierno.md):
  funciones
  [`cngmd()`](https://crenteriam.github.io/importinegi/reference/cngmd.md)
  y
  [`cndhf()`](https://crenteriam.github.io/importinegi/reference/cndhf.md).

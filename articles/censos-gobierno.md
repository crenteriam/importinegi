# Censos Nacionales de Gobierno del INEGI en R: CNGMD y CNDHF

Esta viñeta explica, con ejemplos, cómo descargar en R con el paquete
`importinegi` las tablas del Censo Nacional de Gobiernos Municipales y
Demarcaciones Territoriales de la Ciudad de México (CNGMD) y del Censo
Nacional de Derechos Humanos Federal (CNDHF) del INEGI, con las
funciones
[`cngmd()`](https://crenteriam.github.io/importinegi/reference/cngmd.md)
y
[`cndhf()`](https://crenteriam.github.io/importinegi/reference/cndhf.md).
La configuración de la sesión y la sintaxis común a todas las funciones
se explican en la guía general del paquete,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md).

## Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México

La función
[`cngmd()`](https://crenteriam.github.io/importinegi/reference/cngmd.md)
descarga las tablas del Censo Nacional de Gobiernos Municipales y
Demarcaciones Territoriales de la Ciudad de México (CNGMD), antes
llamado Censo Nacional de Gobiernos Municipales y Delegacionales, y
tiene tres parámetros indispensables. Primero, se debe establecer en
formato numérico el año del levantamiento del CNGMD (`year`), que puede
ser 2011, 2013, 2015, 2017, 2019, 2021, 2023 o 2025. En el parámetro
`modulo`, se debe definir en formato alfanumérico el módulo del censo.
Finalmente, en el parámetro `tema`, se debe definir en formato
alfanumérico el tema del módulo, que es el conjunto de tablas requerido.

El CNGMD tiene nueve módulos. No todos los módulos están disponibles
para todos los años de levantamiento, como se muestra en la siguiente
tabla.

| `modulo` | Módulo | Años disponibles |
|:---|:---|:---|
| `ayuntamiento` | Ayuntamientos y, desde 2021, alcaldías de la Ciudad de México | 2011 a 2025 |
| `administracion` | Administración pública municipal | 2011 a 2025 |
| `catastro` | Catastro municipal | 2015 a 2025 |
| `territorio` | Planeación y gestión territorial | 2017 a 2025 |
| `seguridad` | Seguridad pública | 2011 a 2025 |
| `proteccion_civil` | Protección civil (de 2015 a 2021 es un tema del módulo `administracion`) | 2023 y 2025 |
| `justicia` | Justicia municipal y, desde 2021, justicia cívica | 2011 a 2025 |
| `agua` | Agua potable y saneamiento | 2011 a 2025 |
| `residuos` | Residuos sólidos urbanos | 2011 a 2025 |

El tema se indica con una parte del título que le da el INEGI o con una
parte del nombre de su archivo, sin distinguir entre mayúsculas y
minúsculas ni entre letras con y sin acento. Por ejemplo, el tema
“Comisiones e iniciativas de los ayuntamientos” de 2011, cuyo archivo se
llama `ayu_comisiones_cngmd2011`, se puede pedir con
`tema = "comisiones"` o con `tema = "ayu_comisiones"`. Si el texto
coincide con varios temas del módulo o con ninguno, la función se
detiene y muestra los temas del módulo.

La relación entre los módulos, los temas y las tablas puede ser
complicada, especialmente a partir del CNGMD de 2015: el censo pasó de
17 temas en 2011 a 130 en 2025, y los nombres de los temas cambian de
una edición a otra. Se recomienda consultar la disponibilidad de temas
por cada módulo y año de levantamiento con la función
[`bases_importinegi()`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md),
como se muestra en el siguiente bloque de código. En el resultado, la
columna `modulo` indica el módulo; la columna `descripcion`, el título
del tema, y la columna `base`, el nombre de su archivo.

``` r

# Temas del CNGMD 2025, con su módulo y el tamaño de cada descarga
temas.2025 = bases_importinegi(proyecto = "cngmd", year = 2025)

# Temas del módulo de seguridad pública en todas las ediciones
temas = bases_importinegi(proyecto = "cngmd")
temas.seguridad = temas[temas$modulo == "seguridad", ]
```

Al elegir un módulo y un tema específicos, la función descarga una lista
de R con el conjunto de tablas correspondiente. En el siguiente bloque
de código, se ilustra la descarga del tema `comision`, del módulo
`ayuntamiento`. El resultado de la descarga es una lista de R con cinco
tablas (act_ayun, com_ayun, com_tasu, in_teasu, ini_ayun).

``` r

# Descargar el tema "comision" del censo 2011
datos.comision = cngmd(year = 2011, modulo = "ayuntamiento", tema = "comision")
```

Esta lista, sin embargo, no es útil para el análisis estadístico; cada
tabla debe extraerse de la lista y almacenarse en un objeto de R
distinto. Esto se logra, primero, identificando la posición y el nombre
de la tabla en la lista con la función
[`summary()`](https://rdrr.io/r/base/summary.html). Posteriormente, se
debe extraer la tabla, utilizando su posición dentro de la lista o su
nombre, como se ilustra en el siguiente bloque de código.

``` r

# Explorar la posición de cada tabla en la lista
summary(datos.comision)

# Extraer la tabla act_ayun, en la posición 1
datos.actas = datos.comision[[1]]

# Extraer la misma tabla con su nombre
datos.actas = datos.comision$act_ayun
```

También se puede descargar una sola tabla con el parámetro `tabla`; en
ese caso, la función devuelve la tabla y no una lista. Con varias
tablas, por ejemplo `tabla = c("m1s1p1", "m1s1p3")`, devuelve una lista
con solo esas tablas. Desde el CNGMD de 2021, el INEGI publica una tabla
por cada pregunta del cuestionario, y su nombre indica el módulo, la
sección y la pregunta: `m1s1p3` es la pregunta 3 de la sección 1 del
módulo 1. Desde esa edición, cada tema incluye también un índice que
describe el contenido de cada tabla, y que se obtiene con
`tabla = "indice"`. Por su parte, el parámetro `estado` limita el
resultado a una o varias entidades federativas; por omisión, la función
devuelve los datos de todo el país.

La mayoría de las variables del CNGMD están codificadas. La función
devuelve los códigos y no los sustituye por su descripción. La
descripción de cada código está en los catálogos del tema, que se
obtienen con `tabla = "catalogos"`; uno de ellos contiene los nombres de
los municipios. Los nombres de las columnas son los del INEGI, en
mayúsculas. La clave del municipio también conserva su nombre, que
cambia con la edición y con la tabla (por ejemplo, `UBIC_GEO` en 2011 y
`CVEGEO` en 2025), y se devuelve siempre como texto de cinco dígitos.

El INEGI escribe siglas en lugar de un dato: `NA` (no aplica), `NS`,
`ND` (información no disponible) y, desde el CNGMD de 2017, `NSS` (el
informante no cuenta con elementos para responder). Algunas tablas las
escriben con palabras (`NO APLICA`, `NO SE SABE`). La función convierte
en el valor perdido de R (`NA`) las que significan «no aplica» (`NA`,
`N/A` y `NO APLICA`) y conserva las demás como las publica el INEGI. Por
lo tanto, las columnas de cantidades que contienen `NSS`, `ND` o `NS` se
devuelven como texto: para hacer cálculos con ellas, primero hay que
decidir cómo tratar esas siglas y convertir la columna a número. El
texto `NULL`, que algunos archivos traen en lugar de un dato, también se
convierte en `NA`.

``` r

# Índice de las tablas del tema "Ayuntamientos" del CNGMD 2025
indice = cngmd(2025, modulo = "ayuntamiento", tema = "ayuntamientos", tabla = "indice")

# Personas síndicas de los ayuntamientos de Jalisco en el CNGMD 2025
sindicas = cngmd(2025, modulo = "ayuntamiento", tema = "ayuntamientos", tabla = "m1s1p3", estado = "Jalisco")

# Dos tablas del tema, en una lista
tablas = cngmd(2025, modulo = "ayuntamiento", tema = "ayuntamientos", tabla = c("m1s1p1", "m1s1p3"))

# Catálogos del tema, para interpretar los códigos
catalogos = cngmd(2025, modulo = "ayuntamiento", tema = "ayuntamientos", tabla = "catalogos")
```

## Censo Nacional de Derechos Humanos Federal

La función
[`cndhf()`](https://crenteriam.github.io/importinegi/reference/cndhf.md)
descarga las tablas del Censo Nacional de Derechos Humanos Federal
(CNDHF), un proyecto estadístico sobre la gestión y el desempeño de la
Comisión Nacional de los Derechos Humanos (CNDH). El censo se levanta
cada año y pregunta por el año anterior; por ejemplo, el CNDHF de 2025
informa de 2024. La función se utiliza de la misma manera que
[`cngmd()`](https://crenteriam.github.io/importinegi/reference/cngmd.md)
y tiene tres parámetros indispensables. Primero, se debe establecer en
formato numérico el año del levantamiento del CNDHF (`year`), que puede
ser cualquiera de 2017 a 2025. En el parámetro `modulo`, se debe definir
en formato alfanumérico el módulo del censo. Finalmente, en el parámetro
`tema`, se debe definir en formato alfanumérico el tema del módulo, que
es el conjunto de tablas requerido.

El CNDHF tiene dos módulos, disponibles en todos los años de
levantamiento, como se muestra en la siguiente tabla.

| `modulo` | Módulo | Temas del CNDHF de 2025 |
|:---|:---|:---|
| `estructura` | Estructura organizacional y recursos | 12 temas; entre ellos, Consejo Consultivo, recursos humanos, recursos presupuestales, y control interno y anticorrupción |
| `proteccion` | Capacitación, difusión, defensa y protección de los derechos humanos (hasta 2019, “Ejercicio de la función en materia de protección de derechos humanos”; en 2020, “Protección de derechos humanos”) | 10 temas; entre ellos, solicitudes de queja, expedientes calificados, expedientes concluidos y seguimiento |

El CNDHF tiene entre 17 y 22 temas en cada edición, y sus nombres
cambian de una edición a otra. Se recomienda consultar los temas de cada
módulo y año de levantamiento con la función
[`bases_importinegi()`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md),
como se muestra en el siguiente bloque de código. En el resultado, la
columna `modulo` indica el módulo; la columna `descripcion`, el título
del tema, y la columna `base`, el nombre de su archivo.

``` r

# Temas del CNDHF 2025, con su módulo y el tamaño de cada descarga
temas.2025 = bases_importinegi(proyecto = "cndhf", year = 2025)

# Temas del módulo de protección de derechos humanos en todas las ediciones
temas = bases_importinegi(proyecto = "cndhf")
temas.proteccion = temas[temas$modulo == "proteccion", ]
```

Al igual que en el CNGMD, el tema se indica con una parte del título que
le da el INEGI o con una parte del nombre de su archivo, sin distinguir
entre mayúsculas y minúsculas ni entre letras con y sin acento. Por
ejemplo, el tema “Expedientes calificados” de 2025, cuyo archivo aparece
en
[`bases_importinegi()`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
como `exped_calificado`, se puede pedir con
`tema = "expedientes calificados"` o con `tema = "exped_calificado"`. Si
el texto coincide con varios temas del módulo o con ninguno, la función
se detiene y muestra los temas del módulo.

Al elegir un módulo y un tema específicos, la función descarga una lista
de R con las tablas del tema. Cada tabla se extrae de la lista con su
posición o con su nombre, como en el CNGMD. También se puede descargar
una sola tabla con el parámetro `tabla`; en ese caso, la función
devuelve la tabla y no una lista. Con varias tablas, por ejemplo
`tabla = c("m1s1p2", "m1s1p3")`, devuelve una lista con solo esas
tablas. En el siguiente bloque de código, se descarga el tema “Consejo
Consultivo” del módulo `estructura` y se extrae la tabla de las personas
consejeras; después, se descarga una sola tabla del tema “Expedientes
calificados” del módulo `proteccion`.

``` r

# Descargar el tema "Consejo Consultivo" del CNDHF 2025
datos.consejo = cndhf(year = 2025, modulo = "estructura", tema = "consejo consultivo")

# Explorar la posición de cada tabla en la lista
summary(datos.consejo)

# Extraer la tabla de las personas consejeras con su nombre
datos.consejeras = datos.consejo$m1s1p2

# Descargar dos tablas del tema, en una lista
tablas.consejo = cndhf(2025, modulo = "estructura", tema = "consejo consultivo", tabla = c("m1s1p2", "m1s1p3"))

# Descargar una sola tabla: hechos presuntamente violatorios, por tipo de hecho
datos.hechos = cndhf(2025, modulo = "proteccion", tema = "expedientes calificados", tabla = "m2s5p24")
```

El nombre de las tablas cambia con la edición. Hasta el CNDHF de 2019,
tienen nombres cortos (por ejemplo, `partciud`). Desde el CNDHF de 2020,
el INEGI publica una tabla por cada pregunta del cuestionario: en 2020,
su nombre indica el módulo y la pregunta (`m1p2`) y, desde 2021, el
módulo, la sección y la pregunta (`m1s1p4` es la pregunta 4 de la
sección 1 del módulo 1). Desde el CNDHF de 2020, cada tema incluye
también un índice que describe el contenido de cada tabla, y que se
obtiene con `tabla = "indice"`.

El contenido de las tablas sigue las mismas reglas que en el CNGMD. Los
nombres de las columnas son los del INEGI, en mayúsculas. La mayoría de
las variables de clasificación están codificadas; la función devuelve
los códigos, y su descripción está en los catálogos del tema, que se
obtienen con `tabla = "catalogos"`. De las siglas que el INEGI escribe
en lugar de un dato, la función convierte `NA` (no aplica), `N/A` y
`NO APLICA` en el valor perdido de R (`NA`) y conserva `NSS` como la
publica el INEGI. Por lo tanto, las columnas de cantidades que contienen
`NSS` se devuelven como texto. El texto `NULL`, que algunos archivos
traen en lugar de un dato, también se convierte en `NA`.

A diferencia del CNGMD, el CNDHF tiene un solo informante, la CNDH; por
lo tanto, la función
[`cndhf()`](https://crenteriam.github.io/importinegi/reference/cndhf.md)
no tiene el parámetro `estado`. Sin embargo, desde el CNDHF de 2020,
algunas tablas desglosan la información por entidad federativa o por
municipio. De 2020 a 2022, la clave del municipio viene en una sola
columna (`UBICAGEO_B` en 2020, `UBICAGEO_C` en 2021 y `UBICAGEO_E` en
2022), que se devuelve como texto de cinco dígitos, para que se pueda
combinar con las tablas de otros proyectos. Desde 2022, la clave de la
entidad federativa viene en la columna `ENTICVE1`, que se devuelve como
texto de dos dígitos, y desde 2023, la clave del municipio viene en la
columna `MUNICVE1`, que se devuelve como texto de tres dígitos. En estas
últimas ediciones, la clave de cinco dígitos del municipio se obtiene al
unir las dos columnas, como se muestra en el siguiente bloque de código.

``` r

# Índice de las tablas del tema "Expedientes calificados" del CNDHF 2025
indice = cndhf(2025, modulo = "proteccion", tema = "expedientes calificados", tabla = "indice")

# Catálogos del tema, para interpretar los códigos
catalogos = cndhf(2025, modulo = "proteccion", tema = "expedientes calificados", tabla = "catalogos")

# Hechos violatorios seleccionados, por municipio, en el CNDHF 2025
datos.municipios = cndhf(2025, modulo = "proteccion", tema = "hechos violatorios", tabla = "m2s9p2cp4")

# Clave de cinco dígitos del municipio, a partir de las claves de la entidad y del municipio
datos.municipios$CVEGEO = paste0(datos.municipios$ENTICVE1, datos.municipios$MUNICVE1)
```

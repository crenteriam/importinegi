# Bases de datos que descarga importinegi

Devuelve una tabla con las bases de datos del INEGI que se pueden
descargar con las funciones de este paquete, por proyecto estadístico y
año. No descarga ningún archivo ni requiere conexión a internet.

## Uso

``` r
bases_importinegi(proyecto = NULL, year = NULL)
```

## Argumentos

- proyecto:

  Proyecto o proyectos que se quieren consultar, con el nombre de la
  función que los descarga (por ejemplo, `"cpv_censo"` o
  `c("enoe", "etoe")`). También acepta una parte del nombre: `"enigh"`
  devuelve las tres series de la ENIGH. Por omisión, todos los
  proyectos.

- year:

  Año o años que se quieren consultar, en formato numérico. Por omisión,
  todos los años.

## Valor

`data.frame` con una fila por proyecto, año y base de datos (en
`"cngmd"` y `"cndhf"`, una fila por edición y tema), y las siguientes
columnas:

- `proyecto`:

  Proyecto estadístico. Coincide con el nombre de la función que lo
  descarga (por ejemplo, `"cpv_censo"` se descarga con
  [`cpv_censo()`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)).

- `year`:

  Año del levantamiento.

- `modulo`:

  Solo en `"cngmd"` y `"cndhf"`: módulo al que pertenece el tema, como
  se escribe en el argumento `modulo` de la función. En los demás
  proyectos, `NA`.

- `base`:

  Nombre de la base de datos, como se escribe en el argumento `base` de
  la función. En `"cngmd"` y `"cndhf"`, nombre del archivo del tema, que
  se puede escribir en el argumento `tema`.

- `descripcion`:

  Descripción de la base de datos. En `"cngmd"` y `"cndhf"`, título que
  el INEGI le da al tema, que también se puede escribir en el argumento
  `tema`.

- `tablas`:

  Tablas de la base de datos, separadas por comas, cuando se publica en
  varias tablas. La primera es la que se descarga por omisión. Se eligen
  con el argumento `tabla` de la función de descarga. En las bases de
  una sola tabla, `NA`. En `"cngmd"` y `"cndhf"`, también `NA`: las
  tablas de un tema se conocen al descargarlo.

- `cobertura`:

  `"nacional y por entidad"` si el INEGI publica un archivo nacional
  además de los archivos por entidad federativa, `"por entidad"` si solo
  publica archivos por entidad, o `"nacional"` si solo publica el
  archivo nacional.

- `formato`:

  Formato de los archivos que lee el paquete (`"dbf"`, `"csv"`,
  `"xlsx"`, `"shp"` o `"gpkg"`).

- `tamano_mb`:

  Tamaño de la descarga de todo el país, en megabytes: el archivo
  nacional si existe o, si no, la suma de los archivos de todas las
  entidades.

Las filas van por programa de información del INEGI, en el orden de su
sitio, y dentro de cada programa, por proyecto en orden alfabético y por
año. La tabla lleva el atributo `"registro"`, con la fecha en que se
generó el registro de archivos.

En `"enigh_tradicional"`, `"enigh_nc"` y `"enigh_ns"` hay una fila por
edición: `base` vale `"microdatos"`, `tablas` lista las tablas que se
pueden pedir con el argumento `tabla` de la función (la primera es la
que se descarga por omisión) y `tamano_mb` es el peso de todos los
archivos de la edición.

En `"enoe"` hay una fila por trimestre: `base` es el trimestre, como se
escribe en el argumento `trimestre` de la función (`"trim1"`);
`descripcion` indica la edición de la encuesta y el cuestionario de
ocupación y empleo que se aplicó (básico o ampliado), y `tablas` lista
las cinco tablas del trimestre, que se descargan todas por omisión.

En `"etoe"` hay una fila por mes: `base` es el mes, como se escribe en
el argumento `mes` de la función (`"abril"`); `descripcion` indica las
versiones de los ponderadores en que se publica el mes, como se escriben
en el argumento `poblacion` (`"cpv2020"` y `"conapo"`); `tablas` lista
las cinco tablas del mes, que se descargan todas por omisión, y
`tamano_mb` es el tamaño del archivo de la versión que se descarga por
omisión.

En `"sig_mg"` hay una fila por edición del Marco Geoestadístico: `year`
es el año de edición; `base` es la versión de la edición, como se
escribe en el argumento `version` de la función (solo hace falta
indicarla en los años que tienen varias ediciones); `tablas` lista las
capas de la edición, que se piden con el argumento `capa`, y `tamano_mb`
es el peso de todas las capas de la edición para todo el país.

En `"sig_rnc"` hay una fila por edición de la Red Nacional de Caminos:
`year` es el año de edición; `base` vale `"rnc"`; `tablas` lista las
capas de la edición, que se piden con el argumento `capa`; `formato` es
`"shp"` de 2014 a 2024 y `"gpkg"` en 2025, y `tamano_mb` es el peso del
archivo de la edición, con todas sus capas (la función descarga solo la
capa que se pide, salvo en 2025).

## Detalles

La tabla sale del registro de archivos del INEGI que se distribuye con
el paquete, el mismo que usan las funciones de descarga para validar sus
argumentos y encontrar la dirección de cada archivo. Por eso, lo que
muestra esta función es lo que esas funciones pueden descargar
([`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md)
busca, además, los trimestres posteriores al registro). El atributo
`"registro"` de la tabla indica la fecha en que se generó el registro:
los archivos que el INEGI publique después de esa fecha aparecerán al
actualizar el paquete.

La tabla incluye todos los proyectos que descarga el paquete: el Censo
de Población y Vivienda
([`cpv_censo`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)),
el Conteo de Población y Vivienda
([`cpv_conteo`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)),
la Encuesta Intercensal
([`cpv_intercensal`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md)),
las tres series de la Encuesta Nacional de Ingresos y Gastos de los
Hogares
([`enigh_tradicional`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md),
[`enigh_nc`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md)
y
[`enigh_ns`](https://crenteriam.github.io/importinegi/reference/enigh_ns.md)),
la Encuesta Nacional de Ocupación y Empleo
([`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md)),
la Encuesta Telefónica de Ocupación y Empleo
([`etoe`](https://crenteriam.github.io/importinegi/reference/etoe.md)),
el Marco Geoestadístico
([`sig_mg`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)),
la Red Nacional de Caminos
([`sig_rnc`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)),
el Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales
de la Ciudad de México
([`cngmd`](https://crenteriam.github.io/importinegi/reference/cngmd.md))
y el Censo Nacional de Derechos Humanos Federal
([`cndhf`](https://crenteriam.github.io/importinegi/reference/cndhf.md)).
Las filas del Marco Geoestadístico y de la Red Nacional de Caminos no
salen del registro de microdatos, sino de las listas de productos de
esos dos proyectos del INEGI, que también se distribuyen con el paquete.

A diferencia de
[`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md),
que consulta en línea todos los proyectos estadísticos que documenta el
INEGI, esta función muestra solo lo que `importinegi` puede descargar.

## Ver también

[`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
para consultar en línea el catálogo de proyectos estadísticos del INEGI
y la documentación de cada uno. Cada base de datos se descarga con la
función de su proyecto, que es la que nombra la columna `proyecto`.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga de esas funciones. La viñeta del paquete,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md),
explica la función con ejemplos.

## Ejemplos

``` r

# Consulta todas las bases de datos que descarga el paquete
bases = bases_importinegi()
head(bases)
#>    proyecto year modulo    base
#> 1 cpv_censo 1990   <NA>    iter
#> 2 cpv_censo 1990   <NA> muestra
#> 3 cpv_censo 2000   <NA>    iter
#> 4 cpv_censo 2000   <NA> muestra
#> 5 cpv_censo 2010   <NA>    iter
#> 6 cpv_censo 2010   <NA>    ageb
#>                                        descripcion
#> 1      Principales resultados por localidad (ITER)
#> 2     Muestra (extracto del 10 % de las viviendas)
#> 3      Principales resultados por localidad (ITER)
#> 4                  Muestra (cuestionario ampliado)
#> 5      Principales resultados por localidad (ITER)
#> 6 Principales resultados por AGEB y manzana urbana
#>                           tablas              cobertura formato tamano_mb
#> 1                           <NA> nacional y por entidad     dbf       8.7
#> 2                           <NA>            por entidad     dbf     107.4
#> 3                           <NA> nacional y por entidad     dbf      26.4
#> 4 personas, viviendas, migrantes            por entidad     dbf     217.1
#> 5                           <NA> nacional y por entidad     dbf      37.6
#> 6                           <NA>            por entidad     dbf     264.3

# Consulta las bases de datos del Censo de Población y Vivienda 2020
bases_importinegi(proyecto = "cpv_censo", year = 2020)
#>    proyecto year modulo        base
#> 1 cpv_censo 2020   <NA>        iter
#> 2 cpv_censo 2020   <NA>        ageb
#> 3 cpv_censo 2020   <NA>     muestra
#> 4 cpv_censo 2020   <NA> localidades
#> 5 cpv_censo 2020   <NA>     entorno
#>                                        descripcion
#> 1      Principales resultados por localidad (ITER)
#> 2 Principales resultados por AGEB y manzana urbana
#> 3                  Muestra (cuestionario ampliado)
#> 4               Características de las localidades
#> 5               Características del entorno urbano
#>                           tablas              cobertura formato tamano_mb
#> 1                           <NA> nacional y por entidad     csv      29.5
#> 2                           <NA>            por entidad     csv     225.8
#> 3 personas, viviendas, migrantes            por entidad     csv     466.4
#> 4                           <NA> nacional y por entidad     csv       5.0
#> 5           manzanas, vialidades nacional y por entidad     csv     129.0

# Consulta los años en los que existe la base de resultados por AGEB y manzana urbana
censo = bases_importinegi("cpv_censo")
censo$year[censo$base == "ageb"]
#> [1] 2010 2020

# Cuenta los temas de cada módulo del Censo Nacional de Gobiernos Municipales 2025
temas = bases_importinegi(proyecto = "cngmd", year = 2025)
table(temas$modulo)
#> 
#>   administracion             agua     ayuntamiento         catastro 
#>               42               10                4                7 
#>         justicia proteccion_civil         residuos        seguridad 
#>                8               14                6               31 
#>       territorio 
#>                8 

# Consulta las tablas de una edición de la serie tradicional de la ENIGH
ediciones = bases_importinegi(proyecto = "enigh_tradicional")
ediciones$tablas[ediciones$year == 2010]
#> [1] "concentrado, hogares, poblacion, trabajos, ingresos, gastos, gastodiario, gastoeducacion, gastorecibo, gastocosto, gastotarjetas, erogaciones, nomonetario, agro, noagro"

# Consulta los trimestres de la ENOE de 2020, con su edición y su cuestionario
bases_importinegi(proyecto = "enoe", year = 2020)
#>   proyecto year modulo  base                                      descripcion
#> 1     enoe 2020   <NA> trim1                      ENOE, cuestionario ampliado
#> 2     enoe 2020   <NA> trim3 ENOE Nueva Edición (ENOE_N), cuestionario básico
#> 3     enoe 2020   <NA> trim4 ENOE Nueva Edición (ENOE_N), cuestionario básico
#>                       tablas cobertura formato tamano_mb
#> 1 coe1, coe2, hog, sdem, viv  nacional     dbf      28.8
#> 2 coe1, coe2, hog, sdem, viv  nacional     dbf      18.3
#> 3 coe1, coe2, hog, sdem, viv  nacional     dbf      21.2

# Consulta los meses de la ETOE, con las versiones de sus ponderadores
bases_importinegi(proyecto = "etoe")
#>   proyecto year modulo  base
#> 1     etoe 2020   <NA> abril
#> 2     etoe 2020   <NA>  mayo
#> 3     etoe 2020   <NA> junio
#>                                                                 descripcion
#> 1 Versiones de los ponderadores (argumento poblacion): "cpv2020" y "conapo"
#> 2 Versiones de los ponderadores (argumento poblacion): "cpv2020" y "conapo"
#> 3 Versiones de los ponderadores (argumento poblacion): "cpv2020" y "conapo"
#>                       tablas cobertura formato tamano_mb
#> 1 coe1, coe2, hog, sdem, viv  nacional     dbf       2.4
#> 2 coe1, coe2, hog, sdem, viv  nacional     dbf       2.2
#> 3 coe1, coe2, hog, sdem, viv  nacional     dbf       2.6

# Consulta las ediciones del Marco Geoestadístico y las capas de la edición de 2025
marco = bases_importinegi(proyecto = "sig_mg")
marco[, c("year", "base", "descripcion")]
#>    year                               base
#> 1  1995                        conteo 1995
#> 2  2000                         censo 2000
#> 3  2005                                1.0
#> 4  2007          censos agropecuarios 2007
#> 5  2009                                4.3
#> 6  2010                                4.3
#> 7  2010                                5.0
#> 8  2010                              5.0.A
#> 9  2010                     5.0.A 1:20 000
#> 10 2013                                6.0
#> 11 2014                                6.2
#> 12 2016                              junio
#> 13 2017                              junio
#> 14 2017                          diciembre
#> 15 2018                            febrero
#> 16 2018                              junio
#> 17 2018                          diciembre
#> 18 2019                         septiembre
#> 19 2020 censo de poblacion y vivienda 2020
#> 20 2021                          diciembre
#> 21 2022                          diciembre
#> 22 2023            censo agropecuario 2022
#> 23 2023                          diciembre
#> 24 2024                               2024
#> 25 2025                               2025
#> 26 2026          encuesta intercensal 2025
#> 27 2026                               2026
#>                                                                                      descripcion
#> 1                       Marco Geoestadístico municipal 1995. Conteo de Población y Vivienda 1995
#> 2                Marco Geoestadístico municipal 2000. Censo General de Población y Vivienda 2000
#> 3          Marco Geoestadístico municipal 2005. Versión 1.0. Conteo de Población y Vivienda 2005
#> 4                                           Marco Geoestadístico 2007. Censos Agropecuarios 2007
#> 5                                 Marco Geoestadístico 2009. Versión 4.3. Censos Económicos 2009
#> 6                     Marco Geoestadístico 2010. Versión 4.3. Censo de Población y Vivienda 2010
#> 7                     Marco Geoestadístico 2010. Versión 5.0. Censo de Población y Vivienda 2010
#> 8                   Marco Geoestadístico 2010. Versión 5.0.A. Censo de Población y Vivienda 2010
#> 9  Marco Geoestadístico 2010. Versión 5.0.A. Censo de Población y Vivienda 2010, escala 1:20 000
#> 10                 Marco Geoestadístico 2013. Versión 6.0. Inventario Nacional de Viviendas 2012
#> 11                                                 Marco geoestadístico 2014 versión 6.2 (DENUE)
#> 12                                                              Marco Geoestadístico, junio 2016
#> 13                                                              Marco Geoestadístico, junio 2017
#> 14                                                          Marco Geoestadístico, diciembre 2017
#> 15                                                            Marco Geoestadístico, febrero 2018
#> 16                                                              Marco Geoestadístico, junio 2018
#> 17                                                          Marco Geoestadístico, diciembre 2018
#> 18                                                         Marco Geoestadístico, septiembre 2019
#> 19                                      Marco Geoestadístico. Censo de Población y Vivienda 2020
#> 20                                                          Marco Geoestadístico, diciembre 2021
#> 21                                                          Marco Geoestadístico, diciembre 2022
#> 22                                                 Marco Geoestadístico, Censo Agropecuario 2022
#> 23                                                          Marco Geoestadístico, diciembre 2023
#> 24                                                                     Marco Geoestadístico 2024
#> 25                                                                     Marco Geoestadístico 2025
#> 26                                               Marco Geoestadístico, Encuesta Intercensal 2025
#> 27                                                                     Marco Geoestadístico 2026
marco$tablas[marco$year == 2025]
#> [1] "entidades, municipios, ageb_rural, ageb_urbana, localidades_amanzanadas, localidades_rurales, territorio_insular, manzanas, frentes, vialidades, servicios_area, servicios_linea, servicios_punto, caserio_disperso, poligono_externo, poligono_externo_manzana"

# Consulta las capas de la edición de 2014 de la Red Nacional de Caminos
rnc = bases_importinegi(proyecto = "sig_rnc")
rnc$tablas[rnc$year == 2014]
#> [1] "red_vial, union, transbordador, maniobra_prohibida, estructura, puente, plaza_cobro, poste_de_referencia, localidad, sitio_de_interes, tarifas, tred_sitio_de_interes"

# Consulta la fecha del registro de archivos del que sale la tabla
attr(bases, "registro")
#> [1] "2026-12-18"
```

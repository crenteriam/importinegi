# importinegi: Descargar datos del INEGI (censos, encuestas y capas geográficas)

Facilita la búsqueda, la descarga y la gestión de los datos abiertos que
publica el Instituto Nacional de Estadística y Geografía (INEGI) de
México <https://www.inegi.org.mx/>: microdatos y resultados de censos y
encuestas, y capas geográficas. Descarga los archivos del INEGI y los
lee en R: las tablas, como data.frame, y las capas, como objetos de
clase 'sf'. Incluye el Censo de Población y Vivienda, el Conteo de
Población y Vivienda, la Encuesta Intercensal, la Encuesta Nacional de
Ingresos y Gastos de los Hogares (ENIGH) en sus tres series
(tradicional, Nueva construcción y Nueva serie), la Encuesta Nacional de
Ocupación y Empleo (ENOE), la Encuesta Telefónica de Ocupación y Empleo
(ETOE), el Marco Geoestadístico, la Red Nacional de Caminos, el Censo
Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la
Ciudad de México (CNGMD) y el Censo Nacional de Derechos Humanos Federal
(CNDHF). También muestra los años, las bases de datos y las tablas que
se pueden descargar, y consulta el catálogo de proyectos estadísticos
del INEGI y la documentación de cada proyecto.

## Funciones

Catálogo y documentación de los proyectos estadísticos:

- [`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md):
  catálogo de proyectos de la Red Nacional de Metadatos del INEGI y
  acceso a la ficha de cada proyecto.

- [`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md):
  bases de datos que se pueden descargar con el paquete, por proyecto y
  año, con su cobertura y su tamaño. No requiere conexión a internet.

Información Demográfica y Social:

- [`cpv_censo`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md):
  todas las bases de datos de los Censos de Población y Vivienda de 1990
  a 2020 (ITER, AGEB y manzana, muestra, localidades y entorno urbano)
  en una sola función.

- [`cpv_conteo`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md):
  bases de datos de los Conteos de Población y Vivienda de 1995 y 2005
  (ITER, muestra y viviendas) en una sola función.

- [`cpv_intercensal`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md):
  bases de datos de las Encuestas Intercensales de 2015 y 2025 (muestra
  y, en 2025, principales resultados por localidad de 50,000 y más
  habitantes) en una sola función.

- [`enigh_tradicional`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md):
  Encuesta Nacional de Ingresos y Gastos de los Hogares, serie
  tradicional, de 1984 a 2014, por tabla.

- [`enigh_nc`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md):
  Encuesta Nacional de Ingresos y Gastos de los Hogares, Nueva
  construcción, de 2008 a 2014, por tabla.

- [`enigh_ns`](https://crenteriam.github.io/importinegi/reference/enigh_ns.md):
  Encuesta Nacional de Ingresos y Gastos de los Hogares, Nueva serie, de
  2016 a 2024, por tabla y por entidad federativa.

- [`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md):
  Encuesta Nacional de Ocupación y Empleo, de 2005 a 2026, por
  trimestre.

- [`etoe`](https://crenteriam.github.io/importinegi/reference/etoe.md):
  Encuesta Telefónica de Ocupación y Empleo, de abril, mayo y junio de
  2020, por mes.

Información Económica:

Todavía no hay funciones para los proyectos de este programa. Se
incorporarán en la versión `2.1.0` del paquete.

Información Geográfica, Medio Ambiente, Ordenamiento Territorial y
Urbano:

- [`sig_mg`](https://crenteriam.github.io/importinegi/reference/sig_mg.md):
  Marco Geoestadístico, de 1995 a 2026, por edición, capa y entidad.

- [`sig_rnc`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md):
  Red Nacional de Caminos, de 2014 a 2026, por capa.

Información de Gobierno, Seguridad Pública e Impartición de Justicia:

- [`cngmd`](https://crenteriam.github.io/importinegi/reference/cngmd.md):
  Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales
  de la Ciudad de México, de 2011 a 2025, por módulo y tema.

- [`cndhf`](https://crenteriam.github.io/importinegi/reference/cndhf.md):
  Censo Nacional de Derechos Humanos Federal, de 2017 a 2025, por módulo
  y tema.

## Opciones de descarga

Las funciones de descarga comparten cinco opciones, que se cambian con
[`options()`](https://rdrr.io/r/base/options.html):

- `importinegi.intentos`: número de intentos por descarga (por omisión,
  3).

- `importinegi.espera`: segundos de espera antes del segundo intento; la
  espera se duplica en cada intento siguiente (por omisión, 2).

- `importinegi.timeout`: tiempo máximo de cada descarga, en segundos
  (por omisión, 7200).

- `importinegi.cache`: con `TRUE`, las descargas se guardan en una
  carpeta y las siguientes llamadas, en esa sesión o en otra, usan esa
  copia (por omisión, `FALSE`).

- `importinegi.cache_dir`: carpeta de la copia local (por omisión,
  `tools::R_user_dir("importinegi", which = "cache")`).

Por ejemplo, `options(importinegi.timeout = 14400)` amplía a cuatro
horas el tiempo máximo de cada descarga. La copia local no se actualiza
sola: para descargar de nuevo un archivo, se borra de esa carpeta. La
guía general,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md),
lo explica en la sección de configuración de la sesión.

## Paquetes opcionales

Las funciones
[`sig_mg`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)
y
[`sig_rnc`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)
requieren el paquete `sf`, que no se instala junto con `importinegi`. Se
instala con `install.packages("sf")`. La base `"resultados"` de
[`cpv_intercensal`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md)
requiere el paquete `readxl`, que se instala con
`install.packages("readxl")`.

## Guía de uso

La guía general del paquete,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md),
explica la configuración de la sesión y la sintaxis de las funciones.
Cada familia de proyectos tiene su propia viñeta, con ejemplos:
[`vignette("censo-poblacion-vivienda")`](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.md),
[`vignette("enigh")`](https://crenteriam.github.io/importinegi/articles/enigh.md),
[`vignette("enoe-etoe")`](https://crenteriam.github.io/importinegi/articles/enoe-etoe.md),
[`vignette("capas-geograficas")`](https://crenteriam.github.io/importinegi/articles/capas-geograficas.md)
y
[`vignette("censos-gobierno")`](https://crenteriam.github.io/importinegi/articles/censos-gobierno.md).

## Ver también

Useful links:

- <https://crenteriam.github.io/importinegi/>

- <https://github.com/crenteriam/importinegi>

- Report bugs at <https://github.com/crenteriam/importinegi/issues>

## Autor-a

**Maintainer**: Cesar Renteria <cesar.renteria@cide.edu>
([ORCID](https://orcid.org/0000-0002-6125-5723))

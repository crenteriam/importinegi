# importinegi: descargar datos del INEGI en R

## Introducción

`importinegi` es un paquete de R para descargar y gestionar bases de
datos abiertas del INEGI. El paquete facilita la búsqueda, descarga y
gestión de los datos abiertos del INEGI: microdatos y resultados de
censos y encuestas, y capas geográficas para hacer mapas.

La versión `2.0.0`, la última versión estable en CRAN, descarga los
datos de los siguientes proyectos estadísticos, ordenados según los
programas de información del INEGI:

### Información Demográfica y Social

- Censo de Población y Vivienda (1990, 2000, 2010 y 2020), con la
  función
  [`cpv_censo()`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)
- Conteo de Población y Vivienda (1995 y 2005), con la función
  [`cpv_conteo()`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)
- Encuesta Intercensal (2015 y 2025), con la función
  [`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md)
- Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), serie
  tradicional (1984-2014), con la función
  [`enigh_tradicional()`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md)
- Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), Nueva
  construcción (2008-2014), con la función
  [`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md)
- Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), Nueva
  serie (2016-2024), con la función
  [`enigh_ns()`](https://crenteriam.github.io/importinegi/reference/enigh_ns.md)
- Encuesta Nacional de Ocupación y Empleo (ENOE), trimestral
  (2005-2026), con la función
  [`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md)
- Encuesta Telefónica de Ocupación y Empleo (ETOE), mensual (abril, mayo
  y junio de 2020), con la función
  [`etoe()`](https://crenteriam.github.io/importinegi/reference/etoe.md)

### Información Económica

Todavía no hay funciones para los proyectos de este programa. Se
incorporarán en la versión `2.1.0` del paquete.

### Información Geográfica, Medio Ambiente, Ordenamiento Territorial y Urbano

- Marco Geoestadístico (1995-2026), con la función
  [`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)
- Red Nacional de Caminos (RNC) (2014-2026), con la función
  [`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)

### Información de Gobierno, Seguridad Pública e Impartición de Justicia

- Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales
  de la Ciudad de México (CNGMD) (2011-2025), con la función
  [`cngmd()`](https://crenteriam.github.io/importinegi/reference/cngmd.md)
- Censo Nacional de Derechos Humanos Federal (CNDHF) (2017-2025), con la
  función
  [`cndhf()`](https://crenteriam.github.io/importinegi/reference/cndhf.md)

La función
[`bases_importinegi()`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
muestra los años, las bases de datos y las tablas que se pueden
descargar con estas funciones. La función
[`catalogo_inegi()`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
consulta el catálogo de proyectos estadísticos del INEGI y da acceso a
la documentación de cada proyecto.

La versión `2.1.0` está en desarrollo en este repositorio.

## Instalación

    install.packages("importinegi")
    library(importinegi)

Versión en desarrollo `2.1.0`, en binario para Windows, macOS y Linux
(desde R-universe):

    install.packages("importinegi", repos = c("https://crenteriam.r-universe.dev", "https://cloud.r-project.org"))

Versión en desarrollo `2.1.0`, desde el código fuente (GitHub):

    install.packages("pak")
    pak::pak("crenteriam/importinegi")

El paquete requiere R 4.1 o posterior. Las funciones de capas
geográficas
[`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)
y
[`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)
necesitan, además, el paquete `sf`, que se instala aparte con
`install.packages("sf")`. La base de datos `"resultados"` de
[`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md)
necesita el paquete `readxl`, que se instala aparte con
`install.packages("readxl")`.

## Documentación

La guía general del paquete,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md),
explica la configuración de la sesión y la sintaxis de las funciones.
Cada familia de proyectos tiene su propia viñeta, con ejemplos:

- [Censo de Población y Vivienda, Conteo y Encuesta
  Intercensal](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.html):
  [`vignette("censo-poblacion-vivienda")`](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.md)
- [Microdatos de la
  ENIGH](https://crenteriam.github.io/importinegi/articles/enigh.html):
  [`vignette("enigh")`](https://crenteriam.github.io/importinegi/articles/enigh.md)
- [Microdatos de la ENOE y la
  ETOE](https://crenteriam.github.io/importinegi/articles/enoe-etoe.html):
  [`vignette("enoe-etoe")`](https://crenteriam.github.io/importinegi/articles/enoe-etoe.md)
- [Mapas de México con el Marco Geoestadístico y la Red Nacional de
  Caminos](https://crenteriam.github.io/importinegi/articles/capas-geograficas.html):
  [`vignette("capas-geograficas")`](https://crenteriam.github.io/importinegi/articles/capas-geograficas.md)
- [Censos Nacionales de
  Gobierno](https://crenteriam.github.io/importinegi/articles/censos-gobierno.html):
  [`vignette("censos-gobierno")`](https://crenteriam.github.io/importinegi/articles/censos-gobierno.md)

## Cómo citar

Para citar el paquete, ejecuta `citation("importinegi")` en R. DOI:
10.32614/CRAN.package.importinegi

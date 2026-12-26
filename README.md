# importinegi: descargar datos del INEGI en R

<!-- badges: start -->
[![Versión en CRAN](https://www.r-pkg.org/badges/version-last-release/importinegi)](https://cran.r-project.org/package=importinegi) [![Descargas mensuales desde CRAN](https://cranlogs.r-pkg.org/badges/importinegi)](https://cran.r-project.org/package=importinegi) [![Descargas totales desde CRAN](https://cranlogs.r-pkg.org/badges/grand-total/importinegi)](https://cran.r-project.org/package=importinegi) [![R-CMD-check](https://github.com/crenteriam/importinegi/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/crenteriam/importinegi/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->
 
## Introducción

`importinegi` es un paquete de R para descargar y gestionar bases de datos abiertas del INEGI. El paquete facilita la búsqueda, descarga y gestión de los datos abiertos del INEGI: microdatos y resultados de censos y encuestas, y capas geográficas para hacer mapas.

La versión `2.0.0`, la última versión estable en CRAN, descarga los datos de los siguientes proyectos estadísticos, ordenados según los programas de información del INEGI:

### Información Demográfica y Social

- Censo de Población y Vivienda (desde 1990), con la función `cpv_censo()`
- Conteo de Población y Vivienda (1995 y 2005), con la función `cpv_conteo()`
- Encuesta Intercensal (desde 2015), con la función `cpv_intercensal()`
- Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), serie tradicional (1984-2014), con la función `enigh_tradicional()`
- Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), Nueva construcción (2008-2014), con la función `enigh_nc()`
- Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), Nueva serie (desde 2016), con la función `enigh_ns()`
- Encuesta Nacional de Ocupación y Empleo (ENOE), trimestral (desde 2005), con la función `enoe()`
- Encuesta Telefónica de Ocupación y Empleo (ETOE), mensual (abril, mayo y junio de 2020), con la función `etoe()`

### Información Económica

Todavía no hay funciones para los proyectos de este programa. Se incorporarán en la versión `2.1.0` del paquete.

### Información Geográfica, Medio Ambiente, Ordenamiento Territorial y Urbano

- Marco Geoestadístico (desde 1995), con la función `sig_mg()`
- Red Nacional de Caminos (RNC) (desde 2014), con la función `sig_rnc()`

### Información de Gobierno, Seguridad Pública e Impartición de Justicia

- Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México (CNGMD) (desde 2011), con la función `cngmd()`
- Censo Nacional de Derechos Humanos Federal (CNDHF) (desde 2017), con la función `cndhf()`

La función `bases_importinegi()` muestra los años, las bases de datos y las tablas que se pueden descargar con estas funciones. Desde la versión `2.1.0`, esa lista se actualiza por separado del paquete, en un registro que se publica en este repositorio: cuando el INEGI publica una nueva edición de un proyecto, se agrega al registro y se puede descargar sin instalar otra versión. Por eso, las bases de datos disponibles se consultan siempre con `bases_importinegi()`.

La función `catalogo_inegi()` consulta el catálogo de proyectos estadísticos del INEGI y da acceso a la documentación de cada proyecto.

La versión `2.1.0` está en desarrollo en este repositorio.

## Instalación

```
install.packages("importinegi")
library(importinegi)
```

Versión en desarrollo `2.1.0`, en binario para Windows, macOS y Linux (desde R-universe):
```
install.packages("importinegi", repos = c("https://crenteriam.r-universe.dev", "https://cloud.r-project.org"))
```

Versión en desarrollo `2.1.0`, desde el código fuente (GitHub):
```
install.packages("pak")
pak::pak("crenteriam/importinegi")
```

El paquete requiere R 4.1 o posterior. Las funciones de capas geográficas `sig_mg()` y `sig_rnc()` necesitan, además, el paquete `sf`, que se instala aparte con `install.packages("sf")`. La base de datos `"resultados"` de `cpv_intercensal()` necesita el paquete `readxl`, que se instala aparte con `install.packages("readxl")`.

## Documentación

La guía general del paquete, `vignette("importinegi")`, explica la configuración de la sesión y la sintaxis de las funciones. Cada familia de proyectos tiene su propia viñeta, con ejemplos:

- [Censo de Población y Vivienda, Conteo y Encuesta Intercensal](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.html): `vignette("censo-poblacion-vivienda")`
- [Microdatos de la ENIGH](https://crenteriam.github.io/importinegi/articles/enigh.html): `vignette("enigh")`
- [Microdatos de la ENOE y la ETOE](https://crenteriam.github.io/importinegi/articles/enoe-etoe.html): `vignette("enoe-etoe")`
- [Mapas de México con el Marco Geoestadístico y la Red Nacional de Caminos](https://crenteriam.github.io/importinegi/articles/capas-geograficas.html): `vignette("capas-geograficas")`
- [Censos Nacionales de Gobierno](https://crenteriam.github.io/importinegi/articles/censos-gobierno.html): `vignette("censos-gobierno")`

## Cómo citar

Para citar el paquete, ejecuta `citation("importinegi")` en R. DOI: 10.32614/CRAN.package.importinegi

<!-- badges: start -->
[![](https://www.r-pkg.org/badges/version-last-release/importinegi)](https://cran.r-project.org/package=importinegi) [![](https://cranlogs.r-pkg.org/badges/importinegi)](https://cran.r-project.org/package=importinegi) [![R-CMD-check](https://github.com/crenteriam/importinegi/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/crenteriam/importinegi/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->
 
## Introduccion

`importinegi` es un paquete de R para descargar y gestionar bases de datos abiertas del INEGI. El paquete facilita la búsqueda, descarga y gestión de los datos abiertos del INEGI. Con la versión `2.0.0` del paquete se pueden descargar y gestionar los datos de los siguientes proyectos estadísticos:

- Censo de Población y Vivienda (1990, 2000, 2010 y 2020), con la función `cpv_censo()`
- Conteo de Población y Vivienda (1995 y 2005), con la función `cpv_conteo()`
- Encuesta Intercensal (2015 y 2025), con la función `cpv_intercensal()`
- Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México (2011-2025), con la función `cngmd()`
- Censo Nacional de Derechos Humanos Federal (CNDHF) (2017-2025), con la función `cndhf()`
- Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), serie tradicional (1984-2014), con la función `enigh_tradicional()`
- Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), Nueva Construcción (2008-2014), con la función `enigh_nc()`
- Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), Nueva Serie (2016-2024), con la función `enigh_ns()`
- Encuesta Nacional de Ocupación y Empleo (ENOE), trimestral (2005-2026), con la función `enoe()`
- Encuesta Telefónica de Ocupación y Empleo (ETOE), mensual (abril, mayo y junio de 2020), con la función `etoe()`
- Marco Geoestadístico Nacional (1995-2026), con la función `sig_mg()`
- Red Nacional de Caminos (RNC) (2014-2025), con la función `sig_rnc()`

La función `bases_importinegi()` muestra los años, las bases de datos y las tablas que se pueden descargar con estas funciones. La función `catalogo_inegi()` consulta el catálogo de proyectos estadísticos del INEGI y da acceso a la documentación de cada proyecto.

La versión `2.1.0` está en desarrollo en este repositorio. La última versión estable es la `2.0.0`, disponible en CRAN.

## Instalacion

Última versión estable `2.0.0` (desde CRAN):
```
install.packages("importinegi")
library(importinegi)
```

Versión en desarrollo `2.1.0` (desde GitHub):
```
install.packages("devtools")
devtools::install_github("crenteriam/importinegi")
library(importinegi)
```

El paquete requiere R 4.1 o posterior. Las funciones de mapas `sig_mg()` y `sig_rnc()` necesitan, además, el paquete `sf`, que se instala aparte con `install.packages("sf")`. La base de datos `"resultados"` de `cpv_intercensal()` necesita el paquete `readxl`, que se instala aparte con `install.packages("readxl")`.

## Uso

El siguiente ejemplo consulta las bases de datos que descarga el paquete y descarga tres de ellas:

```
# Consulta las bases de datos que se pueden descargar, sin descargar nada
bases <- bases_importinegi()

# Bases de datos del Censo de Poblacion y Vivienda 2020
bases_importinegi("cpv_censo", 2020)

# Descarga los principales resultados por localidad (ITER) del Censo 2020 en Colima
colima <- cpv_censo(year = 2020, estado = "Colima")

# Descarga el concentrado de hogares de la ENIGH 2024
concentrado <- enigh_ns(year = 2024, tabla = "concentrado")

# Descarga el mapa de municipios del Marco Geoestadistico de 2025
municipios <- sig_mg(year = 2025, mapa = "municipios")
```

El siguiente ejemplo consulta el catálogo de proyectos estadísticos del INEGI:

```
# Descarga el catalogo de proyectos estadisticos del INEGI
catalogo <- catalogo_inegi()

# Busca proyectos por nombre o por siglas, y por año
catalogo_inegi(buscar = "enoe", year = 2020)

# Accede a la documentacion de un proyecto con su numero (id)
catalogo_inegi(id = 489)
```

La sintaxis de todas las funciones, con ejemplos, se explica en la [viñeta del paquete](https://github.com/crenteriam/importinegi/blob/master/vignettes/importinegi.Rmd). Con el paquete instalado desde CRAN, la viñeta también se consulta con `vignette("importinegi")`.

## Novedades

Los cambios de cada versión se registran en [NEWS.md](https://github.com/crenteriam/importinegi/blob/master/NEWS.md). Las funciones que la versión `2.0.0` eliminó o renombró tienen ahí su llamada equivalente.

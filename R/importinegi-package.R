#' @section Funciones:
#'
#' Catálogo y documentación de los proyectos estadísticos:
#' \itemize{
#'   \item \code{\link{catalogo_inegi}}: catálogo de proyectos de la Red Nacional de Metadatos del INEGI y acceso a la ficha de cada proyecto.
#'   \item \code{\link{bases_importinegi}}: bases de datos que se pueden descargar con el paquete, por proyecto y año, con su cobertura y su tamaño. No requiere conexión a internet.
#' }
#'
#' Información Demográfica y Social:
#' \itemize{
#'   \item \code{\link{cpv_censo}}: todas las bases de datos de los Censos de Población y Vivienda de 1990 a 2020 (ITER, AGEB y manzana, muestra, localidades y entorno urbano) en una sola función.
#'   \item \code{\link{cpv_conteo}}: bases de datos de los Conteos de Población y Vivienda de 1995 y 2005 (ITER, muestra y viviendas) en una sola función.
#'   \item \code{\link{cpv_intercensal}}: bases de datos de las Encuestas Intercensales de 2015 y 2025 (muestra y, en 2025, principales resultados por localidad de 50,000 y más habitantes) en una sola función.
#'   \item \code{\link{enigh_tradicional}}: Encuesta Nacional de Ingresos y Gastos de los Hogares, serie tradicional, de 1984 a 2014, por tabla.
#'   \item \code{\link{enigh_nc}}: Encuesta Nacional de Ingresos y Gastos de los Hogares, Nueva construcción, de 2008 a 2014, por tabla.
#'   \item \code{\link{enigh_ns}}: Encuesta Nacional de Ingresos y Gastos de los Hogares, Nueva serie, de 2016 a 2024, por tabla y por entidad federativa.
#'   \item \code{\link{enoe}}: Encuesta Nacional de Ocupación y Empleo, de 2005 a 2026, por trimestre.
#'   \item \code{\link{etoe}}: Encuesta Telefónica de Ocupación y Empleo, de abril, mayo y junio de 2020, por mes.
#' }
#'
#' Información Económica:
#' \itemize{
#'   \item \code{\link{ce}}: Censos Económicos, de 2004 a 2024, por entidad, municipio, actividad económica y estrato de personal ocupado.
#' }
#'
#' Información Geográfica, Medio Ambiente, Ordenamiento Territorial y Urbano:
#' \itemize{
#'   \item \code{\link{sig_mg}}: Marco Geoestadístico, de 1995 a 2026, por edición, capa y entidad.
#'   \item \code{\link{sig_rnc}}: Red Nacional de Caminos, de 2014 a 2026, por capa.
#'   \item \code{\link{sig_usyv}}: Información de la Carta de Uso del Suelo y Vegetación a escala 1:250 000, de la serie I (1985) a la serie VIII (2023), por capa.
#' }
#'
#' Información de Gobierno, Seguridad Pública e Impartición de Justicia:
#' \itemize{
#'   \item \code{\link{cngmd}}: Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México, de 2011 a 2025, por módulo y tema.
#'   \item \code{\link{cndhf}}: Censo Nacional de Derechos Humanos Federal, de 2017 a 2025, por módulo y tema.
#'   \item \code{\link{cntaippdpf}}: Censo Nacional de Transparencia, Acceso a la Información Pública y Protección de Datos Personales Federal, de 2016 a 2023, por módulo y tema.
#' }
#'
#' @section Opciones de descarga:
#'
#' Las funciones de descarga comparten cinco opciones, que se cambian con \code{options()}:
#' \itemize{
#'   \item \code{importinegi.intentos}: número de intentos por descarga (por omisión, 3).
#'   \item \code{importinegi.espera}: segundos de espera antes del segundo intento; la espera se duplica en cada intento siguiente (por omisión, 2).
#'   \item \code{importinegi.timeout}: tiempo máximo de cada descarga, en segundos (por omisión, 7200).
#'   \item \code{importinegi.cache}: con \code{TRUE}, las descargas se guardan en una carpeta y las siguientes llamadas, en esa sesión o en otra, usan esa copia (por omisión, \code{FALSE}).
#'   \item \code{importinegi.cache_dir}: carpeta de la copia local (por omisión, \code{tools::R_user_dir("importinegi", which = "cache")}).
#' }
#' Por ejemplo, \code{options(importinegi.timeout = 14400)} amplía a cuatro horas el tiempo máximo de cada descarga. La copia local no se actualiza sola: para descargar de nuevo un archivo, se borra de esa carpeta. La guía general, \code{vignette("importinegi")}, lo explica en la sección de configuración de la sesión.
#'
#' @section Paquetes opcionales:
#'
#' Las funciones \code{\link{sig_mg}}, \code{\link{sig_rnc}} y \code{\link{sig_usyv}} requieren el paquete \code{sf}, que no se instala junto con \code{importinegi}. Se instala con \code{install.packages("sf")}. La base \code{"resultados"} de \code{\link{cpv_intercensal}} requiere el paquete \code{readxl}, que se instala con \code{install.packages("readxl")}.
#'
#' @section Guía de uso:
#'
#' La guía general del paquete, \code{vignette("importinegi")}, explica la configuración de la sesión y la sintaxis de las funciones. Cada familia de proyectos tiene su propia viñeta, con ejemplos: \code{vignette("censo-poblacion-vivienda")}, \code{vignette("enigh")}, \code{vignette("enoe-etoe")}, \code{vignette("censos-economicos")}, \code{vignette("capas-geograficas")} y \code{vignette("censos-gobierno")}.
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
## usethis namespace: end
NULL

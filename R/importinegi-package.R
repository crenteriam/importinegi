#' @section Funciones:
#'
#' Catálogo y documentación de los proyectos estadísticos:
#' \itemize{
#'   \item \code{\link{catalogo_inegi}}: catálogo de proyectos de la Red Nacional de Metadatos del INEGI y acceso a la ficha de cada proyecto.
#'   \item \code{\link{bases_importinegi}}: bases de datos que se pueden descargar con el paquete, por proyecto y año, con su cobertura y su tamaño. La lista se actualiza sin instalar otra versión del paquete.
#' }
#'
#' Información Demográfica y Social:
#' \itemize{
#'   \item \code{\link{cpv_censo}}: todas las bases de datos de los Censos de Población y Vivienda desde 1990 (ITER, AGEB y manzana, muestra, localidades y entorno urbano) en una sola función.
#'   \item \code{\link{cpv_conteo}}: bases de datos de los Conteos de Población y Vivienda de 1995 y 2005 (ITER, muestra y viviendas) en una sola función.
#'   \item \code{\link{cpv_intercensal}}: bases de datos de las Encuestas Intercensales desde 2015 (muestra y, desde 2025, principales resultados por localidad de 50,000 y más habitantes) en una sola función.
#'   \item \code{\link{enadid}}: Encuesta Nacional de la Dinámica Demográfica, desde 1992, por tabla.
#'   \item \code{\link{enasem}}: Encuesta Nacional sobre Salud y Envejecimiento en México, desde 2018, por tabla.
#'   \item \code{\link{enif}}: Encuesta Nacional de Inclusión Financiera, desde 2012, por tabla.
#'   \item \code{\link{enigh_tradicional}}: Encuesta Nacional de Ingresos y Gastos de los Hogares, serie tradicional, de 1984 a 2014, por tabla.
#'   \item \code{\link{enigh_nc}}: Encuesta Nacional de Ingresos y Gastos de los Hogares, Nueva construcción, de 2008 a 2014, por tabla.
#'   \item \code{\link{enigh_ns}}: Encuesta Nacional de Ingresos y Gastos de los Hogares, Nueva serie, desde 2016, por tabla y por entidad federativa.
#'   \item \code{\link{enoe}}: Encuesta Nacional de Ocupación y Empleo, desde 2005, por trimestre.
#'   \item \code{\link{etoe}}: Encuesta Telefónica de Ocupación y Empleo, de abril, mayo y junio de 2020, por mes.
#'   \item \code{\link{enut}}: Encuesta Nacional sobre Uso del Tiempo, desde 2002, por tabla.
#' }
#'
#' Información Económica:
#' \itemize{
#'   \item \code{\link{ca}}: Censo Agropecuario, desde 2007, por tabla, entidad y municipio.
#'   \item \code{\link{ce}}: Censos Económicos, desde 2004, por entidad, municipio, actividad económica y estrato de personal ocupado.
#'   \item \code{\link{denue_tablas}} y \code{\link{denue_mapas}}: Directorio Estadístico Nacional de Unidades Económicas, desde 2010, por edición, entidad y actividad económica, como tabla y como capa de puntos.
#'   \item \code{\link{ena}}: Encuesta Nacional Agropecuaria, desde 2012, por tabla y entidad.
#'   \item \code{\link{enaproce}}: Encuesta Nacional sobre Productividad y Competitividad de las Micro, Pequeñas y Medianas Empresas, desde 2015, por tabla, tamaño, sector y entidad.
#'   \item \code{\link{endutih}}: Encuesta Nacional sobre Disponibilidad y Uso de Tecnologías de la Información en los Hogares, desde 2015, por tabla.
#' }
#'
#' Información Geográfica, Medio Ambiente, Ordenamiento Territorial y Urbano:
#' \itemize{
#'   \item \code{\link{sig_cem}}: Continuo de Elevaciones Mexicano, desde la versión 3.0 (2013), por entidad y resolución.
#'   \item \code{\link{sig_dcah}}: Delimitación de Colonias y otros Asentamientos Humanos, desde 2023, por entidad.
#'   \item \code{\link{sig_geol}}: Geología y Fisiografía (provincias fisiográficas, rocas, fallas, minas, sismos y otros fenómenos geológicos), por capa.
#'   \item \code{\link{sig_mg}}: Marco Geoestadístico, desde 1995, por edición, capa y entidad.
#'   \item \code{\link{sig_rnc}}: Red Nacional de Caminos, desde 2014, por capa.
#'   \item \code{\link{sig_suelos}}: Suelos a escala 1:250 000 (polígonos, perfiles y erosión), desde la serie I (1980), por capa.
#'   \item \code{\link{sig_topo}}: Topografía Base a escala 1:50 000 y 1:250 000 (relieve, agua, vías, localidades y servicios), desde 2023, por capa.
#'   \item \code{\link{sig_usyv}}: Información de la Carta de Uso del Suelo y Vegetación a escala 1:250 000, desde la serie I (1985), por capa.
#' }
#'
#' Información de Gobierno, Seguridad Pública e Impartición de Justicia:
#' \itemize{
#'   \item \code{\link{cngmd}}: Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México, desde 2011, por módulo y tema.
#'   \item \code{\link{cnge}}: Censo Nacional de Gobiernos Estatales, desde 2021, por módulo y tema.
#'   \item \code{\link{cngspspe}}: Censo Nacional de Gobierno, Seguridad Pública y Sistema Penitenciario Estatales, de 2011 a 2020, por módulo y tema.
#'   \item \code{\link{cngf}}: Censo Nacional de Gobierno Federal, desde 2017, por módulo y tema.
#'   \item \code{\link{cnije}}: Censo Nacional de Impartición de Justicia Estatal, desde 2011, por módulo y tema.
#'   \item \code{\link{cndhf}}: Censo Nacional de Derechos Humanos Federal, desde 2017, por módulo y tema.
#'   \item \code{\link{cndhe}}: Censo Nacional de Derechos Humanos Estatal, desde 2017, por módulo y tema.
#'   \item \code{\link{cntaippdpf}}: Censo Nacional de Transparencia, Acceso a la Información Pública y Protección de Datos Personales Federal, de 2016 a 2023, por módulo y tema.
#'   \item \code{\link{cntaippdpe}}: Censo Nacional de Transparencia, Acceso a la Información Pública y Protección de Datos Personales Estatal, desde 2016, por módulo y tema.
#' }
#'
#' @section Registro de bases de datos:
#'
#' Las ediciones de cada proyecto y la dirección de sus archivos están en un registro que se publica en el repositorio del paquete en GitHub y que se actualiza por separado del paquete. Cuando el INEGI publica una edición nueva o cambia la dirección de un archivo, se actualiza el registro, y los datos se pueden descargar sin instalar otra versión del paquete. \code{\link{bases_importinegi}} muestra lo que contiene el registro, que es lo que se puede descargar. Otra versión del paquete solo es necesaria para descargar un proyecto nuevo o una edición cuyos archivos cambian de forma; en ese caso, un mensaje dice qué versión se necesita.
#'
#' El paquete consulta el registro en línea la primera vez que hace falta, una vez al día como máximo. Si no lo puede consultar, lo avisa y usa la última copia consultada o, si no la hay, la que trae el paquete. La última copia es un archivo de unos 270 KB, que se guarda en la carpeta que R asigna al paquete (\code{tools::R_user_dir("importinegi", which = "cache")}). Con \code{options(importinegi.registro = "paquete")}, las funciones usan solo la copia que trae el paquete, sin consultar el registro en línea, y la lista de bases de datos no cambia mientras no se instale otra versión. Por omisión, la opción vale \code{"github"}.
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
#' Las funciones \code{\link{denue_mapas}}, \code{\link{sig_dcah}}, \code{\link{sig_geol}}, \code{\link{sig_mg}}, \code{\link{sig_rnc}}, \code{\link{sig_suelos}}, \code{\link{sig_topo}} y \code{\link{sig_usyv}} requieren el paquete \code{sf}, que no se instala junto con \code{importinegi}. Se instala con \code{install.packages("sf")}. La función \code{\link{sig_cem}} requiere el paquete \code{terra}, que se instala con \code{install.packages("terra")}. La función \code{\link{enaproce}}, la base \code{"resultados"} de \code{\link{cpv_intercensal}} y varias tablas de \code{\link{ca}} y \code{\link{ena}} requieren el paquete \code{readxl}, que se instala con \code{install.packages("readxl")}.
#'
#' @section Guía de uso:
#'
#' La guía general del paquete, \code{vignette("importinegi")}, explica la configuración de la sesión, la sintaxis de las funciones y el registro de bases de datos. Cada familia de proyectos tiene su propia viñeta, con ejemplos: \code{vignette("censo-poblacion-vivienda")}, \code{vignette("enadid")}, \code{vignette("enasem")}, \code{vignette("enif")}, \code{vignette("enigh")}, \code{vignette("enoe-etoe")}, \code{vignette("enut")}, \code{vignette("censo-agropecuario")}, \code{vignette("censos-economicos")}, \code{vignette("denue")}, \code{vignette("encuesta-agropecuaria")}, \code{vignette("enaproce")}, \code{vignette("endutih")}, \code{vignette("capas-geograficas")} y \code{vignette("censos-gobierno")}.
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
## usethis namespace: end
NULL

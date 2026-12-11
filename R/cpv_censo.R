#' Censo de Poblacion y Vivienda
#'
#' Descarga las bases de datos de los Censos de Poblacion y Vivienda de 1990, 2000, 2010 y 2020 y las devuelve como data.frame.
#'
#' El Censo de Poblacion y Vivienda se levanta cada diez años y enumera a toda la poblacion del pais y sus viviendas. Una sola funcion da acceso a todas las bases de datos de cada censo. El argumento \code{base} elige cual:
#' \describe{
#'   \item{\code{"iter"}}{Principales resultados por localidad (ITER). Censos de 1990, 2000, 2010 y 2020. Tiene archivo nacional.}
#'   \item{\code{"ageb"}}{Principales resultados por AGEB y manzana urbana. Censos de 2010 y 2020. Se publica por entidad.}
#'   \item{\code{"muestra"}}{Microdatos de la muestra censal. Censos de 1990, 2000, 2010 y 2020. Desde 2000, la muestra esta formada por las viviendas que respondieron el cuestionario ampliado. En 1990 no hubo cuestionario ampliado: la muestra es un extracto del 10 por ciento de las viviendas particulares, tomado del archivo completo del censo. Se publica por entidad (el archivo nacional de 2020 no se usa: R no puede descomprimirlo).}
#'   \item{\code{"localidades"}}{Resultados sobre las caracteristicas de las localidades pequeñas (con menos de 5 mil habitantes en 2010 y de 2,500 en 2020). Censos de 2010 y 2020. Tiene archivo nacional.}
#'   \item{\code{"entorno"}}{Resultados sobre infraestructura y caracteristicas del entorno urbano, por manzana. Censos de 2010 y 2020. Se publica por entidad; en 2020 tambien hay archivo nacional y una segunda tabla, por vialidad (ver el argumento \code{tabla}).}
#' }
#'
#' Los Conteos de Poblacion y Vivienda (1995 y 2005) se descargan con \code{\link{cpv_conteo}} y las Encuestas Intercensales (2015 y 2025), con \code{\link{cpv_intercensal}}.
#'
#' La funcion toma la direccion de cada archivo del registro de archivos del INEGI que se distribuye con el paquete, descarga los archivos en una carpeta temporal y los lee. Hasta 2010 lee los archivos en formato DBF; en 2020, en formato CSV. Requiere conexion a internet.
#'
#' Algunas descargas son grandes. Antes de descargar varios archivos, la funcion indica cuanto pesan en total. Por ejemplo, la muestra del Censo 2010 de las 32 entidades pesa cerca de 350 MB. El tamaño de cada base se puede consultar antes con \code{\link{bases_importinegi}}.
#'
#' @section Entidades federativas:
#' Con varias entidades, la funcion descarga el archivo de cada una y los combina en una sola tabla. Con \code{"nacional"}, descarga el archivo nacional o, si el INEGI publica la base solo por entidad, las 32 entidades. Si no se indica \code{estado} en la muestra, en el entorno urbano o en una base que se publica solo por entidad, descarga Aguascalientes y avisa cuanto pesaria la descarga de todo el pais.
#'
#' @section Niveles de agregacion:
#' Las bases \code{"iter"} y \code{"ageb"} mezclan filas de detalle con filas de totales. El INEGI identifica los totales con claves en ceros: municipio \code{"000"} para el total de la entidad, localidad \code{"0000"} para el total del municipio, AGEB \code{"0000"} para el total de la localidad urbana y manzana \code{"000"} para el total del AGEB. El argumento \code{nivel} elige que filas se conservan; por omision, solo las de mayor detalle (localidades en \code{"iter"}, manzanas en \code{"ageb"}).
#'
#' En el ITER, las filas con clave de localidad \code{"9998"} y \code{"9999"} son agregados de las localidades de una y de dos viviendas. No son localidades, asi que solo se incluyen con \code{nivel = "todos"}.
#'
#' @section Como unir las tablas:
#' En la muestra de 2010 y de 2020, la columna \code{ID_VIV} identifica a cada vivienda en las tres tablas: con ella se unen las personas y los migrantes con su vivienda. En la de 2000 no hay un identificador unico: la vivienda y el hogar se identifican con \code{ENT}, \code{MUN}, \code{LOC}, \code{NUMVIV} y \code{NUMHOG}. La muestra de 1990 se publica en una sola tabla, con una fila por persona y las caracteristicas de su vivienda.
#'
#' @section Ponderadores:
#' En la muestra de 2000, 2010 y 2020, cada registro trae su factor de expansion (\code{FACTOR}), que indica cuantas personas o viviendas representa; las estimaciones deben usarlo. Las variables del diseño muestral (\code{ESTRATO} y \code{UPM}) sirven para calcular su precision. La muestra de 1990 no trae factor de expansion: como se tomo 1 de cada 10 viviendas, cada vivienda de la muestra representa a 10 viviendas y cada persona, a 10 personas.
#'
#' @section Contenido de las tablas:
#' Las columnas conservan los nombres que les da el INEGI, en mayusculas. Las claves geograficas (entidad, municipio, localidad, AGEB y manzana) son texto y conservan los ceros a la izquierda (\code{"09"}, \code{"001"}). Las columnas que solo contienen numeros se convierten a numero, salvo las que tienen valores con ceros a la izquierda (\code{"0020"}), que se conservan como texto porque suelen ser codigos. En la muestra, esas columnas tambien se convierten a numero (la edad \code{"008"} pasa a ser \code{8}), salvo los identificadores (de vivienda o persona) y las variables del diseño muestral. Una columna puede ser numero con una entidad y texto con otra: conviene pedir en una sola llamada las entidades que se van a combinar.
#'
#' Las coordenadas (\code{LONGITUD} y \code{LATITUD}) se conservan como texto, porque el INEGI las escribe en grados, minutos y segundos: sin separadores hasta 2010 y con simbolos en 2020. La altitud (\code{ALTITUD}) siempre se devuelve como numero: \code{"0020"} pasa a ser \code{20} y \code{"00-2"}, \code{-2}. El ITER de 1990 no trae altitud ni coordenadas.
#'
#' En las bases \code{"iter"}, \code{"ageb"} y \code{"localidades"}, los datos que el INEGI reserva por confidencialidad (\code{"*"}) o no puede calcular (\code{"N/A"}, en 2020) se convierten en \code{NA}; en \code{"localidades"}, tambien \code{"NA"} (no aplica). Se conservan como texto \code{"NE"} (no especificado), \code{"NDAI"} (no disponible por ausencia de informante) y \code{"N/D"} (no disponible). Con \code{"N/D"}, casi todos los indicadores son texto. Tambien se convierte en \code{NA} el texto \code{"NULL"}.
#'
#' @param year Año del censo en formato numerico. Es obligatorio. Los años disponibles son 1990, 2000, 2010 y 2020.
#' @param base Base de datos que se descarga: \code{"iter"} (por omision), \code{"ageb"}, \code{"muestra"}, \code{"localidades"} o \code{"entorno"}. No todas las bases existen para todos los censos (ver Detalles).
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de Mexico"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayusculas ni acentos, y varias entidades a la vez. \code{"nacional"} devuelve la base de todo el pais. Por omision, \code{"nacional"} en las bases con archivo nacional y \code{"Aguascalientes"} en la muestra, en el entorno urbano y en las bases que se publican solo por entidad.
#' @param tabla Solo para las bases que se publican en varias tablas. En \code{base = "muestra"}: \code{"personas"} (por omision), \code{"viviendas"} o \code{"migrantes"}; la muestra de 1990 se publica en una sola tabla y no usa este argumento. En \code{base = "entorno"} del Censo 2020: \code{"manzanas"} (por omision) o \code{"vialidades"}.
#' @param nivel Solo para las bases \code{"iter"} y \code{"ageb"}: niveles de agregacion que se conservan. En \code{"iter"}: \code{"nacional"}, \code{"entidad"}, \code{"municipio"} y \code{"localidad"}; en \code{"ageb"}: \code{"entidad"}, \code{"municipio"}, \code{"localidad"}, \code{"ageb"} y \code{"manzana"}. Acepta varios niveles, o \code{"todos"} para conservar todas las filas. Por omision, el nivel de mayor detalle.
#'
#' @examples
#'
#' # Bases de datos disponibles, con sus años y su tamaño.
#' bases_importinegi("cpv_censo")
#'
#' # Principales resultados por localidad (ITER) del Censo 2010, todo el pais.
#' \dontrun{iter <- cpv_censo(2010)}
#'
#' # ITER de Colima: solo los totales de la entidad y de sus municipios.
#' \dontrun{colima <- cpv_censo(2010, estado = "Colima", nivel = c("entidad", "municipio"))}
#'
#' # Resultados por manzana urbana de Jalisco.
#' \dontrun{manzanas <- cpv_censo(2010, base = "ageb", estado = "Jalisco")}
#'
#' # Viviendas de la muestra del Censo 2010 en dos entidades.
#' \dontrun{
#' viviendas <- cpv_censo(2010, base = "muestra", estado = c("Colima", "Nayarit"),
#'                    tabla = "viviendas")
#' }
#'
#' # Resultados sobre las localidades pequeñas del Censo 2020, todo el pais.
#' \dontrun{localidades <- cpv_censo(2020, base = "localidades")}
#'
#' # Estima la poblacion de Colima con la muestra del Censo 2020.
#' \dontrun{
#' personas <- cpv_censo(2020, base = "muestra", estado = "Colima")
#' sum(personas$FACTOR)
#' }
#'
#' # Direccion de los archivos que se descargaron.
#' \dontrun{attr(iter, "fuente")}
#'
#' @return Data.frame con la base de datos solicitada. El atributo \code{"fuente"} contiene la direccion de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, que bases existen para cada censo y cuanto pesan. \code{\link{cpv_conteo}} e \code{\link{cpv_intercensal}} para los Conteos de Poblacion y Vivienda y las Encuestas Intercensales. \code{\link{catalogo_inegi}} para consultar la documentacion de cada censo en la Red Nacional de Metadatos (por ejemplo, \code{catalogo_inegi(buscar = "censo de poblacion")}). La viñeta del paquete, \code{vignette("importinegi")}, explica la funcion con mas ejemplos.
#' @export

cpv_censo <- function(year, base = "iter", estado = NULL, tabla = NULL, nivel = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  poblacion_obtener("censo", year, base, estado, tabla, nivel)
}

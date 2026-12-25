#' Encuesta Telefónica de Ocupación y Empleo (ETOE)
#'
#' Descarga los microdatos de un mes de la Encuesta Telefónica de Ocupación y Empleo (ETOE), que el INEGI levantó en abril, mayo y junio de 2020, y devuelve sus tablas por separado o integradas en una sola.
#'
#' La ETOE es un proyecto estadístico de encuestas en hogares especializado en información sobre el mercado laboral. El INEGI la levantó en abril, mayo y junio de 2020, cuando suspendió las entrevistas en las viviendas de la Encuesta Nacional de Ocupación y Empleo (ENOE) por la emergencia sanitaria de COVID-19. La ETOE provee información mensual sobre la fuerza laboral, la ocupación, subocupación y desocupación de los miembros del hogar encuestado, y cubre el segundo trimestre de 2020, que la ENOE no tiene (ver \code{\link{enoe}}).
#'
#' La ETOE usa el mismo diseño conceptual y el mismo cuestionario básico de ocupación y empleo que la ENOE. En abril y mayo, su muestra es una parte de las viviendas de la ENOE del primer trimestre de 2020 que tenían teléfono; en junio se agregaron entrevistas en las viviendas. El INEGI presenta la ETOE con alcance nacional y advierte que sus cifras no son estrictamente comparables con las de la ENOE. \code{bases_importinegi("etoe")} lista los archivos disponibles sin descargar nada.
#'
#' Cada mes se publica en las cinco tablas de la ENOE, que se eligen con el argumento \code{tabla}: \code{"viv"} (vivienda), \code{"hog"} (hogar), \code{"sdem"} (sociodemográfico, una fila por residente), y \code{"coe1"} y \code{"coe2"} (cuestionario básico de ocupación y empleo, una fila por residente de 12 años o más). La ayuda de \code{\link{enoe}} las describe.
#'
#' La función toma la dirección del archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo nacional del mes (de 2 a 3 MB) en una carpeta temporal y lee las tablas en formato DBF. La muestra es pequeña para hacer estimaciones por entidad: en algunas entidades tiene unas decenas de viviendas por mes. Requiere conexión a internet.
#'
#' @section Cómo unir las tablas:
#' Las tablas de un mes se unen como las de la ENOE hasta el primer trimestre de 2020: con las columnas que identifican a la vivienda (\code{CD_A}, \code{ENT}, \code{CON} y \code{V_SEL}), al hogar (las de la vivienda, \code{N_HOG} y \code{H_MUD}) y al residente (las del hogar y \code{N_REN}). Son las mismas en los tres meses y en las dos versiones de los ponderadores. El atributo \code{"llave"} del resultado indica las columnas que identifican cada fila.
#'
#' Con \code{integrar = TRUE}, la función hace esa unión con las reglas de \code{\link{enoe}}, que su ayuda explica, y devuelve una sola tabla, con una fila por residente. Los hogares sin residentes, que son hogares que no se entrevistaron (entre 5 mil y 6.3 mil en cada mes), se agregan al final, con \code{NA} en las columnas de los residentes.
#'
#' @section Ponderadores:
#' El INEGI publica cada mes en dos versiones, que tienen las mismas filas y difieren en los ponderadores. La versión se elige con el argumento \code{poblacion}:
#' \describe{
#'   \item{\code{"cpv2020"}}{Ponderadores calculados con la estimación de población del INEGI con base en el Censo de Población y Vivienda 2020. Se llaman \code{FAC_NP}, \code{FAC32_NP} y \code{FAC39_NP}. Es la versión más reciente y la que se descarga por omisión.}
#'   \item{\code{"conapo"}}{Ponderadores calculados con las proyecciones de población del CONAPO. Se llaman \code{FAC}, \code{FAC32} y \code{FAC39}. Es la versión que el INEGI publicó en 2020: con ella se reproducen las cifras de los boletines de ese año.}
#' }
#'
#' El ponderador indica cuántas personas, hogares o viviendas representa cada fila de la muestra, y las estimaciones deben usarlo. Cada tabla tiene tres. \code{FAC_NP} (o \code{FAC}) sirve para las estimaciones nacionales. \code{FAC32_NP} y \code{FAC39_NP} (o \code{FAC32} y \code{FAC39}) sirven para las estimaciones del agregado de 32 y de 39 ciudades, y valen cero en las filas que no son de esas ciudades. Las cifras nacionales que publica el INEGI se reproducen con el ponderador de la tabla \code{"sdem"} y los criterios que explica la ayuda de \code{\link{enoe}}.
#'
#' Como en \code{\link{enoe}}, la tabla integrada mantiene los ponderadores del residente, del hogar y de la vivienda: los del residente conservan su nombre y los del hogar y los de la vivienda llevan el sufijo de su tabla (por ejemplo, \code{FAC_NP_HOG} y \code{FAC_NP_VIV}).
#'
#' @section Contenido de las tablas:
#' Salvo por los ponderadores, las tablas de abril y mayo tienen las mismas columnas que las de la ENOE del cuarto trimestre de 2019, con los mismos nombres y tipos. Las de junio tienen además \code{NUPM} (número consecutivo de la unidad primaria de muestreo) y, en la versión \code{"cpv2020"}, \code{TIPO}, que distingue las entrevistas en la vivienda (\code{"1"}) de las telefónicas (\code{"2"}). La columna \code{EST_D} es número en abril y mayo, y texto en junio. La columna \code{T_LOC} (tamaño de localidad) está en blanco en los tres meses.
#'
#' Como en \code{\link{enoe}}, los nombres de las columnas son los del INEGI, en mayúsculas, las columnas conservan el tipo que les da el INEGI y los datos que deja en blanco se devuelven como \code{NA}.
#'
#' Ninguna columna indica el mes: \code{PER} vale \code{"220"} (segundo trimestre de 2020) en los tres meses. Para apilar varios meses hay que agregar antes una columna con el mes (la viñeta \code{vignette("enoe-etoe")} tiene un ejemplo); para apilar junio con abril o mayo hay que igualar además sus columnas, porque las de junio no son las mismas. La muestra es un panel: cuatro de cada cinco viviendas están en los tres meses, así que al apilar los meses, las mismas viviendas, hogares y residentes aparecen varias veces.
#'
#' @param year Año del levantamiento de la encuesta en formato numérico. Es obligatorio. El único año disponible es 2020.
#' @param mes Mes del levantamiento en formato alfanumérico. Es obligatorio. Las opciones son: \code{"abril"}, \code{"mayo"} y \code{"junio"}; también se acepta el número del mes, de 4 a 6.
#' @param integrar \code{FALSE}: devuelve por separado, en una lista, las tablas del mes. \code{TRUE}: las integra en una sola tabla, con una fila por residente. Por omisión, \code{FALSE}.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional, conserva las filas de las entidades indicadas y avisa que la encuesta tiene alcance nacional. Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven: \code{"viv"} (vivienda), \code{"hog"} (hogar), \code{"sdem"} (sociodemográfico), \code{"coe1"} y \code{"coe2"} (cuestionario de ocupación y empleo, primera y segunda parte). Por omisión, las cinco.
#' @param poblacion Versión de los ponderadores: \code{"cpv2020"} (estimación de población con base en el Censo de Población y Vivienda 2020) o \code{"conapo"} (proyecciones de población del CONAPO). Por omisión, \code{"cpv2020"} (ver la sección Ponderadores).
#'
#' @examples
#'
#' # Consulta los meses disponibles, sin descargar nada
#' meses = bases_importinegi("etoe")
#'
#' \dontrun{
#' # Descarga las cinco tablas de la ETOE de abril de 2020, en una lista
#' tablas = etoe(year = 2020, mes = "abril")
#'
#' # Descarga dos tablas de mayo de 2020 y extrae una
#' tablas = etoe(year = 2020, mes = "mayo", tabla = c("sdem", "coe1"))
#' coe1 = tablas$coe1
#'
#' # Descarga las tablas de junio de 2020, integradas en una sola
#' integrada = etoe(year = 2020, mes = "junio", integrar = TRUE)
#'
#' # Descarga la tabla sociodemográfica de mayo de 2020,
#' # con los ponderadores de las proyecciones de población del CONAPO
#' mayo.conapo = etoe(year = 2020, mes = "mayo", tabla = "sdem", poblacion = "conapo")
#'
#' # Consulta la dirección del archivo descargado
#' attr(mayo.conapo, "fuente")
#' }
#' @return Con \code{integrar = FALSE}, una lista con las cinco tablas en formato data.frame, con los nombres \code{coe1}, \code{coe2}, \code{hog}, \code{sdem} y \code{viv}. Si en \code{tabla} se indica una sola tabla, un data.frame; si se indican varias, una lista con esas tablas, en el orden indicado. Con \code{integrar = TRUE}, un data.frame. El resultado tiene los atributos \code{"fuente"} y \code{"llave"}.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los meses disponibles y cuánto pesan. \code{\link{enoe}} para la Encuesta Nacional de Ocupación y Empleo, con la que comparte tablas, llaves y reglas de integración. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("enoe-etoe")} explica la función con ejemplos.
#' @export

etoe <- function(year, mes, integrar = FALSE, estado = NULL, tabla = NULL, poblacion = "cpv2020") {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(mes)) {
    mes <- NULL
  }
  etoe_obtener(year, mes, integrar, tabla, estado, poblacion)
}

# Encuesta Telefonica de Ocupacion y Empleo -------------------------------------
#
# El INEGI publica un zip por mes (abril, mayo y junio de 2020) y por version
# de los ponderadores: seis zip de 2.2 a 2.9 MB, con las mismas cinco tablas en
# DBF que la ENOE. La forma de los archivos se reviso el 27 de noviembre de
# 2026 en las 30 tablas, leidas completas:
#
#   - Columnas: las de la ENOE de 2019-T4 (estructura de 2005-T1 a 2020-T1,
#     cuestionario basico), mas dos ponderadores de ciudades. En junio, ademas,
#     NUPM y, en la version del Censo 2020, TIPO; EST_D es numero en abril y
#     mayo, y texto en junio. T_LOC esta en blanco y PER vale "220" en los tres
#     meses: ninguna columna indica el mes.
#   - Ponderadores: FAC, FAC32 y FAC39 en la version de las proyecciones del
#     CONAPO; FAC_NP, FAC32_NP y FAC39_NP en la de la estimacion de poblacion
#     con base en el Censo 2020. Las dos versiones de un mes tienen las mismas
#     filas, en el mismo orden.
#   - Llave: la de la ENOE hasta 2020-T1 (CD_A, ENT, CON y V_SEL; el hogar
#     agrega N_HOG y H_MUD, y la persona, N_REN) identifica cada fila de las 30
#     tablas. En junio no hace falta TIPO: la llave es la misma en los seis
#     archivos y TIPO se trata como cualquier otra columna.
#   - Nombres de los archivos: COE1T0420.dbf, con la extension en mayusculas o
#     en minusculas; en mayo de la version del Censo 2020, dentro de una
#     carpeta; en junio de esa version, coe1n0620.dbf. Ningun zip trae notas.
#
# La pagina de la encuesta esta en la seccion de investigacion del sitio del
# INEGI (/investigacion/etoe/), no en la de programas.
#
# La lectura y la integracion de las tablas son las de enoe() (R/enoe.R). Aqui
# esta lo propio de la ETOE: los meses del registro, la validacion de los
# argumentos y las filas de bases_importinegi().

# Nombres de los meses, como los escribe el INEGI en las rutas de sus archivos.
etoe_nombres_mes <- function() {
  c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre",
    "noviembre", "diciembre")
}

# Versiones de los ponderadores, como se escriben en `poblacion`, con su
# descripcion. La primera es la que se descarga por omision.
etoe_versiones <- function() {
  c(
    cpv2020 = "estimaci\u00f3n de poblaci\u00f3n con base en el Censo de Poblaci\u00f3n y Vivienda 2020",
    conapo = "proyecciones de poblaci\u00f3n del CONAPO"
  )
}

# Varios textos en uno, para los mensajes: "abril, mayo y junio".
etoe_lista <- function(textos) {
  if (length(textos) < 2) {
    return(paste(textos))
  }
  paste(paste(utils::head(textos, -1), collapse = ", "), "y", utils::tail(textos, 1))
}

# Meses del registro -----------------------------------------------------------

# Archivos de la ETOE en el registro de archivos del paquete: una fila por mes
# y version de los ponderadores. El año, el mes y la version se leen de la ruta
# del archivo ("etoe_2020_abril" es la version de las proyecciones del CONAPO y
# "etoe_2020_abril_cpv2020", la de la estimacion con base en el Censo 2020).
etoe_meses <- function() {
  registro <- registro_inegi()
  patron <- "^/investigacion/etoe/microdatos/etoe_([0-9]{4})_([a-z]+)(_cpv2020)?$"
  propias <- registro$proyecto %in% "etoe" & registro$formato %in% "dbf" & grepl(patron, registro$ruta)
  filas <- registro[propias, , drop = FALSE]
  nombre <- sub(patron, "\\2", filas$ruta)
  meses <- data.frame(
    year = as.integer(sub(patron, "\\1", filas$ruta)),
    mes = match(nombre, etoe_nombres_mes()),
    nombre = nombre,
    poblacion = c("conapo", "cpv2020")[grepl("_cpv2020$", filas$ruta) + 1L],
    url = registro_url(filas),
    tamano = filas$tamano,
    bytes = filas$bytes,
    stringsAsFactors = FALSE
  )
  meses <- meses[!is.na(meses$mes), , drop = FALSE]
  orden <- order(meses$year, meses$mes, match(meses$poblacion, names(etoe_versiones())))
  meses <- meses[orden, , drop = FALSE]
  meses <- meses[!duplicated(meses[c("year", "mes", "poblacion")]), , drop = FALSE]
  rownames(meses) <- NULL
  meses
}

# Periodo de la encuesta para los mensajes: "abril, mayo y junio de 2020".
etoe_periodo <- function(meses) {
  paste(etoe_lista(unique(meses$nombre)), "de", etoe_lista(unique(meses$year)))
}

# Meses de la ETOE con la forma de bases_importinegi(): una fila por mes, para
# que cada fila de esa tabla siga siendo una combinacion distinta de proyecto,
# año y base. `base` es el mes como se escribe en etoe(); la descripcion indica
# las versiones de los ponderadores que tiene el registro, como se escriben en
# `poblacion`, y el tamaño es el del archivo de la primera, que es la que se
# descarga por omision.
etoe_bases <- function() {
  meses <- etoe_meses()
  grupo <- paste(meses$year, meses$mes)
  primera <- !duplicated(grupo)
  versiones <- vapply(grupo[primera], function(g) {
    etoe_lista(paste0("\"", meses$poblacion[grupo == g], "\""))
  }, character(1), USE.NAMES = FALSE)
  veces <- sum(primera)
  data.frame(
    proyecto = rep("etoe", veces),
    year = meses$year[primera],
    modulo = rep(NA_character_, veces),
    base = meses$nombre[primera],
    descripcion = paste0(rep("Versiones de los ponderadores (argumento poblacion): ", veces), versiones),
    tablas = rep(paste(enoe_tablas(), collapse = ", "), veces),
    cobertura = rep("nacional", veces),
    formato = rep("dbf", veces),
    tamano_mb = round(round(meses$bytes[primera]) / 1024^2, 1),
    stringsAsFactors = FALSE
  )
}

# Validacion de los argumentos -------------------------------------------------

etoe_validar_year <- function(year, meses) {
  disponibles <- " Sus archivos se consultan con bases_importinegi(\"etoe\")."
  validar_year(
    year, meses$year, "etoe",
    nota = paste0(
      "El INEGI solo levant\u00f3 la ETOE en ", etoe_periodo(meses),
      "; los dem\u00e1s periodos se descargan con enoe(), la Encuesta Nacional de Ocupaci\u00f3n y Empleo. "
    ),
    cierre = disponibles
  )
}

# El mes se acepta con su nombre ("abril"), con sus tres primeras letras
# ("abr") o con su numero (4), sin distinguir mayusculas. Devuelve el numero.
etoe_validar_mes <- function(mes, year, meses) {
  propios <- meses[meses$year == year, , drop = FALSE]
  opciones <- paste0(
    "Opciones: ", etoe_lista(paste0("\"", unique(propios$nombre), "\"")), ", o el n\u00famero del mes (",
    min(propios$mes), " a ", max(propios$mes), ")."
  )
  if (is.null(mes) || length(mes) != 1 || is.na(mes)) {
    detener("Falta indicar el mes en `mes` (un solo valor). ", opciones)
  }
  todos <- etoe_nombres_mes()
  texto <- tolower(trimws(as.character(mes)))
  numero <- if (grepl("^(0?[1-9]|1[0-2])$", texto)) {
    as.integer(texto)
  } else if (texto %in% todos) {
    match(texto, todos)
  } else {
    match(texto, substr(todos, 1, 3))
  }
  if (is.na(numero)) {
    detener("`mes = ", comillas(mes), "` no es un mes. ", opciones)
  }
  if (!numero %in% propios$mes) {
    detener(
      "La ETOE de ", todos[numero], " de ", year, " no existe: el INEGI solo la levant\u00f3 en ", etoe_periodo(meses),
      ". Los dem\u00e1s periodos se descargan con enoe(), la Encuesta Nacional de Ocupaci\u00f3n y Empleo."
    )
  }
  numero
}

etoe_validar_poblacion <- function(poblacion) {
  versiones <- etoe_versiones()
  opciones <- paste0(
    "Opciones: ", etoe_lista(paste0("\"", names(versiones), "\" (", versiones, ")")), "."
  )
  if (!is.character(poblacion) || length(poblacion) != 1 || is.na(poblacion)) {
    detener("`poblacion` debe ser la versi\u00f3n de los ponderadores (un solo valor). ", opciones)
  }
  texto <- tolower(trimws(poblacion))
  if (!texto %in% names(versiones)) {
    detener("`poblacion = ", comillas(poblacion), "` no es una versi\u00f3n de los ponderadores de la ETOE. ", opciones)
  }
  texto
}

# Archivo de un mes y una version de los ponderadores, segun el registro.
etoe_elegir <- function(year, mes, poblacion) {
  meses <- etoe_meses()
  if (nrow(meses) == 0) {
    detener("El registro de archivos del paquete no tiene los archivos de la ETOE.")
  }
  year <- etoe_validar_year(year, meses)
  mes <- etoe_validar_mes(mes, year, meses)
  poblacion <- etoe_validar_poblacion(poblacion)
  etiqueta <- paste(etoe_nombres_mes()[mes], "de", year)
  fila <- meses[meses$year == year & meses$mes == mes & meses$poblacion == poblacion, , drop = FALSE]
  if (nrow(fila) != 1) {
    detener(
      "El registro de archivos del paquete (", registro_generado(), ") no tiene la ETOE de ", etiqueta,
      " con los ponderadores \"", poblacion, "\". Los archivos disponibles se consultan con ",
      "bases_importinegi(\"etoe\")."
    )
  }
  list(year = year, mes = mes, etiqueta = etiqueta, poblacion = poblacion, url = fila$url, tamano = fila$tamano)
}

# Flujo de la funcion ----------------------------------------------------------

etoe_obtener <- function(year, mes, integrar, tabla, estado, poblacion) {
  elegido <- etoe_elegir(year, mes, poblacion)
  integrar <- enoe_validar_integrar(integrar)
  pedidas <- enoe_validar_tabla(tabla, encuesta = "ETOE")
  entidades <- enoe_entidades(estado)
  if (!is.null(entidades)) {
    avisar_archivo_nacional(paste("la ETOE de", elegido$etiqueta), entidades, elegido$tamano)
    message(
      "La ETOE tiene alcance nacional. Su muestra es peque\u00f1a para hacer estimaciones por entidad federativa: ",
      "en algunas entidades tiene unas decenas de viviendas por mes."
    )
  }

  zip <- inegi_descargar(elegido$url, tamano = elegido$tamano)
  if (!isTRUE(getOption("importinegi.cache", FALSE))) {
    on.exit(unlink(zip), add = TRUE)
  }
  # La llave de la ETOE no usa TIPO ni las demas columnas que la ENOE agrega
  # desde 2020-T3 (ver el comentario inicial)
  enoe_leer(zip, elegido$url, paste("de", elegido$etiqueta), pedidas, integrar, entidades,
            encuesta = "ETOE", adicionales = character())
}

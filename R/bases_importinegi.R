#' Bases de datos que descarga importinegi
#'
#' Devuelve una tabla con las bases de datos del INEGI que se pueden descargar con las funciones de este paquete, por proyecto estadístico y año. No descarga ningún archivo ni requiere conexión a internet.
#'
#' La tabla sale del registro de archivos del INEGI que se distribuye con el paquete, el mismo que usan las funciones de descarga para validar sus argumentos y encontrar la dirección de cada archivo. Por eso, lo que muestra esta función es lo que esas funciones pueden descargar (\code{\link{enoe}} busca, además, los trimestres posteriores al registro). El atributo \code{"registro"} de la tabla indica la fecha en que se generó el registro: los archivos que el INEGI publique después de esa fecha aparecerán al actualizar el paquete.
#'
#' La tabla incluye todos los proyectos que descarga el paquete: el Censo de Población y Vivienda (\code{\link{cpv_censo}}), el Conteo de Población y Vivienda (\code{\link{cpv_conteo}}), la Encuesta Intercensal (\code{\link{cpv_intercensal}}), las tres series de la Encuesta Nacional de Ingresos y Gastos de los Hogares (\code{\link{enigh_tradicional}}, \code{\link{enigh_nc}} y \code{\link{enigh_ns}}), la Encuesta Nacional de Ocupación y Empleo (\code{\link{enoe}}), la Encuesta Telefónica de Ocupación y Empleo (\code{\link{etoe}}), los Censos Económicos (\code{\link{ce}}), el Marco Geoestadístico (\code{\link{sig_mg}}), la Red Nacional de Caminos (\code{\link{sig_rnc}}), la Información de la Carta de Uso del Suelo y Vegetación (\code{\link{sig_usyv}}), el Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México (\code{\link{cngmd}}), el Censo Nacional de Derechos Humanos Federal (\code{\link{cndhf}}) y el Censo Nacional de Transparencia, Acceso a la Información Pública y Protección de Datos Personales Federal (\code{\link{cntaippdpf}}). Las filas de \code{"sig_mg"}, \code{"sig_rnc"} y \code{"sig_usyv"} no salen del registro de microdatos, sino de las listas de productos de esos tres proyectos del INEGI, que también se distribuyen con el paquete.
#'
#' A diferencia de \code{\link{catalogo_inegi}}, que consulta en línea todos los proyectos estadísticos que documenta el INEGI, esta función muestra solo lo que \code{importinegi} puede descargar.
#'
#' @param proyecto Proyecto o proyectos que se quieren consultar, con el nombre de la función que los descarga (por ejemplo, \code{"cpv_censo"} o \code{c("enoe", "etoe")}). También acepta una parte del nombre: \code{"enigh"} devuelve las tres series de la ENIGH. Por omisión, todos los proyectos.
#' @param year Año o años que se quieren consultar, en formato numérico. Por omisión, todos los años.
#'
#' @examples
#'
#' # Consulta todas las bases de datos que descarga el paquete
#' bases = bases_importinegi()
#' head(bases)
#'
#' # Consulta las bases de datos del Censo de Población y Vivienda 2020
#' bases_importinegi(proyecto = "cpv_censo", year = 2020)
#'
#' # Consulta los años en los que existe la base de resultados por AGEB y manzana urbana
#' censo = bases_importinegi("cpv_censo")
#' censo$year[censo$base == "ageb"]
#'
#' # Cuenta los temas de cada módulo del Censo Nacional de Gobiernos Municipales 2025
#' temas = bases_importinegi(proyecto = "cngmd", year = 2025)
#' table(temas$modulo)
#'
#' # Consulta las tablas de una edición de la serie tradicional de la ENIGH
#' ediciones = bases_importinegi(proyecto = "enigh_tradicional")
#' ediciones$tablas[ediciones$year == 2010]
#'
#' # Consulta los trimestres de la ENOE de 2020, con su edición y su cuestionario
#' bases_importinegi(proyecto = "enoe", year = 2020)
#'
#' # Consulta los meses de la ETOE, con las versiones de sus ponderadores
#' bases_importinegi(proyecto = "etoe")
#'
#' # Consulta las ediciones del Marco Geoestadístico y las capas de la edición de 2025
#' marco = bases_importinegi(proyecto = "sig_mg")
#' marco[, c("year", "base", "descripcion")]
#' marco$tablas[marco$year == 2025]
#'
#' # Consulta las capas de la edición de 2014 de la Red Nacional de Caminos
#' rnc = bases_importinegi(proyecto = "sig_rnc")
#' rnc$tablas[rnc$year == 2014]
#'
#' # Consulta la fecha del registro de archivos del que sale la tabla
#' attr(bases, "registro")
#'
#' @return \code{data.frame} con una fila por proyecto, año y base de datos (en \code{"cngmd"}, \code{"cndhf"} y \code{"cntaippdpf"}, una fila por edición y tema), y las siguientes columnas:
#' \describe{
#'   \item{\code{proyecto}}{Proyecto estadístico. Coincide con el nombre de la función que lo descarga (por ejemplo, \code{"cpv_censo"} se descarga con \code{cpv_censo()}).}
#'   \item{\code{year}}{Año del levantamiento.}
#'   \item{\code{modulo}}{Solo en \code{"cngmd"}, \code{"cndhf"} y \code{"cntaippdpf"}: módulo al que pertenece el tema, como se escribe en el argumento \code{modulo} de la función. En los demás proyectos, \code{NA}.}
#'   \item{\code{base}}{Nombre de la base de datos, como se escribe en el argumento \code{base} de la función. En \code{"cngmd"}, \code{"cndhf"} y \code{"cntaippdpf"}, nombre del archivo del tema, que se puede escribir en el argumento \code{tema}.}
#'   \item{\code{descripcion}}{Descripción de la base de datos. En \code{"cngmd"}, \code{"cndhf"} y \code{"cntaippdpf"}, título que el INEGI le da al tema, que también se puede escribir en el argumento \code{tema}.}
#'   \item{\code{tablas}}{Tablas de la base de datos, separadas por comas, cuando se publica en varias tablas. La primera es la que se descarga por omisión. Se eligen con el argumento \code{tabla} de la función de descarga. En las bases de una sola tabla, \code{NA}. En \code{"cngmd"}, \code{"cndhf"} y \code{"cntaippdpf"}, también \code{NA}: las tablas de un tema se conocen al descargarlo.}
#'   \item{\code{cobertura}}{\code{"nacional y por entidad"} si el INEGI publica un archivo nacional además de los archivos por entidad federativa, \code{"por entidad"} si solo publica archivos por entidad, o \code{"nacional"} si solo publica el archivo nacional.}
#'   \item{\code{formato}}{Formato de los archivos que lee el paquete (\code{"dbf"}, \code{"csv"}, \code{"xlsx"}, \code{"shp"} o \code{"gpkg"}).}
#'   \item{\code{tamano_mb}}{Tamaño de la descarga de todo el país, en megabytes: el archivo nacional si existe o, si no, la suma de los archivos de todas las entidades.}
#' }
#'
#' Las filas van por programa de información del INEGI, en el orden de su sitio, y dentro de cada programa, por proyecto en orden alfabético y por año. La tabla lleva el atributo \code{"registro"}, con la fecha en que se generó el registro de archivos.
#'
#' En \code{"enigh_tradicional"}, \code{"enigh_nc"} y \code{"enigh_ns"} hay una fila por edición: \code{base} vale \code{"microdatos"}, \code{tablas} lista las tablas que se pueden pedir con el argumento \code{tabla} de la función (la primera es la que se descarga por omisión) y \code{tamano_mb} es el peso de todos los archivos de la edición.
#'
#' En \code{"enoe"} hay una fila por trimestre: \code{base} es el trimestre, como se escribe en el argumento \code{trimestre} de la función (\code{"trim1"}); \code{descripcion} indica la edición de la encuesta y el cuestionario de ocupación y empleo que se aplicó (básico o ampliado), y \code{tablas} lista las cinco tablas del trimestre, que se descargan todas por omisión.
#'
#' En \code{"etoe"} hay una fila por mes: \code{base} es el mes, como se escribe en el argumento \code{mes} de la función (\code{"abril"}); \code{descripcion} indica las versiones de los ponderadores en que se publica el mes, como se escriben en el argumento \code{poblacion} (\code{"cpv2020"} y \code{"conapo"}); \code{tablas} lista las cinco tablas del mes, que se descargan todas por omisión, y \code{tamano_mb} es el tamaño del archivo de la versión que se descarga por omisión.
#'
#' En \code{"ce"} hay una fila por censo y edición: \code{base} es el clasificador de actividades de la edición, como se escribe en el argumento \code{scian} de la función (en cada censo, la primera es la que se descarga por omisión); \code{tablas} lista lo que se pide con el argumento \code{tabla}, y \code{tamano_mb} es el peso del archivo nacional, que trae solo los totales del país.
#'
#' En \code{"sig_mg"} hay una fila por edición del Marco Geoestadístico: \code{year} es el año de edición; \code{base} es la versión de la edición, como se escribe en el argumento \code{version} de la función (solo hace falta indicarla en los años que tienen varias ediciones); \code{tablas} lista las capas de la edición, que se piden con el argumento \code{capa}, y \code{tamano_mb} es el peso de todas las capas de la edición para todo el país.
#'
#' En \code{"sig_rnc"} hay una fila por edición de la Red Nacional de Caminos: \code{year} es el año de edición; \code{base} vale \code{"rnc"}; \code{tablas} lista las capas de la edición, que se piden con el argumento \code{capa}; \code{formato} es \code{"shp"} de 2014 a 2024 y \code{"gpkg"} en 2025, y \code{tamano_mb} es el peso del archivo de la edición, con todas sus capas (la función descarga solo la capa que se pide, salvo en 2025).
#'
#' En \code{"sig_usyv"} hay una fila por serie: \code{year} es su año base; \code{base}, su número (\code{"serie VII"}); \code{tablas} lista sus capas, y \code{tamano_mb} es el peso de todas ellas (la función descarga solo la que se pide).
#' @seealso \code{\link{catalogo_inegi}} para consultar en línea el catálogo de proyectos estadísticos del INEGI y la documentación de cada uno. Cada base de datos se descarga con la función de su proyecto, que es la que nombra la columna \code{proyecto}. \code{\link{importinegi}} para las opciones de descarga de esas funciones. La viñeta del paquete, \code{vignette("importinegi")}, explica la función con ejemplos.
#' @export

bases_importinegi <- function(proyecto = NULL, year = NULL) {
  proyectos <- bases_proyectos()
  pedidos <- if (is.null(proyecto)) NULL else bases_validar_proyecto(proyecto, proyectos)
  years <- if (is.null(year)) NULL else validar_years(year)

  tabla <- bases_tabla(pedidos, years)
  tabla <- tabla[order(match(tabla$proyecto, proyectos)), , drop = FALSE]
  if (!is.null(pedidos)) {
    tabla <- tabla[tabla$proyecto %in% pedidos, , drop = FALSE]
  }
  if (!is.null(years)) {
    tabla <- tabla[tabla$year %in% years, , drop = FALSE]
  }
  if (nrow(tabla) == 0) {
    # Los años de cada proyecto salen de la tabla completa, que solo se arma aqui
    message(bases_sin_resultados(bases_tabla(), pedidos))
  }
  registro_avisar_versiones(pedidos %||% proyectos, years)
  rownames(tabla) <- NULL
  attr(tabla, "registro") <- registro_generado()
  tabla
}

# Funciones internas de la tabla -------------------------------------------------

# Proyectos de la tabla, en el orden en que se presentan (decision del autor,
# 11-dic): por programa de informacion del INEGI, en el orden de su sitio
# (Demografica y Social; Economica; Geografica, Medio Ambiente, Ordenamiento
# Territorial y Urbano; Gobierno, Seguridad Publica e Imparticion de Justicia),
# y dentro de cada programa, por orden alfabetico. Cada proyecto se llama como
# la funcion que lo descarga.
bases_proyectos <- function() {
  c(
    "cpv_censo", "cpv_conteo", "cpv_intercensal", "enigh_nc", "enigh_ns", "enigh_tradicional", "enoe", "etoe",
    "ce",
    "sig_mg", "sig_rnc", "sig_usyv",
    "cndhf", "cngmd", "cntaippdpf"
  )
}

# Convierte `proyecto` en nombres de proyectos. Acepta el nombre de la funcion
# (con mayusculas, espacios o parentesis) o una de sus partes: "enigh" son las
# tres series; "cpv", los tres proyectos de poblacion; "censo", "rnc" o "mg",
# el suyo.
bases_validar_proyecto <- function(proyecto, proyectos) {
  disponibles <- paste0("Proyectos disponibles: ", enumerar(proyectos), ".")
  if (!is.character(proyecto) || length(proyecto) == 0 || anyNA(proyecto)) {
    pista <- ""
    if (is.numeric(proyecto) && length(proyecto) > 0 && all(vapply(proyecto, parece_year, logical(1)))) {
      escrito <- if (length(proyecto) == 1) as.character(proyecto) else paste0("c(", paste(proyecto, collapse = ", "), ")")
      pista <- paste0(
        " Si ", paste(proyecto, collapse = ", "), if (length(proyecto) == 1) " es un a\u00f1o" else " son a\u00f1os",
        ", va en `year`: bases_importinegi(year = ", escrito, ")."
      )
    }
    detener("`proyecto` debe ser el nombre de un proyecto. ", disponibles, pista)
  }
  partes <- strsplit(proyectos, "_", fixed = TRUE)
  elegidos <- character()
  ajenos <- character()
  for (valor in proyecto) {
    limpio <- gsub("[ -]+", "_", sub("\\(\\)$", "", tolower(trimws(valor))))
    if (limpio %in% proyectos) {
      elegidos <- c(elegidos, limpio)
      next
    }
    por_parte <- proyectos[vapply(partes, function(parte) limpio %in% parte, logical(1))]
    if (length(por_parte) > 0) {
      elegidos <- c(elegidos, por_parte)
    } else {
      ajenos <- c(ajenos, valor)
    }
  }
  if (length(ajenos) > 0) {
    detener("`proyecto = ", enumerar(ajenos), "` no es una opci\u00f3n v\u00e1lida. ", disponibles)
  }
  proyectos[proyectos %in% elegidos]
}

# Mensaje de una consulta sin resultados: dice los años que si tiene cada
# proyecto pedido.
bases_sin_resultados <- function(completa, pedidos) {
  inicio <- "importinegi no tiene bases de datos para esa consulta."
  partes <- vapply(pedidos %||% character(), function(pedido) {
    propios <- sort(unique(completa$year[completa$proyecto == pedido]))
    if (length(propios) == 0) NA_character_ else paste0(pedido, "(): ", enumerar(propios))
  }, character(1))
  partes <- partes[!is.na(partes)]
  if (length(partes) == 0) {
    return(paste(inicio, "Usa bases_importinegi() para ver todas."))
  }
  paste0(inicio, " A\u00f1os disponibles en ", paste(partes, collapse = "; "), ".")
}

# Filas de la tabla, sin ordenar. Las de Poblacion son las que mas tardan en
# armarse (hay que sumar los archivos de cada base de datos): cuando se piden
# proyectos o años, solo se arman las que les corresponden. Las demas se
# devuelven todas y las filtra bases_importinegi().
bases_tabla <- function(pedidos = NULL, years = NULL) {
  bases <- poblacion_bases()
  # El proyecto se llama como la funcion que lo descarga
  programas <- poblacion_programas()
  bases$proyecto <- vapply(bases$programa, function(programa) programas[[programa]]$funcion, character(1))
  if (!is.null(pedidos)) {
    bases <- bases[bases$proyecto %in% pedidos, , drop = FALSE]
  }
  if (!is.null(years)) {
    bases <- bases[bases$year %in% years, , drop = FALSE]
  }
  poblacion <- lapply(seq_len(nrow(bases)), function(i) {
    archivos <- poblacion_archivos(bases$programa[i], bases$year[i], bases$base[i])
    if (nrow(archivos) == 0) {
      return(NULL)
    }
    nacional <- archivos$clave == "00"
    bytes <- sumar_bytes(if (any(nacional)) archivos$bytes[nacional] else archivos$bytes)
    tablas <- names(poblacion_tablas(bases$programa[i], bases$year[i], bases$base[i]))
    data.frame(
      proyecto = bases$proyecto[i],
      year = bases$year[i],
      modulo = NA_character_,
      base = bases$base[i],
      descripcion = bases$titulo[i],
      # Las bases de una sola tabla no tienen tablas que elegir
      tablas = if (length(tablas) > 0) paste(tablas, collapse = ", ") else NA_character_,
      cobertura = if (all(nacional)) "nacional" else if (any(nacional)) "nacional y por entidad" else "por entidad",
      formato = archivos$formato[1],
      tamano_mb = round(bytes / 1024^2, 1),
      stringsAsFactors = FALSE
    )
  })
  # Censos de gobierno, ENIGH, ocupacion, Censos Economicos e informacion
  # georreferenciada (Marco Geoestadistico, Red Nacional de Caminos y Uso del
  # Suelo y Vegetacion)
  partes <- c(poblacion, list(
    gobierno_bases(), enigh_bases(), enoe_bases(), etoe_bases(), ce_bases(), marcogeo_bases(), rnc_bases(), usyv_bases()
  ))
  partes <- partes[vapply(partes, function(parte) is.data.frame(parte) && nrow(parte) > 0, logical(1))]
  if (length(partes) == 0) {
    return(data.frame(
      proyecto = character(), year = integer(), modulo = character(), base = character(),
      descripcion = character(),
      tablas = character(), cobertura = character(), formato = character(), tamano_mb = numeric(),
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, partes)
}

#' Bases de datos que descarga importinegi
#'
#' Devuelve una tabla con las bases de datos del INEGI que se pueden descargar con las funciones de este paquete, por proyecto estadístico y año. La lista se actualiza en línea, sin instalar otra versión del paquete.
#'
#' La tabla sale del registro de bases de datos del paquete, el mismo que usan las funciones de descarga para validar sus argumentos y encontrar la dirección de cada archivo. Por eso, lo que muestra esta función es lo que esas funciones pueden descargar (\code{\link{enoe}} busca, además, los trimestres posteriores al registro).
#'
#' El registro se publica en el repositorio del paquete en GitHub y se actualiza por separado: una edición nueva aparece en esta tabla, y se puede descargar, en cuanto se agrega al registro. La función lo consulta en línea una vez al día como máximo; sin conexión a internet, usa la última copia consultada o la del paquete, y lo avisa. Una edición que solo lee una versión posterior del paquete no aparece en la tabla, y un mensaje lo dice.
#'
#' La ayuda de \code{\link{importinegi}} explica el registro y presenta la función de cada proyecto. \code{\link{catalogo_inegi}}, en cambio, consulta todos los proyectos estadísticos que documenta el INEGI.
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
#' # Consulta los trimestres de la ENOE de 2020, con su edición y su cuestionario
#' bases_importinegi(proyecto = "enoe", year = 2020)
#'
#' # Consulta las ediciones del Marco Geoestadístico y las capas de la edición de 2025
#' marco = bases_importinegi(proyecto = "sig_mg")
#' marco[, c("year", "base", "descripcion")]
#' marco$tablas[marco$year == 2025]
#'
#' # Consulta la fecha del registro del que sale la tabla
#' attr(bases, "registro")
#'
#' @return \code{data.frame} con una fila por proyecto, año y base de datos (en los censos nacionales de gobierno, una fila por edición y tema), y las siguientes columnas:
#' \describe{
#'   \item{\code{proyecto}}{Proyecto estadístico, con el nombre de la función que lo descarga.}
#'   \item{\code{year}}{Año del levantamiento o de la edición.}
#'   \item{\code{modulo}}{Solo en los censos nacionales de gobierno, cuyo nombre empieza con \code{cn}: módulo al que pertenece el tema, como se escribe en el argumento \code{modulo} de la función. En los demás proyectos, \code{NA}.}
#'   \item{\code{base}}{Nombre de la base de datos, como se escribe en el argumento \code{base} de la función. En los censos de gobierno, nombre del archivo del tema, que se puede escribir en el argumento \code{tema}.}
#'   \item{\code{descripcion}}{Descripción de la base de datos. En los censos de gobierno, título que el INEGI le da al tema, que también se puede escribir en el argumento \code{tema}.}
#'   \item{\code{tablas}}{Tablas de la base de datos, separadas por comas, cuando se publica en varias tablas. La primera es la que se descarga por omisión. Se eligen con el argumento \code{tabla} de la función de descarga. En las funciones \code{sig_}, lista las capas, que se piden con el argumento \code{capa}. En las bases de una sola tabla, \code{NA}. En los censos de gobierno, también \code{NA}: las tablas de un tema se conocen al descargarlo.}
#'   \item{\code{cobertura}}{\code{"nacional y por entidad"} si el INEGI publica un archivo nacional además de los archivos por entidad federativa, \code{"por entidad"} si solo publica archivos por entidad, o \code{"nacional"} si solo publica el archivo nacional.}
#'   \item{\code{formato}}{Formato de los archivos que lee el paquete (\code{"dbf"}, \code{"csv"}, \code{"xlsx"}, \code{"shp"}, \code{"gpkg"}, \code{"tif"} o \code{"bil"}).}
#'   \item{\code{tamano_mb}}{Tamaño de la descarga de todo el país, en megabytes: el archivo nacional si existe o, si no, la suma de los archivos de todas las entidades.}
#' }
#'
#' Las filas van por programa de información del INEGI, en el orden de su sitio, y dentro de cada programa, por proyecto en orden alfabético y por año. La tabla lleva el atributo \code{"registro"}, con la fecha del registro.
#'
#' En \code{"enigh_tradicional"}, \code{"enigh_nc"} y \code{"enigh_ns"} hay una fila por edición: \code{base} vale \code{"microdatos"} y \code{tamano_mb} es el peso de todos los archivos de la edición.
#'
#' En \code{"enoe"} hay una fila por trimestre: \code{base} es el trimestre, como se escribe en el argumento \code{trimestre} de la función (\code{"trim1"}); \code{descripcion} indica la edición de la encuesta y el cuestionario de ocupación y empleo que se aplicó (básico o ampliado), y \code{tablas} lista las cinco tablas del trimestre, que se descargan todas por omisión.
#'
#' En \code{"etoe"} hay una fila por mes: \code{base} es el mes, como se escribe en el argumento \code{mes} de la función (\code{"abril"}); \code{descripcion} indica las versiones de los ponderadores en que se publica el mes, como se escriben en el argumento \code{poblacion} (\code{"cpv2020"} y \code{"conapo"}); \code{tablas} lista las cinco tablas del mes, que se descargan todas por omisión, y \code{tamano_mb} es el tamaño del archivo de la versión que se descarga por omisión.
#'
#' En \code{"enut"} hay una fila por edición y base de datos: \code{base} es la base, como se escribe en el argumento \code{base} de la función (\code{"general"} o \code{"indigena"}); \code{tablas} lista las tablas de la edición, que se descargan todas por omisión, y \code{tamano_mb} es el tamaño del archivo de la edición, que en 2014 y 2019 contiene las dos bases.
#'
#' En \code{"ca"}, \code{"ena"} y \code{"enaproce"}, las tablas se consultan con \code{tabla = "indice"}.
#'
#' En \code{"ce"} hay una fila por censo y edición: \code{base} es el clasificador de actividades de la edición, como se escribe en el argumento \code{scian} de la función (en cada censo, la primera es la que se descarga por omisión); \code{tablas} lista lo que se pide con el argumento \code{tabla}, y \code{tamano_mb} es el peso del archivo nacional, que trae solo los totales del país.
#'
#' En \code{"denue_mapas"} y \code{"denue_tablas"} hay una fila por edición: \code{base} es el mes, como se escribe en el argumento \code{mes} de las dos funciones, y \code{descripcion} indica el clasificador de actividades.
#'
#' En \code{"enadid"}, \code{"enasem"}, \code{"endutih"} y \code{"enif"} hay una fila por edición: \code{base} vale \code{"microdatos"}; \code{tablas} lista las tablas de la edición, que se descargan todas por omisión, y \code{tamano_mb} es el tamaño que publica el INEGI, que en algunas ediciones de la ENDUTIH no es el del archivo actual.
#'
#' En \code{"sig_cem"} hay una fila por versión y resolución: \code{base} es la resolución, en metros.
#'
#' En \code{"sig_dcah"} hay una fila por edición: \code{base} vale \code{"dcah"} y \code{tamano_mb} es el peso de la capa de todo el país.
#'
#' En \code{"sig_geol"} hay una fila por tema y edición: \code{base} es el tema, y \code{year}, el año de la edición, que la función no pide. En la carta geológica, \code{year} es el primer año de su periodo, y \code{cobertura}, \code{"por carta"}.
#'
#' En \code{"sig_mg"} hay una fila por edición: \code{base} es la versión, como se escribe en el argumento \code{version} de la función (solo hace falta indicarla en los años que tienen varias ediciones), y \code{tamano_mb} es el peso de todas las capas de la edición para todo el país.
#'
#' En \code{"sig_rnc"} hay una fila por edición: \code{base} vale \code{"rnc"}; \code{formato} es \code{"shp"} hasta 2024 y \code{"gpkg"} desde 2025, y \code{tamano_mb} es el peso del archivo de la edición, con todas sus capas (la función descarga solo la capa que se pide, salvo desde 2025).
#'
#' En \code{"sig_suelos"} hay una fila por serie: \code{year} es el primer año de su periodo, y \code{base}, su nombre (\code{"serie III"}, \code{"erosión"}).
#'
#' En \code{"sig_usyv"} hay una fila por serie: \code{year} es su año base; \code{base}, su número (\code{"serie VII"}), y \code{tamano_mb}, el peso de todas sus capas (la función descarga solo la que se pide).
#' @seealso \code{\link{catalogo_inegi}} para consultar en línea el catálogo de proyectos estadísticos del INEGI y la documentación de cada uno. \code{\link{importinegi}} para las opciones de descarga de esas funciones. La viñeta del paquete, \code{vignette("importinegi")}, explica la función con ejemplos.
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
    "cpv_censo", "cpv_conteo", "cpv_intercensal", "enadid", "enasem", "enif", "enigh_nc", "enigh_ns", "enigh_tradicional", "enoe",
    "enut", "etoe",
    "ca", "ce", "denue_mapas", "denue_tablas", "ena", "enaproce", "endutih",
    "sig_cem", "sig_dcah", "sig_geol", "sig_mg", "sig_rnc", "sig_suelos", "sig_usyv",
    "cndhe", "cndhf", "cnge", "cngf", "cngmd", "cngspspe", "cnije", "cntaippdpe", "cntaippdpf"
  )
}

# Convierte `proyecto` en nombres de proyectos. Acepta el nombre de la funcion
# (con mayusculas, espacios o parentesis) o una de sus partes: "enigh" son las
# tres series; "cpv", los tres proyectos de poblacion; "denue", la tabla y la
# capa; "censo", "rnc" o "mg", el suyo.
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
  # Censos de gobierno, ENIGH, ocupacion, uso del tiempo, Censo Agropecuario, Censos Economicos,
  # Encuesta Nacional Agropecuaria, tecnologias de la informacion en los hogares, dinamica
  # demografica, inclusion financiera e informacion georreferenciada (Continuo de Elevaciones
  # Mexicano, Delimitacion de Colonias, Geologia y Fisiografia, Marco Geoestadistico, Red
  # Nacional de Caminos, Suelos y Uso del Suelo y Vegetacion)
  partes <- c(poblacion, list(
    gobierno_bases(), enigh_bases(), enoe_bases(), encuesta_bases("enut"), etoe_bases(), ca_bases(), ce_bases(),
    ena_bases(), encuesta_bases("endutih"), encuesta_bases("enadid"), encuesta_bases("enasem"), encuesta_bases("enif"), cem_bases(), dcah_bases(),
    geol_bases(), marcogeo_bases(), rnc_bases(), suelos_bases(), usyv_bases(),
    # Directorio de establecimientos
    denue_bases(),
    # Productividad y competitividad de las empresas
    enaproce_bases()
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

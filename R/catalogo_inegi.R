#' Catálogo de proyectos estadísticos del INEGI
#'
#' Consulta el catálogo de la Red Nacional de Metadatos del INEGI, completo o filtrado por nombre y por año, o abre la ficha de un proyecto estadístico, con su documentación.
#'
#' La Red Nacional de Metadatos es la plataforma de difusión y consulta de los metadatos de los proyectos estadísticos del INEGI. \code{catalogo_inegi()} sin argumentos devuelve la lista de proyectos, cada uno con un número de identificación único (\code{id}). Si conoces el \code{id} de un proyecto, utilízalo en el argumento \code{id} para abrir su ficha, con el libro de códigos y los metadatos del proyecto. Si no lo conoces, busca el proyecto en el catálogo con \code{buscar} y \code{year} (ver ejemplos).
#'
#' El catálogo tiene más de 800 proyectos, ordenados por el año en que comenzaron, del más reciente al más antiguo. No todo lo que descarga este paquete está ahí: la Red Nacional de Metadatos no documenta la Encuesta Telefónica de Ocupación y Empleo, el Marco Geoestadístico ni la Red Nacional de Caminos, ni algunas ediciones de los demás proyectos (por ejemplo, el Censo de 1990). Lo que descarga el paquete se consulta con \code{\link{bases_importinegi}}.
#'
#' El catálogo se descarga una sola vez por sesión de R: las consultas siguientes, con o sin \code{buscar} y \code{year}, usan la copia que queda en memoria. El argumento \code{id} no se combina con \code{buscar} ni con \code{year}. La función requiere conexión a internet.
#'
#' @param id Número de identificación de un proyecto en la Red Nacional de Metadatos, en formato numérico (por ejemplo, \code{489}). Si se indica, la función abre la ficha del proyecto en el navegador y devuelve su dirección; si el número no está en el catálogo, se detiene y lo indica. Por omisión, la función devuelve el catálogo. Los números se consultan en la columna \code{id} del catálogo (ver ejemplos).
#' @param buscar Texto para buscar proyectos por su nombre o por su clave, sin distinguir mayúsculas ni acentos (por ejemplo, \code{"empleo"}). Si se escriben varias palabras, se devuelven los proyectos que las contienen todas. Cada palabra se busca como fragmento (\code{"censo"} encuentra también "Censos") y la eñe se respeta cuando se escribe (\code{"año"} no encuentra "Humanos"). Por omisión, no se filtra por nombre.
#' @param year Año, o vector de años, en formato numérico, para conservar solo los proyectos cuyo periodo incluye alguno de ellos (por ejemplo, \code{2020}). Por omisión, todos los años.
#'
#' @examples
#'
#' \dontrun{
#' # Descarga el catálogo de proyectos de la Red Nacional de Metadatos
#' catalogo = catalogo_inegi()
#'
#' # Busca proyectos por nombre y por año
#' catalogo_inegi(buscar = "ocupacion y empleo", year = 2020)
#'
#' # Busca proyectos por sus siglas
#' catalogo_inegi(buscar = "enigh")
#'
#' # Abre la ficha de un proyecto con su número de identificación
#' catalogo_inegi(id = 489)
#'
#' # Busca un proyecto y abre la ficha de uno de los encontrados
#' ciberacoso = catalogo_inegi(buscar = "ciberacoso")
#' catalogo_inegi(id = ciberacoso$id[1])
#' }
#'
#' @return \code{data.frame} con el catálogo de proyectos. Si se usa \code{id}, la función no devuelve el catálogo: abre la ficha del proyecto en el navegador y devuelve su dirección (fuera de una sesión interactiva, solo la muestra).
#'
#' El catálogo tiene una fila por proyecto y las siguientes columnas:
#' \describe{
#'   \item{\code{id}}{Número de identificación único del proyecto en la Red Nacional de Metadatos.}
#'   \item{\code{idno}}{Clave del proyecto, que incluye sus siglas (por ejemplo, \code{MEX-INEGI.ESD3.03-ENOE-2025-II}).}
#'   \item{\code{title}}{Nombre del proyecto.}
#'   \item{\code{nation}}{País.}
#'   \item{\code{authoring_entity}}{Institución y área responsables del proyecto.}
#'   \item{\code{year_start}, \code{year_end}}{Años de inicio y de fin del periodo que la Red Nacional de Metadatos registra para el proyecto. Puede ser más amplio que el levantamiento de los datos: el Censo de Población y Vivienda 2020 aparece de 2017 a 2021.}
#'   \item{\code{created}, \code{changed}}{Fecha de creación de los metadatos y fecha de su última actualización (clase \code{Date}).}
#'   \item{\code{url}}{Dirección de la ficha del proyecto en la Red Nacional de Metadatos.}
#' }
#' @seealso \code{\link{bases_importinegi}} para consultar, sin conexión a internet, las bases de datos que descarga el paquete. \code{\link{importinegi}} para las opciones de descarga. La viñeta del paquete, \code{vignette("importinegi")}, explica la función con ejemplos. El catálogo también se puede consultar en el \href{https://www.inegi.org.mx/rnm/index.php/catalog/}{sitio de la Red Nacional de Metadatos del INEGI}.
#' @export

catalogo_inegi <- function(id = NULL, buscar = NULL, year = NULL) {
  hay_id <- !(is.null(id) || (length(id) == 1 && is.na(id)))

  # Con id: abre la ficha del proyecto en el navegador ------------------------
  if (hay_id) {
    id <- catalogo_validar_id(id, buscar, year)
    if (!is.null(buscar) || !is.null(year)) {
      detener(
        "`id` abre la ficha de un proyecto y no se combina con `buscar` ni con `year`. ",
        "Usa `id` solo, o busca sin `id`.", catalogo_pista_year(id, buscar, year)
      )
    }
    # El numero se comprueba contra el catalogo: el sitio responde con una
    # pagina "404" cuando el proyecto no existe
    catalogo <- catalogo_rnm()
    if (!as.numeric(id) %in% catalogo$id) {
      detener(
        "`id = ", id, "` no est\u00e1 en el cat\u00e1logo de la Red Nacional de Metadatos. ",
        "Busca el proyecto con `buscar`, por ejemplo catalogo_inegi(buscar = \"empleo\"), ",
        "y usa el n\u00famero de su columna `id`.", catalogo_pista_year(id, NULL, NULL)
      )
    }
    return(abrir_pagina(catalogo_ficha(id)))
  }

  # Sin id: devuelve el catalogo, completo o filtrado. Los filtros se validan
  # antes de descargarlo.
  terminos <- if (is.null(buscar)) NULL else catalogo_terminos(buscar)
  years <- if (is.null(year)) NULL else validar_years(year)
  catalogo <- catalogo_rnm()
  if (!is.null(terminos)) {
    catalogo <- catalogo_buscar(catalogo, terminos)
  }
  if (!is.null(years)) {
    catalogo <- catalogo_filtrar_year(catalogo, years)
  }
  if (nrow(catalogo) == 0) {
    message("Ning\u00fan proyecto del cat\u00e1logo coincide con la b\u00fasqueda.")
  }
  rownames(catalogo) <- NULL
  catalogo
}

# Funciones internas del catalogo ----------------------------------------------

# Numero de proyectos que se pide a la Red Nacional de Metadatos. El sitio
# entrega como maximo los que se le piden en `ps`, empezando por los mas
# recientes, asi que debe ser mayor que el total del catalogo. Verificado el
# 11 de diciembre de 2026: sin `ps` entrega 15 proyectos; con ps=500, 500; con
# ps=5000 o mas, los 825.
catalogo_tamano <- function() {
  5000L
}

# Direccion de la exportacion del catalogo.
catalogo_url_exportacion <- function() {
  paste0("/rnm/index.php/catalog/export/csv?ps=", catalogo_tamano())
}

# Direccion de la ficha de un proyecto.
catalogo_ficha <- function(id) {
  paste0(inegi_base(), "/rnm/index.php/catalog/", id)
}

# El identificador de un proyecto es un solo numero entero positivo. Cuando en
# su lugar llega un texto, lo mas probable es que se quisiera buscar por
# nombre: el error dice como.
catalogo_validar_id <- function(id, buscar = NULL, year = NULL) {
  if (is.character(id) && length(id) == 1 && !is.na(id)) {
    id <- trimws(id)
    es_nombre <- grepl("[^0-9.eE+ -]", id) && !grepl("://", id, fixed = TRUE)
    if (es_nombre) {
      con_year <- is.null(year) && is.numeric(buscar) && parece_year(buscar)
      detener(
        "`id = ", comillas(id), "` no es el n\u00famero de identificaci\u00f3n de un proyecto. ",
        "Para buscar proyectos por su nombre usa `buscar`: catalogo_inegi(buscar = ", comillas(id),
        if (con_year) paste0(", year = ", buscar), ")."
      )
    }
  }
  es_numero <- is.numeric(id) || (is.character(id) && all(grepl("^[0-9]+$", id)))
  valido <- length(id) == 1 && !is.na(id) && es_numero && is.finite(as.numeric(id)) &&
    as.numeric(id) >= 1 && as.numeric(id) == round(as.numeric(id))
  if (!isTRUE(valido)) {
    detener(
      "`id` debe ser el n\u00famero de identificaci\u00f3n de un proyecto (un solo n\u00famero ",
      "entero), por ejemplo `id = 489`. Consulta los identificadores con catalogo_inegi()."
    )
  }
  format(as.numeric(id), scientific = FALSE, trim = TRUE)
}

# Pista para los errores de `id`: cuando el numero parece un año y `year` no
# se indico, lo mas probable es que el año haya caido en `id`.
catalogo_pista_year <- function(id, buscar, year) {
  if (!is.null(year) || !parece_year(id)) {
    return("")
  }
  con_buscar <- is.character(buscar) && length(buscar) == 1 && !is.na(buscar)
  paste0(
    " Si ", id, " es un a\u00f1o, escr\u00edbelo en `year`: catalogo_inegi(",
    if (con_buscar) paste0("buscar = ", comillas(buscar), ", "), "year = ", id, ")."
  )
}

# Descarga y lee el catalogo. Se conserva en la memoria de la sesion para no
# descargarlo en cada llamada. Un catalogo que llega incompleto no se devuelve
# ni se guarda.
catalogo_rnm <- function() {
  guardado <- memoria_obtener("catalogo_rnm")
  if (!is.null(guardado)) {
    return(guardado)
  }
  message("Descargando el cat\u00e1logo de la Red Nacional de Metadatos del INEGI ...")
  archivo <- inegi_descargar(
    catalogo_url_exportacion(),
    destino = tempfile("importinegi_", fileext = ".csv"),
    silencioso = TRUE
  )
  on.exit(unlink(archivo), add = TRUE)

  catalogo <- tryCatch(
    suppressWarnings(leer_tabla(archivo, convertir = TRUE)),
    error = function(e) NULL
  )
  # Si el sitio responde con una pagina en lugar del catalogo, no se devuelve
  # una tabla sin sentido: se avisa.
  es_catalogo <- is.data.frame(catalogo) && nrow(catalogo) > 0 &&
    all(c("id", "idno", "title") %in% names(catalogo))
  if (!es_catalogo) {
    detener(
      "El INEGI no devolvi\u00f3 el cat\u00e1logo de la Red Nacional de Metadatos ",
      "(la respuesta no tiene el formato esperado). Intenta m\u00e1s tarde o ",
      "consulta el cat\u00e1logo en ", inegi_base(), "/rnm/index.php/catalog/"
    )
  }
  # El INEGI envia el catalogo sin declarar su tamaño: un archivo recortado se
  # lee sin error. Se revisa que termine en una fila completa y que tenga los
  # proyectos que declara el servicio del catalogo.
  if (!catalogo_archivo_completo(archivo)) {
    detener(catalogo_incompleto("el archivo termina a la mitad de una fila"))
  }
  declarados <- catalogo_declarados()
  if (!is.na(declarados) && nrow(catalogo) < declarados) {
    detener(catalogo_incompleto(paste0(nrow(catalogo), " de ", declarados, " proyectos")))
  }
  # Si llegan tantos proyectos como se pidieron, el catalogo crecio mas alla del
  # limite y podria venir recortado: se avisa en lugar de callarlo.
  if (nrow(catalogo) >= catalogo_tamano()) {
    warning(
      "El cat\u00e1logo recibido tiene ", nrow(catalogo), " proyectos, el m\u00e1ximo que ",
      "se pide al INEGI, y podr\u00eda estar incompleto. Rep\u00f3rtalo en ",
      "https://github.com/crenteriam/importinegi/issues",
      call. = FALSE
    )
  }
  # Los campos entre comillas conservan los espacios con que los escribe el
  # INEGI (el area responsable de 69 proyectos termina en un espacio): se quitan
  for (columna in names(catalogo)) {
    if (is.character(catalogo[[columna]])) {
      catalogo[[columna]] <- trimws(catalogo[[columna]])
    }
  }
  for (columna in intersect(c("created", "changed"), names(catalogo))) {
    catalogo[[columna]] <- catalogo_fecha(catalogo[[columna]])
  }
  catalogo$url <- catalogo_ficha(catalogo$id)
  memoria_guardar("catalogo_rnm", catalogo)
  catalogo
}

# Mensaje del error de un catalogo que llega incompleto.
catalogo_incompleto <- function(detalle) {
  paste0(
    "El cat\u00e1logo de la Red Nacional de Metadatos lleg\u00f3 incompleto (", detalle, "). ",
    "Vuelve a ejecutar la funci\u00f3n; si se repite, intenta m\u00e1s tarde o consulta el cat\u00e1logo en ",
    inegi_base(), "/rnm/index.php/catalog/"
  )
}

# Dice si el archivo del catalogo termina en una fila completa: el ultimo byte
# es un salto de linea, ninguna comilla queda abierta (las comillas de un CSV
# van en pares) y la ultima fila tiene tantos campos como el encabezado.
catalogo_archivo_completo <- function(archivo) {
  tamano <- file.size(archivo)
  if (is.na(tamano) || tamano == 0) {
    return(FALSE)
  }
  bytes <- readBin(archivo, "raw", n = tamano)
  if (!identical(bytes[length(bytes)], as.raw(0x0a)) || sum(bytes == as.raw(0x22)) %% 2 != 0) {
    return(FALSE)
  }
  campos <- tryCatch(
    suppressWarnings(utils::count.fields(archivo, sep = ",", quote = "\"", comment.char = "")),
    error = function(e) NA_integer_
  )
  isTRUE(campos[length(campos)] == campos[1])
}

# Numero de proyectos que declara el servicio del catalogo (una consulta de
# menos de 1 KB). Si el servicio no responde o cambia de forma, devuelve NA y
# la comparacion se omite: el catalogo no depende de el.
catalogo_declarados <- function() {
  anterior <- options(importinegi.intentos = 1)
  on.exit(options(anterior), add = TRUE)
  tryCatch({
    respuesta <- jsonlite::fromJSON(inegi_texto("/rnm/index.php/api/catalog/search?ps=1"))
    declarados <- suppressWarnings(as.integer(respuesta$result$found))
    if (length(declarados) == 1 && !is.na(declarados) && declarados > 0) declarados else NA_integer_
  }, error = function(e) NA_integer_)
}

# Convierte a fecha el texto con que el INEGI entrega las fechas del catalogo:
# "Mes-DD-AA", con el mes abreviado en ingles (por ejemplo "Aug-20-25"). No
# depende del idioma del sistema. Si algun valor no tiene ese formato o no es
# una fecha valida, devuelve el texto original sin cambios.
catalogo_fecha <- function(texto) {
  if (!is.character(texto)) {
    return(texto)
  }
  partes <- regmatches(texto, regexec("^([A-Za-z]{3})-([0-9]{2})-([0-9]{2})$", texto))
  completas <- lengths(partes) == 4
  if (!all(completas | is.na(texto))) {
    return(texto)
  }
  parte <- function(i) {
    vapply(partes[completas], function(p) p[i], character(1))
  }
  mes <- parte(2)
  mes <- match(paste0(toupper(substr(mes, 1, 1)), tolower(substr(mes, 2, 3))), month.abb)
  anio <- as.integer(parte(4))
  anio <- ifelse(anio <= 68L, 2000L + anio, 1900L + anio)
  fecha <- rep(as.Date(NA), length(texto))
  fecha[completas] <- as.Date(
    sprintf("%04d-%02d-%s", anio, mes, parte(3)),
    format = "%Y-%m-%d"
  )
  if (anyNA(fecha[completas])) {
    return(texto)
  }
  fecha
}

# Texto sin mayusculas, acentos ni signos, como normalizar_texto(), pero con
# la eñe marcada con "~" en lugar de convertida en "n": la busqueda la respeta
# cuando se escribe.
catalogo_normalizar <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("~", " ", x, fixed = TRUE)
  x <- gsub("\u00f1", "~", x, fixed = TRUE)
  x <- gsub("\u00d1", "~", x, fixed = TRUE)
  x <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00c1\u00c9\u00cd\u00d3\u00da\u00dc", "aeiouuAEIOUU", x)
  x <- tolower(x)
  x <- gsub("[^a-z0-9~]+", " ", x)
  trimws(gsub(" +", " ", x))
}

# Palabras de `buscar`, normalizadas. Se validan antes de descargar el catalogo.
catalogo_terminos <- function(buscar) {
  terminos <- if (is.character(buscar) && !anyNA(buscar)) {
    palabras <- unlist(strsplit(catalogo_normalizar(buscar), " ", fixed = TRUE))
    palabras[nzchar(palabras)]
  } else {
    character()
  }
  if (length(terminos) == 0) {
    detener("`buscar` debe ser un texto con al menos una palabra, por ejemplo `buscar = \"empleo\"`.")
  }
  terminos
}

# Conserva los proyectos cuyo nombre o clave contiene todas las palabras
# buscadas, sin distinguir mayusculas ni acentos. Cada palabra se busca como
# fragmento. Una palabra escrita con eñe solo coincide con una eñe ("año" no
# encuentra "Humanos"); escrita con "n", coincide con las dos.
catalogo_buscar <- function(catalogo, terminos) {
  campo <- function(nombre) {
    valores <- as.character(catalogo[[nombre]])
    valores[is.na(valores)] <- ""
    valores
  }
  con_enie <- catalogo_normalizar(paste(campo("title"), campo("idno")))
  sin_enie <- gsub("~", "n", con_enie, fixed = TRUE)
  coincide <- rep(TRUE, nrow(catalogo))
  for (termino in terminos) {
    donde <- if (grepl("~", termino, fixed = TRUE)) con_enie else sin_enie
    coincide <- coincide & grepl(termino, donde, fixed = TRUE)
  }
  catalogo[coincide, , drop = FALSE]
}

# Conserva los proyectos cuyo periodo (year_start a year_end) incluye alguno de
# los años pedidos.
catalogo_filtrar_year <- function(catalogo, years) {
  if (!all(c("year_start", "year_end") %in% names(catalogo))) {
    detener("El cat\u00e1logo no incluye el periodo de los proyectos; no se puede filtrar con `year`.")
  }
  inicio <- suppressWarnings(as.numeric(catalogo$year_start))
  fin <- suppressWarnings(as.numeric(catalogo$year_end))
  fin[is.na(fin)] <- inicio[is.na(fin)]
  inicio[is.na(inicio)] <- fin[is.na(inicio)]
  incluye <- rep(FALSE, nrow(catalogo))
  for (anio in years) {
    incluye <- incluye | (!is.na(inicio) & anio >= inicio & anio <= fin)
  }
  catalogo[incluye, , drop = FALSE]
}

# Utilidades de las pruebas que cambian el registro de bases de datos.

# Sustituye tablas del registro mientras dura una prueba: local_registro(
# mg_capas = capas). Las demas son las de la copia que trae el paquete.
local_registro <- function(..., fecha = NULL, entorno = parent.frame()) {
  registro <- registro_paquete()
  cambios <- list(...)
  stopifnot(all(names(cambios) %in% names(registro)))
  registro[names(cambios)] <- cambios
  if (!is.null(fecha)) {
    attr(registro, "generado") <- fecha
  }
  local_mocked_bindings(registro_paquete = function() registro, .env = entorno)
  invisible(registro)
}

# Agrega a una tabla copias de algunas de sus filas con otros valores:
# agregar_filas(tabla, tabla$year == 2024, year = 2026L).
agregar_filas <- function(tabla, filas, ...) {
  nuevas <- tabla[filas, , drop = FALSE]
  valores <- list(...)
  for (columna in names(valores)) {
    nuevas[[columna]] <- valores[[columna]]
  }
  unidas <- rbind(tabla, nuevas)
  rownames(unidas) <- NULL
  unidas
}

# Archivos del registro cuando el INEGI publica otra edicion del DENUE ("2027/05"):
# la nueva queda en las direcciones sin fecha, donde estaba la ultima, y esa pasa a
# las suyas, con fecha.
archivos_denue_siguiente <- function(nueva, ultima = "2026/11", archivos = registro_paquete()$archivos) {
  # El listado del INEGI enlaza Jalisco de mayo de 2024 con la direccion sin fecha
  suyos <- archivos$proyecto == "denue" & grepl("^/masiva/denue/denue_[0-9]", archivos$ruta) &
    !startsWith(archivos$titulo, "|2024/05")
  nuevos <- archivos[suyos, ]
  nuevos$titulo <- sub(paste0("^[|]", ultima), paste0("|", nueva), nuevos$titulo)
  con_fecha <- paste0(
    sub("/", "_", ultima), "/", basename(archivos$ruta[suyos]), "_", substr(ultima, 6, 7), substr(ultima, 3, 4)
  )
  archivos$ruta[suyos] <- paste0("/masiva/denue/", con_fecha)
  archivos$url[suyos] <- paste0("https://www.inegi.org.mx/contenidos", archivos$ruta[suyos], archivos$sufijo[suyos])
  rbind(archivos, nuevos)
}

# Ejecuta una llamada con la red sustituida y devuelve la direccion del primer
# archivo que pide, los mensajes que da y el error con que se detiene, si no
# llega a pedir ninguno.
primera_descarga <- function(llamada, entorno = parent.frame()) {
  local_mocked_bindings(
    inegi_ejecutar = function(solicitud, destino = NULL) {
      stop(structure(class = c("pide", "error", "condition"), list(message = solicitud$url, call = NULL)))
    },
    requiere_paquete = function(...) invisible(TRUE)
  )
  mensajes <- character()
  url <- NA_character_
  error <- NA_character_
  tryCatch(
    withCallingHandlers(
      eval(substitute(llamada), entorno),
      message = function(m) {
        mensajes <<- c(mensajes, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    ),
    pide = function(e) url <<- conditionMessage(e),
    error = function(e) error <<- conditionMessage(e)
  )
  list(url = url, mensajes = mensajes, error = error)
}

# Escribe un registro en un archivo, como los que se publican. `...` cambia
# partes del archivo (esquema, fecha, direcciones o tablas) para las pruebas de
# los que no sirven.
escribir_registro <- function(registro, archivo = withr::local_tempfile(fileext = ".json", .local_envir = entorno),
                              ..., entorno = parent.frame()) {
  contenido <- list(
    esquema = registro_esquema(),
    fecha = attr(registro, "generado"),
    direcciones = as.list(attr(registro, "direcciones")),
    tablas = lapply(registro, function(tabla) {
      celdas <- vapply(tabla, as.character, character(nrow(tabla)))
      celdas[is.na(celdas)] <- ""
      list(columnas = as.list(names(tabla)), filas = unname(matrix(celdas, nrow = nrow(tabla))))
    })
  )
  contenido <- utils::modifyList(contenido, list(...))
  writeLines(enc2utf8(as.character(jsonlite::toJSON(contenido, auto_unbox = TRUE))), archivo, useBytes = TRUE)
  archivo
}

# Registro con las primeras filas de cada tabla, para las pruebas que solo
# miran de donde se toma.
registro_chico <- function(fecha, direcciones = character()) {
  registro <- lapply(registro_paquete(), utils::head, 3)
  attr(registro, "generado") <- fecha
  attr(registro, "direcciones") <- direcciones
  registro
}

# Lo que tienen en comun el registro del paquete y uno ya publicado: las tablas
# del paquete, con las columnas que trae el archivo. Una rama que agrega una tabla
# o una columna no la encuentra en el publicado hasta que llega a master. El
# atributo "faltan" dice cuales son (una columna, como tabla$columna).
registro_en_comun <- function(archivo, modelo = registro_paquete()) {
  tablas <- jsonlite::fromJSON(archivo)$tablas
  comun <- list()
  faltan <- character()
  for (nombre in names(modelo)) {
    columnas <- intersect(names(modelo[[nombre]]), tablas[[nombre]]$columnas)
    if (length(columnas) == 0) {
      faltan <- c(faltan, nombre)
      next
    }
    comun[[nombre]] <- modelo[[nombre]][columnas]
    nuevas <- setdiff(names(modelo[[nombre]]), columnas)
    faltan <- c(faltan, if (length(nuevas) > 0) paste0(nombre, "$", nuevas))
  }
  attr(comun, "faltan") <- faltan
  comun
}

# Prepara una prueba de la consulta en linea sin red: la copia del paquete es del
# 15 de enero de 2027; la ultima copia consultada esta en una carpeta temporal, y
# `en_linea` dice que archivo entrega cada direccion (NULL si no responde). Las
# dos primeras direcciones son "https://uno" y "https://dos". Devuelve un
# entorno que anota las direcciones consultadas.
consulta_simulada <- function(entorno = parent.frame()) {
  carpeta <- withr::local_tempdir(.local_envir = entorno)
  simulada <- new.env()
  simulada$en_linea <- list()
  simulada$consultas <- character()
  simulada$copia <- file.path(carpeta, "importinegi", "registro.json.gz")
  withr::local_options(
    importinegi.registro = "github", importinegi.registro_url = c("https://uno", "https://dos"),
    .local_envir = entorno
  )
  # R CMD check pone esta variable, que apaga la consulta
  withr::local_envvar("_R_CHECK_PACKAGE_NAME_" = NA, .local_envir = entorno)
  del_paquete <- registro_chico("2027-01-15")
  local_mocked_bindings(
    registro_paquete = function() del_paquete,
    registro_ruta_copia = function() simulada$copia,
    registro_pedir = function(direccion, destino) {
      simulada$consultas <- c(simulada$consultas, direccion)
      archivo <- simulada$en_linea[[direccion]]
      !is.null(archivo) && file.copy(archivo, destino, overwrite = TRUE)
    },
    .env = entorno
  )
  memoria_borrar()
  withr::defer(memoria_borrar(), envir = entorno)
  simulada
}

# Empieza otra sesion de R, `dias` despues de la ultima consulta.
otra_sesion <- function(simulada, dias = 0) {
  memoria_borrar()
  simulada$consultas <- character()
  if (file.exists(simulada$copia)) {
    Sys.setFileTime(simulada$copia, Sys.time() - dias * 24 * 3600)
  }
}

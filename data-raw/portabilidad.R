# Pruebas de portabilidad de importinegi: sistema operativo, version de R,
# configuracion regional, carpeta temporal y archivos zip.
#
#   Rscript data-raw/portabilidad.R            # todas las variantes del sistema
#   Rscript data-raw/portabilidad.R <tarea>    # una tarea, en la sesion actual
#
# Se ejecuta desde la carpeta del paquete. Sin argumentos corre, para cada
# variante de configuracion regional y de carpeta temporal del sistema en que
# se ejecuta, las tareas:
#
#   entorno   version de R, de GDAL y de los paquetes; configuracion regional;
#             carpeta temporal y lo que el sistema de archivos admite
#   zip       cada motor de extraccion del paquete con cada zip sintetico de
#             data-raw/portabilidad_zips.R
#   contrato  una llamada por caso de uso contra los servidores locales de las
#             pruebas, con la huella de lo que devuelve
#   rutas     copia local en una carpeta con espacios y acentos, en una ruta de
#             mas de 260 caracteres y en otra unidad de disco
#   pruebas   la bateria de pruebas del paquete (sin las pruebas en vivo)
#   vivo      una descarga pequena por funcion contra el sitio del INEGI
#
# La variable IMPORTINEGI_TAREAS (nombres separados por comas) limita las
# tareas que se corren. La tarea "grandes" (dos archivos nacionales, 1.2 GB)
# solo corre si se nombra ahi.
#
# Nunca termina con error: lo que falla queda escrito. Cada resultado es una
# linea que empieza con "@@|variante|tarea|", en ASCII, para compararla con la
# de otros sistemas (dos huellas iguales quieren decir que la funcion devolvio
# lo mismo byte por byte). La usa la opcion "portabilidad" de la tarea
# .github/workflows/pruebas-en-vivo.yaml.

argumentos <- commandArgs(trailingOnly = TRUE)
tarea <- if (length(argumentos) >= 1) argumentos[1] else "director"
variante <- Sys.getenv("IMPORTINEGI_VARIANTE", "base")
es_windows <- .Platform$OS.type == "windows"

# Salida ------------------------------------------------------------------------

# Texto en ASCII: cada byte que no lo es queda como <xx>.
ascii <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- iconv(x, from = "UTF-8", to = "ASCII", sub = "byte")
  x[is.na(x)] <- "(texto ilegible)"
  gsub("[\r\n\t]+", " ", x)
}
emitir <- function(...) {
  campos <- vapply(list(...), function(campo) paste(ascii(campo), collapse = " "), character(1))
  writeLines(paste(c("@@", variante, campos), collapse = "|"), useBytes = TRUE)
  flush(stdout())
}
recortar <- function(x, n = 160) {
  x <- ascii(x)
  ifelse(nchar(x) > n, paste0(substr(x, 1, n), "..."), x)
}
# Ejecuta una expresion y devuelve su valor o el texto del error.
intentar <- function(expr) {
  avisos <- character()
  valor <- tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) {
        avisos <<- c(avisos, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    ),
    error = function(e) structure(paste0("ERROR: ", conditionMessage(e)), class = "fallo"),
    # Los ayudantes de las pruebas omiten lo que necesita un paquete opcional
    # que no esta instalado.
    skip = function(o) structure(paste0("OMITIDO: ", conditionMessage(o)), class = "fallo")
  )
  attr(valor, "avisos") <- avisos
  valor
}
texto_de <- function(valor, n = 160) {
  avisos <- attr(valor, "avisos")
  texto <- recortar(paste(as.character(unclass(valor)), collapse = ", "), n)
  if (length(avisos) > 0) {
    texto <- paste0(texto, " [aviso: ", recortar(avisos[1], 90), "]")
  }
  texto
}

# Huella de un resultado ---------------------------------------------------------

md5_lineas <- function(x) {
  archivo <- tempfile("huella_")
  on.exit(unlink(archivo))
  conexion <- file(archivo, open = "wb")
  writeLines(x, conexion, sep = "\n", useBytes = TRUE)
  close(conexion)
  unname(tools::md5sum(archivo))
}
md5_bytes <- function(x) {
  archivo <- tempfile("huella_")
  on.exit(unlink(archivo))
  writeBin(x, archivo)
  unname(tools::md5sum(archivo))
}
# Lo que cambia de una corrida a otra sin que cambie el resultado: el puerto
# del servidor local y la carpeta temporal de la sesion.
normalizar <- function(x) {
  x <- enc2utf8(x)
  for (carpeta in unique(c(tempdir(), normalizePath(tempdir(), winslash = "/", mustWork = FALSE),
                           normalizePath(tempdir(), winslash = "\\", mustWork = FALSE)))) {
    x <- gsub(enc2utf8(carpeta), "TMP", x, fixed = TRUE)
  }
  x <- gsub("127\\.0\\.0\\.1:[0-9]+", "127.0.0.1:PUERTO", x)
  gsub("importinegi_[0-9a-f]+", "importinegi_X", x)
}
canonico <- function(x) {
  if (inherits(x, "sfc")) {
    return(md5_bytes(unlist(sf::st_as_binary(x), use.names = FALSE)))
  }
  if (is.factor(x)) return(c("factor", enc2utf8(levels(x)), as.integer(x)))
  if (is.character(x)) return(normalizar(x))
  if (is.numeric(x)) return(sprintf("%.15g", x))
  if (is.list(x)) return(vapply(x, function(e) paste(canonico(e), collapse = "\x1f"), character(1)))
  as.character(x)
}
no_ascii <- function(x) {
  x <- x[!is.na(x)]
  x[grepl("[^\x01-\x7f]", x, useBytes = TRUE)]
}
huella_tabla <- function(d) {
  nombres <- names(d)
  clases <- vapply(d, function(columna) paste(class(columna), collapse = "/"), character(1))
  valores <- unlist(lapply(d, canonico), use.names = FALSE)
  texto <- unlist(lapply(d, function(columna) {
    if (is.character(columna)) columna else if (is.factor(columna)) levels(columna) else NULL
  }), use.names = FALSE)
  raros <- no_ascii(c(texto, nombres))
  atributos <- setdiff(names(attributes(d)), c("names", "row.names", "class", "sf_column", "agr"))
  crs <- if (inherits(d, "sf")) {
    c(sf::st_crs(d)$input, as.character(sf::st_geometry_type(d, by_geometry = FALSE)))
  } else {
    character()
  }
  list(
    forma = paste0(class(d)[1], " ", nrow(d), "x", ncol(d)),
    datos = md5_lineas(c(
      nombres, clases, valores, as.character(attr(d, "row.names")), atributos, crs,
      vapply(atributos, function(a) paste(canonico(attr(d, a)), collapse = "\x1f"), character(1))
    )),
    marcas = if (length(raros) > 0) paste(sort(unique(Encoding(raros)), method = "radix"), collapse = "+") else "ascii",
    validos = all(validUTF8(raros))
  )
}
huella <- function(x) {
  if (inherits(x, "error")) {
    return(list(forma = "ERROR", datos = md5_lineas(normalizar(conditionMessage(x))), marcas = "-", validos = TRUE))
  }
  if (is.data.frame(x)) {
    return(huella_tabla(x))
  }
  # Una capa de terra: sus valores, donde esta cada celda y sus coordenadas
  if (inherits(x, "SpatRaster")) {
    lugar <- sprintf("%.10f", c(as.vector(terra::ext(x)), terra::res(x)))
    return(list(
      forma = paste0("SpatRaster ", paste(dim(x), collapse = "x")),
      datos = md5_lineas(c(
        names(x), canonico(as.vector(terra::values(x))), lugar, as.character(terra::is.lonlat(x)),
        normalizar(attr(x, "fuente"))
      )),
      marcas = "ascii", validos = TRUE
    ))
  }
  if (is.list(x)) {
    partes <- lapply(x, huella)
    return(list(
      forma = paste0("lista[", length(x), "]"),
      datos = md5_lineas(c(names(x), vapply(partes, function(p) paste(p$forma, p$datos), character(1)))),
      marcas = paste(sort(unique(unlist(lapply(partes, function(p) strsplit(p$marcas, "+", fixed = TRUE)[[1]]))), method = "radix"), collapse = "+"),
      validos = all(vapply(partes, function(p) isTRUE(p$validos), logical(1)))
    ))
  }
  list(forma = class(x)[1], datos = md5_lineas(canonico(x)), marcas = "-", validos = TRUE)
}
# Evalua una llamada y emite su huella.
huella_de_llamada <- function(tarea, numero, llamada, entorno = globalenv()) {
  mensajes <- character()
  avisos <- character()
  inicio <- Sys.time()
  valor <- tryCatch(
    withCallingHandlers(
      eval(llamada, envir = entorno),
      message = function(m) {
        mensajes <<- c(mensajes, trimws(conditionMessage(m)))
        invokeRestart("muffleMessage")
      },
      warning = function(w) {
        avisos <<- c(avisos, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) e
  )
  segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
  h <- tryCatch(huella(valor), error = function(e) {
    list(forma = paste("HUELLA FALLIDA:", conditionMessage(e)), datos = "-", marcas = "-", validos = NA)
  })
  emitir(
    tarea, sprintf("%02d", numero), h$forma, h$datos,
    md5_lineas(normalizar(c(mensajes, "--", avisos))),
    paste0("marcas=", h$marcas), paste0("utf8=", h$validos), sprintf("%.1fs", segundos),
    paste(deparse(llamada, width.cutoff = 500L), collapse = ""),
    if (inherits(valor, "error")) recortar(normalizar(conditionMessage(valor)), 220) else "",
    recortar(paste(normalizar(c(mensajes, if (length(avisos) > 0) c("AVISOS:", avisos))), collapse = " // "), 900)
  )
  dudosas <- tryCatch(columnas_dudosas(valor), error = function(e) character())
  if (length(dudosas) > 0) {
    emitir(tarea, sprintf("%02d", numero), "COLUMNAS DUDOSAS", paste(dudosas, collapse = " ; "))
  }
  invisible(valor)
}
# Columnas cuyo nombre no viene del INEGI (lo puso R porque el archivo no lo
# trae: "X", "X.1", "V3") o que tiene caracteres que no son letras, digitos o
# "_": posicion, nombre, clase, cuantos valores no vacios y dos ejemplos.
columnas_dudosas <- function(x) {
  if (is.data.frame(x)) {
    x <- list(x)
  }
  if (!is.list(x)) {
    return(character())
  }
  unlist(lapply(seq_along(x), function(i) {
    tabla <- x[[i]]
    if (!is.data.frame(tabla)) {
      return(character())
    }
    nombres <- setdiff(names(tabla), attr(tabla, "sf_column"))
    raros <- nombres[grepl("^(X|V)[0-9.]*$|^$|[^A-Za-z0-9_]", nombres)]
    vapply(raros, function(nombre) {
      valores <- as.character(tabla[[nombre]])
      llenos <- valores[!is.na(valores) & nzchar(trimws(valores))]
      sprintf("%s[%d] \"%s\" %s: %d de %d con valor (%s)", if (length(x) > 1) paste0(names(x)[i], " ") else "",
              match(nombre, names(tabla)), nombre, class(tabla[[nombre]])[1], length(llenos), length(valores),
              paste(utils::head(unique(llenos), 2), collapse = ", "))
    }, character(1))
  }), use.names = FALSE)
}

# Preparacion comun de las tareas ------------------------------------------------

preparar <- function() {
  Sys.setenv(NOT_CRAN = "true")
  pedida <- Sys.getenv("IMPORTINEGI_LOCALE", "")
  if (nzchar(pedida) && es_windows) {
    suppressWarnings(Sys.setlocale("LC_ALL", pedida))
  }
  suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))
  # Usa la copia del registro que trae el paquete, no la publicada
  options(importinegi.registro = "paquete")
  for (ayudante in c("helper-registro.R", "helper-muestras.R")) {
    sys.source(file.path("tests", "testthat", ayudante), envir = globalenv())
  }
  invisible(pedida)
}
interno <- function(nombre) {
  get(nombre, envir = asNamespace("importinegi"))
}
# Deja listo el servidor local de una familia de funciones mientras viva
# `entorno`.
servidor_local <- function(familia, entorno) {
  switch(familia,
    censo = censo_local(entorno),
    cem = cem_local(entorno),
    dcah = dcah_local(entorno),
    geol = geol_local(entorno),
    mg = marcogeo_local(entorno),
    rnc = rnc_local(entorno),
    suelos = suelos_local(entorno),
    topo = topo_local(entorno),
    usyv = usyv_local(entorno),
    ca = ca_local(entorno),
    ena = ena_local(entorno),
    enaproce = enaproce_local(entorno),
    ce = ce_local(entorno),
    denue = denue_local(entorno),
    cat = {
      censo_local(entorno)
      interno("memoria_borrar")("catalogo_rnm")
    },
    nada = NULL
  )
  invisible(NULL)
}

# Tarea: entorno ------------------------------------------------------------------

tarea_entorno <- function() {
  pedida <- preparar()
  info <- l10n_info()
  emitir("entorno", "R", R.version.string)
  emitir("entorno", "plataforma", R.version$platform, paste(Sys.info()[c("sysname", "release")], collapse = " "))
  emitir("entorno", "configuracion regional pedida", if (nzchar(pedida)) pedida else "(la del sistema)")
  emitir("entorno", "LC_CTYPE", Sys.getlocale("LC_CTYPE"))
  emitir("entorno", "LC_COLLATE", Sys.getlocale("LC_COLLATE"))
  emitir("entorno", "codificacion", paste0(
    "UTF-8=", info[["UTF-8"]], " Latin-1=", info[["Latin-1"]], " MBCS=", info[["MBCS"]],
    " codeset=", if (is.null(info$codeset)) "-" else info$codeset,
    " codepage=", if (is.null(info$codepage)) "-" else info$codepage
  ))
  emitir("entorno", "acentos representables", identical(enc2native("\u00e1\u00f1"), "\u00e1\u00f1"))
  carpeta <- tempdir()
  emitir("entorno", "tempdir", carpeta, paste0("caracteres=", nchar(carpeta)),
         paste0("espacios=", grepl(" ", carpeta, fixed = TRUE)),
         paste0("no_ascii=", length(no_ascii(carpeta)) > 0), paste0("marca=", Encoding(carpeta)))
  emitir("entorno", "TMPDIR", Sys.getenv("TMPDIR", "(sin definir)"))
  emitir("entorno", "copia local por omision", tools::R_user_dir("importinegi", which = "cache"))

  # Lo que admite el sistema de archivos de la carpeta temporal
  prueba <- tempfile("sistema_")
  dir.create(prueba)
  writeLines("a", file.path(prueba, "Mayus.txt"))
  emitir("entorno", "distingue mayusculas", !file.exists(file.path(prueba, "mayus.txt")))
  larga <- file.path(prueba, paste(rep("carpeta_larga_0123456789_0123456789", 8), collapse = "/"))
  escrita <- intentar({
    creada <- dir.create(larga, recursive = TRUE)
    writeLines("a", file.path(larga, "archivo.txt"))
    creada && file.exists(file.path(larga, "archivo.txt"))
  })
  emitir("entorno", "rutas de mas de 260 caracteres", texto_de(escrita), paste0("probada=", nchar(file.path(larga, "archivo.txt"))))
  acentos <- intentar({
    carpeta_acentos <- file.path(prueba, "acent\u00f3s \u00f1")
    creada <- dir.create(carpeta_acentos) && dir.exists(carpeta_acentos)
    en_disco <- setdiff(list.files(prueba), c("Mayus.txt", "carpeta_larga_0123456789_0123456789"))
    paste0(creada, "; bytes del nombre en el disco: ", paste(as.character(charToRaw(en_disco[1])), collapse = ""))
  })
  emitir("entorno", "carpeta con acentos", texto_de(acentos))
  reservado <- intentar({
    writeLines("a", file.path(prueba, "aux.csv"))
    paste(sort(list.files(prueba, pattern = "csv$")), collapse = ",")
  })
  emitir("entorno", "nombres reservados de Windows", texto_de(reservado))
  unlink(prueba, recursive = TRUE)

  emitir("entorno", "orden de sort()", paste(sort(c("b", "A", "a", "B", "_", "1", "Z")), collapse = " "),
         paste0("toupper=", toupper("a\u00f1o")), paste0("tolower=", tolower("A\u00d1O")))
  paquetes <- c(
    "httr2", "curl", "jsonlite", "foreign", "readxl", "sf", "terra", "webfakes", "testthat", "withr", "pkgload"
  )
  versiones <- vapply(paquetes, function(p) {
    if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "NO INSTALADO"
  }, character(1))
  emitir("entorno", "paquetes", paste(paquetes, versiones, collapse = " "))
  emitir("entorno", "libcurl", curl::curl_version()$version, paste0("zlib=", extSoftVersion()[["zlib"]]),
         paste0("iconv=", extSoftVersion()[["iconv"]]))
  if (requireNamespace("terra", quietly = TRUE)) {
    emitir("entorno", "GDAL de terra", terra::gdal())
  }
  if (requireNamespace("sf", quietly = TRUE)) {
    externas <- sf::sf_extSoftVersion()
    emitir("entorno", "GDAL", externas[["GDAL"]], paste0("GEOS=", externas[["GEOS"]]), paste0("PROJ=", externas[["PROJ"]]))
    controladores <- sf::st_drivers()
    emitir("entorno", "controladores", paste(
      vapply(c("ESRI Shapefile", "GPKG"), function(n) paste0(n, "=", n %in% controladores$name), character(1)),
      collapse = " "
    ))
  }
  conversiones <- vapply(c("CP1252", "latin1", "CP437", "CP850", "UTF-16LE"), function(desde) {
    !is.na(suppressWarnings(iconv("a", from = desde, to = "UTF-8")))
  }, logical(1))
  emitir("entorno", "iconv convierte desde", paste(names(conversiones), conversiones, sep = "=", collapse = " "))
}

# Tarea: zip ----------------------------------------------------------------------

zip_motores <- function() {
  list(
    # Lo que R lista del zip
    lista = function(zip) {
      nombres <- utils::unzip(zip, list = TRUE)$Name
      raros <- no_ascii(nombres)
      sprintf("%d nombres; no ASCII %d (marca %s; UTF-8 valido %s); con barra invertida %d", length(nombres), length(raros),
              paste(unique(Encoding(raros)), collapse = "/"), all(validUTF8(raros)), sum(grepl("\\", nombres, fixed = TRUE)))
    },
    # El lector de indices del paquete
    indice = function(zip) {
      indice <- interno("zip_indice_local")(zip)
      sprintf("%d entradas; sin nombre original %d; metodos %s; bytes %s", nrow(indice), sum(is.na(indice$original)),
              paste(sort(unique(indice$metodo)), collapse = ","), format(sum(indice$tamano), scientific = FALSE))
    },
    # cpv_censo(), cpv_conteo() y cpv_intercensal(): el zip completo
    descomprimir = function(zip) {
      carpeta <- interno("inegi_descomprimir")(zip)
      archivos <- list.files(carpeta, recursive = TRUE)
      sprintf("%d archivos; csv %d; dbf %d; shp %d; ruta mas larga dentro de la carpeta %d", length(archivos),
              sum(grepl("[.]csv$", archivos, useBytes = TRUE)), sum(grepl("[.]dbf$", archivos, useBytes = TRUE)),
              sum(grepl("[.]shp$", archivos, useBytes = TRUE)), max(nchar(archivos, type = "bytes")))
    },
    # cpv_*: solo el archivo de la tabla
    poblacion = function(zip) {
      carpeta <- interno("poblacion_descomprimir")(zip, "csv")
      archivos <- interno("buscar_archivos")(carpeta, extension = "csv")
      sprintf("%d csv; primero: %s", length(archivos), paste(readLines(archivos[1], n = 2), collapse = " / "))
    },
    # enoe() y etoe()
    enoe = function(zip) {
      contenido <- interno("enoe_contenido")(zip)
      if (!"sdem" %in% names(contenido$tablas)) {
        return(sprintf("no reconoce ninguna tabla entre %d archivos", length(contenido$archivos)))
      }
      carpeta <- interno("inegi_descomprimir")(zip, anidados = FALSE, archivos = contenido$tablas[["sdem"]])
      datos <- interno("leer_dbf")(interno("buscar_archivos")(carpeta, extension = "dbf")[1])
      sprintf("tablas %s; sdem %s; FOLIO %s", paste(names(contenido$tablas), collapse = ","),
              paste(dim(datos), collapse = "x"), paste(datos[[1]], collapse = ","))
    },
    # cngmd(), cndhf() y las tres de la ENIGH
    gobierno = function(zip) {
      contenido <- interno("gobierno_contenido")(zip, "csv")
      filas <- contenido[contenido$tipo %in% c("datos", "catalogo"), , drop = FALSE]
      extraidos <- interno("gobierno_extraer")(zip, filas)
      sprintf("%s; %s", paste(filas$tipo, filas$tabla, sep = ":", collapse = ","),
              paste(vapply(extraidos$archivos, function(a) readLines(a, n = 2)[2], character(1)), collapse = " + "))
    },
    # sig_mg()
    mapa = function(zip) {
      shp <- interno("marcogeo_extraer_shp")(zip)
      datos <- interno("marcogeo_leer")(shp)
      sprintf("%d fila(s); NOMGEO %s; %s", nrow(datos), datos$NOMGEO[1], paste(sort(list.files(dirname(shp))), collapse = ","))
    },
    # sig_rnc()
    completo = function(zip) {
      carpeta <- tempfile("completo_")
      dir.create(carpeta)
      interno("zip_extraer_completo")(zip, carpeta)
      sprintf("%d archivos", length(list.files(carpeta, recursive = TRUE)))
    }
  )
}
tarea_zip <- function() {
  preparar()
  source(file.path("data-raw", "portabilidad_zips.R"), local = TRUE)
  carpeta <- tempfile("zips_")
  dir.create(carpeta)
  rutas <- vapply(names(zips_sinteticos), function(nombre) {
    ruta <- file.path(carpeta, paste0(nombre, ".zip"))
    writeBin(jsonlite::base64_dec(zips_sinteticos[[nombre]]), ruta)
    ruta
  }, character(1))
  # Donde quedaria un archivo que se saliera de la carpeta de extraccion
  vigiladas <- unique(c(tempdir(), dirname(tempdir()), dirname(dirname(tempdir())), getwd(), dirname(getwd())))
  fugas <- function() {
    list.files(vigiladas, pattern = "^fuera2?_importinegi", full.names = TRUE)
  }
  unlink(fugas())
  motores <- zip_motores()
  if (!requireNamespace("sf", quietly = TRUE)) {
    motores$mapa <- NULL
    emitir("zip", "-", "mapa", "OMITIDO: sf no esta instalado")
  }
  for (nombre in names(rutas)) {
    for (motor in names(motores)) {
      if (nzchar(Sys.getenv("IMPORTINEGI_TRAZA")) || getRversion() < "4.2.0") {
        emitir("zip", nombre, motor, "(inicio)")
      }
      valor <- intentar(motores[[motor]](rutas[[nombre]]))
      fuera <- fugas()
      if (length(fuera) > 0) {
        unlink(fuera)
      }
      emitir("zip", nombre, motor, texto_de(valor, 230),
             if (length(fuera) > 0) paste0("ESCRIBIO FUERA DE SU CARPETA: ", length(fuera), " archivo(s)") else "")
    }
  }
}

# Tarea: contrato -----------------------------------------------------------------

contrato_llamadas <- function() {
  list(
    censo = quote(cpv_censo(2020, estado = "Colima")),
    censo = quote(cpv_censo(2020)),
    censo = quote(cpv_censo(2010, "ageb", estado = "Colima")),
    censo = quote(cpv_censo(2010, "muestra", estado = "Colima")),
    censo = quote(cpv_censo(2010, "muestra")),
    censo = quote(cpv_censo(2010, "localidades", estado = "Colima")),
    censo = quote(cpv_censo(2020, "entorno", estado = "Colima", tabla = "vialidades")),
    censo = quote(cpv_censo(2010, "muestra", estado = "Jalisco")),
    censo = quote(cpv_conteo(2005, estado = "Colima")),
    censo = quote(cpv_conteo(1995, "muestra", estado = "Colima")),
    censo = quote(cpv_intercensal(2015, estado = "Colima")),
    censo = quote(cpv_intercensal(2025, "resultados")),
    censo = quote(cpv_intercensal(2025, "resultados", estado = "Colima")),
    censo = quote(enigh_tradicional(1984)),
    censo = quote(enigh_tradicional(2006, tabla = c("concentrado", "hogares"))),
    censo = quote(enigh_nc(2014)),
    censo = quote(enigh_nc(2008, tabla = c("concentrado", "hogares"))),
    censo = quote(enigh_ns(2024)),
    censo = quote(enigh_ns(2024, estado = "Colima")),
    censo = quote(enigh_ns(2016, tabla = c("viviendas", "hogares"))),
    censo = quote(enoe(2024, 1)),
    censo = quote(enoe(2024, 1, tabla = "viv")),
    censo = quote(enoe(2024, 1, integrar = TRUE)),
    censo = quote(enoe(2024, 1, estado = "Jalisco")),
    censo = quote(enoe(2024, 1, tabla = "sdem", estado = "Jalisco")),
    # Dos columnas de la ENUT 2002 tienen una letra que no es ASCII en el nombre
    censo = quote(enut(2002, tabla = "hogar")),
    censo = quote(enut(2014)),
    censo = quote(enut(2014, "indigena", tabla = "modulo")),
    censo = quote(enut(2019, estado = "Jalisco")),
    censo = quote(enut(2019, "indigena", tabla = "sdem")),
    censo = quote(enut(2024)),
    censo = quote(enut(2024, estado = "Jalisco", tabla = "modulo")),
    # Las formas de la ENADID: factores como texto, respuestas abiertas en una pagina de
    # codigos de DOS que el archivo no declara, mujeres en distinto orden y un CSV
    censo = quote(enadid(1992, estado = "Jalisco")),
    censo = quote(enadid(1997)),
    censo = quote(enadid(2018, tabla = c("hogares", "mujeres"))),
    censo = quote(enadid(2023, estado = "Jalisco")),
    # Las formas de los DBF de la ENDUTIH: con y sin pagina de codigos, y los de
    # Visual FoxPro, con una columna interna
    censo = quote(endutih(2015, estado = "Jalisco")),
    censo = quote(endutih(2019)),
    censo = quote(endutih(2024, estado = "Jalisco")),
    censo = quote(endutih(2025)),
    # Las formas de la ENIF: partes del cuestionario en distinto orden, factores como texto
    # y respuestas abiertas, y un CSV con la entidad en una sola tabla
    censo = quote(enif(2012)),
    censo = quote(enif(2015, tabla = "modulo")),
    censo = quote(enif(2018, estado = "Jalisco")),
    censo = quote(enif(2024, estado = "Jalisco")),
    # Las de la ENASEM: llaves sin ceros, dos archivos en distinto orden y texto en UTF-8
    censo = quote(enasem(2021)),
    censo = quote(enasem(2024)),
    censo = quote(etoe(2020, "abril")),
    censo = quote(etoe(2020, "abril", tabla = "sdem", estado = "Jalisco")),
    censo = quote(etoe(2020, "abril", integrar = TRUE)),
    censo = quote(etoe(2020, "abril", poblacion = "CONAPO")),
    # CSV y Excel, con las claves de los municipios que salen del nombre; los reportes de 2007
    ca = quote(ca(2022, tabla = "04")),
    ca = quote(ca(2022, c("Colima", "Oaxaca"), "11", "municipio")),
    ca = quote(ca(2022, tabla = "agr01", nivel = c("municipio", "cultivo"))),
    ca = quote(ca(2022, tabla = "mo01")),
    ca = quote(ca(2022, tabla = "gan40")),
    ca = quote(ca(2007, tabla = "8")),
    ca = quote(ca(2007, tabla = "84")),
    ca = quote(ca(2007, tabla = "80", nivel = "entidad")),
    # Las formas de la ENA: tablas anchas, con la estimacion en Excel o corregidas; el diccionario; las
    # largas, con la precision por el orden de las celdas o por la cifra, y las claves que salen de un
    # nombre, de un Excel o de la variable
    ena = quote(ena(2012, tabla = c("agricola_ent_estimacion", "pecuaria_ent_estimacion"))),
    ena = quote(ena(2014, tabla = c("agricola_entidad", "agropecuaria_nacional"))),
    ena = quote(ena(2014, tabla = "diccionario")),
    ena = quote(ena(2017, tabla = c("cria01", "ent_cria02", "ent_agri03", "for01"))),
    ena = quote(ena(2017, "Coahuila", "mun_agri13")),
    ena = quote(ena(2019, c("M\u00e9xico", "Veracruz"), c("nac_soci01", "ent_cria01"))),
    ena = quote(ena(2025, tabla = c("agr01", "gan02b", "gan19b", "soc01"))),
    # Los libros de Excel de la ENAPROCE: las dos ediciones, los indicadores que no son de su cifra, los
    # encabezados con las letras de las notas y los libros por entidad, que se descargan por partes
    enaproce = quote(enaproce(2015, "micro", tabla = c("1", "15", "16", "38"))),
    enaproce = quote(enaproce(2015, "tamano", tabla = "14")),
    enaproce = quote(enaproce(2015, "entidad", c("Ciudad de M\u00e9xico", "Chihuahua"), "1")),
    enaproce = quote(enaproce(2015, "entidad", "Chihuahua", "12")),
    enaproce = quote(enaproce(2018, "micro", tabla = "26")),
    enaproce = quote(enaproce(2018, "tamano", tabla = c("13", "17", "53", "54.1"))),
    enaproce = quote(enaproce(2018, "grandes", tabla = "15")),
    enaproce = quote(enaproce(2018, "entidad", "Hidalgo", c("17", "53"))),
    ce = quote(ce(2024)),
    ce = quote(ce(2024, c("Colima", "Aguascalientes"), nivel = c("municipio", "sector"))),
    ce = quote(ce(2004, "Aguascalientes", scian = 2018)),
    ce = quote(ce(2019, "Colima", nivel = "clase", scian = 2018)),
    ce = quote(ce(2024, tabla = "catalogos")),
    ce = quote(ce(2004, tabla = "diccionario", scian = 2018)),
    denue = quote(denue_tablas(2026, "noviembre", "Colima")),
    denue = quote(denue_tablas(2026, 11, "Jalisco", actividad = "61")),
    denue = quote(denue_tablas(2016, "enero", "nacional", actividad = "517")),
    denue = quote(denue_tablas(2012, estado = c("Colima", "Guerrero", "Jalisco"))),
    denue = quote(denue_tablas(2015, estado = c("Aguascalientes", "Guanajuato"))),
    denue = quote(denue_mapas(2026, 11, c("Aguascalientes", "Colima"))),
    denue = quote(denue_mapas(2011, estado = c("Colima", "Zacatecas"))),
    # El nombre de la capa y los de sus campos, con acentos en otra codificacion
    denue = quote(denue_mapas(2010, estado = "M\u00e9xico")),
    denue = quote(denue_mapas(2012, estado = "Coahuila")),
    denue = quote(denue_mapas(2019, "noviembre", "Aguascalientes")),
    # Un raster cuyo nombre esta en una pagina de codigos de DOS, dos que se unen y uno
    # que viene en dos partes
    cem = quote(sig_cem(2025, "Ciudad de M\u00e9xico")),
    cem = quote(sig_cem(2013, c("Ciudad de M\u00e9xico", "Morelos"), 120)),
    cem = quote(sig_cem(2013, "nacional", 60)),
    # Las tres maneras de declarar la codificacion: "ISO 88591", ninguna y UTF-8
    dcah = quote(sig_dcah(2023)),
    dcah = quote(sig_dcah(2025, "Colima")),
    dcah = quote(sig_dcah(2026, c("Colima", "Nayarit"))),
    # Un zip dentro de otro, con un nombre que no esta en UTF-8; espacios en el nombre de la
    # capa; texto en UTF-8 sin declararlo; magnitudes que pasan a texto, y letras que se
    # reponen. De las cartas unidas, solo la tabla: las coordenadas transformadas cambian en
    # las ultimas cifras de una version de PROJ a otra
    geol = quote(sig_geol("subprovincias")),
    geol = quote(sig_geol("minas")),
    geol = quote(sig_geol("movimientos")),
    geol = quote(sig_geol("sismos")),
    geol = quote(sig_geol("muestras_sedimentarias")),
    geol = quote(sig_geol("muestras_fosiles")),
    geol = quote(sig_geol("rocas", "E14-2")),
    geol = quote(sf::st_drop_geometry(sig_geol("rocas", c("E14-2", "E14-5")))),
    mg = quote(sig_mg(2025, "municipios")),
    mg = quote(sig_mg(2025, "municipios", estado = "Colima")),
    mg = quote(sig_mg(2025, "manzanas")),
    mg = quote(sig_mg(2025, "municipios", estado = c("nacional", "Colima"))),
    rnc = quote(sig_rnc(2024, "puente")),
    rnc = quote(sig_rnc(2024, "tarifas")),
    rnc = quote(sig_rnc(2014, "puente")),
    # Nombres de columna con acentos, sin la codificacion declarada; un espacio en el nombre
    # del archivo, y la extension .CPG en mayusculas
    suelos = quote(sig_suelos(1980, "perfiles")),
    suelos = quote(sig_suelos(2002, "perfiles")),
    suelos = quote(sig_suelos(2002, "suelos")),
    suelos = quote(sig_suelos(2008, "erosi\u00f3n")),
    suelos = quote(sig_suelos(2013, "perfiles")),
    # Una capa en tres partes, y una de ellas con otra codificacion; dos entidades que se unen,
    # y los nombres de la escala 1:250 000
    topo = quote(sig_topo(2026, "corriente_ag_l", "nacional")),
    topo = quote(sig_topo(2025, "corriente_ag_l", "nacional")),
    topo = quote(sig_topo(2024, "presa")),
    topo = quote(sig_topo(2025, "presa_l", c("Aguascalientes", "Zacatecas"))),
    topo = quote(sig_topo(2023, "localidad_a", escala = 250000)),
    usyv = quote(sig_usyv(1993, "cultivos")),
    usyv = quote(sig_usyv(2011, "vegetaci\u00f3n")),
    usyv = quote(sig_usyv(2023, "union")),
    censo = quote(cngmd(2021, "ayuntamiento", "alcaldias")),
    censo = quote(cngmd(2021, "ayuntamiento", "alcald\u00edas", estado = "Ciudad de M\u00e9xico")),
    censo = quote(cngmd(2021, "ayuntamiento", "alcaldias", tabla = "diccionario")),
    censo = quote(cngmd(2021, "ayuntamiento", "alcaldias", tabla = "zzz")),
    censo = quote(cndhf(2025, "proteccion", "hechos violatorios")),
    censo = quote(cndhf(2025, "protecci\u00f3n", "hechos violatorios", tabla = "catalogos")),
    censo = quote(cndhf(2021, "proteccion", "seguimiento", tabla = "indice")),
    censo = quote(cndhe(2019, "estructura", "funciones espec\u00edficas")),
    censo = quote(cndhe(2017, "estructura", "Estructura organizacional", tabla = "desccons")),
    censo = quote(cnge(2025, "administracion", "recursos humanos", estado = "Yucat\u00e1n")),
    censo = quote(cnge(2023, "medio_ambiente", "otros temas")),
    censo = quote(cnge(2022, "catastro", "resguardo", tabla = "catalogos")),
    censo = quote(cngspspe(2020, "seguridad", "presuntos delitos", estado = "Coahuila")),
    censo = quote(cngspspe(2019, "medio_ambiente")),
    censo = quote(cngspspe(2018, "administracion", "estructura organizacional")),
    censo = quote(cngspspe(2012, "seguridad", "ejercicio", tabla = "catalogos")),
    censo = quote(cngf(2017, "administracion", "recursos humanos")),
    censo = quote(cngf(2023, "administracion", "recursos materiales")),
    censo = quote(cngf(2024, "programas_sociales")),
    censo = quote(cngf(2025, "empresas", "recursos humanos de petr\u00f3leos")),
    censo = quote(cnije(2021, "penal", "caracter\u00edsticas geogr\u00e1ficas", estado = "Coahuila")),
    censo = quote(cnije(2017, "estructura", "recursos presupuestales")),
    censo = quote(cnije(2014, "alternativa", "recursos humanos")),
    censo = quote(cnije(2012, "estructura", "jurisdiccionales")),
    censo = quote(cnije(2011, "estructura", "ejercicio de funciones")),
    censo = quote(cntaippdpe(2016, "estructura", "recursos humanos")),
    censo = quote(cntaippdpe(2019, "estructura", "recursos humanos", tabla = "indice")),
    censo = quote(cntaippdpe(2023, "garantia", "medios de impugnaci\u00f3n", estado = "Nuevo Le\u00f3n")),
    cat = quote(catalogo_inegi()),
    cat = quote(catalogo_inegi(buscar = "poblaci\u00f3n")),
    cat = quote(catalogo_inegi(year = 2020)),
    cat = quote(catalogo_inegi(year = "zzz")),
    cat = quote(catalogo_inegi(id = 632)),
    nada = quote(bases_importinegi()),
    nada = quote(bases_importinegi("cpv_censo", 2020)),
    nada = quote(bases_importinegi(year = 1800))
  )
}
con_servidor <- function(tarea, numero, familia, llamada) {
  entorno <- environment()
  servidor_local(familia, entorno)
  huella_de_llamada(tarea, numero, llamada)
}
tarea_contrato <- function() {
  preparar()
  llamadas <- contrato_llamadas()
  for (i in seq_along(llamadas)) {
    resultado <- tryCatch(
      con_servidor("contrato", i, names(llamadas)[i], llamadas[[i]]),
      error = function(e) emitir("contrato", sprintf("%02d", i), "NO SE PUDO EJECUTAR", recortar(conditionMessage(e), 220)),
      skip = function(o) emitir("contrato", sprintf("%02d", i), "OMITIDO", recortar(conditionMessage(o), 220))
    )
  }
}

# Tarea: rutas --------------------------------------------------------------------

# Otra unidad de disco (en Windows) u otro sistema de archivos (en Linux), o
# NULL si no hay. `raiz = TRUE` devuelve la raiz de la unidad con su barra
# final ("D:/"), como la escribiria una persona.
rutas_otra_unidad <- function(raiz = FALSE) {
  if (es_windows) {
    actual <- toupper(substr(normalizePath(tempdir(), winslash = "/"), 1, 2))
    candidatas <- setdiff(c("C:", "D:", "E:"), actual)
    candidatas <- candidatas[dir.exists(paste0(candidatas, "/"))]
    if (length(candidatas) == 0) {
      return(NULL)
    }
    return(if (raiz) paste0(candidatas[1], "/") else paste0(candidatas[1], "/importinegi_portabilidad"))
  }
  if (raiz) {
    return(NULL)
  }
  if (dir.exists("/dev/shm") && file.access("/dev/shm", 2) == 0) {
    return("/dev/shm/importinegi_portabilidad")
  }
  NULL
}
rutas_caso <- function(nombre, carpeta) {
  entorno <- environment()
  if (is.null(carpeta)) {
    emitir("rutas", nombre, "OMITIDO: no hay otra unidad de disco en este sistema")
    return(invisible(NULL))
  }
  unlink(carpeta, recursive = TRUE)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  llamadas <- list(
    censo = quote(cpv_censo(2020, estado = "Colima")),
    censo = quote(enigh_ns(2024, estado = "Colima")),
    censo = quote(cngmd(2021, "ayuntamiento", "alcaldias")),
    ca = quote(ca(2007, "Oaxaca", "84")),
    ena = quote(ena(2025, "Sonora", "agr01")),
    enaproce = quote(enaproce(2018, "entidad", "Hidalgo", "17")),
    ce = quote(ce(2024, "Colima")),
    denue = quote(denue_tablas(2026, 11, "Colima")),
    # sf lee la capa dentro del zip: depende de la ruta de la copia
    denue = quote(denue_mapas(2026, 11, "Colima")),
    cem = quote(sig_cem(2025, "Morelos")),
    dcah = quote(sig_dcah(2026, "Colima")),
    geol = quote(sig_geol("estructuras", c("E14-2", "E14-5"))),
    mg = quote(sig_mg(2025, "municipios", estado = "Colima")),
    rnc = quote(sig_rnc(2024, "puente")),
    suelos = quote(sig_suelos(2002, "perfiles")),
    topo = quote(sig_topo(2025, "presa_l", c("Aguascalientes", "Zacatecas"))),
    usyv = quote(sig_usyv(2014, "union"))
  )
  for (i in seq_along(llamadas)) {
    resultado <- intentar({
      local({
        aqui <- environment()
        servidor_local(names(llamadas)[i], aqui)
        withr::local_options(list(importinegi.cache = TRUE, importinegi.cache_dir = carpeta), .local_envir = aqui)
        mensajes <- character()
        primera <- withCallingHandlers(eval(llamadas[[i]], envir = globalenv()),
          message = function(m) mensajes <<- c(mensajes, conditionMessage(m)))
        segunda <- withCallingHandlers(eval(llamadas[[i]], envir = globalenv()),
          message = function(m) mensajes <<- c(mensajes, conditionMessage(m)))
        guardados <- list.files(carpeta, recursive = TRUE)
        sprintf("iguales=%s; usa la copia=%s; archivos en la copia=%d; ruta mas larga=%d",
                identical(huella(primera)$datos, huella(segunda)$datos), any(grepl("copia local", mensajes)),
                length(guardados), if (length(guardados) > 0) max(nchar(file.path(carpeta, guardados))) else 0L)
      })
    })
    emitir("rutas", nombre, paste(deparse(llamadas[[i]]), collapse = ""), texto_de(resultado, if (inherits(resultado, "fallo")) 900 else 260))
  }
}
tarea_rutas <- function() {
  preparar()
  emitir("rutas", "carpetas", paste0("tempdir=", nchar(tempdir()), " caracteres"))
  rutas_caso("acentos y espacios", file.path(tempdir(), "copia con espacios y acent\u00f3s \u00f1"))
  rutas_caso("ruta de mas de 260 caracteres", file.path(tempdir(), paste(rep("copia_larga_0123456789_0123456789", 8), collapse = "/")))
  rutas_caso("otra unidad de disco", rutas_otra_unidad())
  rutas_caso("carpeta escrita con barra final", paste0(file.path(tempdir(), "copia_con_barra_final"), "/"))
  # La raiz de otra unidad ("D:/"): la carpeta de la copia queda con dos
  # barras seguidas al principio. Lo que se guarda se borra al terminar.
  raiz <- rutas_otra_unidad(raiz = TRUE)
  if (!is.null(raiz)) {
    antes <- list.files(raiz)
    resultado <- intentar({
      local({
        aqui <- environment()
        servidor_local("censo", aqui)
        withr::local_options(list(importinegi.cache = TRUE, importinegi.cache_dir = raiz), .local_envir = aqui)
        datos <- cpv_censo(2020, estado = "Colima")
        paste0("bien: ", nrow(datos), " filas; ", interno("ruta_cache")("https://www.inegi.org.mx/contenidos/x.zip"))
      })
    })
    unlink(file.path(raiz, setdiff(list.files(raiz), antes)), recursive = TRUE)
    emitir("rutas", "raiz de otra unidad", "cpv_censo(2020, estado = \"Colima\")", texto_de(resultado, 900))
  }
  rutas_caso("ruta relativa", file.path("portabilidad_copia_relativa"))
  # Una carpeta donde no se puede escribir: el mensaje debe decirlo
  ocupada <- tempfile("ocupada_")
  writeLines("a", ocupada)
  rutas_caso("carpeta que no se puede crear", file.path(ocupada, "copia"))
}

# Tarea: pruebas ------------------------------------------------------------------

tarea_pruebas <- function() {
  preparar()
  lista <- testthat::test_local(".", reporter = "silent", stop_on_failure = FALSE, stop_on_warning = FALSE)
  tabla <- as.data.frame(lista)
  emitir("pruebas", "resumen", sprintf(
    "archivos %d | bloques %d | FAIL %d | ERROR %d | WARN %d | SKIP %d | PASS %d | %.0f s", length(unique(tabla$file)), nrow(tabla),
    sum(tabla$failed), sum(tabla$error), sum(tabla$warning), sum(tabla$skipped), sum(tabla$passed), sum(tabla$real)
  ))
  emitidas <- 0
  for (bloque in lista) {
    for (resultado in bloque$results) {
      tipo <- if (inherits(resultado, "expectation_warning")) "advertencia" else "falla"
      if (inherits(resultado, c("expectation_failure", "expectation_error", "expectation_warning")) && emitidas < 80) {
        emitidas <- emitidas + 1
        emitir("pruebas", tipo, bloque$file, bloque$test, class(resultado)[1], recortar(conditionMessage(resultado), 420))
      }
    }
  }
  omitidas <- unlist(lapply(lista, function(bloque) {
    vapply(Filter(function(r) inherits(r, "expectation_skip"), bloque$results), function(r) conditionMessage(r), character(1))
  }))
  if (length(omitidas) > 0) {
    cuenta <- sort(table(sub("^Reason: ", "", omitidas)), decreasing = TRUE)
    for (i in seq_along(cuenta)) {
      emitir("pruebas", "omitidas", as.integer(cuenta[i]), recortar(names(cuenta)[i], 160))
    }
  }
}

# Tarea: vivo ---------------------------------------------------------------------

vivo_llamadas <- function() {
  list(
    quote(cpv_censo(2020, estado = "Colima")),
    quote(cpv_censo(2010, estado = "Colima")),
    quote(cpv_censo(2020, "muestra", estado = "Colima", tabla = "viviendas")),
    quote(cpv_conteo(2005, estado = "Colima")),
    quote(cpv_intercensal(2015, estado = "Colima", tabla = "viviendas")),
    quote(cpv_intercensal(2025, "resultados", estado = "Colima")),
    quote(enigh_tradicional(1984)),
    quote(enigh_nc(2014)),
    quote(enigh_ns(2024, estado = "Colima")),
    quote(enoe(2024, 1, estado = "Colima", tabla = "viv")),
    # Dos columnas con una letra que no es ASCII en el nombre
    quote(enut(2002, tabla = "hogar")),
    quote(enut(2019, "indigena", tabla = "vivienda")),
    # Respuestas abiertas en una pagina de codigos de DOS que el archivo no declara
    quote(enadid(1992, tabla = c("mujeres", "migrantes"))),
    # Dos archivos con las mismas personas en distinto orden, y llaves sin sus ceros
    quote(enasem(2021, tabla = c("fallecidas", "variables_creadas"))),
    quote(endutih(2025, estado = "Colima")),
    # Respuestas abiertas en la pagina de codigos 1252
    quote(enif(2015, tabla = "modulo")),
    quote(etoe(2020, "abril", tabla = "viv")),
    # Las dos formas de los Censos Economicos: sin y con marca de orden de bytes,
    # tabuladores en las claves y una coma de mas en cada fila
    quote(ca(2022, "Oaxaca", "11", "municipio")),
    quote(ca(2022, tabla = "mo01", nivel = "entidad")),
    quote(ca(2007, "Michoac\u00e1n", "84")),
    # Los datos abiertos de la ENA y sus tabulados en Excel, de donde salen la precision, la
    # estimacion de 2014 y una tabla de 2025
    quote(ena(2014, "Jalisco", "agricola_entidad")),
    quote(ena(2017, "Veracruz", "ent_agri03")),
    quote(ena(2019, tabla = "nac_soci01")),
    quote(ena(2025, tabla = c("agr01", "gan02b"))),
    # Los libros de Excel de la ENAPROCE y los de una entidad, que se descargan por partes
    quote(enaproce(2015, "micro", tabla = c("15", "16"))),
    quote(enaproce(2015, "entidad", "Chihuahua", "12")),
    quote(enaproce(2018, "sector", tabla = c("1", "53"))),
    quote(enaproce(2018, "entidad", "Ciudad de M\u00e9xico", "17")),
    quote(ce(2024, "Colima", nivel = "sector")),
    quote(ce(2004, "Colima", scian = 2018)),
    quote(ce(2024, tabla = "catalogos")),
    # La edicion mas reciente y una de 2010, cuya capa tiene un nombre con acentos en
    # una pagina de codigos de DOS (5 MB)
    quote(denue_tablas(2026, "noviembre", "nacional", actividad = "55")),
    quote(denue_mapas(2026, "noviembre", "nacional", actividad = "55")),
    quote(denue_mapas(2010, estado = "Quer\u00e9taro")),
    # Los dos formatos del Continuo de Elevaciones Mexicano: TIFF, con el nombre en una
    # pagina de codigos de DOS, y BIL, en dos entidades que se unen
    quote(sig_cem(2025, "Ciudad de M\u00e9xico")),
    quote(sig_cem(2013, c("Ciudad de M\u00e9xico", "Morelos"), 120)),
    # Texto en Latin-1 con el .cpg "ISO 88591", que GNU libiconv no reconoce, y sin
    # .cpg
    quote(sig_dcah(2023, "Colima")),
    quote(sig_dcah(2025, "Colima")),
    quote(sig_dcah(2026, "Colima")),
    # Espacios en el nombre de la capa, letras que se reponen y un zip dentro de otro
    quote(sig_geol("minas")),
    quote(sig_geol("muestras_sedimentarias")),
    quote(sig_geol("rocas", "E14-2")),
    quote(sig_mg(2025, "municipios", estado = "Colima")),
    quote(sig_mg(2018, "municipios", estado = "Colima", version = "febrero")),
    # Producto con zip anidados y comprimidos, nombres que no son ASCII y
    # capas en Latin-1 sin archivo .cpg (59 MB)
    quote(sig_mg(2010, "municipios", estado = "Colima", version = "5.0.A")),
    quote(sig_rnc(2024, "puente")),
    quote(sig_rnc(2024, "tarifas")),
    quote(sig_rnc(2014, "puente")),
    # Nombres de columna en Latin-1, sin la pagina de codigos en el DBF
    quote(sig_suelos(2002, "perfiles")),
    quote(sig_suelos(2013, "perfiles")),
    # Una capa de un zip de 13 GB, una de la escala 1:250 000 y una de un archivo por entidad, que esta
    # en otro servidor
    quote(sig_topo(2026, "presa_l")),
    quote(sig_topo(2023, "cementerio_a", escala = 250000)),
    quote(sig_topo(2025, "presa_l", estado = "Aguascalientes")),
    quote(sig_usyv(2014, "cultivos")),
    quote(cngmd(2021, "ayuntamiento", "alcaldias")),
    # Zip con nombres en una pagina de codigos de DOS, con "\\" como separador
    # y con las rutas internas mas largas del registro
    quote(cngmd(2011, "ayuntamiento", "ayu_comisiones")),
    quote(cngmd(2015, "catastro", "estructura_organizacional_catastro")),
    quote(cndhf(2017, "estructura", "admon_archivo_gestion")),
    quote(cndhf(2025, "proteccion", "hechos violatorios")),
    # Acentos danados, listas de municipios que se unen y una tabla en DBF
    quote(cndhe(2019, "estructura", "funciones espec\u00edficas")),
    quote(cndhe(2020, "proteccion", "capacitaci\u00f3n")),
    quote(cndhe(2017, "estructura", "Estructura organizacional")),
    # Una tabla separada con tabuladores y una lista de municipios
    quote(cnge(2023, "medio_ambiente", "otros_temas")),
    quote(cnge(2025, "catastro", "impuesto_predial", estado = "Yucat\u00e1n")),
    # Columnas con el tipo de dato en su nombre, una tabla en DBF y un catalogo cuyo nombre
    # esta en la pagina de codigos de DOS
    quote(cngspspe(2019, "medio_ambiente")),
    quote(cngspspe(2018, "administracion", "estructura_rechuma")),
    quote(cngspspe(2012, "seguridad", "sp_ejercicio", tabla = "catalogos")),
    # Una bitacora entre las tablas y un diccionario entre los catalogos
    quote(cngf(2019, "administracion", "recursos_humanos")),
    quote(cngf(2019, "administracion", "estruc_organizacional", tabla = "catalogos")),
    # Colonias que perdieron la enie y cantidades con comas
    quote(cngf(2020, "administracion", "recursos_materiales")),
    quote(cngf(2024, "programas_sociales")),
    # Una carpeta con su nombre en la pagina de codigos de DOS, tablas de los microdatos y un
    # zip listado como CSV que trae DBF
    quote(cnije(2011, "estructura", "ejercicio_de_funciones_especificas")),
    quote(cnije(2012, "estructura", "organos_jurisdiccionales")),
    quote(cnije(2014, "alternativa", "estructura_org_rec_hum_alternativa")),
    # Indice que sale del diccionario y carpetas separadas con "\\"
    quote(cntaippdpe(2017, "garantia", "denuncias_actos", tabla = "indice")),
    quote(cntaippdpe(2023, "garantia", "denun_acto_omisi")),
    quote(catalogo_inegi(buscar = "poblaci\u00f3n y vivienda")),
    quote(bases_importinegi("enoe", 2024))
  )
}
tarea_vivo <- function() {
  preparar()
  llamadas <- vivo_llamadas()
  antes <- sum(file.size(list.files(tempdir(), recursive = TRUE, full.names = TRUE)), na.rm = TRUE)
  for (i in seq_along(llamadas)) {
    huella_de_llamada("vivo", i, llamadas[[i]])
  }
  despues <- sum(file.size(list.files(tempdir(), recursive = TRUE, full.names = TRUE)), na.rm = TRUE)
  emitir("vivo", "carpeta temporal al terminar", sprintf("%.1f MB mas", (despues - antes) / 1024^2))
}

# Tarea: grandes ------------------------------------------------------------------

# Los dos archivos nacionales que el censo de zip (data-raw/censo_zip.R) marca
# como distintos del resto: la muestra del Censo 2020 esta comprimida con
# Deflate64 (464 MB) y la de la Encuesta Intercensal 2025 usa las estructuras
# zip64 (727 MB). Solo corre si se pide: IMPORTINEGI_TAREAS=grandes.
tarea_grandes <- function() {
  preparar()
  huella_de_llamada("grandes", 1, quote(cpv_censo(2020, "muestra", estado = "nacional", tabla = "migrantes")))
  huella_de_llamada("grandes", 2, quote(cpv_intercensal(2025, estado = "nacional", tabla = "migrantes")))
}

# Director ------------------------------------------------------------------------

director_variantes <- function(raro) {
  todas <- c("entorno", "zip", "contrato", "rutas", "pruebas")
  sistema <- Sys.info()[["sysname"]]
  antigua <- getRversion() < "4.2.0"
  if (sistema == "Windows") {
    return(list(
      list(nombre = "base", locale = "", tmp = "", tareas = c(todas, "vivo")),
      list(nombre = "es_MX", locale = if (antigua) "Spanish_Mexico.1252" else "Spanish_Mexico.utf8", tmp = raro, tareas = c(todas, "vivo")),
      # Desde R 4.2 la sesion de Windows trabaja en UTF-8; al cambiarla a la
      # pagina 1252, las rutas con acentos ya no corresponden a su
      # codificacion: esta variante usa la carpeta temporal por omision.
      if (!antigua) list(nombre = "cp1252", locale = "Spanish_Mexico.1252", tmp = "", tareas = todas),
      list(nombre = "C", locale = "C", tmp = "", tareas = c("entorno", "zip", "contrato"))
    ))
  }
  latin1 <- if (sistema == "Darwin") "es_MX.ISO8859-1" else "es_MX.ISO-8859-1"
  list(
    list(nombre = "base", locale = "", tmp = "", tareas = c(todas, "vivo")),
    list(nombre = "es_MX", locale = "es_MX.UTF-8", tmp = raro, tareas = c(todas, "vivo")),
    # En Linux y macOS los nombres de carpeta estan en UTF-8: con una sesion en
    # Latin-1 no corresponden a su codificacion, asi que esta variante usa la
    # carpeta temporal por omision.
    list(nombre = "latin1", locale = latin1, tmp = "", tareas = todas),
    list(nombre = "C", locale = "C", tmp = "", tareas = c("entorno", "zip", "contrato"))
  )
}
director <- function() {
  solo <- trimws(strsplit(Sys.getenv("IMPORTINEGI_TAREAS", ""), ",", fixed = TRUE)[[1]])
  raiz <- Sys.getenv("RUNNER_TEMP", dirname(tempdir()))
  rscript <- file.path(R.home("bin"), if (es_windows) "Rscript.exe" else "Rscript")
  # R no arranca si su carpeta temporal tiene espacios (en Windows los evita
  # con los nombres cortos del sistema, si el disco los tiene): se usa la
  # carpeta con espacios y acentos si R la acepta y, si no, la que solo tiene
  # acentos.
  sirve <- function(carpeta) {
    dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
    anterior <- Sys.getenv("TMPDIR", unset = NA)
    on.exit(if (is.na(anterior)) Sys.unsetenv("TMPDIR") else Sys.setenv(TMPDIR = anterior))
    Sys.setenv(TMPDIR = carpeta)
    salida <- suppressWarnings(tryCatch(
      system2(rscript, c("-e", shQuote("cat('listo')", type = if (es_windows) "cmd" else "sh")), stdout = TRUE, stderr = TRUE),
      error = function(e) ""
    ))
    any(grepl("listo", salida, fixed = TRUE))
  }
  raro <- file.path(raiz, "acent\u00f3\u00f1", "con espacios y acent\u00f3s")
  if (!sirve(raro)) {
    cat("@@|director|carpeta temporal|R no arranca con espacios en TMPDIR: se usa una carpeta que solo tiene acentos\n")
    raro <- file.path(raiz, "acent\u00f3\u00f1", "m\u00e1s_acent\u00f3s")
    if (!sirve(raro)) {
      cat("@@|director|carpeta temporal|R tampoco arranca con acentos en TMPDIR: las variantes usan la carpeta por omision\n")
      raro <- ""
    }
  }
  originales <- Sys.getenv(c("TMPDIR", "LC_ALL", "LANG", "IMPORTINEGI_VARIANTE", "IMPORTINEGI_LOCALE"), unset = NA)
  on.exit({
    for (nombre in names(originales)) {
      if (is.na(originales[[nombre]])) Sys.unsetenv(nombre) else do.call(Sys.setenv, stats::setNames(list(originales[[nombre]]), nombre))
    }
  }, add = TRUE)
  variantes <- Filter(Negate(is.null), director_variantes(raro))
  if ("grandes" %in% solo) {
    variantes[[1]]$tareas <- c(variantes[[1]]$tareas, "grandes")
  }
  for (v in variantes) {
    Sys.setenv(IMPORTINEGI_VARIANTE = v$nombre, IMPORTINEGI_LOCALE = v$locale)
    if (nzchar(v$tmp)) Sys.setenv(TMPDIR = v$tmp) else if (is.na(originales[["TMPDIR"]])) Sys.unsetenv("TMPDIR") else Sys.setenv(TMPDIR = originales[["TMPDIR"]])
    if (!es_windows) {
      if (nzchar(v$locale)) {
        Sys.setenv(LC_ALL = v$locale, LANG = v$locale)
      } else {
        if (is.na(originales[["LC_ALL"]])) Sys.unsetenv("LC_ALL") else Sys.setenv(LC_ALL = originales[["LC_ALL"]])
        if (is.na(originales[["LANG"]])) Sys.unsetenv("LANG") else Sys.setenv(LANG = originales[["LANG"]])
      }
    }
    for (una in v$tareas) {
      if (length(solo) > 0 && !una %in% solo) {
        next
      }
      cat(sprintf("\n##### variante %s | tarea %s\n", v$nombre, una))
      flush(stdout())
      inicio <- Sys.time()
      estado <- tryCatch(
        system2(rscript, c(file.path("data-raw", "portabilidad.R"), una), timeout = 2400),
        error = function(e) conditionMessage(e), warning = function(w) conditionMessage(w)
      )
      cat(sprintf("@@|%s|%s|FIN|estado=%s|%.0f s\n", v$nombre, una, ascii(as.character(estado))[1],
                  as.numeric(difftime(Sys.time(), inicio, units = "secs"))))
      flush(stdout())
    }
  }
}

# Ejecucion -----------------------------------------------------------------------

tareas <- list(
  entorno = tarea_entorno, zip = tarea_zip, contrato = tarea_contrato,
  rutas = tarea_rutas, pruebas = tarea_pruebas, vivo = tarea_vivo, grandes = tarea_grandes
)
if (identical(tarea, "director")) {
  director()
} else if (tarea %in% names(tareas)) {
  tryCatch(
    tareas[[tarea]](),
    error = function(e) emitir(tarea, "ERROR FATAL", recortar(conditionMessage(e), 400))
  )
} else {
  stop("Tarea desconocida: ", tarea, ". Tareas: ", paste(names(tareas), collapse = ", "), ".")
}

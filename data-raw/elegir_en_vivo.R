# Que pruebas en vivo corren en un pull request.
#
#   Rscript data-raw/elegir_en_vivo.R [commit]
#
# Se ejecuta desde la carpeta del paquete. Compara los archivos con los de otro
# commit y elige las pruebas en vivo (tests/testthat/test-en-vivo-*.R) que usan
# algo de lo que cambio, directamente o a traves de otras funciones. Por omision,
# el commit es HEAD^1: GitHub prueba el pull request ya unido con master, y el
# primer padre de esa union es master.
#
# - Si solo se agrega o cambia una funcion de descarga, corren las suyas.
# - Si cambia codigo que usan varias, corren las de todas las que lo usan. El de
#   descargar y el de corregir el texto lo usan todas.
# - Una fila del registro cuenta para las funciones de su proyecto.
# - No cuentan los comentarios, la ayuda, bases_importinegi() ni la consulta del
#   registro en linea: con eso no se lee ninguna base, y lo revisa la bateria sin
#   red, que corre completa en cada pull request (R-CMD-check.yaml).
#
# Siempre corren las del catalogo y las del registro, que tardan unos segundos. Si
# algo impide comparar, corren todas.
#
# Escribe que eligio y por que, tambien en el resumen de la ejecucion en GitHub, y
# deja en la salida "filtro" del paso la expresion regular para testthat. La usa
# .github/workflows/pruebas-en-vivo.yaml. Si esa tarea se ejecuta a mano, corren
# todas: asi se hace antes de publicar una version. Tambien corren todas cada tres
# meses (pruebas-en-vivo-trimestral.yaml).

siempre <- c("catalogo", "registro")

# Funciones por las que no pasa la descarga de ninguna base: bases_importinegi() solo
# da la lista, y registro_elegir() consulta el registro en linea, que las pruebas no
# usan (tests/testthat/setup.R). La unica que lo consulta es la del registro.
sin_descarga <- c("bases_importinegi", "registro_elegir")

# Tablas del registro que reunen varios proyectos, con la columna que dice de cual es
# cada fila. En las demas, el nombre de la tabla empieza con el del proyecto.
de_varios <- c(
  archivos = "proyecto", poblacion_bases = "programa", poblacion_tablas = "programa", enigh_tablas = "programa",
  gobierno_modulos = "programa", patrones = "clave", versiones = "funcion"
)

# Lectura -----------------------------------------------------------------------

# Nombres y textos que aparecen en una lista de expresiones. Los textos cuentan porque
# las funciones piden por su nombre el proyecto y las tablas del registro, y las
# pruebas, algunas funciones. Avanza por niveles: cada llamada se sustituye por sus
# partes hasta que no queda ninguna.
menciones <- function(expresiones) {
  encontrados <- character()
  while (length(expresiones) > 0) {
    es_nombre <- vapply(expresiones, is.symbol, logical(1))
    es_texto <- vapply(expresiones, is.character, logical(1))
    encontrados <- c(encontrados, vapply(expresiones[es_nombre], as.character, character(1)), unlist(expresiones[es_texto]))
    con_partes <- vapply(expresiones, is.recursive, logical(1))
    expresiones <- unlist(lapply(expresiones[con_partes], as.list), recursive = FALSE)
  }
  unique(encontrados)
}

# Expresiones de un archivo de R, sin los comentarios.
leer_expresiones <- function(archivo) {
  as.list(parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
}

# Funciones y constantes del paquete y de las utilidades de las pruebas, por nombre, y
# cada archivo de pruebas en vivo, completo, con el nombre del archivo. Lo que un
# archivo de codigo hace fuera de sus funciones lleva tambien el nombre del archivo.
leer_codigo <- function(carpeta) {
  pruebas <- file.path(carpeta, "tests", "testthat")
  codigo <- c(
    list.files(file.path(carpeta, "R"), pattern = "[.]R$", full.names = TRUE),
    list.files(pruebas, pattern = "^(helper|setup).*[.]R$", full.names = TRUE)
  )
  objetos <- list()
  for (archivo in codigo) {
    for (expresion in leer_expresiones(archivo)) {
      # NULL y "_PACKAGE" solo llevan la ayuda
      if (is.null(expresion) || is.character(expresion)) {
        next
      }
      asigna <- is.call(expresion) && identical(expresion[[1]], quote(`<-`)) && is.symbol(expresion[[2]])
      nombre <- if (asigna) as.character(expresion[[2]]) else basename(archivo)
      objetos[[nombre]] <- c(objetos[[nombre]], list(expresion))
    }
  }
  for (archivo in list.files(pruebas, pattern = "^test-en-vivo-.*[.]R$", full.names = TRUE)) {
    objetos[[basename(archivo)]] <- leer_expresiones(archivo)
  }
  objetos
}

# Filas del registro, con los textos con que las funciones las piden: el proyecto en las
# tablas de varios ("cngmd"), y la tabla y su proyecto en las demas ("enif_bases enif"),
# porque algunas se piden con paste0(proyecto, "_bases").
leer_registro <- function(carpeta) {
  tablas <- jsonlite::fromJSON(file.path(carpeta, "registro", "v1", "registro.json"))$tablas
  registro <- list()
  for (nombre in names(tablas)) {
    columnas <- tablas[[nombre]]$columnas
    filas <- tablas[[nombre]]$filas
    if (length(filas) == 0) {
      next
    }
    if (nombre %in% names(de_varios)) {
      proyecto <- filas[, match(de_varios[[nombre]], columnas)]
      if (nombre == "patrones") {
        # Se llaman "enoe_archivo", "denue_titulo"...
        proyecto <- sub("_.*$", "", proyecto)
      }
      for (uno in unique(proyecto)) {
        registro[[uno]] <- c(registro[[uno]], list(columnas, filas[proyecto == uno, ]))
      }
    } else {
      registro[[paste(nombre, sub("_.*$", "", nombre))]] <- list(columnas, filas)
    }
  }
  registro
}

# Los demas datos internos del paquete. La copia del registro ya se compara arriba.
leer_datos_internos <- function(carpeta) {
  datos <- new.env()
  load(file.path(carpeta, "R", "sysdata.rda"), envir = datos)
  datos <- as.list(datos)
  datos[setdiff(names(datos), "registro_interno")]
}

leer_paquete <- function(carpeta) {
  list(codigo = leer_codigo(carpeta), registro = leer_registro(carpeta), datos = leer_datos_internos(carpeta))
}

# Comparacion -------------------------------------------------------------------

# Nombres de lo que se agrego, se quito o cambio.
que_cambia <- function(antes, ahora) {
  nombres <- union(names(antes), names(ahora))
  nombres[!vapply(nombres, function(nombre) identical(antes[[nombre]], ahora[[nombre]]), logical(1))]
}

# Por cada nombre o texto, lo que lo menciona en el codigo.
quien_menciona <- function(codigo) {
  textos <- lapply(codigo, menciones)
  split(rep(names(textos), lengths(textos)), unlist(textos, use.names = FALSE))
}

# Todo lo que usa alguno de los `cambios`, directamente o a traves de otras funciones,
# segun quien_menciona(). Los nombres del vector que devuelve son los de lo alcanzado, y
# los valores, el cambio por el que se llego.
quien_usa <- function(cambios, menciona) {
  alcanzado <- stats::setNames(cambios, cambios)
  pendientes <- cambios
  while (length(pendientes) > 0) {
    lo_usan <- menciona[pendientes]
    cambio <- rep(alcanzado[pendientes], lengths(lo_usan))
    nuevos <- unlist(lo_usan, use.names = FALSE)
    faltan <- !duplicated(nuevos) & !nuevos %in% c(names(alcanzado), sin_descarga)
    pendientes <- nuevos[faltan]
    alcanzado[pendientes] <- cambio[faltan]
  }
  alcanzado
}

# Pruebas en vivo que corresponden a lo que cambio entre dos copias del paquete, ya
# leidas con leer_paquete(). Los nombres son los de las pruebas ("enif"), y los
# valores, el cambio que alcanza a cada una.
elegir_pruebas <- function(antes, ahora, menciona = quien_menciona(ahora$codigo)) {
  pruebas <- grep("^test-en-vivo-", names(ahora$codigo), value = TRUE)
  elegir <- function(cambios) {
    alcanzado <- quien_usa(setdiff(unique(cambios), sin_descarga), menciona)
    elegidas <- alcanzado[intersect(pruebas, names(alcanzado))]
    stats::setNames(elegidas, sub("^test-en-vivo-(.*)[.]R$", "\\1", names(elegidas)))
  }

  # Toda descarga pasa por inegi_ejecutar(), y toda tabla del registro la pide alguna
  # funcion. Si desde ahi no se llega a las pruebas, este analisis no ve como se usa
  # algo, y no hay que confiar en el.
  sin_llegar <- setdiff(sub("^test-en-vivo-(.*)[.]R$", "\\1", pruebas), c(names(elegir("inegi_ejecutar")), siempre))
  if (length(sin_llegar) > 0) {
    stop("no se encontro que funciones usan las pruebas ", paste(sin_llegar, collapse = ", "))
  }
  del_registro <- strsplit(que_cambia(antes$registro, ahora$registro), " ", fixed = TRUE)
  for (textos in del_registro) {
    if (length(setdiff(names(elegir(textos)), siempre)) == 0) {
      stop("no se encontro que pruebas usan lo que cambio en el registro: ", textos[1])
    }
  }

  del_codigo <- que_cambia(antes$codigo, ahora$codigo)
  elegidas <- if ("setup.R" %in% del_codigo) {
    # Prepara la sesion de todas las pruebas
    stats::setNames(rep("setup.R", length(pruebas)), sub("^test-en-vivo-(.*)[.]R$", "\\1", pruebas))
  } else {
    elegir(c(del_codigo, que_cambia(antes$datos, ahora$datos), unlist(del_registro)))
  }
  elegidas[setdiff(siempre, names(elegidas))] <- "siempre corre"
  elegidas[order(names(elegidas))]
}

# Ejecucion ---------------------------------------------------------------------

# Copia de lo que hace falta de otro commit.
archivos_de <- function(commit) {
  carpeta <- tempfile("commit_")
  dir.create(carpeta)
  paquete <- file.path(carpeta, "commit.tar")
  estado <- system2("git", c(
    "archive", "--format=tar", paste0("--output=", shQuote(paquete)), shQuote(commit), "R", "tests/testthat", "registro/v1"
  ))
  if (estado != 0 || utils::untar(paquete, exdir = carpeta) != 0) {
    stop("no se pudieron leer los archivos de ", commit)
  }
  carpeta
}

# Agrega lineas al archivo que indica una variable de entorno de GitHub, si existe.
anotar_en_github <- function(variable, lineas) {
  archivo <- Sys.getenv(variable)
  if (nzchar(archivo)) {
    cat(enc2utf8(lineas), sep = "\n", file = archivo, append = TRUE)
  }
}

principal <- function(commit) {
  total <- length(list.files(file.path("tests", "testthat"), pattern = "^test-en-vivo-.*[.]R$"))
  elegidas <- tryCatch(
    elegir_pruebas(leer_paquete(archivos_de(commit)), leer_paquete(".")),
    error = function(e) conditionMessage(e)
  )
  if (is.null(names(elegidas))) {
    filtro <- "en-vivo"
    resumen <- c(paste0("### Pruebas en vivo: todas (", total, ")"), "", paste0("No se pudo comparar: ", elegidas, "."))
  } else {
    filtro <- paste0("^en-vivo-(", paste(names(elegidas), collapse = "|"), ")$")
    cambio <- ifelse(elegidas == "siempre corre", elegidas, paste0("`", elegidas, "`"))
    resumen <- c(
      paste0("### Pruebas en vivo: ", length(elegidas), " de ", total), "",
      "| Prueba | Cambio que la alcanza |", "|---|---|", paste0("| ", names(elegidas), " | ", cambio, " |")
    )
  }
  writeLines(enc2utf8(resumen), useBytes = TRUE)
  anotar_en_github("GITHUB_STEP_SUMMARY", resumen)
  anotar_en_github("GITHUB_OUTPUT", paste0("filtro=", filtro))
}

# Con source() solo se cargan las funciones (tests/testthat/test-elegir-en-vivo.R)
if (sys.nframe() == 0) {
  argumentos <- commandArgs(trailingOnly = TRUE)
  principal(if (length(argumentos) >= 1) argumentos[1] else "HEAD^1")
}

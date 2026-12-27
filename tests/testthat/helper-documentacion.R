# Utilidades de las pruebas que revisan la documentacion y el codigo fuente
# (tests/testthat/test-documentacion.R y tests/testthat/test-codigo-ascii.R).

# Carpeta del codigo fuente del paquete, o NULL si no esta disponible. Con
# devtools::test() es la carpeta del paquete; en R CMD check es la copia que
# deja en <paquete>.Rcheck/00_pkg_src. En un paquete instalado no existe.
raiz_fuente <- function() {
  candidatas <- c(
    test_path("..", ".."),
    test_path("..", "..", "00_pkg_src", "importinegi")
  )
  for (carpeta in candidatas) {
    if (file.exists(file.path(carpeta, "DESCRIPTION")) && dir.exists(file.path(carpeta, "man"))) {
      return(normalizePath(carpeta, winslash = "/"))
    }
  }
  NULL
}

leer_utf8 <- function(archivo) {
  readLines(archivo, encoding = "UTF-8", warn = FALSE)
}

# Codigo de los ejemplos de cada pagina de ayuda, incluido el que esta dentro
# de \dontrun{} y de \donttest{}. Devuelve un vector con un elemento por pagina.
codigo_ayuda <- function(raiz) {
  paginas <- list.files(file.path(raiz, "man"), pattern = "[.]Rd$", full.names = TRUE)
  codigo <- vapply(paginas, function(pagina) {
    salida <- tempfile(fileext = ".R")
    on.exit(unlink(salida))
    # Sin decir la codificacion, R lee la pagina en la de la sesion
    pagina <- tools::parse_Rd(pagina, encoding = "UTF-8")
    tools::Rd2ex(pagina, out = salida, commentDontrun = FALSE, commentDonttest = FALSE)
    if (!file.exists(salida)) "" else paste(leer_utf8(salida), collapse = "\n")
  }, character(1))
  names(codigo) <- paste0("ayuda de ", sub("[.]Rd$", "", basename(paginas)))
  codigo[nzchar(codigo)]
}

# Texto de un argumento en la pagina de ayuda de una funcion.
argumento_ayuda <- function(raiz, funcion, argumento) {
  pagina <- tools::parse_Rd(file.path(raiz, "man", paste0(funcion, ".Rd")), encoding = "UTF-8")
  de_tipo <- function(partes, tipo) partes[vapply(partes, function(p) identical(attr(p, "Rd_tag"), tipo), logical(1))]
  entradas <- de_tipo(de_tipo(pagina, "\\arguments")[[1]], "\\item")
  nombres <- vapply(entradas, function(entrada) paste(unlist(entrada[[1]]), collapse = ""), character(1))
  gsub("\\s+", " ", paste(unlist(entradas[[match(argumento, nombres)]][[2]]), collapse = ""))
}

# Bloques de codigo de un archivo Markdown. `apertura` reconoce la linea que
# abre un bloque: en la vineta, ```{r ...}; en el README, ``` sin lenguaje.
bloques_markdown <- function(archivo, apertura, etiqueta) {
  lineas <- leer_utf8(archivo)
  cercas <- grep("^```", lineas)
  bloques <- character()
  i <- 1
  while (i < length(cercas)) {
    abre <- cercas[i]
    cierra <- cercas[i + 1]
    if (grepl(apertura, lineas[abre]) && cierra > abre + 1) {
      bloque <- paste(lineas[seq(abre + 1, cierra - 1)], collapse = "\n")
      names(bloque) <- paste0(etiqueta, ", linea ", abre + 1)
      bloques <- c(bloques, bloque)
    }
    i <- i + 2
  }
  bloques
}

codigo_vineta <- function(raiz) {
  archivos <- list.files(file.path(raiz, "vignettes"), pattern = "[.]Rmd$", full.names = TRUE)
  unlist(lapply(archivos, bloques_markdown, apertura = "^```\\{r", etiqueta = "vineta"))
}

codigo_readme <- function(raiz) {
  archivo <- file.path(raiz, "README.md")
  if (!file.exists(archivo)) character() else bloques_markdown(archivo, "^```\\s*$", "README")
}

# Codigo entre acentos graves de NEWS.md. La mayoria no son llamadas (nombres
# de argumentos, de columnas o de funciones): solo se conservan los que R puede
# analizar.
codigo_news <- function(raiz) {
  archivo <- file.path(raiz, "NEWS.md")
  if (!file.exists(archivo)) {
    return(character())
  }
  lineas <- leer_utf8(archivo)
  hallados <- regmatches(lineas, gregexpr("`[^`]+`", lineas))
  tramos <- unlist(lapply(seq_along(hallados), function(i) {
    if (length(hallados[[i]]) == 0) {
      return(character())
    }
    stats::setNames(gsub("^`|`$", "", hallados[[i]]), rep(paste0("NEWS, linea ", i), length(hallados[[i]])))
  }))
  analizable <- vapply(tramos, function(tramo) {
    !inherits(tryCatch(parse(text = tramo, keep.source = FALSE, encoding = "UTF-8"), error = function(e) e), "error")
  }, logical(1))
  tramos[analizable]
}

# Llamadas a las funciones exportadas del paquete dentro de una expresion,
# tambien las anidadas. No cuenta las menciones sin argumentos (`enoe()`), que
# en la documentacion son el nombre de la funcion y no una llamada.
llamadas_exportadas <- function(expresion, exportadas) {
  halladas <- list()
  recorrer <- function(e) {
    if (is.call(e)) {
      cabeza <- e[[1]]
      nombre <- if (is.symbol(cabeza)) {
        as.character(cabeza)
      } else if (is.call(cabeza) && identical(cabeza[[1]], as.symbol("::")) &&
                 identical(as.character(cabeza[[2]]), "importinegi")) {
        as.character(cabeza[[3]])
      } else {
        NA_character_
      }
      if (!is.na(nombre) && nombre %in% exportadas && length(e) > 1) {
        e[[1]] <- as.symbol(nombre)
        halladas[[length(halladas) + 1]] <<- e
      }
      recorrer_partes(e)
    } else if (is.pairlist(e) || is.expression(e)) {
      recorrer_partes(e)
    }
  }
  # Los argumentos sin valor por omision de una funcion (`function(i)`) son el
  # simbolo vacio, que no se puede pasar como argumento: se saltan.
  recorrer_partes <- function(e) {
    partes <- as.list(e)
    for (k in seq_along(partes)) {
      if (!identical(partes[[k]], quote(expr = ))) {
        recorrer(partes[[k]])
      }
    }
  }
  recorrer(expresion)
  halladas
}

# Revisa una llamada documentada. Devuelve NULL si es valida o un texto que
# describe el problema.
#
# 1. Sus argumentos deben existir en la funcion.
# 2. Si todos sus argumentos son valores escritos (sin variables), se ejecuta
#    con la red sustituida: la llamada es valida si termina sin error o si
#    llega a pedir un archivo al INEGI, porque las funciones validan todos sus
#    argumentos antes de descargar. No se descarga nada ni se abre el navegador.
revisar_llamada <- function(llamada) {
  funcion <- get(as.character(llamada[[1]]), envir = asNamespace("importinegi"))
  if (any(vapply(as.list(llamada)[-1], identical, logical(1), as.symbol("...")))) {
    return(NULL)
  }
  coincidencia <- tryCatch(match.call(funcion, llamada), error = function(e) e)
  if (inherits(coincidencia, "error")) {
    return(paste0("argumentos que no existen: ", conditionMessage(coincidencia)))
  }
  if (length(all.vars(llamada)) > 0) {
    return(NULL)
  }

  estado <- new.env()
  estado$red <- FALSE
  local_mocked_bindings(
    inegi_ejecutar = function(...) {
      estado$red <- TRUE
      stop("La prueba no usa la red.", call. = FALSE)
    },
    abrir_pagina = function(url, ...) invisible(url),
    requiere_paquete = function(...) invisible(TRUE)
  )
  withr::local_options(importinegi.cache = FALSE)
  resultado <- tryCatch(
    suppressWarnings(suppressMessages(eval(llamada, envir = new.env(parent = asNamespace("importinegi"))))),
    error = function(e) e
  )
  if (inherits(resultado, "error") && !estado$red) {
    return(conditionMessage(resultado))
  }
  NULL
}

# Fidelidad de lo que devuelve el paquete: lee archivos reales del INEGI y
# compara lo que se obtiene con cifras publicadas y entre bases de la misma
# edicion.
#
#   Rscript data-raw/fidelidad.R <familia>
#
# Se ejecuta desde la carpeta del paquete, con acceso a https://www.inegi.org.mx.
# Nunca termina con error: lo que falla queda escrito. Cada resultado es una
# linea que empieza con "@@|fid|", en ASCII. La usa la opcion "revision" de
# .github/workflows/pruebas-en-vivo.yaml.
#
# Familias: poblacion (cpv_censo(), cpv_conteo() y cpv_intercensal()).
#
# Bloques de la familia poblacion:
#   estructura  cada edicion, base y tabla, con la entidad de archivo mas chico:
#               forma, tipos, claves, texto, marcas de dato faltante sin
#               convertir, niveles y factores de expansion
#   tipos       la misma tabla con una entidad de archivo mediano: columnas
#               cuya clase cambia de una entidad a otra
#   nacional    archivo nacional de cada ITER (y de las bases nacionales
#               chicas): total publicado, numero de localidades y columnas
#               cuya clase dependeria de la entidad
#   muestras    suma del factor de expansion contra el total de la misma
#               entidad en el ITER o contra la cifra publicada

argumentos <- commandArgs(trailingOnly = TRUE)
familia <- if (length(argumentos) >= 1) argumentos[1] else "poblacion"
en_local <- identical(Sys.getenv("IMPORTINEGI_FIDELIDAD_LOCAL"), "true")

Sys.setenv(NOT_CRAN = "true")
suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))
interno <- function(nombre) get(nombre, envir = asNamespace("importinegi"))

# Salida ------------------------------------------------------------------------

ascii <- function(x) {
  x <- iconv(enc2utf8(as.character(x)), from = "UTF-8", to = "ASCII", sub = "byte")
  x[is.na(x)] <- "(ilegible)"
  gsub("[\r\n\t|]+", " ", x)
}
emitir <- function(...) {
  campos <- vapply(list(...), function(campo) paste(ascii(campo), collapse = " "), character(1))
  writeLines(substr(paste(c("@@", "fid", campos), collapse = "|"), 1, 2900), useBytes = TRUE)
  flush(stdout())
}
recortar <- function(x, n = 200) {
  x <- ascii(x)
  ifelse(nchar(x) > n, paste0(substr(x, 1, n), "..."), x)
}
# Evalua una llamada y devuelve su valor (o el error), sus mensajes y el tiempo.
llamar <- function(funcion, argumentos) {
  mensajes <- character()
  avisos <- character()
  inicio <- Sys.time()
  valor <- tryCatch(
    withCallingHandlers(
      do.call(funcion, argumentos),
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
  list(valor = valor, mensajes = mensajes, avisos = avisos,
       segundos = as.numeric(difftime(Sys.time(), inicio, units = "secs")))
}
texto_llamada <- function(nombre, argumentos) {
  partes <- vapply(seq_along(argumentos), function(i) {
    valor <- argumentos[[i]]
    escrito <- if (is.character(valor)) paste0("\"", valor, "\"") else as.character(valor)
    if (nzchar(names(argumentos)[i])) paste0(names(argumentos)[i], " = ", escrito) else escrito
  }, character(1))
  paste0(nombre, "(", paste(partes, collapse = ", "), ")")
}

# Descripcion de una tabla --------------------------------------------------------

patron_claves <- "^(ENTIDAD|ENT|CVE_ENT|MUN|CVE_MUN|LOC|CVE_LOC|LOC50K|AGEB|MZA|CVEGEO|ID_VIV|ID_PERSONA|ID_PER)$"
patron_poblacion <- "^(POBTOT|P_TOTAL|POB_TOT|POBTOTAL)$"
patron_factor <- "^(FACTOR|FAC_[A-Z]+|FACTOR_[A-Z]+|PONDERADOR|FAC)$"
es_numero <- function(x) grepl("^-?[0-9]+([.][0-9]+)?$", x)

clases <- function(d) vapply(d, function(columna) class(columna)[1], character(1))

describir <- function(d) {
  tipo <- clases(d)
  texto <- names(d)[tipo == "character"]
  claves <- grep(patron_claves, names(d), value = TRUE)
  de_clave <- vapply(claves, function(nombre) {
    valores <- d[[nombre]]
    anchos <- if (is.character(valores)) sort(unique(nchar(valores[!is.na(valores)]))) else NA
    sprintf("%s:%s:%s", nombre, class(valores)[1], paste(utils::head(anchos, 4), collapse = "/"))
  }, character(1))
  marcas <- c("*" = 0, "N/D" = 0, "NULL" = 0, "NA" = 0, "ND" = 0, "(vacio)" = 0, "(espacios)" = 0)
  no_ascii <- 0
  invalidos <- 0
  revueltos <- 0
  casi <- character()
  enteras <- character()
  for (nombre in texto) {
    valores <- d[[nombre]]
    valores <- valores[!is.na(valores)]
    if (length(valores) == 0) {
      next
    }
    marcas[["*"]] <- marcas[["*"]] + sum(valores == "*")
    marcas[["N/D"]] <- marcas[["N/D"]] + sum(valores == "N/D")
    marcas[["NULL"]] <- marcas[["NULL"]] + sum(toupper(valores) == "NULL")
    marcas[["NA"]] <- marcas[["NA"]] + sum(valores == "NA")
    marcas[["ND"]] <- marcas[["ND"]] + sum(valores == "ND")
    marcas[["(vacio)"]] <- marcas[["(vacio)"]] + sum(valores == "")
    marcas[["(espacios)"]] <- marcas[["(espacios)"]] + sum(valores != "" & !nzchar(trimws(valores)))
    raros <- grepl("[^\x01-\x7f]", valores, useBytes = TRUE)
    no_ascii <- no_ascii + sum(raros)
    invalidos <- invalidos + sum(!validUTF8(valores[raros]))
    revueltos <- revueltos + sum(grepl("\u00c3[\u0080-\u00bf]|\u00c2[\u0080-\u00bf]|\ufffd", valores[raros]))
    if (nombre %in% claves || grepl("^NOM|^LONGITUD$|^LATITUD$", nombre)) {
      next
    }
    numericos <- es_numero(valores)
    if (all(numericos)) {
      con_ceros <- any(grepl("^0[0-9]", valores))
      enteras <- c(enteras, paste0(nombre, if (con_ceros) "(ceros)" else ""))
    } else if (mean(numericos) >= 0.8) {
      otros <- sort(table(valores[!numericos]), decreasing = TRUE)
      casi <- c(casi, sprintf("%s{%s}", nombre, paste(sprintf("'%s'x%d", names(otros)[seq_len(min(3, length(otros)))],
                                                               as.integer(otros)[seq_len(min(3, length(otros)))]), collapse = ",")))
    }
  }
  atributos <- setdiff(names(attributes(d)), c("names", "row.names", "class"))
  cuenta <- table(tipo)
  c(
    forma = paste0(nrow(d), "x", ncol(d)),
    clases = paste(names(cuenta), as.integer(cuenta), sep = ":", collapse = " "),
    filas = if (.row_names_info(d) < 0) "automaticas" else "de texto",
    atributos = paste(atributos, collapse = ","),
    claves = paste(de_clave, collapse = " "),
    texto = sprintf("no_ascii=%d invalidos=%d revueltos=%d", no_ascii, invalidos, revueltos),
    marcas = paste(names(marcas)[marcas > 0], marcas[marcas > 0], sep = "=", collapse = " "),
    casi_numericas = paste(utils::head(casi, 12), collapse = " "),
    numericas_como_texto = paste(utils::head(enteras, 12), collapse = " "),
    na = sprintf("%.1f%%", 100 * mean(vapply(d, function(columna) mean(is.na(columna)), numeric(1)))),
    mb = sprintf("%.1f", as.numeric(utils::object.size(d)) / 1024^2),
    duplicadas = as.character(if (nrow(d) <= 200000) sum(duplicated(d)) else NA)
  )
}
emitir_descripcion <- function(bloque, etiqueta, resultado, extra = character()) {
  valor <- resultado$valor
  if (inherits(valor, "error")) {
    emitir(bloque, etiqueta, "ERROR", recortar(conditionMessage(valor), 400))
    return(invisible(NULL))
  }
  if (!is.data.frame(valor)) {
    emitir(bloque, etiqueta, "NO ES TABLA", paste(class(valor), collapse = "/"))
    return(invisible(NULL))
  }
  campos <- tryCatch(describir(valor), error = function(e) c(error_al_describir = conditionMessage(e)))
  campos <- c(campos, extra, segundos = sprintf("%.1f", resultado$segundos),
              avisos = recortar(paste(resultado$avisos, collapse = " // "), 300),
              mensajes = recortar(paste(resultado$mensajes, collapse = " // "), 500))
  campos <- campos[nzchar(campos)]
  do.call(emitir, c(list(bloque, etiqueta), as.list(paste(names(campos), campos, sep = "="))))
}

# Familia: poblacion ----------------------------------------------------------------

poblacion_funciones <- function() {
  list(censo = "cpv_censo", conteo = "cpv_conteo", intercensal = "cpv_intercensal")
}
# Una fila por edicion, base y tabla de los tres proyectos.
poblacion_combinaciones <- function() {
  bases <- interno("poblacion_bases")()
  filas <- list()
  for (i in seq_len(nrow(bases))) {
    tablas <- interno("poblacion_tablas")(bases$programa[i], bases$year[i], bases$base[i])
    tablas <- if (length(tablas) == 0) NA_character_ else names(tablas)
    filas[[i]] <- data.frame(programa = bases$programa[i], year = bases$year[i], base = bases$base[i],
                             tabla = tablas, stringsAsFactors = FALSE)
  }
  do.call(rbind, filas)
}
poblacion_argumentos <- function(fila, estado) {
  argumentos <- list(fila$year, fila$base)
  if (!is.null(estado)) {
    argumentos$estado <- estado
  }
  if (!is.na(fila$tabla)) {
    argumentos$tabla <- fila$tabla
  }
  if (fila$base %in% interno("poblacion_bases_con_niveles")(fila$programa)) {
    argumentos$nivel <- "todos"
  }
  argumentos
}
# Entidades de una base ordenadas por el peso de su archivo.
poblacion_entidades <- function(fila) {
  archivos <- interno("poblacion_archivos")(fila$programa, fila$year, fila$base)
  archivos[archivos$clave != "00", , drop = FALSE][order(archivos$bytes[archivos$clave != "00"]), , drop = FALSE]
}
extra_poblacion <- function(valor, fila) {
  if (!is.data.frame(valor)) {
    return(character())
  }
  extra <- character()
  niveles <- tryCatch(interno("poblacion_clasificar_nivel")(valor, fila$base), error = function(e) NULL)
  poblacion <- grep(patron_poblacion, names(valor), value = TRUE)
  if (!is.null(niveles)) {
    cuenta <- table(niveles)
    extra[["niveles"]] <- paste(names(cuenta), as.integer(cuenta), sep = ":", collapse = " ")
    if (length(poblacion) > 0 && is.numeric(valor[[poblacion[1]]])) {
      totales <- tapply(as.numeric(valor[[poblacion[1]]]), niveles, sum, na.rm = TRUE)
      extra[["poblacion"]] <- paste0(poblacion[1], " ", paste(names(totales), sprintf("%.0f", totales), sep = ":", collapse = " "))
    }
  }
  factores <- grep(patron_factor, names(valor), value = TRUE)
  if (length(factores) > 0) {
    extra[["factores"]] <- paste(vapply(factores, function(nombre) {
      sprintf("%s:%s:%.0f", nombre, class(valor[[nombre]])[1], sum(as.numeric(valor[[nombre]]), na.rm = TRUE))
    }, character(1)), collapse = " ")
  } else if (identical(fila$base, "muestra")) {
    extra[["factores"]] <- "(ninguna columna de factor)"
  }
  extra
}

fidelidad_poblacion <- function() {
  funciones <- poblacion_funciones()
  combinaciones <- poblacion_combinaciones()
  emitir("inicio", "poblacion", paste(nrow(combinaciones), "combinaciones de edicion, base y tabla"), R.version.string)
  totales_iter <- list()
  suma_factor <- list()

  # estructura y tipos
  for (i in seq_len(nrow(combinaciones))) {
    fila <- combinaciones[i, ]
    nombre <- funciones[[fila$programa]]
    entidades <- poblacion_entidades(fila)
    menor <- if (nrow(entidades) > 0) entidades$clave[1] else NULL
    argumentos <- poblacion_argumentos(fila, menor)
    etiqueta <- texto_llamada(nombre, argumentos)
    resultado <- llamar(interno(nombre), argumentos)
    emitir_descripcion("estructura", etiqueta, resultado, extra_poblacion(resultado$valor, fila))
    valor <- resultado$valor
    if (!is.data.frame(valor)) {
      next
    }
    clave_edicion <- paste(fila$programa, fila$year)
    if (identical(fila$base, "iter")) {
      poblacion <- grep(patron_poblacion, names(valor), value = TRUE)
      niveles <- tryCatch(interno("poblacion_clasificar_nivel")(valor, "iter"), error = function(e) NULL)
      if (length(poblacion) > 0 && !is.null(niveles)) {
        totales_iter[[clave_edicion]] <- c(entidad = menor, total = sum(as.numeric(valor[[poblacion[1]]])[niveles == "entidad"]))
      }
    }
    if (identical(fila$base, "muestra") && identical(fila$tabla %in% c("personas", NA), TRUE)) {
      factores <- grep(patron_factor, names(valor), value = TRUE)
      if (length(factores) > 0) {
        suma_factor[[clave_edicion]] <- c(entidad = menor, columna = factores[1],
                                          suma = sum(as.numeric(valor[[factores[1]]]), na.rm = TRUE))
      }
    }
    # La misma tabla con una entidad de archivo mediano
    if (nrow(entidades) >= 3) {
      mediana <- entidades$clave[ceiling(nrow(entidades) / 2)]
      argumentos_b <- poblacion_argumentos(fila, mediana)
      otro <- llamar(interno(nombre), argumentos_b)
      if (is.data.frame(otro$valor)) {
        a <- clases(valor)
        b <- clases(otro$valor)
        comunes <- intersect(names(a), names(b))
        distintas <- comunes[a[comunes] != b[comunes]]
        emitir("tipos", etiqueta, paste0("contra estado = \"", mediana, "\" (", nrow(otro$valor), "x", ncol(otro$valor), ")"),
               paste0("columnas=", length(a), "/", length(b)),
               paste0("solo_en_una=", paste(utils::head(c(setdiff(names(a), names(b)), setdiff(names(b), names(a))), 10), collapse = ",")),
               paste0("orden_igual=", identical(names(a), names(b))),
               paste0("clase_distinta=", length(distintas)),
               paste(utils::head(sprintf("%s:%s/%s", distintas, a[distintas], b[distintas]), 25), collapse = " "))
      } else {
        emitir("tipos", etiqueta, paste0("contra estado = \"", mediana, "\""), "ERROR",
               recortar(conditionMessage(otro$valor), 300))
      }
      rm(otro)
    }
    rm(resultado, valor)
    invisible(gc())
  }

  # archivos nacionales
  publicados <- c("censo 1990" = 81249645, "conteo 1995" = 91158290, "censo 2000" = 97483412,
                  "conteo 2005" = 103263388, "censo 2010" = 112336538, "censo 2020" = 126014024)
  bases <- unique(combinaciones[c("programa", "year", "base")])
  for (i in seq_len(nrow(bases))) {
    fila <- cbind(bases[i, ], tabla = NA_character_, stringsAsFactors = FALSE)
    archivos <- interno("poblacion_archivos")(fila$programa, fila$year, fila$base)
    nacional <- archivos[archivos$clave == "00", , drop = FALSE]
    if (nrow(nacional) == 0 || nacional$bytes[1] > 80 * 1024^2 || fila$base %in% c("muestra", "resultados")) {
      next
    }
    nombre <- funciones[[fila$programa]]
    argumentos <- poblacion_argumentos(fila, "nacional")
    etiqueta <- texto_llamada(nombre, argumentos)
    resultado <- llamar(interno(nombre), argumentos)
    valor <- resultado$valor
    extra <- extra_poblacion(valor, fila)
    if (is.data.frame(valor)) {
      entidad <- grep("^(ENTIDAD|ENT|CVE_ENT)$", names(valor), value = TRUE)
      poblacion <- grep(patron_poblacion, names(valor), value = TRUE)
      niveles <- tryCatch(interno("poblacion_clasificar_nivel")(valor, fila$base), error = function(e) NULL)
      edicion <- paste(fila$programa, fila$year)
      if (identical(fila$base, "iter") && length(poblacion) > 0 && !is.null(niveles)) {
        total <- sum(as.numeric(valor[[poblacion[1]]])[niveles == "nacional"])
        extra[["oraculo"]] <- sprintf("total nacional %.0f; publicado %.0f; %s", total, publicados[[edicion]],
                                      if (isTRUE(total == publicados[[edicion]])) "IGUAL" else "DISTINTO")
        extra[["entidades"]] <- as.character(length(unique(valor[[entidad[1]]][niveles == "entidad"])))
      }
      # Columnas de texto que serian numero en el archivo de algunas entidades
      if (length(entidad) > 0) {
        texto <- setdiff(names(valor)[clases(valor) == "character"], grep(patron_claves, names(valor), value = TRUE))
        texto <- texto[!grepl("^NOM|^LONGITUD$|^LATITUD$", texto)]
        grupos <- split(seq_len(nrow(valor)), valor[[entidad[1]]])
        inestables <- character()
        for (columna in texto) {
          valores <- valor[[columna]]
          por_entidad <- vapply(grupos, function(filas) {
            suyos <- valores[filas]
            suyos <- suyos[!is.na(suyos)]
            length(suyos) > 0 && all(es_numero(suyos)) && !any(grepl("^0[0-9]", suyos))
          }, logical(1))
          if (any(por_entidad)) {
            inestables <- c(inestables, sprintf("%s(numero en %d de %d)", columna, sum(por_entidad), length(grupos)))
          }
        }
        extra[["texto_que_seria_numero_por_entidad"]] <- paste0(length(inestables), ": ", paste(utils::head(inestables, 20), collapse = " "))
      }
    }
    emitir_descripcion("nacional", etiqueta, resultado, extra)
    rm(resultado, valor)
    invisible(gc())
  }

  # muestras: factor de expansion contra el ITER de la misma entidad
  for (edicion in names(suma_factor)) {
    factor <- suma_factor[[edicion]]
    iter <- totales_iter[[edicion]]
    if (is.null(iter) || !identical(iter[["entidad"]], factor[["entidad"]])) {
      emitir("muestras", edicion, paste0("entidad ", factor[["entidad"]]), paste0(factor[["columna"]], "=", factor[["suma"]]),
             "sin ITER de la misma entidad para comparar")
      next
    }
    razon <- as.numeric(factor[["suma"]]) / as.numeric(iter[["total"]])
    emitir("muestras", edicion, paste0("entidad ", factor[["entidad"]]), paste0(factor[["columna"]], "=", factor[["suma"]]),
           paste0("ITER=", iter[["total"]]), sprintf("razon=%.4f", razon))
  }
  # cifras publicadas de las encuestas intercensales (poblacion en viviendas
  # particulares habitadas): Zacatecas 2015 y Ciudad de Mexico 2025
  publicadas <- list(
    list(year = 2015, estado = "32", cifra = 1579209),
    list(year = 2025, estado = "09", cifra = 9165819)
  )
  for (caso in publicadas) {
    argumentos <- list(caso$year, "muestra", estado = caso$estado, tabla = "personas")
    resultado <- llamar(interno("cpv_intercensal"), argumentos)
    valor <- resultado$valor
    if (is.data.frame(valor) && "FACTOR" %in% names(valor)) {
      suma <- sum(as.numeric(valor$FACTOR), na.rm = TRUE)
      emitir("muestras", texto_llamada("cpv_intercensal", argumentos), paste0(nrow(valor), "x", ncol(valor)),
             sprintf("suma de FACTOR %.0f; publicado %.0f; %s", suma, caso$cifra, if (suma == caso$cifra) "IGUAL" else "DISTINTO"),
             sprintf("%.1f s", resultado$segundos))
    } else {
      emitir("muestras", texto_llamada("cpv_intercensal", argumentos), "ERROR o sin FACTOR",
             if (inherits(valor, "error")) recortar(conditionMessage(valor), 300) else paste(utils::head(names(valor), 20), collapse = ","))
    }
    rm(resultado, valor)
    invisible(gc())
  }
  # resultados de la Encuesta Intercensal 2025: poblacion total nacional y por entidad
  resultado <- llamar(interno("cpv_intercensal"), list(2025, "resultados"))
  valor <- resultado$valor
  if (is.data.frame(valor) && all(c("ESTIMADOR", "POBTOT") %in% names(valor))) {
    valores <- valor[valor$ESTIMADOR == "Valor", , drop = FALSE]
    geografia <- intersect(c("CVEGEO", "CVE_ENT", "CVE_MUN", "CVE_LOC", "NOM_ENT"), names(valores))
    primeras <- utils::head(valores[order(-as.numeric(valores$POBTOT)), c(geografia, "POBTOT")], 4)
    emitir("muestras", "cpv_intercensal(2025, \"resultados\")", paste0(nrow(valor), "x", ncol(valor)),
           paste0("estimadores=", paste(unique(valor$ESTIMADOR), collapse = ",")),
           paste0("mayores POBTOT: ", paste(apply(primeras, 1, function(f) paste(trimws(f), collapse = " ")), collapse = " ; ")),
           paste0("clases POBTOT=", class(valor$POBTOT)[1]))
  }
  emitir("fin", "poblacion")
}

# Ejecucion -----------------------------------------------------------------------

familias <- list(poblacion = fidelidad_poblacion)
if (!familia %in% names(familias)) {
  stop("Familia desconocida: ", familia, ". Familias: ", paste(names(familias), collapse = ", "), ".")
}
if (en_local) {
  # Para probar el script sin red: los servidores locales de las pruebas
  sys.source(file.path("tests", "testthat", "helper-muestras.R"), envir = globalenv())
  censo_local(globalenv())
}
tryCatch(familias[[familia]](), error = function(e) emitir("ERROR FATAL", recortar(conditionMessage(e), 500)))

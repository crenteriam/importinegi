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
# Familias: poblacion (cpv_censo(), cpv_conteo() y cpv_intercensal()), con
# poblacion_detalle, poblacion_detalle2, poblacion_llaves (columnas de las muestras y llaves para
# unir sus tablas), poblacion_correcciones (comprobacion de las correcciones
# de H-37 a H-42 con archivos reales), poblacion_muestra2020 (el archivo
# nacional de la muestra del Censo 2020, H-27) y poblacion_barrido. A poblacion_barrido se le pueden
# indicar las ediciones despues de dos puntos:
#   Rscript data-raw/fidelidad.R poblacion_barrido:censo-1990,censo-2000
#
# Otras familias (cada una se describe en su seccion): gobierno y sus
# variantes, enigh, enigh_ejemplos, enigh_detalle, ocupacion (enoe() y
# etoe(); por ejemplo, ocupacion:enoe-2005-2006,etoe), ocupacion_ejemplos y
# ocupacion_detalle, mapas (sig_mg() y sig_rnc(); por ejemplo, mapas:mg-1995-2000,rnc-2014),
# mapas_ejemplos y mapas_detalle, consulta (catalogo_inegi() contra la Red Nacional
# de Metadatos), consulta_ejemplos y consulta_detalle, ce_ejemplos y denue_ejemplos
# (los de la ayuda y la viñeta de ce() y de denue_tablas() y denue_mapas(); los datos
# los comprueban test-en-vivo-ce.R y test-en-vivo-denue.R), y texto (acentos dañados en
# cualquier base; por ejemplo, texto:cngmd-2025,sig_rnc). Esta ultima se corre con las
# ediciones que se agregan al registro, antes de publicarlo.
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
#
# poblacion_detalle mira de cerca lo que salio distinto en la familia
# poblacion: total de cada entidad en el ITER de 1995, valores que impiden
# convertir una columna a numero, columnas cuya clase depende de la entidad,
# resultados de la Encuesta Intercensal 2025 y memoria de las descargas
# nacionales que se hacen por omision.
#
# poblacion_barrido lee el archivo de cada entidad de cada edicion, base y
# tabla (bloque "barrido", una linea por archivo) y resume, por tabla, las
# columnas cuya clase cambia entre entidades, la suma de los factores de
# expansion y si cada archivo es de la entidad que se pidio (bloque
# "barrido_resumen").

argumentos <- commandArgs(trailingOnly = TRUE)
familia <- if (length(argumentos) >= 1) argumentos[1] else "poblacion"
filtro <- NA_character_
if (grepl(":", familia, fixed = TRUE)) {
  filtro <- sub("^[^:]*:", "", familia)
  familia <- sub(":.*$", "", familia)
}
en_local <- identical(Sys.getenv("IMPORTINEGI_FIDELIDAD_LOCAL"), "true")

Sys.setenv(NOT_CRAN = "true")
suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))
# Usa la copia del registro que trae el paquete, no la publicada
options(importinegi.registro = "paquete")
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
  if (is.null(names(argumentos))) {
    names(argumentos) <- rep("", length(argumentos))
  }
  partes <- vapply(seq_along(argumentos), function(i) {
    valor <- argumentos[[i]]
    escrito <- if (is.character(valor)) paste0("\"", valor, "\"") else as.character(valor)
    if (nzchar(names(argumentos)[i])) paste0(names(argumentos)[i], " = ", escrito) else escrito
  }, character(1))
  paste0(nombre, "(", paste(partes, collapse = ", "), ")")
}

# Texto -----------------------------------------------------------------------------

# Textos distintos de una tabla, de una capa o de una lista de tablas.
textos_de <- function(datos) {
  if (inherits(datos, "sf")) {
    datos <- sf::st_drop_geometry(datos)
  }
  tablas <- if (is.data.frame(datos)) list(datos) else datos
  textos <- unlist(lapply(tablas, function(tabla) {
    lapply(tabla[vapply(tabla, is.character, logical(1))], unique)
  }), use.names = FALSE)
  textos <- unique(as.character(textos))
  textos[!is.na(textos)]
}
# De unos textos, los que siguen dañados despues de leerlos: la misma revision que
# hacen las pruebas en vivo (revisar_texto(), en tests/testthat/helper-en-vivo.R).
danados_de <- function(textos) {
  textos[interno("texto_danado")(textos)]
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
  danados <- 0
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
    danados <- danados + sum(valores %in% danados_de(unique(valores)))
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
    texto = sprintf("no_ascii=%d invalidos=%d danados=%d", no_ascii, invalidos, danados),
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

# Familia: poblacion_detalle -------------------------------------------------------

patron_entidad <- "^(ENTIDAD|ENT|CVE_ENT)$"
# Marcas que pueden quedar como texto en una columna.
contar_marcas <- function(d) {
  marcas <- c("*" = 0, "N/D" = 0, "N/A" = 0, "NA" = 0, "ND" = 0, "NULL" = 0, "(vacio)" = 0)
  for (nombre in names(d)[clases(d) == "character"]) {
    valores <- d[[nombre]]
    valores <- trimws(valores[!is.na(valores)])
    if (length(valores) == 0) {
      next
    }
    for (marca in setdiff(names(marcas), c("NULL", "(vacio)"))) {
      marcas[[marca]] <- marcas[[marca]] + sum(valores == marca)
    }
    marcas[["NULL"]] <- marcas[["NULL"]] + sum(toupper(valores) == "NULL")
    marcas[["(vacio)"]] <- marcas[["(vacio)"]] + sum(valores == "")
  }
  if (any(marcas > 0)) paste(names(marcas)[marcas > 0], marcas[marcas > 0], sep = "=", collapse = " ") else ""
}
frecuentes <- function(valores, n) {
  cuenta <- sort(table(valores), decreasing = TRUE)
  cuenta <- utils::head(cuenta, n)
  paste(sprintf("'%s'x%d", recortar(names(cuenta), 25), as.integer(cuenta)), collapse = ",")
}
# Columnas de texto que no son claves, nombres ni coordenadas.
columnas_de_datos <- function(d) {
  texto <- setdiff(names(d)[clases(d) == "character"], grep(patron_claves, names(d), value = TRUE))
  texto[!grepl("^NOM|^LONGITUD$|^LATITUD$", texto)]
}
# Perfil de cada columna: cuantos valores, cuantos distintos, que parte son
# numeros, los valores no numericos mas frecuentes y los mas frecuentes.
perfil_columnas <- function(bloque, etiqueta, d, columnas, por_linea = 5, valores = 5) {
  if (length(columnas) == 0) {
    emitir(bloque, etiqueta, "perfil", "(ninguna columna)")
    return(invisible(NULL))
  }
  partes <- vapply(columnas, function(columna) {
    v <- d[[columna]]
    v <- trimws(v[!is.na(v)])
    if (length(v) == 0) {
      return(sprintf("%s[sin valores]", columna))
    }
    numericos <- es_numero(v)
    sprintf("%s[n=%d distintos=%d numeros=%.2f%% ceros=%s no_numeros={%s} frecuentes={%s}]", columna, length(v),
            length(unique(v)), 100 * mean(numericos), any(grepl("^0[0-9]", v[numericos])),
            frecuentes(v[!numericos], valores), frecuentes(v, valores))
  }, character(1))
  for (inicio in seq(1, length(partes), by = por_linea)) {
    emitir(bloque, etiqueta, "perfil", paste(partes[inicio:min(inicio + por_linea - 1, length(partes))], collapse = " ; "))
  }
}
# Columnas de texto que el paquete convertiria a numero si solo se leyera una
# entidad: usa la misma regla que el paquete, entidad por entidad.
decision_por_entidad <- function(bloque, etiqueta, d, base) {
  entidad <- grep(patron_entidad, names(d), value = TRUE)
  if (length(entidad) == 0) {
    return(invisible(NULL))
  }
  texto <- names(d)[clases(d) == "character"]
  grupos <- split(seq_len(nrow(d)), d[[entidad[1]]])
  grupos <- grupos[setdiff(names(grupos), "00")]
  convierte <- lapply(grupos, function(filas) {
    names(interno("poblacion_decidir_conversion")(list(d[filas, texto, drop = FALSE]), base))
  })
  columnas <- unique(unlist(convierte))
  if (length(columnas) == 0) {
    emitir(bloque, etiqueta, "clase_por_entidad", paste0(length(grupos), " entidades"), "ninguna columna de texto seria numero en alguna entidad")
    return(invisible(NULL))
  }
  partes <- vapply(columnas, function(columna) {
    donde <- names(convierte)[vapply(convierte, function(x) columna %in% x, logical(1))]
    sprintf("%s: numero en %d de %d (%s)", columna, length(donde), length(grupos), paste(donde, collapse = ","))
  }, character(1))
  emitir(bloque, etiqueta, "clase_por_entidad", paste0(length(grupos), " entidades"), paste(partes, collapse = " ; "))
}
# Llama y mide el maximo de memoria de la sesion durante la llamada.
medir <- function(funcion, argumentos) {
  invisible(gc(reset = TRUE))
  resultado <- llamar(funcion, argumentos)
  memoria <- gc()
  resultado$mb_max <- sum(memoria[, 6])
  resultado
}

fidelidad_poblacion_detalle <- function() {
  emitir("inicio", "poblacion_detalle", R.version.string)

  # ITER de 1995: total de cada entidad en el archivo nacional y en su archivo
  resultado <- llamar(interno("cpv_conteo"), list(1995, "iter", estado = "nacional", nivel = "todos"))
  valor <- resultado$valor
  if (is.data.frame(valor)) {
    niveles <- interno("poblacion_clasificar_nivel")(valor, "iter")
    filas <- valor[niveles == "entidad", , drop = FALSE]
    emitir("d1995", "archivo nacional, fila de cada entidad",
           paste(sprintf("%s=%.0f", filas$ENTIDAD, as.numeric(filas$POBTOTAL)), collapse = " "))
    emitir("d1995", "archivo nacional, fila nacional",
           paste(sprintf("%s=%s", names(valor), vapply(valor[niveles == "nacional", , drop = FALSE], function(x) format(x[1], scientific = FALSE, trim = TRUE), character(1)))[1:min(20, ncol(valor))], collapse = " "))
    municipios <- tapply(as.numeric(valor$POBTOTAL)[niveles == "municipio"], valor$ENTIDAD[niveles == "municipio"], sum, na.rm = TRUE)
    emitir("d1995", "archivo nacional, suma de los municipios de cada entidad",
           paste(sprintf("%s=%.0f", names(municipios), municipios), collapse = " "))
    emitir("d1995", "archivo nacional, columnas", paste(names(valor), collapse = ","))
    raras <- which(!is.na(valor$ALTITUD) & !es_numero(trimws(valor$ALTITUD)))
    emitir("d1995", "ALTITUD que no es numero",
           paste(utils::head(sprintf("%s-%s-%s %s '%s'", valor$ENTIDAD[raras], valor$MUN[raras], valor$LOC[raras],
                                     valor$NOM_LOC[raras], valor$ALTITUD[raras]), 20), collapse = " ; "))
    perfil_columnas("d1995", "archivo nacional", valor, columnas_de_datos(valor))
    decision_por_entidad("d1995", "archivo nacional", valor, "iter")
  } else {
    emitir("d1995", "archivo nacional", "ERROR", recortar(conditionMessage(valor), 300))
  }
  rm(resultado, valor)
  claves <- sprintf("%02d", 1:32)
  totales <- vapply(claves, function(clave) {
    r <- llamar(interno("cpv_conteo"), list(1995, "iter", estado = clave, nivel = "entidad"))
    if (is.data.frame(r$valor) && nrow(r$valor) == 1) sprintf("%s=%.0f", clave, as.numeric(r$valor$POBTOTAL)) else paste0(clave, "=ERROR")
  }, character(1))
  emitir("d1995", "archivo de cada entidad, fila de la entidad", paste(totales, collapse = " "))

  # Archivos nacionales con columnas que no se convierten a numero
  casos <- list(
    list("cpv_censo", list(2020, "iter", estado = "nacional", nivel = "todos"), "iter"),
    list("cpv_censo", list(2020, "localidades", estado = "nacional"), "localidades"),
    list("cpv_censo", list(2010, "localidades", estado = "nacional"), "localidades"),
    list("cpv_censo", list(1990, "iter", estado = "nacional", nivel = "todos"), "iter"),
    list("cpv_conteo", list(2005, "viviendas", estado = "nacional", nivel = "todos"), "viviendas")
  )
  for (caso in casos) {
    etiqueta <- texto_llamada(caso[[1]], caso[[2]])
    resultado <- llamar(interno(caso[[1]]), caso[[2]])
    valor <- resultado$valor
    if (!is.data.frame(valor)) {
      emitir("dtexto", etiqueta, "ERROR", recortar(conditionMessage(valor), 300))
      next
    }
    emitir("dtexto", etiqueta, paste0(nrow(valor), "x", ncol(valor)), paste0("marcas=", contar_marcas(valor)),
           paste0("texto=", paste(columnas_de_datos(valor), collapse = ",")))
    perfil_columnas("dtexto", etiqueta, valor, columnas_de_datos(valor))
    decision_por_entidad("dtexto", etiqueta, valor, caso[[3]])
    if (identical(caso[[2]][[1]], 2020) && identical(caso[[3]], "iter")) {
      niveles <- interno("poblacion_clasificar_nivel")(valor, "iter")
      for (columna in intersect(c("REL_H_M", "PROM_HNV"), names(valor))) {
        marca <- !is.na(valor[[columna]]) & trimws(valor[[columna]]) == "N/A"
        divisor <- if (columna == "REL_H_M") "POBFEM" else "P_12YMAS_F"
        ceros <- if (divisor %in% names(valor)) sum(marca & !is.na(valor[[divisor]]) & as.numeric(valor[[divisor]]) == 0) else NA
        emitir("dtexto", etiqueta, paste0(columna, " = 'N/A'"),
               paste0("por nivel: ", paste(names(table(niveles[marca])), as.integer(table(niveles[marca])), sep = ":", collapse = " ")),
               paste0("con ", divisor, " = 0: ", ceros, " de ", sum(marca)),
               paste0("NA en la columna: ", sum(is.na(valor[[columna]]))))
      }
      raras <- trimws(valor$ALTITUD[!is.na(valor$ALTITUD) & !es_numero(trimws(valor$ALTITUD))])
      emitir("dtexto", etiqueta, "ALTITUD que no es numero", paste0(length(raras), " valores"), frecuentes(raras, 40))
    }
    rm(resultado, valor)
    invisible(gc())
  }

  # Muestra del Conteo de 1995: columnas cuya clase cambia entre entidades
  for (clave in c("03", "30")) {
    argumentos <- list(1995, "muestra", estado = clave, tabla = "personas")
    etiqueta <- texto_llamada("cpv_conteo", argumentos)
    resultado <- llamar(interno("cpv_conteo"), argumentos)
    valor <- resultado$valor
    if (is.data.frame(valor)) {
      emitir("d1995m", etiqueta, paste0(nrow(valor), "x", ncol(valor)), paste0("texto=", paste(names(valor)[clases(valor) == "character"], collapse = ",")),
             paste0("factores=", paste(grep(patron_factor, names(valor), value = TRUE), collapse = ",")),
             paste0("columnas=", paste(names(valor), collapse = ",")))
      perfil_columnas("d1995m", etiqueta, valor, intersect(c("P8_2H", "P8_3I", columnas_de_datos(valor)), names(valor)))
    }
  }

  # Resultados de la Encuesta Intercensal 2025
  resultado <- llamar(interno("cpv_intercensal"), list(2025, "resultados", nivel = "todos"))
  valor <- resultado$valor
  if (is.data.frame(valor)) {
    niveles <- interno("poblacion_clasificar_nivel")(valor, "resultados")
    puntual <- valor$ESTIMADOR == "Valor"
    emitir("d2025", "filas con el valor puntual, por nivel",
           paste(names(table(niveles[puntual])), as.integer(table(niveles[puntual])), sep = ":", collapse = " "))
    nacional <- valor[puntual & niveles == "nacional", , drop = FALSE]
    emitir("d2025", "nacional", paste(sprintf("%s=%s", names(nacional)[1:min(16, ncol(nacional))],
                                               vapply(nacional[1:min(16, ncol(nacional))], function(x) format(x[1], scientific = FALSE, trim = TRUE), character(1))), collapse = " "))
    entidades <- valor[puntual & niveles == "entidad", , drop = FALSE]
    emitir("d2025", "POBTOT de cada entidad", paste(sprintf("%s=%.0f", entidades$CVE_ENT, as.numeric(entidades$POBTOT)), collapse = " "),
           sprintf("suma=%.0f", sum(as.numeric(entidades$POBTOT))))
    municipios <- valor[puntual & niveles == "municipio", , drop = FALSE]
    emitir("d2025", "municipios", paste0("filas=", nrow(municipios)),
           paste0("NOM_MUN con un asterisco=", sum(grepl("[^*][*]$", municipios$NOM_MUN))),
           paste0("NOM_MUN con dos asteriscos=", sum(grepl("[*][*]$", municipios$NOM_MUN))),
           paste0("con dos: ", paste(utils::head(municipios$NOM_MUN[grepl("[*][*]$", municipios$NOM_MUN)], 10), collapse = " ; ")),
           sprintf("suma POBTOT=%.0f", sum(as.numeric(municipios$POBTOT), na.rm = TRUE)))
    indicadores <- names(valor)[clases(valor) != "character"]
    faltantes <- vapply(valor[puntual, indicadores, drop = FALSE], function(x) sum(is.na(x)), numeric(1))
    emitir("d2025", "indicadores", paste0("columnas=", length(indicadores)), paste0("con algun NA en el valor puntual=", sum(faltantes > 0)),
           paste0("celdas NA=", sum(faltantes)), paste0("columnas de texto=", paste(names(valor)[clases(valor) == "character"], collapse = ",")))
    emitir("d2025", "marcas que quedan como texto", contar_marcas(valor))
  } else {
    emitir("d2025", "ERROR", recortar(conditionMessage(valor), 300))
  }
  rm(resultado, valor)
  invisible(gc())

  # Descargas nacionales que se hacen por omision: tiempo y memoria
  casos <- list(
    list("cpv_censo", list(2020, "entorno")),
    list("cpv_censo", list(2020, "entorno", tabla = "vialidades")),
    list("cpv_censo", list(2020, "iter")),
    list("cpv_censo", list(2020, "localidades")),
    list("cpv_censo", list(2010, "localidades")),
    list("cpv_conteo", list(2005, "viviendas"))
  )
  for (caso in casos) {
    etiqueta <- texto_llamada(caso[[1]], caso[[2]])
    resultado <- medir(interno(caso[[1]]), caso[[2]])
    valor <- resultado$valor
    if (is.data.frame(valor)) {
      emitir("dmemoria", etiqueta, paste0(nrow(valor), "x", ncol(valor)),
             sprintf("objeto=%.0f MB", as.numeric(utils::object.size(valor)) / 1024^2),
             sprintf("maximo de la sesion=%.0f MB", resultado$mb_max), sprintf("segundos=%.0f", resultado$segundos),
             paste0("marcas=", contar_marcas(valor)),
             paste0("mensajes=", recortar(paste(resultado$mensajes, collapse = " // "), 400)),
             paste0("avisos=", recortar(paste(resultado$avisos, collapse = " // "), 300)))
    } else {
      emitir("dmemoria", etiqueta, "ERROR", recortar(conditionMessage(valor), 300))
    }
    rm(resultado, valor)
    invisible(gc())
  }
  emitir("fin", "poblacion_detalle")
}

# Familia: poblacion_barrido -------------------------------------------------------

fidelidad_poblacion_barrido <- function() {
  funciones <- poblacion_funciones()
  combinaciones <- poblacion_combinaciones()
  if (!is.na(filtro)) {
    ediciones <- strsplit(filtro, ",", fixed = TRUE)[[1]]
    combinaciones <- combinaciones[paste(combinaciones$programa, combinaciones$year, sep = "-") %in% ediciones, , drop = FALSE]
  }
  # Cada zip se descarga una sola vez aunque tenga varias tablas
  copia <- file.path(tempdir(), "copia_barrido")
  if (!en_local) {
    options(importinegi.cache = TRUE, importinegi.cache_dir = copia)
  }
  emitir("inicio", "poblacion_barrido", paste(nrow(combinaciones), "combinaciones de edicion, base y tabla"),
         paste0("filtro=", filtro), R.version.string)
  bases <- unique(combinaciones[c("programa", "year", "base")])
  for (b in seq_len(nrow(bases))) {
    tablas <- combinaciones[combinaciones$programa == bases$programa[b] & combinaciones$year == bases$year[b] &
                              combinaciones$base == bases$base[b], , drop = FALSE]
    archivos <- interno("poblacion_archivos")(bases$programa[b], bases$year[b], bases$base[b])
    entidades <- sort(archivos$clave[archivos$clave != "00"])
    if (length(entidades) == 0) {
      next
    }
    nombre <- funciones[[bases$programa[b]]]
    registros <- list()
    for (clave in entidades) {
      for (t in seq_len(nrow(tablas))) {
        fila <- tablas[t, ]
        etiqueta <- paste(fila$programa, fila$year, fila$base, if (is.na(fila$tabla)) "-" else fila$tabla)
        resultado <- llamar(interno(nombre), poblacion_argumentos(fila, clave))
        valor <- resultado$valor
        if (!is.data.frame(valor)) {
          emitir("barrido", etiqueta, clave, "ERROR", recortar(conditionMessage(valor), 300))
          registros[[etiqueta]][[clave]] <- list(error = TRUE)
          next
        }
        entidad <- grep(patron_entidad, names(valor), value = TRUE)
        misma <- if (length(entidad) > 0) all(!is.na(valor[[entidad[1]]]) & valor[[entidad[1]]] == clave) else NA
        factores <- grep(patron_factor, names(valor), value = TRUE)
        sumas <- vapply(factores, function(columna) sum(as.numeric(valor[[columna]]), na.rm = TRUE), numeric(1))
        poblacion <- NA_real_
        columna_poblacion <- grep(patron_poblacion, names(valor), value = TRUE)
        niveles <- tryCatch(interno("poblacion_clasificar_nivel")(valor, fila$base), error = function(e) NULL)
        if (length(columna_poblacion) > 0 && !is.null(niveles) && any(niveles == "entidad")) {
          poblacion <- sum(as.numeric(valor[[columna_poblacion[1]]])[niveles == "entidad"], na.rm = TRUE)
        }
        marcas <- contar_marcas(valor)
        registros[[etiqueta]][[clave]] <- list(error = FALSE, clases = clases(valor), filas = nrow(valor), sumas = sumas,
                                               poblacion = poblacion, misma = misma, marcas = marcas)
        emitir("barrido", etiqueta, clave, paste0("filas=", nrow(valor)), paste0("columnas=", ncol(valor)),
               paste0("entidad_ok=", misma),
               paste0("factores=", paste(sprintf("%s:%.0f", names(sumas), sumas), collapse = " ")),
               sprintf("poblacion=%.0f", poblacion), paste0("marcas=", marcas), sprintf("seg=%.1f", resultado$segundos),
               paste0("avisos=", recortar(paste(resultado$avisos, collapse = " // "), 200)))
        rm(resultado, valor)
        invisible(gc())
      }
      unlink(copia, recursive = TRUE)
    }
    for (etiqueta in names(registros)) {
      leidos <- Filter(function(r) !isTRUE(r$error), registros[[etiqueta]])
      if (length(leidos) == 0) {
        emitir("barrido_resumen", etiqueta, "ninguna entidad leida")
        next
      }
      columnas <- unique(unlist(lapply(leidos, function(r) names(r$clases))))
      mismas_columnas <- vapply(leidos, function(r) identical(names(r$clases), names(leidos[[1]]$clases)), logical(1))
      texto_numero <- character()
      entero_real <- character()
      for (columna in columnas) {
        clase <- vapply(leidos, function(r) if (columna %in% names(r$clases)) r$clases[[columna]] else NA_character_, character(1))
        presentes <- clase[!is.na(clase)]
        if (length(unique(presentes)) < 2) {
          next
        }
        cuenta <- sort(table(presentes), decreasing = TRUE)
        menor <- names(cuenta)[length(cuenta)]
        detalle <- sprintf("%s: %s; %s en %s", columna, paste(names(cuenta), as.integer(cuenta), sep = "=", collapse = " "),
                           menor, paste(names(presentes)[presentes == menor], collapse = ","))
        if ("character" %in% presentes) {
          texto_numero <- c(texto_numero, detalle)
        } else {
          entero_real <- c(entero_real, detalle)
        }
      }
      nombres_factor <- unique(unlist(lapply(leidos, function(r) names(r$sumas))))
      suma_factores <- vapply(nombres_factor, function(columna) {
        sum(vapply(leidos, function(r) if (columna %in% names(r$sumas)) r$sumas[[columna]] else 0, numeric(1)))
      }, numeric(1))
      con_marcas <- vapply(leidos, function(r) nzchar(r$marcas), logical(1))
      emitir("barrido_resumen", etiqueta,
             paste0("entidades=", length(leidos), " de ", length(registros[[etiqueta]])),
             sprintf("filas=%.0f", sum(vapply(leidos, function(r) r$filas, numeric(1)))),
             paste0("entidad_ok=", sum(vapply(leidos, function(r) isTRUE(r$misma), logical(1))), " de ", length(leidos)),
             paste0("mismas_columnas=", sum(mismas_columnas), " de ", length(leidos),
                    if (!all(mismas_columnas)) paste0(" (distintas: ", paste(names(leidos)[!mismas_columnas], collapse = ","), ")") else ""),
             paste0("factores=", paste(sprintf("%s:%.0f", names(suma_factores), suma_factores), collapse = " ")),
             sprintf("poblacion=%.0f", sum(vapply(leidos, function(r) r$poblacion, numeric(1)), na.rm = TRUE)),
             paste0("entidades_con_marcas=", sum(con_marcas)),
             paste0("texto_o_numero=", length(texto_numero)), paste0("entero_o_real=", length(entero_real)))
      for (inicio in seq(1, max(1, length(texto_numero)), by = 6)) {
        if (length(texto_numero) > 0) {
          emitir("barrido_tipos", etiqueta, "texto_o_numero",
                 paste(texto_numero[inicio:min(inicio + 5, length(texto_numero))], collapse = " ; "))
        }
      }
      if (length(entero_real) > 0) {
        emitir("barrido_tipos", etiqueta, "entero_o_real", paste(utils::head(entero_real, 12), collapse = " ; "))
      }
    }
  }
  emitir("fin", "poblacion_barrido")
}

# Familia: poblacion_llaves --------------------------------------------------------

# Columnas de cada tabla de las muestras y llaves para unirlas, con una entidad
# de archivo chico: columnas comunes entre tablas, si una combinacion de
# columnas identifica a cada vivienda (o a cada hogar) y si todas las filas de
# la otra tabla encuentran su par.
fidelidad_poblacion_llaves <- function() {
  funciones <- poblacion_funciones()
  combinaciones <- poblacion_combinaciones()
  combinaciones <- combinaciones[combinaciones$base == "muestra", , drop = FALSE]
  emitir("inicio", "poblacion_llaves", R.version.string)
  ediciones <- unique(combinaciones[c("programa", "year")])
  no_llave <- "^(FACTOR|FAC_[A-Z]+|ESTRATO|UPM|NOM_.*|COBERTURA|TAMLOC|TAM_LOC)$"
  for (e in seq_len(nrow(ediciones))) {
    filas <- combinaciones[combinaciones$programa == ediciones$programa[e] & combinaciones$year == ediciones$year[e], , drop = FALSE]
    nombre <- funciones[[ediciones$programa[e]]]
    edicion <- paste(ediciones$programa[e], ediciones$year[e])
    entidades <- poblacion_entidades(filas[1, ])
    if (nrow(entidades) == 0) {
      next
    }
    clave <- entidades$clave[1]
    if (en_local && "06" %in% entidades$clave) {
      clave <- "06"
    }
    tablas <- list()
    for (t in seq_len(nrow(filas))) {
      resultado <- llamar(interno(nombre), poblacion_argumentos(filas[t, ], clave))
      etiqueta <- if (is.na(filas$tabla[t])) "unica" else filas$tabla[t]
      if (is.data.frame(resultado$valor)) {
        tablas[[etiqueta]] <- resultado$valor
        d <- resultado$valor
        tipos <- clases(d)
        columnas <- sprintf("%s:%s", names(d), substr(tipos, 1, 3))
        for (inicio in seq(1, length(columnas), by = 60)) {
          emitir("llaves", edicion, etiqueta, paste0("entidad ", clave, ", ", nrow(d), "x", ncol(d)), "columnas",
                 paste(columnas[inicio:min(inicio + 59, length(columnas))], collapse = " "))
        }
        personas <- grep("^(ID_PERSONA|ID_PER|NUMPER|NUM_PER|ID_MII|ID_MIN)$", names(d), value = TRUE)
        for (columna in personas) {
          emitir("llaves", edicion, etiqueta, "identificador", columna, paste0("clase=", class(d[[columna]])[1]),
                 paste0("repetidos=", sum(duplicated(d[[columna]])), " de ", nrow(d)),
                 paste0("ejemplo=", paste(utils::head(d[[columna]], 2), collapse = ",")))
        }
        diseno <- grep("^(FACTOR|FAC_[A-Z]+|ESTRATO|UPM|COBERTURA)$", names(d), value = TRUE)
        emitir("llaves", edicion, etiqueta, "diseno muestral", paste(vapply(diseno, function(columna) {
          v <- d[[columna]]
          sprintf("%s[%s; distintos=%d; NA=%d; ejemplo=%s]", columna, class(v)[1], length(unique(v)), sum(is.na(v)),
                  paste(utils::head(unique(v), 3), collapse = ","))
        }, character(1)), collapse = " "))
      } else {
        emitir("llaves", edicion, etiqueta, "ERROR", recortar(conditionMessage(resultado$valor), 300))
      }
    }
    if (length(tablas) < 2) {
      next
    }
    # la tabla de referencia es la de viviendas si existe; si no, la de menos filas
    referencia <- if ("viviendas" %in% names(tablas)) "viviendas" else names(tablas)[which.min(vapply(tablas, nrow, numeric(1)))]
    for (otra in setdiff(names(tablas), referencia)) {
      a <- tablas[[referencia]]
      b <- tablas[[otra]]
      comunes <- intersect(names(a), names(b))
      candidatas <- comunes[!grepl(no_llave, comunes)]
      emitir("llaves", edicion, paste(referencia, "y", otra), "columnas comunes", paste(comunes, collapse = ","))
      # combinaciones por probar: los identificadores, y los identificadores con la geografia
      identificadores <- grep("^(ID_VIV|NUMVIV|NUM_VIV|FOLIO.*|VIVIENDA|ID_HOG|NUMHOG|HOGAR|CONSEC.*|NUMREN|ID_.*)$", candidatas, value = TRUE)
      geografia <- grep("^(ENTIDAD|ENT|CVE_ENT|MUN|CVE_MUN|LOC|CVE_LOC|LOC50K|AGEB|MZA|CVEGEO)$", candidatas, value = TRUE)
      sin_factor <- comunes[!grepl("^(FACTOR|FAC_[A-Z]+|NOM_.*)$", comunes)]
      pruebas <- list(identificadores = identificadores, "identificadores y geografia" = c(geografia, identificadores),
                      "todas las comunes que no son de diseno" = candidatas,
                      "todas las comunes salvo los factores" = sin_factor,
                      "comunes que no son factores ni preguntas" = sin_factor[!grepl("^P[0-9]", sin_factor)],
                      "entidad, municipio, UPM, vivienda y hogar" = intersect(c("ENT", "MUN", "UPM", "VIV", "HOGAR"), comunes),
                      "entidad, UPM, vivienda y hogar" = intersect(c("ENT", "UPM", "VIV", "HOGAR"), comunes),
                      "entidad, UPM y vivienda" = intersect(c("ENT", "UPM", "VIV"), comunes))
      if ("ID_VIV" %in% candidatas) {
        pruebas <- c(list(ID_VIV = "ID_VIV"), pruebas)
      }
      for (nombre_prueba in names(pruebas)) {
        columnas <- unique(pruebas[[nombre_prueba]])
        if (length(columnas) == 0) {
          next
        }
        llave_a <- do.call(paste, c(lapply(a[columnas], as.character), sep = "\r"))
        llave_b <- do.call(paste, c(lapply(b[columnas], as.character), sep = "\r"))
        emitir("llaves", edicion, paste(referencia, "y", otra), nombre_prueba, paste(columnas, collapse = "+"),
               paste0("repetidas en ", referencia, "=", sum(duplicated(llave_a)), " de ", length(llave_a)),
               paste0("repetidas en ", otra, "=", sum(duplicated(llave_b)), " de ", length(llave_b)),
               paste0("filas de ", otra, " sin par=", sum(!llave_b %in% llave_a)),
               paste0("filas de ", referencia, " sin par=", sum(!llave_a %in% llave_b)))
      }
    }
    rm(tablas)
    invisible(gc())
  }
  emitir("fin", "poblacion_llaves")
}

# Familia: poblacion_detalle2 ------------------------------------------------------

# Segunda mirada, con lo que dejo ver el barrido: columnas distintas del
# archivo del Estado de Mexico en la muestra de 2010, columnas cuya clase
# cambia en un solo archivo y coordenadas del ITER de 1990.
fidelidad_poblacion_detalle2 <- function() {
  emitir("inicio", "poblacion_detalle2", R.version.string)
  comparar_nombres <- function(etiqueta, a, b, nombre_a, nombre_b) {
    emitir("d2nombres", etiqueta, paste0(nombre_a, ": ", ncol(a), " columnas; ", nombre_b, ": ", ncol(b)),
           paste0("mismos nombres=", setequal(names(a), names(b))), paste0("mismo orden=", identical(names(a), names(b))),
           paste0("solo en ", nombre_a, "=", paste(setdiff(names(a), names(b)), collapse = ",")),
           paste0("solo en ", nombre_b, "=", paste(setdiff(names(b), names(a)), collapse = ",")),
           paste0("iguales sin mayusculas=", setequal(toupper(names(a)), toupper(names(b)))),
           paste0("posiciones distintas=", paste(utils::head(which(names(a)[seq_len(min(ncol(a), ncol(b)))] != names(b)[seq_len(min(ncol(a), ncol(b)))]), 20), collapse = ",")))
    emitir("d2nombres", etiqueta, nombre_a, paste(names(a), collapse = ","))
    emitir("d2nombres", etiqueta, nombre_b, paste(names(b), collapse = ","))
  }
  for (tabla in c("personas", "viviendas", "migrantes")) {
    a <- llamar(interno("cpv_censo"), list(2010, "muestra", estado = "06", tabla = tabla))$valor
    b <- llamar(interno("cpv_censo"), list(2010, "muestra", estado = "15", tabla = tabla))$valor
    if (is.data.frame(a) && is.data.frame(b)) {
      comparar_nombres(paste("censo 2010 muestra", tabla), a, b, "06", "15")
    }
    rm(a, b)
    invisible(gc())
  }
  # Lo que recibe quien pide juntas dos entidades con columnas distintas
  junto <- llamar(interno("cpv_censo"), list(2010, "muestra", estado = c("06", "15"), tabla = "migrantes"))
  if (is.data.frame(junto$valor)) {
    emitir("d2nombres", "cpv_censo(2010, \"muestra\", estado = c(\"06\", \"15\"), tabla = \"migrantes\")",
           paste0(nrow(junto$valor), "x", ncol(junto$valor)), paste0("avisos=", recortar(paste(junto$avisos, collapse = " // "), 400)),
           paste0("mensajes=", recortar(paste(junto$mensajes, collapse = " // "), 300)),
           paste0("columnas=", paste(names(junto$valor), collapse = ",")),
           paste0("NA por columna (las que tienen)=", paste(vapply(names(junto$valor), function(columna) {
             n <- sum(is.na(junto$valor[[columna]]))
             if (n > 0) paste0(columna, ":", n) else ""
           }, character(1))[vapply(junto$valor, function(x) any(is.na(x)), logical(1))], collapse = " ")))
  } else {
    emitir("d2nombres", "dos entidades juntas", "ERROR", recortar(conditionMessage(junto$valor), 300))
  }
  rm(junto)

  # Columnas cuya clase cambia en un archivo
  casos <- list(
    list("cpv_censo", list(2010, "iter", estado = "15", nivel = "todos"), "TAM_LOC"),
    list("cpv_censo", list(2010, "iter", estado = "14", nivel = "todos"), "TAM_LOC"),
    list("cpv_censo", list(2000, "muestra", estado = "02", tabla = "personas"), "DISOTRA_V"),
    list("cpv_censo", list(2000, "muestra", estado = "03", tabla = "personas"), "DISOTRA_V"),
    list("cpv_censo", list(2020, "localidades", estado = "01"), c("OTROTIPO_C", "BARCOCAB", "OTRO_DANO_DES_C")),
    list("cpv_censo", list(2020, "localidades", estado = "02"), c("OTROTIPO_C", "BARCOCAB", "OTRO_DANO_DES_C")),
    list("cpv_censo", list(2020, "entorno", estado = "08", tabla = "vialidades"), character())
  )
  for (caso in casos) {
    etiqueta <- texto_llamada(caso[[1]], caso[[2]])
    valor <- llamar(interno(caso[[1]]), caso[[2]])$valor
    if (!is.data.frame(valor)) {
      emitir("d2clases", etiqueta, "ERROR", recortar(conditionMessage(valor), 300))
      next
    }
    for (columna in intersect(caso[[3]], names(valor))) {
      v <- valor[[columna]]
      emitir("d2clases", etiqueta, columna, paste0("clase=", class(v)[1]), paste0("con valor=", sum(!is.na(v)), " de ", length(v)),
             paste0("frecuentes=", frecuentes(v[!is.na(v)], 8)))
    }
    if (length(caso[[3]]) == 0) {
      for (columna in names(valor)[clases(valor) == "character"]) {
        v <- valor[[columna]]
        if (any(!is.na(v) & trimws(v) == "ND")) {
          emitir("d2clases", etiqueta, columna, paste0("valores ND=", sum(!is.na(v) & trimws(v) == "ND")),
                 paste0("frecuentes=", frecuentes(v[!is.na(v)], 6)))
        }
      }
    }
    rm(valor)
    invisible(gc())
  }

  # Coordenadas y altitud del ITER: cuantas filas las traen, por edicion
  casos <- list(list("cpv_censo", 1990), list("cpv_conteo", 1995), list("cpv_censo", 2000), list("cpv_conteo", 2005),
                list("cpv_censo", 2010), list("cpv_censo", 2020))
  for (caso in casos) {
    valor <- llamar(interno(caso[[1]]), list(caso[[2]], "iter", estado = "06"))$valor
    if (is.data.frame(valor)) {
      emitir("d2coordenadas", paste0(caso[[1]], "(", caso[[2]], ", estado = \"06\")"), paste0(nrow(valor), " localidades"),
             paste(vapply(intersect(c("LONGITUD", "LATITUD", "ALTITUD"), names(valor)), function(columna) {
               v <- valor[[columna]]
               sprintf("%s[%s; con valor=%d; ejemplo=%s]", columna, class(v)[1], sum(!is.na(v)), paste(utils::head(v[!is.na(v)], 2), collapse = ","))
             }, character(1)), collapse = " "))
    }
  }
  emitir("fin", "poblacion_detalle2")
}

# Correcciones del 4 de diciembre de 2026 (H-37 a H-42), con archivos reales:
# nombres en mayusculas antes de combinar, marcas "N/A" y "NA", altitud como
# numero, entidad por omision del entorno urbano de 2020 y aviso del ITER de
# 1995. Tambien cuenta las coordenadas del ITER de 1990 en todo el pais.
fidelidad_poblacion_correcciones <- function() {
  emitir("inicio", "poblacion_correcciones", R.version.string)
  espacio <- asNamespace("importinegi")
  cuenta_texto <- function(d, marca) {
    texto <- names(d)[clases(d) == "character"]
    sum(vapply(d[texto], function(x) sum(!is.na(x) & trimws(x) == marca), numeric(1)))
  }
  resumen_condiciones <- function(resultado) {
    c(paste0("avisos=", length(resultado$avisos), if (length(resultado$avisos) > 0) paste0(": ", recortar(paste(resultado$avisos, collapse = " // "), 400))),
      paste0("mensajes=", recortar(paste(resultado$mensajes, collapse = " // "), 500)))
  }
  clase_de <- function(d, columnas) {
    columnas <- intersect(columnas, names(d))
    if (length(columnas) == 0) {
      return("(sin esas columnas)")
    }
    paste(vapply(columnas, function(columna) {
      v <- d[[columna]]
      sprintf("%s[%s; NA=%d de %d%s]", columna, class(v)[1], sum(is.na(v)), length(v),
              if (is.numeric(v) && any(!is.na(v))) sprintf("; min=%s; negativos=%d", format(min(v, na.rm = TRUE)), sum(v < 0, na.rm = TRUE)) else "")
    }, character(1)), collapse = " ")
  }

  # 1. Nombres que el INEGI no escribe en mayusculas, en una entidad de cada
  # edicion, base y tabla; clase de la altitud y marcas que quedan como texto
  original <- get("nombres_mayusculas", envir = espacio)
  vistos <- character()
  unlockBinding("nombres_mayusculas", espacio)
  assign("nombres_mayusculas", function(datos) {
    vistos <<- c(vistos, names(datos)[names(datos) != toupper(names(datos))])
    original(datos)
  }, envir = espacio)
  combinaciones <- poblacion_combinaciones()
  for (i in seq_len(nrow(combinaciones))) {
    fila <- combinaciones[i, ]
    entidades <- poblacion_entidades(fila)
    estado <- if (nrow(entidades) > 0) entidades$clave[1] else NULL
    if (en_local && !is.null(estado)) {
      estado <- "06"
    }
    argumentos <- poblacion_argumentos(fila, estado)
    etiqueta <- texto_llamada(poblacion_funciones()[[fila$programa]], argumentos)
    vistos <- character()
    resultado <- llamar(interno(poblacion_funciones()[[fila$programa]]), argumentos)
    if (!is.data.frame(resultado$valor)) {
      emitir("c1nombres", etiqueta, "ERROR", recortar(conditionMessage(resultado$valor), 300))
      next
    }
    d <- resultado$valor
    emitir("c1nombres", etiqueta, paste0(nrow(d), "x", ncol(d)),
           paste0("no en mayusculas en el archivo=", length(unique(vistos)), if (length(vistos) > 0) paste0(": ", recortar(paste(unique(vistos), collapse = ","), 300))),
           paste0("no en mayusculas en el resultado=", sum(names(d) != toupper(names(d)))),
           paste0("altitud=", clase_de(d, "ALTITUD")),
           paste0("texto N/A=", cuenta_texto(d, "N/A"), " NA=", cuenta_texto(d, "NA"), " *=", cuenta_texto(d, "*"), " N/D=", cuenta_texto(d, "N/D")),
           paste0("avisos=", length(resultado$avisos), if (length(resultado$avisos) > 0) paste0(": ", recortar(paste(resultado$avisos, collapse = " // "), 300))))
    rm(d, resultado)
    invisible(gc())
  }
  assign("nombres_mayusculas", original, envir = espacio)

  # 2. Muestra de 2010: Mexico con otra entidad (H-37)
  for (tabla in c("migrantes", "viviendas")) {
    argumentos <- list(2010, "muestra", estado = if (en_local) c("06", "18") else c("06", "15"), tabla = tabla)
    resultado <- llamar(interno("cpv_censo"), argumentos)
    etiqueta <- paste0("cpv_censo(2010, \"muestra\", estado = c(", paste0("\"", argumentos$estado, "\"", collapse = ", "), "), tabla = \"", tabla, "\")")
    if (is.data.frame(resultado$valor)) {
      d <- resultado$valor
      emitir("c2muestra2010", etiqueta, paste0(nrow(d), "x", ncol(d)), resumen_condiciones(resultado),
             paste0("TAM_LOC=", clase_de(d, c("TAM_LOC", "tam_loc"))),
             paste0("filas por entidad=", paste(names(table(d$ENT)), table(d$ENT), sep = ":", collapse = " ")),
             paste0("columnas con NA en toda una entidad=", paste(names(d)[vapply(d, function(x) any(tapply(is.na(x), d$ENT, all)), logical(1))], collapse = ",")))
      rm(d)
    } else {
      emitir("c2muestra2010", etiqueta, "ERROR", recortar(conditionMessage(resultado$valor), 300))
    }
    rm(resultado)
    invisible(gc())
  }

  # 3. Archivos nacionales del ITER: marcas, altitud y coordenadas
  casos <- list(list("cpv_censo", 1990), list("cpv_conteo", 1995), list("cpv_censo", 2000), list("cpv_conteo", 2005),
                list("cpv_censo", 2010), list("cpv_censo", 2020))
  for (caso in casos) {
    argumentos <- list(caso[[2]], "iter", estado = if (en_local) "06" else "nacional", nivel = "todos")
    etiqueta <- texto_llamada(caso[[1]], argumentos)
    resultado <- llamar(interno(caso[[1]]), argumentos)
    if (!is.data.frame(resultado$valor)) {
      emitir("c3iter", etiqueta, "ERROR", recortar(conditionMessage(resultado$valor), 300))
      next
    }
    d <- resultado$valor
    emitir("c3iter", etiqueta, paste0(nrow(d), "x", ncol(d)), resumen_condiciones(resultado),
           paste0("clases=", clase_de(d, c("ALTITUD", "REL_H_M", "PROM_HNV"))),
           paste0("coordenadas=", paste(vapply(intersect(c("LONGITUD", "LATITUD"), names(d)), function(columna) {
             v <- d[[columna]]
             sprintf("%s[%s; con valor=%d de %d; ejemplo=%s]", columna, class(v)[1], sum(!is.na(v) & nzchar(trimws(v))), length(v),
                     paste(utils::head(v[!is.na(v) & nzchar(trimws(v))], 2), collapse = " , "))
           }, character(1)), collapse = " ")),
           paste0("texto N/A=", cuenta_texto(d, "N/A"), " *=", cuenta_texto(d, "*"), " N/D=", cuenta_texto(d, "N/D")))
    if ("ALTITUD" %in% names(d) && is.numeric(d$ALTITUD) && any(d$ALTITUD < 0, na.rm = TRUE)) {
      bajo <- d[!is.na(d$ALTITUD) & d$ALTITUD < 0, ]
      emitir("c3iter", etiqueta, "altitudes negativas", paste0(nrow(bajo), " filas"),
             paste0("valores=", paste(names(table(bajo$ALTITUD)), table(bajo$ALTITUD), sep = "x", collapse = " ")),
             paste0("entidades=", paste(sort(unique(bajo[[1]])), collapse = ",")))
    }
    rm(d, resultado)
    invisible(gc())
  }

  # 4. La clase de la altitud y de los dos indicadores, entidad por entidad
  casos <- list(list("cpv_censo", 2020, "iter"), list("cpv_conteo", 1995, "iter"), list("cpv_censo", 2020, "ageb"))
  for (caso in casos) {
    entidades <- if (en_local) "06" else sprintf("%02d", 1:32)
    encontradas <- list()
    condiciones <- character()
    for (entidad in entidades) {
      resultado <- llamar(interno(caso[[1]]), list(caso[[2]], caso[[3]], estado = entidad, nivel = "todos"))
      if (!is.data.frame(resultado$valor)) {
        condiciones <- c(condiciones, paste0(entidad, ": ERROR ", recortar(conditionMessage(resultado$valor), 120)))
        next
      }
      columnas <- intersect(c("ALTITUD", "REL_H_M", "PROM_HNV"), names(resultado$valor))
      encontradas[[entidad]] <- clases(resultado$valor)[columnas]
      if (length(resultado$avisos) > 0) {
        condiciones <- c(condiciones, paste0(entidad, ": ", recortar(paste(resultado$avisos, collapse = " // "), 200)))
      }
      chiapas <- grep("Chiapas", resultado$mensajes, value = TRUE)
      if (length(chiapas) > 0) {
        condiciones <- c(condiciones, paste0(entidad, ": mensaje ", recortar(chiapas[1], 80)))
      }
      rm(resultado)
      invisible(gc())
    }
    columnas <- unique(unlist(lapply(encontradas, names)))
    emitir("c4clases", paste0(caso[[1]], "(", caso[[2]], ", \"", caso[[3]], "\") por entidad"), paste0(length(encontradas), " entidades"),
           paste(vapply(columnas, function(columna) {
             por_clase <- table(vapply(encontradas, function(x) x[[columna]], character(1)))
             paste0(columna, "[", paste(names(por_clase), por_clase, sep = ":", collapse = " "), "]")
           }, character(1)), collapse = " "),
           paste0("avisos y mensajes=", if (length(condiciones) > 0) paste(condiciones, collapse = " ;; ") else "ninguno"))
  }

  # 5. Localidades de 2010: marcas (H-39)
  argumentos <- list(2010, "localidades", estado = if (en_local) "06" else "nacional")
  resultado <- llamar(interno("cpv_censo"), argumentos)
  if (is.data.frame(resultado$valor)) {
    d <- resultado$valor
    texto <- names(d)[clases(d) == "character"]
    emitir("c5localidades", texto_llamada("cpv_censo", argumentos), paste0(nrow(d), "x", ncol(d)), resumen_condiciones(resultado),
           paste0("columnas de texto=", length(texto)),
           paste0("texto NA=", cuenta_texto(d, "NA"), " N/A=", cuenta_texto(d, "N/A"), " NE=", cuenta_texto(d, "NE"), " NDAI=", cuenta_texto(d, "NDAI"),
                  " *=", cuenta_texto(d, "*"), " N/D=", cuenta_texto(d, "N/D")),
           paste0("celdas NA en columnas de texto=", sum(is.na(d[texto]))))
    rm(d)
  } else {
    emitir("c5localidades", texto_llamada("cpv_censo", argumentos), "ERROR", recortar(conditionMessage(resultado$valor), 300))
  }
  rm(resultado)
  invisible(gc())

  # 6. Entorno urbano: entidad por omision y aviso de memoria (H-41)
  casos <- list(list(2010, "entorno"), list(2020, "entorno"), list(2020, "entorno", tabla = "vialidades"))
  if (!en_local) {
    casos <- c(casos, list(list(2020, "entorno", estado = "nacional")))
  }
  for (argumentos in casos) {
    etiqueta <- texto_llamada("cpv_censo", argumentos)
    resultado <- llamar(interno("cpv_censo"), argumentos)
    if (is.data.frame(resultado$valor)) {
      d <- resultado$valor
      entidad <- d[[interno("columna_clave")(d, "ent")]]
      emitir("c6entorno", etiqueta, paste0(nrow(d), "x", ncol(d)), paste0("entidades=", length(unique(entidad)), " (", paste(utils::head(sort(unique(entidad)), 3), collapse = ","), ")"),
             paste0("mb=", round(as.numeric(utils::object.size(d)) / 1024^2, 1)), paste0("segundos=", round(resultado$segundos, 1)),
             resumen_condiciones(resultado))
      rm(d, entidad)
    } else {
      emitir("c6entorno", etiqueta, "ERROR", recortar(conditionMessage(resultado$valor), 300))
    }
    rm(resultado)
    invisible(gc())
  }
  emitir("fin", "poblacion_correcciones")
}

# La muestra del Censo 2020 de todo el pais (H-27): por que R no abre el
# archivo nacional, con que programas si se abre, si los 32 archivos por
# entidad traen los mismos registros y cuanto cuesta armar el pais con ellos.
# Con FIDELIDAD_ZIP_NACIONAL=<zip> se usa ese archivo en lugar del nacional y
# no se leen las entidades (para probar el script sin red).
fidelidad_poblacion_muestra2020 <- function() {
  emitir("inicio", "poblacion_muestra2020", R.version.string)
  bloque <- function(nombre, expresion) {
    tryCatch(expresion, error = function(e) emitir(nombre, "ERROR", recortar(conditionMessage(e), 400)))
  }
  consola <- function(orden) {
    salida <- suppressWarnings(tryCatch(system(paste(orden, "2>&1"), intern = TRUE), error = function(e) paste("ERROR:", conditionMessage(e))))
    if (length(salida) == 0) "(sin salida)" else salida
  }
  mb <- function(x) format(round(x / 1024^2, 1), nsmall = 1, big.mark = ",", trim = TRUE)
  zip_local <- Sys.getenv("FIDELIDAD_ZIP_NACIONAL")
  simulado <- nzchar(zip_local)
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_muestra2020"))
  registro <- interno("registro_inegi")()
  direcciones <- interno("registro_url")(registro)
  nacional <- direcciones[basename(direcciones) == "Censo2020_CA_eum_csv.zip"]
  archivos <- interno("poblacion_archivos")("censo", 2020L, "muestra")
  emitir("m0registro", paste0("nacional=", nacional), paste0("archivos que usa la funcion=", nrow(archivos)),
         paste0("claves=", paste(range(archivos$clave), collapse = " a ")), paste0("suma=", mb(sum(archivos$bytes)), " MB"))

  # 1. Indices: metodo y tamano de cada tabla, en el nacional y en las entidades
  if (!simulado) {
    bloque("m1indice", {
      indice <- interno("zip_remoto_indice")(nacional)
      emitir("m1indice", "nacional", paste0(indice$nombre, "[", interno("zip_metodo")(indice$metodo), "; ", mb(indice$comprimido), " MB -> ",
                                             mb(indice$tamano), " MB]", collapse = " "))
      todos <- lapply(seq_len(nrow(archivos)), function(i) {
        x <- interno("zip_remoto_indice")(archivos$url[i])
        data.frame(clave = archivos$clave[i], nombre = x$nombre, metodo = x$metodo, comprimido = x$comprimido, tamano = x$tamano,
                   stringsAsFactors = FALSE)
      })
      todos <- do.call(rbind, todos)
      todos$tabla <- tolower(substr(basename(todos$nombre), 1, 3))
      emitir("m1indice", "32 entidades", paste0("entradas=", nrow(todos)),
             paste0("metodos=", paste(names(table(todos$metodo)), table(todos$metodo), sep = ":", collapse = " ")),
             paste(vapply(split(todos, todos$tabla), function(x) {
               paste0(x$tabla[1], "[", nrow(x), " archivos; ", mb(sum(x$comprimido)), " MB -> ", mb(sum(x$tamano)), " MB; mayor ",
                      x$clave[which.max(x$tamano)], " ", mb(max(x$tamano)), " MB]")
             }, character(1)), collapse = " "))
    })
  }

  # 2. Que hace R con el archivo nacional
  zip <- if (simulado) zip_local else tryCatch(suppressMessages(interno("inegi_descargar")(nacional)), error = function(e) e)
  if (inherits(zip, "error")) {
    emitir("m2r", "descarga", "ERROR", recortar(conditionMessage(zip), 300))
    return(invisible(NULL))
  }
  lista <- tryCatch(utils::unzip(zip, list = TRUE), error = function(e) NULL)
  emitir("m2r", "utils::unzip(list = TRUE)", if (is.null(lista)) "ERROR" else paste0(lista$Name, " (", mb(lista$Length), " MB)", collapse = "; "),
         paste0("zip=", mb(file.size(zip)), " MB"))
  nombres <- if (is.null(lista)) character() else lista$Name
  chico <- if (length(nombres) > 0) nombres[which.min(lista$Length)] else NA_character_
  bloque("m2r", {
    destino <- tempfile("m2r")
    extraido <- llamar(utils::unzip, list(zip, files = chico, exdir = destino))
    salida <- file.path(destino, chico)
    emitir("m2r", paste0("utils::unzip(files = \"", chico, "\")"),
           paste0("error=", if (inherits(extraido$valor, "error")) recortar(conditionMessage(extraido$valor), 200) else "ninguno"),
           paste0("avisos=", recortar(paste(extraido$avisos, collapse = " // "), 300)),
           paste0("archivo extraido=", file.exists(salida), if (file.exists(salida)) paste0(" (", file.size(salida), " bytes)")))
    unlink(destino, recursive = TRUE)
    conexion <- tryCatch(withCallingHandlers(readLines(unz(zip, chico), n = 2), warning = function(w) invokeRestart("muffleWarning")),
                         error = function(e) paste("ERROR:", conditionMessage(e)))
    emitir("m2r", "readLines(unz())", recortar(paste(conexion, collapse = " // "), 300))
    paquete <- tryCatch({
      interno("poblacion_descomprimir")(zip, "csv", "^mig|^min", nombre = basename(nacional))
      "sin error"
    }, error = function(e) paste0(class(e)[1], ": ", conditionMessage(e)))
    emitir("m2r", "poblacion_descomprimir()", recortar(paquete, 400))
  })

  # 3. Con que programas del sistema se abre
  extractor <- "unzip -p"
  bloque("m3sistema", {
    emitir("m3sistema", "sistema", paste(Sys.info()[c("sysname", "release")], collapse = " "))
    detalle <- consola(paste0("unzip -Z -v ", shQuote(zip), " | grep -E 'file system|version of encoding|minimum software|compression method|[^-]compressed size|uncompressed size|^Central directory entry' "))
    emitir("m3sistema", "zipinfo", recortar(paste(trimws(detalle), collapse = " ; "), 1800))
    ordenes <- c(
      unzip = paste0("unzip -p ", shQuote(zip), " ", shQuote(chico), " | wc -l"),
      "7z" = paste0("7z x -so ", shQuote(zip), " ", shQuote(chico), " | wc -l"),
      bsdtar = paste0("bsdtar -xOf ", shQuote(zip), " ", shQuote(chico), " | wc -l"),
      python = paste0("python3 -c \"import zipfile,sys; z=zipfile.ZipFile(sys.argv[1]); print(len(z.read(sys.argv[2]).splitlines()))\" ",
                      shQuote(zip), " ", shQuote(chico))
    )
    versiones <- c(unzip = "unzip -v | head -1", "7z" = "7z | head -3 | tr '\\n' ' '", bsdtar = "bsdtar --version", python = "python3 --version")
    for (programa in names(ordenes)) {
      resultado <- consola(ordenes[[programa]])
      emitir("m3sistema", programa, paste0("version=", recortar(paste(consola(versiones[[programa]]), collapse = " "), 120)),
             paste0("lineas de ", chico, "=", recortar(paste(utils::tail(resultado, 2), collapse = " // "), 200)))
      lineas <- suppressWarnings(as.numeric(trimws(utils::tail(resultado, 1))))
      if (programa == "unzip" && (is.na(lineas) || lineas < 2)) {
        extractor <<- "7z x -so"
      }
    }
    emitir("m3sistema", "extractor para comparar", extractor)
  })

  # 4. Los mismos registros: filas y suma de FACTOR por entidad, en el nacional
  # (leido por partes con unzip y awk) y en cada archivo por entidad
  tablas <- c(personas = "^per", viviendas = "^viv|^vho", migrantes = "^mig|^min")
  for (tabla in names(tablas)) {
    bloque("m4iguales", {
      entrada <- nombres[grepl(tablas[[tabla]], tolower(basename(nombres)))]
      if (length(entrada) != 1) {
        stop("no se encontro la tabla ", tabla, " en el nacional: ", paste(nombres, collapse = ", "))
      }
      encabezado <- utils::tail(consola(paste0(extractor, " ", shQuote(zip), " ", shQuote(entrada), " | head -1")), 1)
      columnas <- toupper(gsub("[\"\r\ufeff]", "", strsplit(encabezado, ",", fixed = TRUE)[[1]]))
      i_ent <- match("ENT", columnas)
      i_factor <- match("FACTOR", columnas)
      inicio <- Sys.time()
      conteo <- consola(paste0(
        extractor, " ", shQuote(zip), " ", shQuote(entrada), " | awk -F, 'NR>1 {e=$", i_ent, "; gsub(/\"/, \"\", e); f=$", i_factor,
        "; gsub(/[\"\\r]/, \"\", f); n[e]++; s[e]+=f} END {for (k in n) printf \"%s %d %.0f\\n\", k, n[k], s[k]}'"
      ))
      partes <- strsplit(conteo, " ", fixed = TRUE)
      partes <- partes[lengths(partes) == 3]
      del_nacional <- data.frame(clave = sprintf("%02d", as.integer(vapply(partes, `[`, "", 1))), filas = as.numeric(vapply(partes, `[`, "", 2)),
                                 factor = as.numeric(vapply(partes, `[`, "", 3)), stringsAsFactors = FALSE)
      del_nacional <- del_nacional[order(del_nacional$clave), ]
      emitir("m4iguales", tabla, "nacional", entrada, paste0(length(columnas), " columnas; ENT=", i_ent, " FACTOR=", i_factor),
             paste0("entidades=", nrow(del_nacional)), paste0("filas=", format(sum(del_nacional$filas), big.mark = ",")),
             paste0("suma de FACTOR=", format(sum(del_nacional$factor), big.mark = ",")),
             paste0("segundos=", round(as.numeric(difftime(Sys.time(), inicio, units = "secs")))))
      if (simulado) {
        emitir("m4iguales", tabla, "nacional por entidad", paste(del_nacional$clave, del_nacional$filas, del_nacional$factor, sep = ":", collapse = " "))
      } else {
        leidas <- lapply(archivos$clave, function(clave) {
          d <- llamar(interno("cpv_censo"), list(2020, "muestra", estado = clave, tabla = tabla))$valor
          if (!is.data.frame(d)) {
            return(data.frame(clave = clave, filas = NA_real_, factor = NA_real_, mb = NA_real_, columnas = NA_character_, stringsAsFactors = FALSE))
          }
          fila <- data.frame(clave = clave, filas = nrow(d), factor = sum(as.numeric(d$FACTOR)), mb = as.numeric(utils::object.size(d)) / 1024^2,
                             columnas = paste(names(d), collapse = ","), stringsAsFactors = FALSE)
          rm(d)
          invisible(gc())
          fila
        })
        leidas <- do.call(rbind, leidas)
        junto <- merge(del_nacional, leidas, by = "clave", all = TRUE, suffixes = c(".nal", ".ent"))
        iguales <- !is.na(junto$filas.nal) & !is.na(junto$filas.ent) & junto$filas.nal == junto$filas.ent & junto$factor.nal == junto$factor.ent
        emitir("m4iguales", tabla, "32 entidades", paste0("filas=", format(sum(leidas$filas), big.mark = ",")),
               paste0("suma de FACTOR=", format(sum(leidas$factor), big.mark = ",")),
               paste0("entidades con las mismas filas y la misma suma que en el nacional=", sum(iguales), " de ", nrow(junto)),
               paste0("distintas=", paste(junto$clave[!iguales], collapse = ",")),
               paste0("mismas columnas que el nacional=", all(leidas$columnas == paste(columnas, collapse = ","), na.rm = TRUE)),
               paste0("memoria de las 32 tablas=", mb(sum(leidas$mb) * 1024^2), " MB; mayor=", leidas$clave[which.max(leidas$mb)], " ", mb(max(leidas$mb, na.rm = TRUE) * 1024^2), " MB"))
      }
    })
  }

  # 5. El pais con la funcion: las tablas que caben en la memoria de la tarea
  if (!simulado) {
    pedir <- if (identical(filtro, "personas")) c("migrantes", "viviendas", "personas") else c("migrantes", "viviendas")
    for (tabla in pedir) {
      bloque("m5pais", {
        invisible(gc(reset = TRUE))
        resultado <- llamar(interno("cpv_censo"), list(2020, "muestra", estado = "nacional", tabla = tabla))
        memoria <- gc()
        if (!is.data.frame(resultado$valor)) {
          stop(conditionMessage(resultado$valor))
        }
        d <- resultado$valor
        emitir("m5pais", texto_llamada("cpv_censo", list(2020, "muestra", estado = "nacional", tabla = tabla)), paste0(nrow(d), "x", ncol(d)),
               paste0("entidades=", length(unique(d$ENT))), paste0("suma de FACTOR=", format(sum(as.numeric(d$FACTOR)), big.mark = ",")),
               paste0("mb=", mb(as.numeric(utils::object.size(d)))), paste0("maximo de memoria=", round(sum(memoria[, 6])), " MB"),
               paste0("segundos=", round(resultado$segundos)), paste0("archivos=", length(attr(d, "fuente"))),
               paste0("avisos=", length(resultado$avisos), if (length(resultado$avisos) > 0) paste0(": ", recortar(paste(resultado$avisos, collapse = " // "), 300))),
               paste0("mensajes=", recortar(paste(resultado$mensajes[!grepl("^Descargando|^Usando", resultado$mensajes)], collapse = " // "), 500)))
        rm(d, resultado)
        invisible(gc())
      })
    }
  }
  emitir("fin", "poblacion_muestra2020")
}

# Censos nacionales de gobierno: cngmd(), cnge(), cngspspe(), cngf(), cnije(), cndhe(),
# cndhf(), cntaippdpe() y cntaippdpf(). Lee todas las tablas de cada tema del registro y
# escribe una linea por tema (bloque "gtema") y un resumen por edicion (bloque "gresumen"). Despues de
# dos puntos se pueden indicar el censo y las ediciones: gobierno:cndhf,
# gobierno:cngmd-2023,cngmd-2025.
fidelidad_gobierno <- function() {
  emitir("inicio", "gobierno", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_gobierno"))
  pedidos <- if (is.na(filtro)) {
    c("cngmd", "cnge", "cngspspe", "cngf", "cnije", "cndhe", "cndhf", "cntaippdpe", "cntaippdpf")
  } else {
    strsplit(filtro, ",", fixed = TRUE)[[1]]
  }
  siglas <- c("NA", "NSS", "ND", "NP", "NULL", "N/A", "N/D", "NS", "NE", "-", "*")
  contar <- function(x, sep = ":") if (length(x) == 0) "" else paste(names(x), as.vector(x), sep = sep, collapse = " ")
  resumenes <- list()
  for (programa in unique(sub("-.*$", "", pedidos))) {
    temas <- interno("gobierno_temas")(programa)
    de_este <- pedidos[sub("-.*$", "", pedidos) == programa]
    if (!programa %in% de_este) {
      temas <- temas[temas$year %in% as.integer(sub("^.*-", "", de_este)), ]
    }
    if (en_local) {
      temas <- utils::head(temas[grepl("agua|comision|estruc|actividad|alcaldia|ayuntamiento|capacitacion|participacion|seguimiento|consejo|hecho|queja|funciones|humanos|impugna|sujeto|transp|predial|otros_temas|certificacion",
                                       tolower(temas$archivo)), ], 40)
    }
    temas <- temas[order(temas$year, temas$modulo, temas$archivo), ]
    funcion <- interno(programa)
    claves_de <- function(d) interno("gobierno_columnas_clave")(d, programa, tema$modulo, tema$year)
    for (i in seq_len(nrow(temas))) {
      tema <- temas[i, ]
      etiqueta <- c(programa, tema$year, tema$modulo, tema$archivo)
      inicio <- Sys.time()
      linea <- tryCatch({
        base <- list(tema$year, tema$modulo, tema = tema$archivo)
        todas <- llamar(funcion, base)
        if (inherits(todas$valor, "error")) {
          stop(conditionMessage(todas$valor))
        }
        tablas <- if (is.data.frame(todas$valor)) list(unica = todas$valor) else todas$valor
        marcas <- stats::setNames(numeric(length(siglas)), siglas)
        otras <- character()
        cuenta <- c(filas = 0, columnas = 0, texto = 0, vacias = 0, sin_filas = 0, minusculas = 0, inventadas = 0, repetidas = 0,
                    invalidos = 0, danados = 0, espacios = 0, duplicadas = 0, todo_na = 0, ceros = 0,
                    con_mun = 0, con_ent = 0, sin_clave = 0, mun_malas = 0, ent_malas = 0, ent_distinta = 0, filas_de_texto = 0)
        municipios <- 0
        ejemplo_mun <- character()
        ejemplo_inv <- character()
        for (nombre in names(tablas)) {
          d <- tablas[[nombre]]
          cuenta[["filas"]] <- cuenta[["filas"]] + nrow(d)
          cuenta[["columnas"]] <- cuenta[["columnas"]] + ncol(d)
          cuenta[["sin_filas"]] <- cuenta[["sin_filas"]] + (nrow(d) == 0)
          cuenta[["minusculas"]] <- cuenta[["minusculas"]] + sum(names(d) != toupper(names(d)))
          # Nombres que pone R cuando falta el encabezado (X, X.1, V1). Los codigos de pregunta
          # del INEGI (V032040300 en agua de 2013) no cuentan.
          inventados <- grep("^(X([.][0-9]+)?|V[0-9]{1,3})$", names(d), value = TRUE)
          cuenta[["inventadas"]] <- cuenta[["inventadas"]] + length(inventados)
          ejemplo_inv <- c(ejemplo_inv, if (length(inventados) > 0) paste0(nombre, "$", inventados))
          cuenta[["repetidas"]] <- cuenta[["repetidas"]] + sum(duplicated(toupper(names(d))))
          cuenta[["filas_de_texto"]] <- cuenta[["filas_de_texto"]] + (.row_names_info(d) > 0)
          cuenta[["todo_na"]] <- cuenta[["todo_na"]] + sum(vapply(d, function(x) nrow(d) > 0 && all(is.na(x)), logical(1)))
          if (nrow(d) > 0 && nrow(d) <= 300000) {
            cuenta[["duplicadas"]] <- cuenta[["duplicadas"]] + sum(duplicated(d))
          }
          claves <- claves_de(d)
          if (length(claves$municipio) > 0) {
            cuenta[["con_mun"]] <- cuenta[["con_mun"]] + 1
            m <- d[[claves$municipio[1]]]
            malas <- !is.na(m) & !grepl("^(0[1-9]|[12][0-9]|3[0-2])[0-9]{3}$", m)
            cuenta[["mun_malas"]] <- cuenta[["mun_malas"]] + sum(malas)
            ejemplo_mun <- unique(c(ejemplo_mun, utils::head(unique(m[malas]), 3)))
            municipios <- max(municipios, length(unique(m[!is.na(m) & !malas])))
          }
          if (length(claves$entidad) > 0) {
            cuenta[["con_ent"]] <- cuenta[["con_ent"]] + 1
            e <- d[[claves$entidad[1]]]
            cuenta[["ent_malas"]] <- cuenta[["ent_malas"]] + sum(!is.na(e) & !grepl("^(0[1-9]|[12][0-9]|3[0-2])$", e))
            if (length(claves$municipio) > 0) {
              m <- d[[claves$municipio[1]]]
              cuenta[["ent_distinta"]] <- cuenta[["ent_distinta"]] + sum(!is.na(e) & !is.na(m) & substr(m, 1, 2) != e)
            }
          }
          if (length(claves$municipio) == 0 && length(claves$entidad) == 0 && length(claves$informante) == 0) {
            cuenta[["sin_clave"]] <- cuenta[["sin_clave"]] + 1
          }
          de_clave <- unlist(claves, use.names = FALSE)
          for (columna in names(d)[clases(d) == "character"]) {
            v <- d[[columna]]
            v <- v[!is.na(v)]
            cuenta[["texto"]] <- cuenta[["texto"]] + 1
            if (length(v) == 0) {
              next
            }
            limpio <- trimws(v)
            cuenta[["vacias"]] <- cuenta[["vacias"]] + sum(limpio == "")
            cuenta[["espacios"]] <- cuenta[["espacios"]] + sum(limpio != v)
            for (sigla in siglas) {
              marcas[[sigla]] <- marcas[[sigla]] + sum(toupper(limpio) == sigla)
            }
            raros <- grepl("[^\x01-\x7f]", v, useBytes = TRUE)
            cuenta[["invalidos"]] <- cuenta[["invalidos"]] + sum(!validUTF8(v[raros]))
            cuenta[["danados"]] <- cuenta[["danados"]] + sum(v %in% danados_de(unique(v)))
            if (columna %in% de_clave) {
              next
            }
            numeros <- es_numero(limpio)
            if (all(numeros)) {
              cuenta[["ceros"]] <- cuenta[["ceros"]] + 1
            } else if (mean(numeros) >= 0.5) {
              ajenos <- toupper(limpio[!numeros])
              ajenos <- ajenos[!ajenos %in% siglas]
              otras <- c(otras, ajenos)
            }
          }
        }
        indice <- attr(todas$valor, "indice")
        catalogos <- llamar(funcion, c(base, list(tabla = "catalogos")))$valor
        diccionario <- llamar(funcion, c(base, list(tabla = "diccionario")))$valor
        # Tablas que reunen varias preguntas: las que lo hacen y las que nombra el aviso
        reunen <- names(tablas)[vapply(names(tablas), function(nombre) {
          columnas <- interno("gobierno_columna_pregunta")(programa, tema$year, nombre)
          interno("gobierno_varias_preguntas")(tablas[[nombre]], columnas)
        }, logical(1))]
        aviso <- grep("varias preguntas del cuestionario", todas$mensajes, value = TRUE)
        # El aviso nombra tambien los catalogos que describen esas columnas
        nombradas <- intersect(gsub("\"", "", unlist(regmatches(aviso, gregexpr("\"[a-z0-9_]+\"", aviso)))), names(tablas))
        # Tablas con claves que vienen con su total y con su desglose
        desglose <- grep("con su total y con su desglose", todas$mensajes, value = TRUE)
        desglose <- unlist(regmatches(desglose, gregexpr("\"[a-z0-9_]+\"", desglose)))
        partes <- c(
          paste0("tablas=", length(tablas)), paste0(names(cuenta), "=", cuenta, collapse = " "),
          paste0("municipios=", municipios), paste0("mun_ej=", paste(utils::head(ejemplo_mun, 4), collapse = ",")),
          paste0("siglas=", contar(marcas[marcas > 0])),
          paste0("otras=", if (length(otras) > 0) recortar(frecuentes(otras, 6), 160) else ""),
          paste0("indice=", if (is.data.frame(indice)) paste0(nrow(indice), "/", sum(!is.na(indice[[ncol(indice)]]))) else "no"),
          paste0("sin_describir=", if (is.data.frame(indice)) paste(indice$TABLA[is.na(indice$CONTENIDO)], collapse = ",")),
          paste0("varias_preguntas=", length(reunen), if (!setequal(reunen, nombradas)) paste0(" y el aviso nombra ", length(nombradas))),
          paste0("con_desglose=", length(desglose)),
          paste0("catalogos=", if (inherits(catalogos, "error")) paste0("E:", recortar(conditionMessage(catalogos), 40)) else length(catalogos)),
          paste0("diccionario=", if (inherits(diccionario, "error")) paste0("E:", recortar(conditionMessage(diccionario), 40)) else
            paste0(NROW(diccionario), "x", NCOL(diccionario))),
          paste0("textos dañados en catalogos=", if (inherits(catalogos, "error")) 0 else length(danados_de(textos_de(catalogos))),
                 " en diccionario=", if (inherits(diccionario, "error")) 0 else length(danados_de(textos_de(diccionario)))),
          paste0("avisos=", length(todas$avisos), if (length(todas$avisos) > 0) paste0(":", recortar(todas$avisos[1], 120))),
          paste0("mensajes=", recortar(paste(todas$mensajes[!grepl("^Descargando|^Usando", todas$mensajes)], collapse = " // "), 160)),
          # Regla C-2: nombres en mayusculas en los catalogos, el indice y el diccionario
          paste0("nombres=indice:", if (is.data.frame(indice)) paste(names(indice), collapse = ",") else "no",
                 " cat_columnas:", if (is.list(catalogos) && !inherits(catalogos, "error")) sum(vapply(catalogos, ncol, numeric(1))) else 0,
                 " cat_minusculas:", if (is.list(catalogos) && !inherits(catalogos, "error")) sum(vapply(catalogos, function(x) sum(names(x) != toupper(names(x))), numeric(1))) else 0,
                 " cat_nombre_minusculas:", if (is.list(catalogos) && !inherits(catalogos, "error")) sum(names(catalogos) == tolower(names(catalogos))) else 0,
                 " cat_sin_su_columna:", if (is.list(catalogos) && !inherits(catalogos, "error")) sum(!toupper(names(catalogos)) %in% unlist(lapply(catalogos, names))) else 0,
                 # Descripciones que quedan como NA: una etiqueta "No aplica" es el
                 # significado de un codigo, no un dato que falta
                 " cat_descripcion_na:", if (is.list(catalogos) && !inherits(catalogos, "error")) sum(vapply(catalogos, function(x) sum(is.na(x[[ncol(x)]])), numeric(1))) else 0,
                 if (is.data.frame(diccionario)) {
                   en_tabla <- vapply(seq_len(nrow(diccionario)), function(k) {
                     propia <- tablas[[diccionario$TABLA[k]]]
                     !is.null(propia) && diccionario$COLUMNA[k] %in% names(propia)
                   }, logical(1))
                   paste0(" dic_nombres:", paste(utils::head(names(diccionario), 3), collapse = ","), " dic_filas:", nrow(diccionario),
                          " dic_minusculas:", sum(diccionario$COLUMNA != toupper(diccionario$COLUMNA), na.rm = TRUE),
                          " dic_en_su_tabla:", sum(en_tabla),
                          " dic_fuera_ej:", paste(utils::head(unique(paste(diccionario$TABLA, diccionario$COLUMNA, sep = "$")[!en_tabla]), 3), collapse = ","))
                 }),
          paste0("inventadas_ej=", paste(utils::head(ejemplo_inv, 30), collapse = ",")),
          paste0("cat_sin_ej=", if (is.list(catalogos) && !inherits(catalogos, "error")) {
            sin <- names(catalogos)[!toupper(names(catalogos)) %in% unlist(lapply(catalogos, names))]
            en_tablas <- toupper(sin) %in% unlist(lapply(tablas, names))
            paste0("en_alguna_tabla:", sum(en_tablas), " de ", length(sin), " ",
                   paste(utils::head(vapply(sin, function(n) paste0(n, "(", paste(names(catalogos[[n]]), collapse = "+"), ")"), character(1)), 3), collapse = " "))
          } else "")
        )
        # El filtro por entidad, con Colima
        if (programa %in% c("cngmd", "cnge", "cngspspe", "cnije", "cndhe", "cntaippdpe")) {
          filtradas <- llamar(funcion, c(base, list(estado = "Colima")))
          if (inherits(filtradas$valor, "error")) {
            partes <- c(partes, paste0("estado=E:", recortar(conditionMessage(filtradas$valor), 60)))
          } else {
            f <- if (is.data.frame(filtradas$valor)) list(unica = filtradas$valor) else filtradas$valor
            distintas <- 0
            completas <- 0
            for (nombre in names(tablas)) {
              entidad <- interno("gobierno_entidad_fila")(tablas[[nombre]], programa, tema$modulo, tema$year)
              if (is.null(entidad)) {
                completas <- completas + 1
                distintas <- distintas + (nrow(f[[nombre]]) != nrow(tablas[[nombre]]))
              } else {
                distintas <- distintas + (nrow(f[[nombre]]) != sum(!is.na(entidad) & entidad == "06"))
              }
            }
            partes <- c(partes, paste0("estado=tablas_distintas:", distintas, " completas:", completas, " filas06:", sum(vapply(f, nrow, numeric(1))),
                                       " aviso:", sum(grepl("Sin clave", filtradas$mensajes))))
          }
        }
        resumenes[[length(resumenes) + 1]] <- data.frame(programa = programa, year = tema$year, error = FALSE, tablas = length(tablas),
                                                         t(cuenta), municipios = municipios, stringsAsFactors = FALSE)
        c(partes, paste0("seg=", round(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 1)))
      }, error = function(e) {
        resumenes[[length(resumenes) + 1]] <<- data.frame(programa = programa, year = tema$year, error = TRUE, tablas = 0, stringsAsFactors = FALSE)
        c("ERROR", recortar(conditionMessage(e), 300))
      })
      do.call(emitir, as.list(c("gtema", etiqueta, linea)))
      invisible(gc())
    }
  }
  columnas <- unique(unlist(lapply(resumenes, names)))
  todo <- do.call(rbind, lapply(resumenes, function(x) {
    x[setdiff(columnas, names(x))] <- 0
    x[columnas]
  }))
  if (!is.null(todo)) {
    for (grupo in split(todo, paste(todo$programa, todo$year))) {
      numeros <- setdiff(names(grupo), c("programa", "year", "error", "municipios"))
      emitir("gresumen", grupo$programa[1], grupo$year[1], paste0("temas=", nrow(grupo)), paste0("errores=", sum(grupo$error)),
             paste0(numeros, "=", colSums(grupo[numeros]), collapse = " "), paste0("municipios_max=", max(grupo$municipios)))
    }
  }
  emitir("fin", "gobierno")
}

# Censos de gobierno, de cerca: lo que salio distinto en la familia "gobierno".
# Una linea por edicion y bloque: filas leidas contra lineas del CSV (gd1),
# columnas de las tablas sin clave geografica (gd2), columnas de numeros que
# quedan como texto (gd3), filas repetidas (gd4), texto dañado (gd5),
# espacios (gd6) y claves fuera de catalogo (gd7); y las llamadas escritas en
# la ayuda y en la vineta (gd8). Acepta el mismo filtro que "gobierno".
fidelidad_gobierno_detalle <- function() {
  emitir("inicio", "gobierno_detalle", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_gobierno"))
  pedidos <- if (is.na(filtro)) c("cngmd", "cndhf") else strsplit(filtro, ",", fixed = TRUE)[[1]]
  pedidos <- setdiff(pedidos, "llamadas")
  siglas <- c("NA", "NSS", "ND", "NP", "NS", "NE", "N/A", "N/D", "NO SABE", "NO APLICA", "S/N", "SN", "-")
  top <- function(x, n = 12) {
    if (length(x) == 0) {
      return("")
    }
    cuenta <- utils::head(sort(table(x), decreasing = TRUE), n)
    paste(sprintf("%s:%d", recortar(names(cuenta), 40), as.integer(cuenta)), collapse = " ")
  }
  for (pedido in pedidos) {
    programa <- sub("-.*$", "", pedido)
    temas <- interno("gobierno_temas")(programa)
    years <- if (grepl("-", pedido)) as.integer(sub("^.*-", "", pedido)) else sort(unique(temas$year))
    funcion <- interno(programa)
    for (year in years) {
      de_year <- temas[temas$year == year, ]
      if (en_local) {
        de_year <- de_year[grepl("agua|comision|estructura|actividad|alcaldia|ayuntamiento|capacitacion|participacion|seguimiento|consejo|hechos",
                                 tolower(de_year$archivo)), ]
      }
      a <- list(filas = 0, lineas = 0, tablas = 0, csv = 0, distintas = character(), avisos = character(), sin_clave = character(),
                texto_num = c(ceros = 0, sin_ceros = 0, punto = 0, coma = 0, con_siglas = 0, espacios = 0), ej_num = character(),
                dup = numeric(), danado = character(), filas_csv = 0, blancos = 0, bordes = 0, ej_bordes = character(), mun = character(), ent = character(),
                errores = character(), nombres_sig = character())
      for (i in seq_len(nrow(de_year))) {
        tema <- de_year[i, ]
        tryCatch({
          todas <- llamar(funcion, list(tema$year, tema$modulo, tema = tema$archivo))
          if (inherits(todas$valor, "error")) {
            stop(conditionMessage(todas$valor))
          }
          tablas <- if (is.data.frame(todas$valor)) list(unica = todas$valor) else todas$valor
          a$avisos <- c(a$avisos, if (length(todas$avisos) > 0) paste0(tema$archivo, ": ", todas$avisos))
          # Lineas de cada CSV contra filas leidas
          lineas <- tryCatch({
            zip <- suppressMessages(interno("inegi_descargar")(tema$url, tamano = tema$tamano))
            contenido <- interno("gobierno_contenido")(zip, tema$formato, programa)
            datos <- contenido[contenido$tipo == "datos", ]
            extraido <- interno("gobierno_extraer")(zip, datos)
            n <- vapply(extraido$archivos, function(f) {
              if (!grepl("[.]csv$", f, ignore.case = TRUE)) NA_real_ else length(readLines(f, warn = FALSE, skipNul = TRUE)) - 1
            }, numeric(1))
            names(n) <- datos$tabla
            unlink(extraido$carpeta, recursive = TRUE)
            n
          }, error = function(e) {
            a$errores <<- c(a$errores, paste0(tema$archivo, " (lineas): ", recortar(conditionMessage(e), 80)))
            NULL
          })
          for (nombre in names(tablas)) {
            d <- tablas[[nombre]]
            donde <- paste0(tema$archivo, "/", nombre)
            a$tablas <- a$tablas + 1
            a$filas <- a$filas + nrow(d)
            if (!is.null(lineas) && !is.na(lineas[nombre])) {
              a$csv <- a$csv + 1
              a$filas_csv <- a$filas_csv + nrow(d)
              a$lineas <- a$lineas + lineas[[nombre]]
              if (lineas[[nombre]] != nrow(d)) {
                a$distintas <- c(a$distintas, paste0(donde, "=", nrow(d), "/", lineas[[nombre]]))
              }
            }
            claves <- interno("gobierno_columnas_clave")(d, programa, year = year)
            if (length(claves$municipio) == 0 && length(claves$entidad) == 0) {
              a$sin_clave <- c(a$sin_clave, tolower(utils::head(names(d), 5)))
            }
            if (length(claves$municipio) > 0) {
              m <- d[[claves$municipio[1]]]
              a$mun <- c(a$mun, unique(m[!is.na(m) & !grepl("^(0[1-9]|[12][0-9]|3[0-2])[0-9]{3}$", m)]))
            }
            if (length(claves$entidad) > 0) {
              e <- d[[claves$entidad[1]]]
              a$ent <- c(a$ent, unique(e[!is.na(e) & !grepl("^(0[1-9]|[12][0-9]|3[0-2])$", e)]))
            }
            if (nrow(d) > 1 && nrow(d) <= 300000) {
              repetidas <- sum(duplicated(d))
              if (repetidas > 0) {
                a$dup <- c(a$dup, stats::setNames(repetidas, paste0(donde, "(", nrow(d), ")")))
              }
            }
            de_clave <- unlist(claves, use.names = FALSE)
            for (columna in setdiff(names(d)[clases(d) == "character"], de_clave)) {
              v <- d[[columna]]
              v <- v[!is.na(v)]
              if (length(v) == 0) {
                next
              }
              limpio <- trimws(v)
              a$blancos <- a$blancos + sum(limpio == "")
              con_borde <- sum(limpio != v)
              if (con_borde > 0) {
                a$bordes <- a$bordes + con_borde
                a$ej_bordes <- c(a$ej_bordes, paste0(donde, "$", columna))
              }
              malo <- danados_de(v)
              if (length(malo) > 0) {
                a$danado <- c(a$danado, paste0(donde, "$", columna, "=", length(malo), " '", recortar(malo[1], 40), "'"))
              }
              limpio <- limpio[limpio != ""]
              if (length(limpio) == 0) {
                next
              }
              es_sigla <- toupper(limpio) %in% siglas
              a$nombres_sig <- c(a$nombres_sig, unique(toupper(limpio[es_sigla])))
              resto <- limpio[!es_sigla]
              if (length(resto) == 0) {
                next
              }
              estricto <- grepl("^-?[0-9]+([.][0-9]+)?$", resto)
              amplio <- grepl("^-?[0-9]*[.]?[0-9]+$", resto)
              tipo <- if (all(estricto)) {
                if (any(es_sigla)) "con_siglas" else if (any(limpio != v[trimws(v) != ""])) "espacios" else if (any(grepl("^-?0[0-9]", resto))) "ceros" else "sin_ceros"
              } else if (all(amplio)) {
                if (any(es_sigla)) "con_siglas" else "punto"
              } else if (all(grepl("^-?[0-9]+([.,][0-9]+)?$", resto)) && !any(es_sigla)) {
                "coma"
              } else {
                NA_character_
              }
              if (!is.na(tipo)) {
                a$texto_num[[tipo]] <- a$texto_num[[tipo]] + 1
                if (tipo %in% c("sin_ceros", "punto", "coma", "espacios")) {
                  a$ej_num <- c(a$ej_num, paste0(tipo, ":", donde, "$", columna, "[", recortar(paste(utils::head(unique(resto[!estricto | tipo != "punto"]), 3), collapse = ","), 30), "]"))
                }
              }
            }
          }
        }, error = function(e) {
          a$errores <<- c(a$errores, paste0(tema$archivo, ": ", recortar(conditionMessage(e), 100)))
        })
        invisible(gc())
      }
      etiqueta <- c(programa, year)
      do.call(emitir, as.list(c("gd1lineas", etiqueta, paste0("temas=", nrow(de_year)), paste0("tablas=", a$tablas), paste0("csv=", a$csv), paste0("filas=", a$filas),
                                paste0("filas de los csv=", a$filas_csv), paste0("lineas de los csv=", a$lineas), paste0("tablas distintas=", length(a$distintas)),
                                recortar(paste(utils::head(a$distintas, 12), collapse = " "), 700), paste0("avisos=", recortar(paste(utils::head(a$avisos, 4), collapse = " // "), 300)),
                                paste0("errores=", recortar(paste(utils::head(a$errores, 4), collapse = " // "), 300)))))
      do.call(emitir, as.list(c("gd2sinclave", etiqueta, paste0("primeras columnas de las tablas sin clave: ", top(a$sin_clave, 30)))))
      do.call(emitir, as.list(c("gd3numeros", etiqueta, paste(names(a$texto_num), a$texto_num, sep = "=", collapse = " "),
                                recortar(paste(utils::head(a$ej_num, 14), collapse = " ; "), 1300), paste0("siglas vistas=", paste(sort(unique(a$nombres_sig)), collapse = ",")))))
      dup <- sort(unlist(a$dup), decreasing = TRUE)
      do.call(emitir, as.list(c("gd4repetidas", etiqueta, paste0("tablas con filas repetidas=", length(dup)), paste0("filas=", sum(dup)),
                                paste(names(utils::head(dup, 8)), utils::head(dup, 8), sep = ":", collapse = " "))))
      do.call(emitir, as.list(c("gd5danado", etiqueta, paste0("columnas=", length(a$danado)), recortar(paste(utils::head(a$danado, 8), collapse = " ; "), 900))))
      do.call(emitir, as.list(c("gd6espacios", etiqueta, paste0("celdas solo con espacios=", a$blancos), paste0("celdas con espacios al borde=", a$bordes),
                                paste0("columnas=", length(unique(a$ej_bordes))), recortar(paste(utils::head(unique(a$ej_bordes), 8), collapse = " "), 500))))
      do.call(emitir, as.list(c("gd7claves", etiqueta, paste0("municipio fuera de catalogo: ", top(a$mun, 15)), paste0("entidad fuera de catalogo: ", top(a$ent, 15)))))
    }
  }
  # Llamadas escritas en la ayuda y en la vineta
  llamadas <- list(
    list("cngmd", list(year = 2011, modulo = "ayuntamiento", tema = "estructura")),
    list("cngmd", list(year = 2011, modulo = "ayuntamiento", tema = "comisiones")),
    list("cngmd", list(year = 2011, modulo = "ayuntamiento", tema = "comision")),
    list("cngmd", list(2025, "ayuntamiento", "ayuntamientos", tabla = "m1s1p3")),
    list("cngmd", list(2025, "ayuntamiento", "ayuntamientos", estado = "Jalisco")),
    list("cngmd", list(2025, "ayuntamiento", "ayuntamientos", tabla = "m1s1p3", estado = "Jalisco")),
    list("cngmd", list(2025, "ayuntamiento", "ayuntamientos", tabla = "indice")),
    list("cngmd", list(2025, "ayuntamiento", "ayuntamientos", tabla = "catalogos")),
    list("cngmd", list(2025, "ayuntamiento", "ayuntamientos", tabla = "diccionario")),
    list("cngmd", list(2017, "ayuntamiento", "integrantes_ayunt")),
    list("cndhf", list(year = 2025, modulo = "estructura", tema = "consejo consultivo")),
    list("cndhf", list(2025, "proteccion", "expedientes calificados", tabla = "m2s5p24")),
    list("cndhf", list(2025, "proteccion", "expedientes calificados", tabla = "indice")),
    list("cndhf", list(2025, "proteccion", "expedientes calificados", tabla = "catalogos")),
    list("cndhf", list(2017, "estructura", "participacion_ciu"))
  )
  if (is.na(filtro) || grepl("llamadas", filtro)) {
    for (llamada in llamadas) {
      r <- llamar(interno(llamada[[1]]), llamada[[2]])
      v <- r$valor
      forma <- if (inherits(v, "error")) paste("ERROR:", recortar(conditionMessage(v), 200)) else if (is.data.frame(v)) paste0("data.frame ", nrow(v), "x", ncol(v), " [", recortar(paste(utils::head(names(v), 6), collapse = ","), 80), "]") else
        paste0("lista de ", length(v), " [", recortar(paste(utils::head(names(v), 8), collapse = ","), 90), "]", if (is.data.frame(v[[1]])) paste0(" primera ", nrow(v[[1]]), "x", ncol(v[[1]])))
      emitir("gd8llamadas", texto_llamada(llamada[[1]], llamada[[2]]), forma, paste0("atributos=", paste(setdiff(names(attributes(v)), c("names", "row.names", "class")), collapse = ",")),
             paste0("mensajes=", recortar(paste(r$mensajes[!grepl("^Descargando|^Usando", r$mensajes)], collapse = " // "), 200)))
    }
  }
  emitir("fin", "gobierno_detalle")
}

# Censos de gobierno, segundo detalle: las tablas cuyo numero de filas no es el
# de lineas de su CSV, contadas con otro programa (gd9); las columnas que
# parecen claves geograficas en las tablas donde el paquete no reconoce
# ninguna (gd10); la pagina de codigos de los DBF (gd11); y dos tablas vistas
# en el primer detalle (gd12). Acepta el mismo filtro que "gobierno".
fidelidad_gobierno_detalle2 <- function() {
  emitir("inicio", "gobierno_detalle2", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_gobierno"))
  pedidos <- if (is.na(filtro)) c("cngmd", "cndhf") else strsplit(filtro, ",", fixed = TRUE)[[1]]
  contador <- tempfile(fileext = ".py")
  writeLines(c(
    "import csv, sys, collections",
    "csv.field_size_limit(10**9)",
    "campos = collections.Counter(); n = 0; largo = 0",
    "with open(sys.argv[1], newline='', encoding='latin-1') as f:",
    "    for fila in csv.reader(f):",
    "        n += 1; campos[len(fila)] += 1",
    "        for c in fila:",
    "            if len(c) > largo: largo = len(c)",
    "print(n - 1, ' '.join('%d:%d' % par for par in sorted(campos.items())), largo)"
  ), contador)
  for (pedido in pedidos) {
    programa <- sub("-.*$", "", pedido)
    temas <- interno("gobierno_temas")(programa)
    years <- if (grepl("-", pedido)) as.integer(sub("^.*-", "", pedido)) else sort(unique(temas$year))
    funcion <- interno(programa)
    for (year in years) {
      de_year <- temas[temas$year == year, ]
      if (en_local) {
        de_year <- de_year[grepl("agua|comision|estructura|actividad|alcaldia|ayuntamiento|capacitacion|participacion|seguimiento|consejo|hechos",
                                 tolower(de_year$archivo)), ]
      }
      geo <- list()
      revisadas <- 0
      for (i in seq_len(nrow(de_year))) {
        tema <- de_year[i, ]
        tryCatch({
          todas <- llamar(funcion, list(tema$year, tema$modulo, tema = tema$archivo))
          if (inherits(todas$valor, "error")) {
            stop(conditionMessage(todas$valor))
          }
          tablas <- if (is.data.frame(todas$valor)) list(unica = todas$valor) else todas$valor
          zip <- suppressMessages(interno("inegi_descargar")(tema$url, tamano = tema$tamano))
          contenido <- interno("gobierno_contenido")(zip, tema$formato, programa)
          datos <- contenido[contenido$tipo == "datos", ]
          extraido <- interno("gobierno_extraer")(zip, datos)
          names(extraido$archivos) <- datos$tabla
          for (nombre in names(tablas)) {
            d <- tablas[[nombre]]
            archivo <- extraido$archivos[[nombre]]
            donde <- paste0(tema$archivo, "/", nombre)
            es_csv <- grepl("[.]csv$", archivo, ignore.case = TRUE)
            if (es_csv) {
              lineas <- length(readLines(archivo, warn = FALSE, skipNul = TRUE)) - 1
              if (lineas != nrow(d) || length(todas$avisos) > 0) {
                revisadas <- revisadas + 1
                otro <- suppressWarnings(tryCatch(system2("python3", c(contador, shQuote(archivo)), stdout = TRUE, stderr = TRUE), error = function(e) conditionMessage(e)))
                texto <- names(d)[clases(d) == "character"]
                con_salto <- sum(vapply(d[texto], function(x) sum(grepl("\n", x, fixed = TRUE)), numeric(1)))
                largo <- max(c(0, unlist(lapply(d[texto], function(x) suppressWarnings(max(nchar(x, type = "bytes"), na.rm = TRUE))))))
                emitir("gd9filas", programa, year, donde, paste0("paquete=", nrow(d), "x", ncol(d)), paste0("lineas=", lineas),
                       paste0("python (registros, campos:registros, campo mas largo)=", recortar(paste(otro, collapse = " "), 160)),
                       paste0("celdas con salto de linea=", con_salto), paste0("celda mas larga=", largo),
                       paste0("avisos=", recortar(paste(todas$avisos, collapse = " // "), 120)))
              }
            } else if (revisadas < 400) {
              # DBF: pagina de codigos declarada y un valor con letras fuera de ASCII
              cabeza <- readBin(archivo, "raw", n = 32)
              emitir("gd11cabeza", programa, year, donde, paste0("byte 29=", as.character(cabeza[30])), paste0("version=", as.character(cabeza[1])),
                     paste0("texto con letras fuera de ASCII en el resultado=", sum(vapply(d[clases(d) == "character"], function(x) sum(grepl("[^ -~]", x)), numeric(1)))))
              crudo <- tryCatch(suppressWarnings(foreign::read.dbf(archivo, as.is = TRUE)), error = function(e) NULL)
              ejemplo <- ""
              if (!is.null(crudo)) {
                for (columna in names(crudo)[vapply(crudo, is.character, logical(1))]) {
                  v <- crudo[[columna]]
                  raros <- which(grepl("[^\x01-\x7f]", v, useBytes = TRUE))
                  if (length(raros) > 0) {
                    bruto <- v[raros[1]]
                    leido <- d[[columna]]
                    leido <- leido[grepl("[^\x01-\x7f]", leido, useBytes = TRUE)][1]
                    ejemplo <- paste0(columna, ": bytes=", paste(as.character(charToRaw(bruto)), collapse = ""), " paquete='", leido,
                                      "' cp850='", iconv(bruto, "CP850", "UTF-8", sub = "?"), "' cp1252='", iconv(bruto, "CP1252", "UTF-8", sub = "?"),
                                      "' filas con letras fuera de ASCII=", length(raros))
                    break
                  }
                }
              }
              emitir("gd11dbf", programa, year, donde, gsub("[^ -~]", "?", recortar(ejemplo, 400)))
            }
            claves <- interno("gobierno_columnas_clave")(d, programa, year = year)
            if (length(claves$municipio) == 0 && length(claves$entidad) == 0) {
              parecidas <- grep("ent|mun|geo|folio|clave|cve|loc$|^id", names(d), value = TRUE, ignore.case = TRUE)
              for (columna in utils::head(parecidas, 8)) {
                v <- d[[columna]]
                v <- v[!is.na(v)]
                llave <- tolower(columna)
                geo[[llave]] <- c(geo[[llave]], paste0(class(d[[columna]])[1], ":", paste(utils::head(unique(v), 2), collapse = "/")))
              }
              if (length(parecidas) == 0) {
                geo[["(ninguna)"]] <- c(geo[["(ninguna)"]], donde)
              }
            }
            if (identical(nombre, "esta_geo") || grepl("sdfn_rsur$", nombre)) {
              veces <- table(table(do.call(paste, c(d, sep = "\r"))))
              emitir("gd12tabla", programa, year, donde, paste0(nrow(d), "x", ncol(d)),
                     paste0("veces que aparece cada fila=", paste(names(veces), as.integer(veces), sep = ":", collapse = " ")),
                     paste0("primeras lineas=", recortar(paste(readLines(archivo, n = 2, warn = FALSE), collapse = " // "), 500)))
            }
          }
          unlink(extraido$carpeta, recursive = TRUE)
        }, error = function(e) emitir("gd9filas", programa, year, tema$archivo, "ERROR", recortar(conditionMessage(e), 200)))
        invisible(gc())
      }
      orden <- order(-lengths(geo))
      emitir("gd10claves", programa, year, paste0("tablas con salto revisadas=", revisadas),
             recortar(paste(vapply(utils::head(orden, 22), function(j) {
               paste0(names(geo)[j], "(", length(geo[[j]]), " tablas; ", recortar(paste(utils::head(unique(geo[[j]]), 2), collapse = " | "), 60), ")")
             }, character(1)), collapse = " ; "), 2300))
    }
  }
  emitir("fin", "gobierno_detalle2")
}

# Censos de gobierno, tercer detalle: en los modulos de agua y de residuos del
# censo municipal, las columnas que parecen claves geograficas, comparadas con
# las claves de municipio que el paquete si reconoce en el modulo de
# ayuntamientos de la misma edicion (gd13); y los bytes de las letras con
# acento de los DBF, leidos del archivo (gd14). Acepta el filtro "cngmd-2019".
fidelidad_gobierno_detalle3 <- function() {
  emitir("inicio", "gobierno_detalle3", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_gobierno"))
  programa <- "cngmd"
  temas <- interno("gobierno_temas")(programa)
  pedidos <- if (is.na(filtro)) character() else strsplit(filtro, ",", fixed = TRUE)[[1]]
  years <- if (length(pedidos) == 0) sort(unique(temas$year)) else as.integer(sub("^.*-", "", pedidos))
  funcion <- interno(programa)
  como_tablas <- function(valor) if (is.data.frame(valor)) list(unica = valor) else valor
  rellenar <- function(v, ancho) {
    v <- trimws(as.character(v))
    cortos <- !is.na(v) & grepl("^[0-9]+$", v) & nchar(v) < ancho
    v[cortos] <- paste0(strrep("0", ancho - nchar(v[cortos])), v[cortos])
    v
  }
  for (year in years) {
    de_year <- temas[temas$year == year, ]
    # Claves de municipio de referencia: las del primer tema de ayuntamientos
    referencia <- character()
    de_ayuntamiento <- de_year[de_year$modulo == "ayuntamiento", ]
    usados <- character()
    for (j in seq_len(min(nrow(de_ayuntamiento), 5))) {
      primero <- de_ayuntamiento[j, ]
      r <- llamar(funcion, list(primero$year, primero$modulo, tema = primero$archivo))
      if (!inherits(r$valor, "error")) {
        for (d in como_tablas(r$valor)) {
          for (columna in interno("gobierno_columnas_clave")(d, programa)$municipio) {
            referencia <- union(referencia, unique(d[[columna]]))
          }
        }
      }
      referencia <- referencia[!is.na(referencia) & grepl("^[0-9]{5}$", referencia)]
      usados <- c(usados, primero$archivo)
      if (length(referencia) >= 2400) {
        break
      }
    }
    emitir("gd13referencia", programa, year, paste(usados, collapse = ","), paste0("municipios=", length(referencia)))
    resumen <- list()
    de_modulos <- de_year[de_year$modulo %in% c("agua", "residuos"), ]
    for (i in seq_len(nrow(de_modulos))) {
      tema <- de_modulos[i, ]
      tryCatch({
        todas <- llamar(funcion, list(tema$year, tema$modulo, tema = tema$archivo))
        if (inherits(todas$valor, "error")) {
          stop(conditionMessage(todas$valor))
        }
        tablas <- como_tablas(todas$valor)
        for (nombre in names(tablas)) {
          d <- tablas[[nombre]]
          reconocidas <- unlist(interno("gobierno_columnas_clave")(d, programa))
          parecidas <- grep("folio|mnpio|municip|entidad|cve_ent|cve_mun|cve_geo|cvegeo|ubic", names(d), value = TRUE, ignore.case = TRUE)
          for (columna in utils::head(parecidas, 6)) {
            v <- d[[columna]]
            v <- v[!is.na(v)]
            texto <- trimws(as.character(v))
            llave <- tolower(columna)
            previo <- resumen[[llave]]
            if (is.null(previo)) {
              previo <- list(tablas = 0, numericas = 0, reconocida = 0, clases = character(), valores = 0, como_mun = 0, como_ent = 0, ancho = integer(),
                             distintos = character(), ejemplos = character(), fuera = character(), filas_tabla = integer(), unicos_tabla = integer())
            }
            previo$tablas <- previo$tablas + 1
            previo$numericas <- previo$numericas + is.numeric(d[[columna]])
            previo$reconocida <- previo$reconocida + (columna %in% reconocidas)
            previo$clases <- union(previo$clases, class(d[[columna]])[1])
            previo$valores <- previo$valores + length(texto)
            previo$como_mun <- previo$como_mun + sum(rellenar(texto, 5) %in% referencia)
            previo$como_ent <- previo$como_ent + sum(rellenar(texto, 2) %in% sprintf("%02d", 1:32))
            previo$ancho <- range(c(previo$ancho, nchar(texto)))
            previo$distintos <- union(previo$distintos, utils::head(unique(texto), 3000))
            previo$ejemplos <- union(previo$ejemplos, utils::head(unique(texto), 2))
            previo$fuera <- union(previo$fuera, utils::head(setdiff(unique(rellenar(texto, 5)), referencia), 3))
            previo$filas_tabla <- c(previo$filas_tabla, nrow(d))
            previo$unicos_tabla <- c(previo$unicos_tabla, length(unique(texto)))
            resumen[[llave]] <- previo
          }
        }
        # DBF: bytes de las letras fuera de ASCII, leidos del archivo
        if (identical(tolower(tema$formato), "dbf")) {
          celdas <- list()
          for (nombre in names(tablas)) {
            d <- tablas[[nombre]]
            for (columna in names(d)[clases(d) == "character"]) {
              raras <- d[[columna]][!is.na(d[[columna]]) & grepl("[^ -~]", d[[columna]])]
              if (length(raras) > 0) {
                celdas[[paste0(nombre, "$", columna)]] <- list(n = length(raras), validas = sum(validUTF8(raras)),
                                                               ejemplos = utils::head(unique(raras), 3))
              }
            }
          }
          for (llave in utils::head(names(celdas)[order(-vapply(celdas, function(x) x$n, numeric(1)))], 14)) {
            emitir("gd14celdas", programa, year, paste0(tema$archivo, "/", llave), paste0("celdas=", celdas[[llave]]$n),
                   paste0("utf8 valido=", celdas[[llave]]$validas), paste0("ejemplos=", recortar(paste(celdas[[llave]]$ejemplos, collapse = " // "), 330)))
          }
          emitir("gd14celdas", programa, year, tema$archivo, paste0("columnas con letras fuera de ASCII=", length(celdas)),
                 paste0("celdas=", sum(vapply(celdas, function(x) x$n, numeric(1)))))
          zip <- suppressMessages(interno("inegi_descargar")(tema$url, tamano = tema$tamano))
          contenido <- interno("gobierno_contenido")(zip, tema$formato, programa)
          datos <- contenido[contenido$tipo == "datos", ]
          extraido <- interno("gobierno_extraer")(zip, datos)
          altos <- integer(256)
          muestra <- ""
          for (archivo in extraido$archivos) {
            bytes <- readBin(archivo, "raw", n = file.size(archivo))
            inicio <- as.integer(bytes[9]) + 256L * as.integer(bytes[10])
            cuerpo <- as.integer(bytes[seq.int(inicio + 1L, length(bytes))])
            altos <- altos + tabulate(cuerpo[cuerpo >= 128L] + 1L, nbins = 256)
            if (!nzchar(muestra)) {
              donde <- which(cuerpo >= 128L)
              donde <- donde[cuerpo[pmax(donde - 1L, 1L)] >= 65L]
              if (length(donde) > 0) {
                ventana <- cuerpo[seq.int(max(1L, donde[1] - 14L), min(length(cuerpo), donde[1] + 8L))]
                muestra <- paste0(basename(archivo), ": ", paste(sprintf("%02x", ventana), collapse = ""))
              }
            }
          }
          orden <- order(-altos)
          orden <- orden[altos[orden] > 0]
          emitir("gd14bytes", programa, year, tema$archivo, paste0("archivos=", length(extraido$archivos)),
                 paste0("bytes de 80 a ff (hex:veces)=", paste(sprintf("%02x:%d", orden - 1L, altos[orden]), collapse = " ")),
                 paste0("muestra=", muestra))
          unlink(extraido$carpeta, recursive = TRUE)
        }
      }, error = function(e) emitir("gd13claves", programa, year, tema$archivo, "ERROR", recortar(conditionMessage(e), 200)))
      invisible(gc())
    }
    for (llave in names(resumen)[order(-vapply(resumen, function(x) x$tablas, numeric(1)))]) {
      x <- resumen[[llave]]
      emitir("gd13claves", programa, year, llave, paste0("tablas=", x$tablas), paste0("como numero en=", x$numericas), paste0("reconocida en=", x$reconocida),
             paste0("clases=", paste(x$clases, collapse = ",")), paste0("valores=", x$valores),
             paste0("municipio valido=", x$como_mun), paste0("entidad valida=", x$como_ent),
             paste0("ancho=", paste(x$ancho, collapse = "-")), paste0("distintos=", length(x$distintos)),
             paste0("tablas con un valor por fila=", sum(x$filas_tabla == x$unicos_tabla)),
             paste0("ejemplos=", recortar(paste(utils::head(x$ejemplos, 6), collapse = " "), 90)),
             paste0("fuera de la referencia=", recortar(paste(utils::head(x$fuera, 8), collapse = " "), 110)))
    }
  }
  emitir("fin", "gobierno_detalle3")
}

# Censos de gobierno, cuarto detalle: columnas del censo municipal cuyo nombre
# se parece al de las claves de agua y residuos ("folio", "mnpio"), en los
# demas modulos. Solo lee la primera linea de cada tabla (gd15).
fidelidad_gobierno_columnas <- function() {
  emitir("inicio", "gobierno_columnas", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_gobierno"))
  programa <- "cngmd"
  temas <- interno("gobierno_temas")(programa)
  temas <- temas[tolower(temas$formato) == "csv", ]
  if (!is.na(filtro)) {
    temas <- temas[temas$year %in% as.integer(sub("^.*-", "", strsplit(filtro, ",", fixed = TRUE)[[1]])), ]
  }
  for (year in sort(unique(temas$year))) {
    de_year <- temas[temas$year == year, ]
    vistas <- list()
    tablas <- 0
    for (i in seq_len(nrow(de_year))) {
      tema <- de_year[i, ]
      tryCatch({
        zip <- suppressMessages(interno("inegi_descargar")(tema$url, tamano = tema$tamano))
        contenido <- interno("gobierno_contenido")(zip, tema$formato, programa)
        datos <- contenido[contenido$tipo == "datos", ]
        extraido <- interno("gobierno_extraer")(zip, datos)
        for (j in seq_along(extraido$archivos)) {
          tablas <- tablas + 1
          cabeza <- readLines(extraido$archivos[j], n = 2, warn = FALSE, skipNul = TRUE)
          nombres <- tolower(gsub("[\"﻿]", "", strsplit(sub("^\xef\xbb\xbf", "", cabeza[1], useBytes = TRUE), ",", fixed = TRUE)[[1]]))
          valores <- gsub("\"", "", strsplit(if (length(cabeza) > 1) cabeza[2] else "", ",", fixed = TRUE)[[1]])
          for (k in grep("folio|mnpio", nombres)) {
            llave <- paste0(if (tema$modulo %in% c("agua", "residuos")) "agua o residuos" else "otros modulos", "|", nombres[k])
            previo <- vistas[[llave]]
            vistas[[llave]] <- list(n = (if (is.null(previo)) 0 else previo$n) + 1,
                                    ejemplos = utils::head(unique(c(previo$ejemplos, paste0(tema$modulo, "/", tema$archivo, "/", datos$tabla[j], "=", if (k <= length(valores)) valores[k] else ""))), 6))
          }
        }
        unlink(extraido$carpeta, recursive = TRUE)
      }, error = function(e) emitir("gd15columnas", programa, year, tema$archivo, "ERROR", recortar(conditionMessage(e), 200)))
    }
    emitir("gd15columnas", programa, year, paste0("temas=", nrow(de_year)), paste0("tablas=", tablas))
    for (llave in names(vistas)) {
      emitir("gd15columnas", programa, year, llave, paste0("tablas=", vistas[[llave]]$n), paste0("ejemplos=", recortar(paste(vistas[[llave]]$ejemplos, collapse = " ; "), 700)))
    }
  }
  emitir("fin", "gobierno_columnas")
}

# Censos de gobierno, exploracion para las correcciones de la familia: celdas
# con letras fuera de ASCII de los DBF de 2011 (gx1), columnas de la tabla de
# 2019 con coma decimal (gx2), tablas de agua y residuos sin "folio" (gx3) y
# primeras lineas de algunas tablas, para armar muestras de prueba (gx4).
fidelidad_gobierno_explora <- function() {
  emitir("inicio", "gobierno_explora", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_gobierno"))
  programa <- "cngmd"
  temas <- interno("gobierno_temas")(programa)
  funcion <- interno(programa)
  partes <- if (is.na(filtro)) c("dbf", "coma", "folio", "lineas") else strsplit(filtro, ",", fixed = TRUE)[[1]]
  uesc <- function(x) {
    vapply(as.character(x), function(s) {
      if (is.na(s)) return("<NA>")
      cp <- utf8ToInt(enc2utf8(s))
      if (length(cp) == 0 || anyNA(cp)) return("")
      simples <- cp >= 32 & cp < 127 & cp != 92 & cp != 124
      trozos <- sprintf("\\u%04x", cp)
      trozos[simples] <- intToUtf8(cp[simples], multiple = TRUE)
      paste(trozos, collapse = "")
    }, character(1), USE.NAMES = FALSE)
  }
  como_tablas <- function(valor) if (is.data.frame(valor)) list(unica = valor) else valor
  crudos <- function(tema) {
    zip <- suppressMessages(interno("inegi_descargar")(tema$url, tamano = tema$tamano))
    contenido <- interno("gobierno_contenido")(zip, tema$formato, programa)
    datos <- contenido[contenido$tipo == "datos", ]
    extraido <- interno("gobierno_extraer")(zip, datos)
    names(extraido$archivos) <- datos$tabla
    extraido
  }
  un_tema <- function(year, patron) {
    de_year <- temas[temas$year == year, ]
    de_year[grepl(patron, de_year$archivo, ignore.case = TRUE), ][1, ]
  }
  if ("dbf" %in% partes) {
    for (modulo in c("agua", "residuos")) {
      tema <- temas[temas$year == 2011 & temas$modulo == modulo, ][1, ]
      tablas <- como_tablas(llamar(funcion, list(2011, modulo))$valor)
      for (nombre in names(tablas)) {
        d <- tablas[[nombre]]
        for (columna in names(d)[clases(d) == "character"]) {
          raras <- d[[columna]][!is.na(d[[columna]]) & grepl("[^ -~]", d[[columna]])]
          cuenta <- table(raras)
          for (valor in names(cuenta)) {
            emitir("gx1", paste0(modulo, "/", nombre, "$", columna), as.integer(cuenta[[valor]]), uesc(valor))
          }
        }
      }
    }
  }
  if ("coma" %in% partes) {
    tema <- un_tema(2019, "^disp_final_rsu")
    d <- llamar(funcion, list(2019, "residuos", tema = tema$archivo, tabla = "secc_iii_td_m6_2019_sdfn_rsur"))$valor
    emitir("gx2", "tabla", paste0(nrow(d), "x", ncol(d)), paste(names(d), collapse = ","))
    for (columna in names(d)) {
      v <- trimws(as.character(d[[columna]]))
      v <- v[!is.na(v)]
      entero <- grepl("^-?[0-9]+$", v)
      punto <- grepl("^-?[0-9]*[.][0-9]+$", v)
      coma <- grepl("^-?[0-9]+,[0-9]+$", v)
      otros <- v[!(entero | punto | coma)]
      emitir("gx2", columna, class(d[[columna]])[1], paste0("n=", length(v)), paste0("entero=", sum(entero)), paste0("punto=", sum(punto)),
             paste0("coma=", sum(coma)), paste0("otros=", length(otros)),
             paste0("ej coma=", paste(utils::head(unique(v[coma]), 4), collapse = " ; ")),
             paste0("ej otros=", recortar(paste(uesc(names(sort(table(otros), decreasing = TRUE))[seq_len(min(6, length(unique(otros))))]), collapse = " ; "), 300)))
    }
    extraido <- crudos(tema)
    lineas <- readLines(extraido$archivos[["secc_iii_td_m6_2019_sdfn_rsur"]], n = 3, warn = FALSE)
    for (linea in lineas) emitir("gx2", "linea", substr(uesc(linea), 1, 2700))
    unlink(extraido$carpeta, recursive = TRUE)
  }
  # Columnas con coma decimal: "coma@2019" revisa todas las tablas de esa
  # edicion del censo municipal; "coma@cndhf", todas las del CNDHF.
  for (parte in grep("^coma@", partes, value = TRUE)) {
    cual <- sub("^coma@", "", parte)
    prog <- if (identical(cual, "cndhf")) "cndhf" else "cngmd"
    de_prog <- interno("gobierno_temas")(prog)
    if (prog == "cngmd") de_prog <- de_prog[de_prog$year == as.integer(cual), ]
    siglas <- c("NSS", "ND", "NS", "NA", "NP", "NE", "N/A", "NO APLICA", "SN", "S/N")
    vistas <- 0
    for (i in seq_len(nrow(de_prog))) {
      tema <- de_prog[i, ]
      tablas <- tryCatch(como_tablas(llamar(interno(prog), list(tema$year, tema$modulo, tema = tema$archivo))$valor), error = function(e) list())
      for (nombre in names(tablas)) {
        d <- tablas[[nombre]]
        if (!is.data.frame(d)) next
        vistas <- vistas + 1
        for (columna in names(d)[clases(d) == "character"]) {
          v <- trimws(d[[columna]])
          v <- v[!is.na(v) & v != ""]
          if (!any(grepl("^-?[0-9]+,[0-9]+$", v))) next
          resto <- v[!toupper(v) %in% siglas]
          coma <- grepl("^-?[0-9]+,[0-9]+$", resto)
          numero <- grepl("^-?([0-9]+([.][0-9]*)?|[.][0-9]+)$", resto)
          otros <- resto[!(coma | numero)]
          emitir("gx5", prog, tema$year, tema$modulo, paste0(tema$archivo, "/", nombre, "$", columna), paste0("n=", length(v)), paste0("siglas=", length(v) - length(resto)),
                 paste0("coma=", sum(coma)), paste0("numero=", sum(numero)), paste0("con punto=", sum(grepl(".", resto[numero], fixed = TRUE))), paste0("otros=", length(otros)),
                 paste0("coma de miles=", sum(grepl("^-?[0-9]{1,3}(,[0-9]{3})+([.][0-9]+)?$", resto))),
                 paste0("ej=", paste(utils::head(unique(resto[coma]), 4), collapse = " ; ")),
                 paste0("ej otros=", recortar(paste(uesc(utils::head(unique(otros), 5)), collapse = " ; "), 160)))
        }
      }
      invisible(gc())
    }
    emitir("gx5", prog, cual, paste0("temas=", nrow(de_prog)), paste0("tablas=", vistas))
  }
  if ("folio" %in% partes) {
    for (year in c(2019, 2021, 2023)) {
      de_year <- temas[temas$year == year & temas$modulo %in% c("agua", "residuos"), ]
      for (i in seq_len(nrow(de_year))) {
        tema <- de_year[i, ]
        tablas <- como_tablas(llamar(funcion, list(tema$year, tema$modulo, tema = tema$archivo))$valor)
        for (nombre in names(tablas)) {
          d <- tablas[[nombre]]
          nombres <- tolower(names(d))
          llave <- grep("^(folio|mnpio)$", nombres)
          relleno <- function(v, ancho) {
            v <- trimws(as.character(v))
            cortos <- !is.na(v) & grepl("^[0-9]+$", v) & nchar(v) < ancho
            v[cortos] <- paste0(strrep("0", ancho - nchar(v[cortos])), v[cortos])
            v
          }
          if (length(llave) == 0) {
            emitir("gx3", year, paste0(tema$archivo, "/", nombre), "sin folio ni mnpio", paste0(nrow(d), "x", ncol(d)),
                   paste(utils::head(names(d), 16), collapse = ","), recortar(paste(uesc(unlist(d[1, seq_len(min(16, ncol(d)))])), collapse = " ; "), 500))
          } else if (length(llave) > 1) {
            emitir("gx3", year, paste0(tema$archivo, "/", nombre), "varias", paste(names(d)[llave], collapse = ","))
          }
          if (length(llave) > 0 && "cve_ent" %in% nombres) {
            informante <- substr(relleno(d[[llave[1]]], 5), 1, 2)
            sitio <- relleno(d[[match("cve_ent", nombres)]], 2)
            emitir("gx3", year, paste0(tema$archivo, "/", nombre), "con cve_ent", paste0(nrow(d), "x", ncol(d)),
                   paste0("filas con otra entidad=", sum(informante != sitio, na.rm = TRUE)), paste0("cve_ent NA=", sum(is.na(sitio))),
                   paste(utils::head(names(d), 12), collapse = ","))
          }
        }
      }
    }
  }
  if ("lineas" %in% partes) {
    pedidas <- list(c(2013, "Identificacion_servicio_agua"), c(2013, "m6_i_rec_rsu"), c(2017, "^admin_agua_red"), c(2017, "^disp_final_rsu"),
                    c(2021, "^administracion_cngmd"), c(2023, "^administracion_cngmd"), c(2023, "^disp_final_rsu"), c(2019, "falleci_func_policial"))
    for (pedida in pedidas) tryCatch({
      tema <- un_tema(as.integer(pedida[1]), pedida[2])
      extraido <- crudos(tema)
      for (nombre in utils::head(names(extraido$archivos), if (pedida[2] == "falleci_func_policial") 6 else 2)) {
        archivo <- extraido$archivos[[nombre]]
        if (pedida[2] == "falleci_func_policial" && nombre != "fallpoed") next
        lineas <- readLines(archivo, n = 3, warn = FALSE)
        for (linea in lineas) emitir("gx4", pedida[1], paste0(tema$archivo, "/", nombre), substr(uesc(linea), 1, 900))
        if (nombre == "fallpoed") {
          bytes <- readBin(archivo, "raw", n = file.size(archivo))
          cola <- rawToChar(bytes[seq.int(max(1, length(bytes) - 500), length(bytes))])
          Encoding(cola) <- "latin1"
          emitir("gx4", pedida[1], "fallpoed cola", paste0("bytes=", length(bytes)), paste0("comillas=", sum(bytes == as.raw(34))),
                 paste0("termina en salto=", bytes[length(bytes)] == as.raw(10)), uesc(gsub("[\r\n]", "<nl>", cola)))
        }
      }
      unlink(extraido$carpeta, recursive = TRUE)
    }, error = function(e) emitir("gx4", pedida[1], pedida[2], "ERROR", recortar(conditionMessage(e), 200)))
    for (modulo in c("agua", "residuos")) {
      tablas <- como_tablas(llamar(funcion, list(2011, modulo))$valor)
      for (nombre in utils::head(names(tablas), 3)) {
        d <- tablas[[nombre]]
        emitir("gx4", 2011, paste0(modulo, "/", nombre), paste0(nrow(d), "x", ncol(d)), paste(names(d), collapse = ","),
               paste(vapply(d, function(x) class(x)[1], character(1)), collapse = ","), recortar(paste(uesc(unlist(d[1, ])), collapse = " ; "), 700))
      }
    }
  }
  emitir("fin", "gobierno_explora")
}

# Censos de gobierno, comprobacion de las correcciones de la familia (4-dic):
# clave de agua y residuos y `estado` (gc1), acentos de los DBF de 2011 (gc2),
# coma decimal de 2019 (gc3), archivo cortado (gc4), tablas del origen de los
# residuos (gc5) y claves especiales del CNDHF en sus catalogos (gc6).
fidelidad_gobierno_correcciones <- function() {
  emitir("inicio", "gobierno_correcciones", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_gobierno"))
  programa <- "cngmd"
  temas <- interno("gobierno_temas")(programa)
  partes <- if (is.na(filtro)) c("claves", "acentos", "coma", "cortado", "origen", "cndhf") else strsplit(filtro, ",", fixed = TRUE)[[1]]
  como_tablas <- function(valor) if (is.data.frame(valor)) list(unica = valor) else valor
  uesc <- function(x) {
    vapply(as.character(x), function(s) {
      if (is.na(s)) return("<NA>")
      cp <- utf8ToInt(enc2utf8(s))
      if (length(cp) == 0 || anyNA(cp)) return("")
      simples <- cp >= 32 & cp < 127 & cp != 92 & cp != 124
      trozos <- sprintf("\\u%04x", cp)
      trozos[simples] <- intToUtf8(cp[simples], multiple = TRUE)
      paste(trozos, collapse = "")
    }, character(1), USE.NAMES = FALSE)
  }
  if ("claves" %in% partes) {
    for (year in sort(unique(temas$year))) {
      de_year <- temas[temas$year == year & temas$modulo %in% c("agua", "residuos"), ]
      cuenta <- c(tablas = 0, con_clave = 0, sin_clave = 0, clave_no_texto = 0, clave_no_5 = 0, filtro_mal = 0, mensaje_mal = 0,
                  con_mun3 = 0, mun3_no_texto = 0, mun3_no_3 = 0)
      sin <- character()
      nombres <- character()
      for (i in seq_len(nrow(de_year))) {
        tema <- de_year[i, ]
        tryCatch({
          todas <- llamar(cngmd, list(tema$year, tema$modulo, tema = tema$archivo))
          filtradas <- llamar(cngmd, list(tema$year, tema$modulo, tema = tema$archivo, estado = "Colima"))
          if (inherits(todas$valor, "error")) stop(conditionMessage(todas$valor))
          if (inherits(filtradas$valor, "error")) stop(conditionMessage(filtradas$valor))
          tablas <- como_tablas(todas$valor)
          f <- como_tablas(filtradas$valor)
          sin_tema <- character()
          for (nombre in names(tablas)) {
            d <- tablas[[nombre]]
            cuenta[["tablas"]] <- cuenta[["tablas"]] + 1
            for (columna in grep("^municipio[0-9]*$", names(d), value = TRUE, ignore.case = TRUE)) {
              cuenta[["con_mun3"]] <- cuenta[["con_mun3"]] + 1
              cuenta[["mun3_no_texto"]] <- cuenta[["mun3_no_texto"]] + !is.character(d[[columna]])
              cuenta[["mun3_no_3"]] <- cuenta[["mun3_no_3"]] + any(!is.na(d[[columna]]) & !grepl("^[0-9]{3}$", d[[columna]]))
            }
            clave <- interno("gobierno_columnas_clave")(d, programa, tema$modulo)$municipio
            entidad <- interno("gobierno_entidad_fila")(d, programa, tema$modulo)
            if (is.null(entidad)) {
              cuenta[["sin_clave"]] <- cuenta[["sin_clave"]] + 1
              sin <- c(sin, paste0(tema$archivo, "/", nombre))
              sin_tema <- c(sin_tema, nombre)
              cuenta[["filtro_mal"]] <- cuenta[["filtro_mal"]] + (nrow(f[[nombre]]) != nrow(d))
              next
            }
            cuenta[["con_clave"]] <- cuenta[["con_clave"]] + 1
            if (length(clave) > 0) {
              nombres <- union(nombres, tolower(clave[1]))
              v <- d[[clave[1]]]
              cuenta[["clave_no_texto"]] <- cuenta[["clave_no_texto"]] + !is.character(v)
              cuenta[["clave_no_5"]] <- cuenta[["clave_no_5"]] + any(!is.na(v) & !grepl("^[0-9]{5}$", v))
            }
            esperadas <- sum(!is.na(entidad) & entidad == "06")
            cuenta[["filtro_mal"]] <- cuenta[["filtro_mal"]] + (nrow(f[[nombre]]) != esperadas)
          }
          dijo <- grep("^Sin clave", filtradas$mensajes, value = TRUE)
          bien <- if (length(sin_tema) == 0) length(dijo) == 0 else length(dijo) == 1 && all(vapply(sin_tema, function(x) grepl(paste0("\"", x, "\""), dijo, fixed = TRUE), logical(1)))
          cuenta[["mensaje_mal"]] <- cuenta[["mensaje_mal"]] + !bien
        }, error = function(e) emitir("gc1", year, tema$archivo, "ERROR", recortar(conditionMessage(e), 200)))
        invisible(gc())
      }
      emitir("gc1", year, paste(names(cuenta), cuenta, sep = "=", collapse = " "), paste0("claves=", recortar(paste(sort(nombres), collapse = ","), 400)),
             paste0("sin clave=", recortar(paste(sin, collapse = " ; "), 600)))
    }
  }
  if ("acentos" %in% partes) {
    for (modulo in c("agua", "residuos")) {
      tema <- temas[temas$year == 2011 & temas$modulo == modulo, ][1, ]
      zip <- suppressMessages(interno("inegi_descargar")(tema$url, tamano = tema$tamano))
      contenido <- interno("gobierno_contenido")(zip, tema$formato, programa)
      datos <- contenido[contenido$tipo == "datos", ]
      extraido <- interno("gobierno_extraer")(zip, datos)
      lineas <- character()
      # Los dos temas de 2011 son la unica excepcion al metodo general de lectura
      # (texto_ordenar()): se comparan los dos resultados
      cuenta <- c(celdas = 0, distintas = 0, danadas_general = 0, danadas_por_palabra = 0)
      danada <- function(valores) {
        vapply(strsplit(valores, " ", fixed = TRUE), function(palabras) {
          any(vapply(palabras[nzchar(palabras)], function(p) interno("acentos_danado")(utf8ToInt(p)) > 0L, logical(1)))
        }, logical(1))
      }
      inicio <- Sys.time()
      for (j in seq_len(nrow(datos))) {
        general <- interno("gobierno_leer_tabla")(extraido$archivos[j], "dbf", programa, modulo, tabla = datos$tabla[j], acentos = FALSE)
        por_palabra <- interno("gobierno_leer_tabla")(extraido$archivos[j], "dbf", programa, modulo, tabla = datos$tabla[j], acentos = TRUE)
        for (columna in names(general)[clases(general) == "character"]) {
          raras <- which(!is.na(general[[columna]]) & grepl("[^ -~]", general[[columna]]))
          if (length(raras) == 0) next
          a <- general[[columna]][raras]
          d <- por_palabra[[columna]][raras]
          cuenta[["celdas"]] <- cuenta[["celdas"]] + length(raras)
          cuenta[["distintas"]] <- cuenta[["distintas"]] + sum(a != d)
          cuenta[["danadas_general"]] <- cuenta[["danadas_general"]] + sum(danada(a))
          cuenta[["danadas_por_palabra"]] <- cuenta[["danadas_por_palabra"]] + sum(danada(d))
          pares <- unique(paste(paste0(modulo, "/", datos$tabla[j], "$", columna), uesc(a), uesc(d), sep = "|"))
          lineas <- c(lineas, pares)
        }
      }
      segundos <- round(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 1)
      archivo <- tempfile()
      writeLines(sort(unique(lineas), method = "radix"), archivo, useBytes = TRUE)
      emitir("gc2", modulo, paste(names(cuenta), cuenta, sep = "=", collapse = " "), paste0("pares distintos=", length(unique(lineas))),
             paste0("md5=", unname(tools::md5sum(archivo))), paste0("segundos (dos lecturas)=", segundos))
      unlink(extraido$carpeta, recursive = TRUE)
    }
  }
  if ("coma" %in% partes) {
    for (identificador in interno("gobierno_tablas_coma")()) {
      p <- strsplit(identificador, "/", fixed = TRUE)[[1]]
      r <- llamar(cngmd, list(2019, "residuos", tema = p[3], tabla = p[4]))
      d <- r$valor
      if (inherits(d, "error")) {
        emitir("gc3", p[4], "ERROR", recortar(conditionMessage(d), 200))
        next
      }
      con_coma <- names(d)[vapply(d, function(x) is.character(x) && any(grepl("^-?[0-9]+,[0-9]+$", x)), logical(1))]
      decimales <- names(d)[vapply(d, function(x) is.double(x) && any(x != round(x), na.rm = TRUE), logical(1))]
      emitir("gc3", p[4], paste0(nrow(d), "x", ncol(d)), paste0("numericas=", sum(vapply(d, is.numeric, logical(1)))),
             paste0("con decimales=", length(decimales)), recortar(paste(decimales, collapse = ","), 300),
             paste0("texto con coma=", paste(con_coma, collapse = ",")), paste0("avisos=", length(r$avisos)))
    }
  }
  if ("cortado" %in% partes) {
    tema <- temas[temas$year == 2019 & grepl("falleci_func_policial", temas$archivo), ][1, ]
    r <- llamar(cngmd, list(2019, tema$modulo, tema = tema$archivo))
    tablas <- como_tablas(r$valor)
    emitir("gc4", tema$archivo, paste0("tablas=", length(tablas)), paste0("fallpoed=", paste(dim(tablas$fallpoed), collapse = "x")),
           paste0("avisos=", length(r$avisos)), recortar(paste(r$avisos, collapse = " // "), 400),
           paste0("ultima fila=", recortar(paste(uesc(unlist(tablas$fallpoed[nrow(tablas$fallpoed), ])), collapse = ","), 200)))
  }
  if ("origen" %in% partes) {
    for (year in c(2019, 2021, 2023)) {
      tema <- temas[temas$year == year & grepl("^disp_final_rsu", temas$archivo), ][1, ]
      tablas <- como_tablas(llamar(cngmd, list(year, "residuos", tema = tema$archivo, estado = "Colima"))$valor)
      for (nombre in grep("orgn", names(tablas), value = TRUE)) {
        d <- tablas[[nombre]]
        emitir("gc5", year, paste0(tema$archivo, "/", nombre), paste0("filas de Colima=", nrow(d)),
               paste0("informante 06=", sum(substr(d$FOLIO, 1, 2) == "06")), paste0("cve_ent distinta de 06=", sum(d$CVE_ENT != "06", na.rm = TRUE)),
               paste(names(d), collapse = ","))
      }
    }
  }
  if ("cndhf" %in% partes) {
    de_cndhf <- interno("gobierno_temas")("cndhf")
    de_cndhf <- de_cndhf[de_cndhf$year >= 2020, ]
    vistos <- character()
    especiales <- c("34", "99", "99997", "99998", "99999", "34999")
    for (i in seq_len(nrow(de_cndhf))) {
      tema <- de_cndhf[i, ]
      tryCatch({
        tablas <- como_tablas(llamar(cndhf, list(tema$year, tema$modulo, tema = tema$archivo))$valor)
        con <- character()
        for (nombre in names(tablas)) {
          d <- tablas[[nombre]]
          claves <- unlist(interno("gobierno_columnas_clave")(d, "cndhf")[c("municipio", "entidad")])
          for (columna in claves) {
            hay <- intersect(unique(d[[columna]]), especiales)
            if (length(hay) > 0) con <- c(con, paste0(nombre, "$", columna, "=", paste(hay, collapse = "/")))
          }
        }
        if (length(con) > 0) {
        catalogos <- tryCatch(llamar(cndhf, list(tema$year, tema$modulo, tema = tema$archivo, tabla = "catalogos"))$valor, error = function(e) list())
        definiciones <- character()
        if (is.list(catalogos) && !inherits(catalogos, "error")) {
          for (nombre in names(catalogos)) {
            catalogo <- catalogos[[nombre]]
            if (!is.data.frame(catalogo) || ncol(catalogo) < 2) next
            filas <- which(trimws(as.character(catalogo[[1]])) %in% c(especiales, "9997", "9998", "9999", "997", "998", "999"))
            if (length(filas) > 0 && grepl("enti|muni|ubica|geo", nombre, ignore.case = TRUE)) {
              definiciones <- c(definiciones, paste0(nombre, ": ", paste(catalogo[[1]][filas], uesc(catalogo[[2]][filas]), sep = "=", collapse = ", ")))
            }
          }
        }
        linea <- paste(recortar(paste(con, collapse = " ; "), 300), "|", recortar(paste(definiciones, collapse = " ; "), 600))
        if (!linea %in% vistos) {
          vistos <<- c(vistos, linea)
          emitir("gc6", tema$year, tema$archivo, linea, paste0("catalogos=", recortar(paste(names(catalogos), collapse = ","), 300)))
        }
        }
      }, error = function(e) emitir("gc6", tema$year, tema$archivo, "ERROR", recortar(conditionMessage(e), 200)))
    }
  }
  emitir("fin", "gobierno_correcciones")
}

# Familia: enigh ---------------------------------------------------------------------
#
# ENIGH: enigh_tradicional(), enigh_nc() y enigh_ns(). Lee cada tabla de cada
# edicion con la funcion del paquete y la compara, celda por celda, con una
# lectura propia de los bytes del DBF (o de las lineas del CSV), que no usa el
# lector del paquete ni foreign. Una linea por archivo del INEGI (e0), tres por
# tabla (e1: forma, tipos y comparacion con los bytes; e2: columnas de llave,
# factor y geografia; e5: descripcion general) y, por edicion, las relaciones
# entre tablas (e3) y, en la Nueva serie, `estado` (e4).
#
# El filtro elige series y ediciones: "enigh_ns-2022-2024,enigh_nc".

# Compara un DBF con la tabla `d` que devolvio el paquete. Devuelve un vector de
# texto con nombre. Los registros se leen por bloques, como texto de ancho fijo.
enigh_comparar_dbf <- function(archivo, d, por_bloque = 150000) {
  entero <- function(b) sum(as.numeric(b) * 256^(seq_along(b) - 1))
  con <- file(archivo, open = "rb")
  on.exit(close(con))
  enc <- readBin(con, what = "raw", n = 32)
  registros <- entero(enc[5:8])
  largo_enc <- entero(enc[9:10])
  largo_reg <- entero(enc[11:12])
  resto <- readBin(con, what = "raw", n = largo_enc - 32)
  fin <- which(resto[seq(1, length(resto), by = 32)] == as.raw(0x0d))[1]
  ncampos <- if (is.na(fin)) length(resto) %/% 32 else fin - 1
  desc <- matrix(resto[seq_len(ncampos * 32)], ncol = 32, byrow = TRUE)
  nombre <- vapply(seq_len(ncampos), function(i) {
    b <- desc[i, 1:11]
    rawToChar(b[seq_len(match(as.raw(0), b, nomatch = 12L) - 1L)])
  }, character(1))
  tipo <- vapply(seq_len(ncampos), function(i) rawToChar(desc[i, 12]), character(1))
  ancho <- as.integer(desc[, 17])
  decimales <- as.integer(desc[, 18])
  if (sum(ancho) + 1 != largo_reg) {
    largos <- tipo == "C"
    ancho[largos] <- ancho[largos] + 256L * decimales[largos]
    decimales[largos] <- 0L
  }
  inicio <- cumsum(c(2L, ancho))[seq_len(ncampos)]
  columna <- match(toupper(nombre), names(d))
  clase <- ifelse(is.na(columna), "(falta)", clases(d)[columna])
  variante <- ifelse(tipo %in% c("N", "F"), ifelse(decimales > 0, "d", ifelse(ancho > 9, "L", "")), "")
  mapa <- table(paste0(tipo, variante, ">", clase))

  cero <- stats::setNames(numeric(ncampos), nombre)
  cuenta <- list(dif = cero, nulos = cero, izq = cero, no_ascii = cero, blanco_na = cero, blanco_valor = cero,
                 ast_na = cero, ast_valor = cero, sucio = cero, amp = cero, menos1 = cero)
  ejemplos <- character()
  ejemplo <- function(etiqueta, campo, crudo, valor) {
    if (length(ejemplos) < 12) {
      ejemplos <<- c(ejemplos, sprintf("%s %s '%s'>'%s'", etiqueta, campo, crudo, valor))
    }
  }
  borrados <- 0
  cortos <- 0
  leidos <- 0
  fila <- 0
  solo_numeros <- rep(TRUE, ncampos)
  con_ceros <- rep(FALSE, ncampos)
  con_datos <- rep(FALSE, ncampos)
  while (leidos < registros) {
    k <- min(por_bloque, registros - leidos)
    reg <- suppressWarnings(readChar(con, nchars = rep(largo_reg, k), useBytes = TRUE))
    if (length(reg) == 0) {
      break
    }
    leidos <- leidos + length(reg)
    Encoding(reg) <- "latin1"
    completos <- nchar(reg, type = "bytes") == largo_reg
    cortos <- cortos + sum(!completos)
    vigentes <- substr(reg, 1, 1) != "*"
    borrados <- borrados + sum(!vigentes)
    filas_d <- fila + seq_len(sum(vigentes))
    fila <- fila + sum(vigentes)
    usar <- completos[vigentes]
    reg <- reg[vigentes]
    if (max(filas_d, 0) > nrow(d)) {
      next
    }
    for (j in seq_len(ncampos)) {
      if (is.na(columna[j])) {
        next
      }
      crudo <- substr(reg, inicio[j], inicio[j] + ancho[j] - 1L)
      limpio <- sub("^ +", "", sub(" +$", "", crudo))
      valor <- d[[columna[j]]][filas_d]
      if (tipo[j] %in% c("N", "F")) {
        en_blanco <- limpio == ""
        con_asterisco <- grepl("*", limpio, fixed = TRUE)
        numero <- suppressWarnings(as.numeric(limpio))
        sucio <- !en_blanco & !con_asterisco & is.na(numero)
        v <- suppressWarnings(as.numeric(valor))
        limpios <- !en_blanco & !con_asterisco & !sucio
        distinto <- usar & limpios & (is.na(v) | abs(v - numero) > 1e-9 * pmax(1, abs(numero)))
        cuenta$blanco_na[j] <- cuenta$blanco_na[j] + sum(usar & en_blanco & is.na(v))
        cuenta$blanco_valor[j] <- cuenta$blanco_valor[j] + sum(usar & en_blanco & !is.na(v))
        cuenta$ast_na[j] <- cuenta$ast_na[j] + sum(usar & con_asterisco & is.na(v))
        cuenta$ast_valor[j] <- cuenta$ast_valor[j] + sum(usar & con_asterisco & !is.na(v))
        cuenta$sucio[j] <- cuenta$sucio[j] + sum(usar & sucio)
        cuenta$menos1[j] <- cuenta$menos1[j] + sum(usar & limpios & numero == -1, na.rm = TRUE)
        cuenta$dif[j] <- cuenta$dif[j] + sum(distinto, na.rm = TRUE)
        if (any(usar & sucio)) {
          i <- which(usar & sucio)[1]
          ejemplo("sucio", nombre[j], crudo[i], format(v[i]))
        }
        if (any(usar & en_blanco & !is.na(v))) {
          i <- which(usar & en_blanco & !is.na(v))[1]
          ejemplo("blanco", nombre[j], crudo[i], format(v[i]))
        }
        if (any(distinto, na.rm = TRUE)) {
          i <- which(distinto)[1]
          ejemplo("dif", nombre[j], crudo[i], format(v[i], digits = 15))
        }
      } else {
        esperado <- limpio
        if (tipo[j] == "D" && inherits(valor, "Date")) {
          valor <- format(valor, "%Y%m%d")
        } else if (tipo[j] == "L" && is.logical(valor)) {
          esperado <- ifelse(limpio %in% c("T", "t", "Y", "y"), "TRUE", ifelse(limpio %in% c("F", "f", "N", "n"), "FALSE", ""))
          valor <- as.character(valor)
        } else {
          valor <- as.character(valor)
        }
        esperado[esperado == ""] <- NA
        es_null <- !is.na(esperado) & toupper(esperado) == "NULL"
        cuenta$nulos[j] <- cuenta$nulos[j] + sum(usar & es_null & is.na(valor))
        esperado[es_null & is.na(valor)] <- NA
        distinto <- usar & (xor(is.na(esperado), is.na(valor)) | (!is.na(esperado) & !is.na(valor) & esperado != valor))
        cuenta$dif[j] <- cuenta$dif[j] + sum(distinto)
        cuenta$izq[j] <- cuenta$izq[j] + sum(usar & grepl("^ +[^ ]", crudo))
        cuenta$no_ascii[j] <- cuenta$no_ascii[j] + sum(usar & grepl("[^\x01-\x7f]", crudo, useBytes = TRUE))
        cuenta$amp[j] <- cuenta$amp[j] + sum(usar & grepl("&", limpio, fixed = TRUE))
        presentes <- limpio[usar & limpio != ""]
        if (length(presentes) > 0) {
          con_datos[j] <- TRUE
          solo_numeros[j] <- solo_numeros[j] && all(grepl("^-?[0-9]+([.][0-9]+)?$", presentes))
          con_ceros[j] <- con_ceros[j] || any(grepl("^0[0-9]", presentes))
        }
        if (any(distinto)) {
          i <- which(distinto)[1]
          ejemplo("dif", nombre[j], crudo[i], valor[i])
        }
        if (cuenta$izq[j] > 0 && sum(grepl(paste0("^izq ", nombre[j], " "), ejemplos)) == 0) {
          i <- which(usar & grepl("^ +[^ ]", crudo))[1]
          if (!is.na(i)) {
            ejemplo("izq", nombre[j], crudo[i], valor[i])
          }
        }
      }
    }
  }
  lista <- function(x, n = 10) {
    x <- x[x > 0]
    if (length(x) == 0) {
      return("0")
    }
    x <- sort(x, decreasing = TRUE)
    paste0(sum(x), " en ", length(x), " col: ", paste(utils::head(paste0(names(x), "=", x), n), collapse = " "))
  }
  de_texto <- tipo == "C" & con_datos
  c(
    dbf = sprintf("registros=%d borrados=%d campos=%d largo=%d(%s) pagina=%s cortos=%d",
                  registros, borrados, ncampos, largo_reg, if (sum(ancho) + 1 == largo_reg) "ok" else "NO CUADRA",
                  sprintf("%02x", as.integer(enc[30])), cortos),
    filas_ok = as.character(fila == nrow(d) && leidos == registros),
    columnas_ok = as.character(ncampos == ncol(d) && !anyNA(columna)),
    tipos = paste(names(mapa), as.integer(mapa), sep = "=", collapse = " "),
    nombres = sprintf("minusculas=%d de %d; de10=%s", sum(nombre != toupper(nombre)), ncampos,
                      paste(toupper(nombre[nchar(nombre) == 10]), collapse = ",")),
    dif = lista(cuenta$dif),
    null_a_na = lista(cuenta$nulos),
    blanco_num_na = lista(cuenta$blanco_na, 4),
    blanco_num_valor = lista(cuenta$blanco_valor),
    asterisco_na = lista(cuenta$ast_na),
    asterisco_valor = lista(cuenta$ast_valor),
    sucio = lista(cuenta$sucio),
    espacio_izq = lista(cuenta$izq),
    no_ascii = lista(cuenta$no_ascii),
    amp = lista(cuenta$amp, 6),
    menos1 = lista(cuenta$menos1, 6),
    texto_numerico = sprintf("%d de %d col de texto con datos (con ceros a la izquierda: %d)",
                             sum(de_texto & solo_numeros), sum(de_texto), sum(de_texto & solo_numeros & con_ceros)),
    ejemplos = recortar(paste(ejemplos, collapse = " ; "), 600)
  )
}

# Compara un CSV con la tabla `d`: lineas y campos del archivo, y cada celda.
enigh_comparar_csv <- function(archivo, d) {
  lineas <- readLines(archivo, warn = FALSE, encoding = "latin1")
  lineas <- lineas[nzchar(lineas)]
  comillas_en <- sum(grepl("\"", lineas, fixed = TRUE))
  partes <- strsplit(lineas, ",", fixed = TRUE)
  # strsplit() no devuelve el ultimo campo si esta vacio
  campos <- lengths(partes) + endsWith(lineas, ",")
  nombres <- toupper(gsub("\"", "", sub("^﻿", "", partes[[1]]), fixed = TRUE))
  n <- length(lineas) - 1
  dif <- stats::setNames(numeric(length(nombres)), nombres)
  blancos <- 0
  ejemplos <- character()
  if (comillas_en <= 1 && all(campos == length(nombres)) && n == nrow(d)) {
    for (j in seq_along(nombres)) {
      crudo <- vapply(partes[-1], function(p) if (length(p) >= j) p[j] else "", character(1))
      limpio <- trimws(gsub("\"", "", crudo, fixed = TRUE))
      valor <- d[[match(nombres[j], names(d))]]
      blancos <- blancos + sum(limpio == "")
      if (is.numeric(valor)) {
        numero <- suppressWarnings(as.numeric(limpio))
        distinto <- xor(limpio == "", is.na(valor)) | (limpio != "" & (is.na(numero) | is.na(valor) | abs(numero - valor) > 1e-9 * pmax(1, abs(numero))))
      } else {
        esperado <- ifelse(limpio == "", NA, limpio)
        distinto <- xor(is.na(esperado), is.na(valor)) | (!is.na(esperado) & !is.na(valor) & esperado != valor)
      }
      distinto[is.na(distinto)] <- TRUE
      dif[j] <- sum(distinto)
      if (any(distinto) && length(ejemplos) < 8) {
        i <- which(distinto)[1]
        ejemplos <- c(ejemplos, sprintf("%s '%s'>'%s'", nombres[j], crudo[i], format(valor[i])))
      }
    }
  }
  c(
    csv = sprintf("lineas=%d campos=%s comillas=%d blancos=%d", n, paste(sort(unique(campos)), collapse = "/"), comillas_en, blancos),
    filas_ok = as.character(n == nrow(d)),
    columnas_ok = as.character(length(nombres) == ncol(d) && all(nombres %in% names(d))),
    tipos = paste(names(table(clases(d))), as.integer(table(clases(d))), sep = "=", collapse = " "),
    dif = if (sum(dif) == 0) "0" else paste0(sum(dif), " en ", sum(dif > 0), " col: ",
                                              paste(utils::head(paste0(names(dif)[dif > 0], "=", dif[dif > 0]), 10), collapse = " ")),
    ejemplos = recortar(paste(ejemplos, collapse = " ; "), 600)
  )
}

# Columnas con las que se unen las tablas, por nivel.
enigh_llaves <- function(d) {
  primero <- function(opciones) {
    hallado <- intersect(opciones, names(d))
    if (length(hallado) == 0) character() else hallado[1]
  }
  hogar <- if (all(c("FOLIOVIV", "FOLIOHOG") %in% names(d))) {
    c("FOLIOVIV", "FOLIOHOG")
  } else if ("FOLIOVIV" %in% names(d)) {
    "FOLIOVIV"
  } else {
    primero(c("FOLIO", "FOLIOHOG"))
  }
  list(
    hogar = hogar,
    persona = primero(c("NUMREN", "NUM_REN", "N_REN", "NUMPER", "NUM_PER")),
    trabajo = primero(c("ID_TRABAJO", "NUMTRAB", "NUM_TRAB", "ID_TRABAJ")),
    producto = primero(c("NUMPROD", "NUM_PROD")),
    clave = primero(c("CLAVE"))
  )
}
enigh_pegar <- function(d, columnas) {
  if (length(columnas) == 0) {
    return(rep("", nrow(d)))
  }
  do.call(paste, c(unname(lapply(d[columnas], as.character)), sep = "\r"))
}

fidelidad_enigh <- function() {
  emitir("inicio", "enigh", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_enigh"))
  pedidos <- if (is.na(filtro)) c("enigh_tradicional", "enigh_nc", "enigh_ns") else strsplit(filtro, ",", fixed = TRUE)[[1]]
  con_hash <- requireNamespace("rlang", quietly = TRUE)
  huella <- function(x) if (con_hash) substr(rlang::hash(x), 1, 12) else "(sin rlang)"
  notables <- paste0(
    "^(FOLIO|FOLIOVIV|FOLIOHOG|NUM_?REN|N_REN|ID_TRABAJO|NUM_?TRAB|NUMPROD|FACTOR.*|HOG|EST_DIS|UPM|UBICA_GEO|",
    "ENTIDAD|ENT|AGEB|CLAVE|TOT_INTEG|TAM_HOG|TOT_RESI|TOT_HOG|ING_?COR|INGCOR|GAS(TO)?_?MON|ANIO_.*|COMBUS.*|",
    "MEDID.*|MIN_8|ESTRATO|TAM_LOC|EST_SOCIO|CONAPO)$"
  )
  for (pedido in pedidos) {
    partes <- strsplit(pedido, "-", fixed = TRUE)[[1]]
    programa <- partes[1]
    todos <- tryCatch(interno("enigh_archivos")(programa), error = function(e) NULL)
    if (is.null(todos)) {
      emitir("e0", pedido, "ERROR", "serie desconocida")
      next
    }
    if (length(partes) > 1) {
      todos <- todos[todos$year %in% as.integer(partes[-1]), , drop = FALSE]
    }
    funcion <- interno(programa)
    for (year in sort(unique(todos$year))) {
      plan <- todos[todos$year == year, , drop = FALSE]
      if (en_local) {
        plan <- plan[plan$tabla %in% c("concentrado", "hogares", "poblacion", "viviendas", "noagro", "erogaciones", "gastotarjetas"), , drop = FALSE]
      }
      edicion <- paste(programa, year, sep = "/")
      guardado <- list()
      for (i in seq_len(nrow(plan))) {
        fila <- plan[i, ]
        etiqueta <- paste(edicion, fila$tabla, sep = "/")
        tryCatch({
          r <- llamar(funcion, list(year = year, tabla = fila$tabla))
          if (inherits(r$valor, "error")) {
            stop(conditionMessage(r$valor))
          }
          d <- r$valor
          zip <- interno("ruta_cache")(fila$url)
          contenido <- interno("enigh_contenido")(zip, fila$formato)
          if (i == match(fila$url, plan$url)) {
            todo <- utils::unzip(zip, list = TRUE)
            emitir("e0", paste(edicion, basename(fila$url), sep = "/"),
                   paste0("bytes=", file.size(zip), " registro=", fila$bytes),
                   paste0("miembros=", nrow(todo)),
                   recortar(paste(sprintf("%s(%.1fMB)", basename(gsub("\\\\", "/", todo$Name)), todo$Length / 1024^2), collapse = " "), 900))
          }
          elegido <- contenido[grep(fila$patron, contenido$nombre), , drop = FALSE]
          extraido <- interno("gobierno_extraer")(zip, elegido[1, , drop = FALSE])
          comparacion <- tryCatch(
            if (identical(fila$formato, "dbf")) enigh_comparar_dbf(extraido$archivos[1], d) else enigh_comparar_csv(extraido$archivos[1], d),
            error = function(e) c(comparacion = paste("ERROR", conditionMessage(e)))
          )
          md5 <- unname(tools::md5sum(extraido$archivos[1]))
          unlink(extraido$carpeta, recursive = TRUE)
          sin_atributos <- unname(lapply(d, identity))
          campos <- c(
            forma = paste0(nrow(d), "x", ncol(d)),
            miembro = paste0(basename(elegido$ruta[1]), if (nrow(elegido) != 1) paste0(" (", nrow(elegido), " candidatos)") else ""),
            comparacion,
            filas_r = if (.row_names_info(d) < 0) "automaticas" else "explicitas",
            atributos = paste(setdiff(names(attributes(d)), c("names", "row.names", "class")), collapse = ","),
            repetidos = as.character(sum(duplicated(names(d)))),
            md5 = substr(md5, 1, 12),
            h_nombres = huella(names(d)),
            h_clases = huella(unname(clases(d))),
            h_contenido = huella(sin_atributos),
            mb = sprintf("%.0f", as.numeric(utils::object.size(d)) / 1024^2),
            segundos = sprintf("%.0f", r$segundos),
            avisos = recortar(paste(r$avisos, collapse = " // "), 300),
            mensajes = recortar(paste(r$mensajes, collapse = " // "), 260)
          )
          campos <- campos[nzchar(campos)]
          do.call(emitir, c(list("e1", etiqueta), as.list(paste(names(campos), campos, sep = "="))))

          # e2: columnas de llave, factor y geografia
          llaves <- enigh_llaves(d)
          de_nota <- grep(notables, names(d), value = TRUE)
          descritas <- vapply(de_nota, function(nombre) {
            v <- d[[nombre]]
            anchos <- if (is.character(v)) paste(utils::head(sort(unique(nchar(v[!is.na(v)]))), 4), collapse = "/") else ""
            sprintf("%s:%s%s", nombre, substr(class(v)[1], 1, 3), if (nzchar(anchos)) paste0(":", anchos) else "")
          }, character(1))
          k_hogar <- enigh_pegar(d, llaves$hogar)
          niveles <- list(H = llaves$hogar, HP = c(llaves$hogar, llaves$persona),
                          HPT = c(llaves$hogar, llaves$persona, llaves$trabajo),
                          HPTN = c(llaves$hogar, llaves$persona, llaves$trabajo, llaves$producto),
                          HPTNC = c(llaves$hogar, llaves$persona, llaves$trabajo, llaves$producto, llaves$clave))
          niveles <- niveles[!duplicated(niveles)]
          repetidas <- vapply(niveles, function(columnas) {
            if (length(columnas) == 0) NA_real_ else sum(duplicated(enigh_pegar(d, columnas)))
          }, numeric(1))
          de_factor <- grep("^(FACTOR.*|HOG)$", names(d), value = TRUE)
          de_factor <- de_factor[vapply(d[de_factor], is.numeric, logical(1))]
          sumas <- vapply(de_factor, function(nombre) sprintf("%s=%.0f(NA %d)", nombre, sum(d[[nombre]], na.rm = TRUE), sum(is.na(d[[nombre]]))), character(1))
          geografia <- character()
          if ("FOLIOVIV" %in% names(d)) {
            prefijo <- substr(as.character(d$FOLIOVIV), 1, 2)
            geografia <- c(geografia, sprintf("prefijos=%d fuera_01_32=%d", length(unique(prefijo)), sum(!prefijo %in% sprintf("%02d", 1:32))))
            for (nombre in intersect(c("ENTIDAD", "ENT", "UBICA_GEO"), names(d))) {
              geografia <- c(geografia, sprintf("%s_distinta=%d", nombre, sum(substr(as.character(d[[nombre]]), 1, 2) != prefijo, na.rm = TRUE)))
            }
          }
          expandido <- character()
          if (fila$tabla == "concentrado" && length(de_factor) > 0) {
            f <- d[[de_factor[1]]]
            for (nombre in intersect(c("TOT_INTEG", "TAM_HOG", "TOT_RESI", "INGCOR", "ING_COR", "GASMON", "GASTO_MON", "GAS_MON"), names(d))) {
              v <- suppressWarnings(as.numeric(d[[nombre]]))
              expandido <- c(expandido, sprintf("sum(f*%s)=%.0f media_pond=%.4f", nombre, sum(f * v, na.rm = TRUE), sum(f * v, na.rm = TRUE) / sum(f[!is.na(v)])))
            }
          }
          emitir("e2", etiqueta,
                 paste0("llaves: H=", paste(llaves$hogar, collapse = "+"), " P=", paste(llaves$persona, collapse = ""),
                        " T=", paste(llaves$trabajo, collapse = ""), " N=", paste(llaves$producto, collapse = ""),
                        " C=", paste(llaves$clave, collapse = "")),
                 paste0("repetidas: ", paste(names(repetidas), repetidas, sep = "=", collapse = " ")),
                 paste0("hogares_distintos=", length(unique(k_hogar)), " llave_NA=", sum(!stats::complete.cases(d[llaves$hogar]))),
                 paste0("factor: ", paste(sumas, collapse = " ")),
                 paste0("geo: ", paste(geografia, collapse = " ")),
                 paste0("expandido: ", paste(expandido, collapse = " ; ")),
                 paste0("notables: ", paste(descritas, collapse = " ")))
          emitir_descripcion("e5", etiqueta, r)

          # Lo que se guarda para las relaciones entre tablas de la edicion
          nota <- list(llave = llaves$hogar, hogares = unique(k_hogar), filas = nrow(d))
          if (length(de_factor) > 0) {
            nota$factor <- stats::setNames(d[[de_factor[1]]], k_hogar)[!duplicated(k_hogar)]
            nota$factor_cte <- all(tapply(d[[de_factor[1]]], k_hogar, function(x) length(unique(x)) == 1))
          }
          if (fila$tabla == "poblacion") {
            nota$personas_por_hogar <- table(k_hogar)
          }
          if ("FOLIOVIV" %in% names(d)) {
            nota$viviendas <- unique(as.character(d$FOLIOVIV))
            nota$prefijo <- table(substr(as.character(d$FOLIOVIV), 1, 2))
          }
          guardado[[fila$tabla]] <- nota

          # e4: `estado` en la Nueva serie, en tres tablas
          if (identical(programa, "enigh_ns") && fila$tabla %in% c("concentrado", "poblacion", "gastotarjetas")) {
            pedidas <- c("06", "14")
            r2 <- llamar(funcion, list(year = year, estado = c("Colima", 14), tabla = fila$tabla))
            if (inherits(r2$valor, "error")) {
              emitir("e4", etiqueta, "ERROR", recortar(conditionMessage(r2$valor), 300))
            } else {
              esperada <- d[substr(as.character(d$FOLIOVIV), 1, 2) %in% pedidas, , drop = FALSE]
              iguales <- isTRUE(all.equal(esperada, r2$valor, check.attributes = FALSE))
              emitir("e4", etiqueta, paste0("filas=", nrow(r2$valor), " esperadas=", nrow(esperada)),
                     paste0("iguales=", iguales),
                     paste0("filas_r=", if (.row_names_info(r2$valor) < 0) "automaticas" else "explicitas"),
                     paste0("atributos=", paste(setdiff(names(attributes(r2$valor)), c("names", "row.names", "class")), collapse = ",")),
                     paste0("mensajes=", recortar(paste(r2$mensajes, collapse = " // "), 200)))
            }
            rm(r2)
          }
          rm(d, r, sin_atributos)
          invisible(gc())
        }, error = function(e) emitir("e1", etiqueta, "ERROR", recortar(conditionMessage(e), 400)))
      }

      # e3: relaciones entre las tablas de la edicion
      tryCatch({
        base <- guardado[["concentrado"]]
        if (is.null(base)) {
          stop("sin concentrado")
        }
        lineas <- character()
        for (tabla in setdiff(names(guardado), "concentrado")) {
          otra <- guardado[[tabla]]
          if (identical(otra$llave, base$llave)) {
            lineas <- c(lineas, sprintf("%s: hogares=%d fuera_del_concentrado=%d faltan=%d%s", tabla, length(otra$hogares),
                                        sum(!otra$hogares %in% base$hogares), sum(!base$hogares %in% otra$hogares),
                                        if (!is.null(otra$factor) && !is.null(base$factor)) {
                                          comunes <- intersect(names(otra$factor), names(base$factor))
                                          sprintf(" factor_distinto=%d factor_cte=%s", sum(otra$factor[comunes] != base$factor[comunes], na.rm = TRUE), otra$factor_cte)
                                        } else ""))
          } else if (!is.null(otra$viviendas) && !is.null(base$viviendas)) {
            extra <- ""
            if (!is.null(otra$factor) && !is.null(base$factor) && identical(otra$llave, "FOLIOVIV")) {
              de_vivienda <- otra$factor[sub("\r.*$", "", names(base$factor))]
              extra <- sprintf(" factor_distinto_al_de_la_vivienda=%d", sum(de_vivienda != base$factor, na.rm = TRUE) + sum(is.na(de_vivienda)))
            }
            lineas <- c(lineas, sprintf("%s (por vivienda): viviendas=%d fuera=%d faltan=%d%s", tabla, length(otra$viviendas),
                                        sum(!otra$viviendas %in% base$viviendas), sum(!base$viviendas %in% otra$viviendas), extra))
          } else {
            lineas <- c(lineas, sprintf("%s: llave distinta (%s)", tabla, paste(otra$llave, collapse = "+")))
          }
        }
        personas <- guardado[["poblacion"]]
        if (!is.null(personas) && !is.null(base$factor) && identical(personas$llave, base$llave)) {
          por_hogar <- personas$personas_por_hogar
          lineas <- c(lineas, sprintf("personas_expandidas(factor del concentrado por fila de poblacion)=%.0f",
                                      sum(as.numeric(por_hogar) * base$factor[names(por_hogar)], na.rm = TRUE)))
        }
        if (!is.null(base$prefijo)) {
          lineas <- c(lineas, paste0("hogares_por_prefijo: min=", min(base$prefijo), " max=", max(base$prefijo), " n=", length(base$prefijo)))
        }
        do.call(emitir, c(list("e3", edicion, paste0("concentrado: hogares=", length(base$hogares), " filas=", base$filas)), as.list(lineas)))
      }, error = function(e) emitir("e3", edicion, "ERROR", recortar(conditionMessage(e), 300)))
      rm(guardado)
      unlink(getOption("importinegi.cache_dir"), recursive = TRUE)
      invisible(gc())
    }
  }
  emitir("fin", "enigh")
}

# Familia: enigh_ejemplos --------------------------------------------------------------
#
# Ejecuta, con los archivos reales, los ejemplos de la ayuda de las tres
# funciones de la ENIGH (incluidos los que van dentro de \dontrun) y los
# bloques de codigo de la seccion de la ENIGH de la viñeta. Una linea por
# expresion: que se ejecuto, si termino bien y que forma tiene el resultado.
# Ejecuta los ejemplos de las paginas de ayuda `paginas` y los bloques de codigo
# de las secciones de la viñeta cuyo titulo cumple con `titulos` (sin ellos, los
# de toda la viñeta).
ejemplos_de <- function(familia, paginas, titulos = NULL, cache = "cache_ejemplos", vineta = "importinegi") {
  emitir("inicio", familia, R.version.string)
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), cache))
  forma <- function(x) {
    if (is.data.frame(x)) {
      return(sprintf("data.frame %dx%d", nrow(x), ncol(x)))
    }
    if (is.list(x) && length(x) > 0 && all(vapply(x, is.data.frame, logical(1)))) {
      return(paste0("lista: ", paste(sprintf("%s %dx%d", names(x), vapply(x, nrow, 1L), vapply(x, ncol, 1L)), collapse = ", ")))
    }
    recortar(paste(utils::capture.output(utils::str(x, give.attr = FALSE, vec.len = 3)), collapse = " "), 300)
  }
  correr <- function(bloque, expresiones, entorno) {
    for (expresion in expresiones) {
      texto <- recortar(paste(deparse(expresion, width.cutoff = 500), collapse = " "), 220)
      r <- llamar(function() eval(expresion, entorno), list())
      if (inherits(r$valor, "error")) {
        emitir("ej", bloque, texto, "ERROR", recortar(conditionMessage(r$valor), 300))
        next
      }
      emitir("ej", bloque, texto, "ok", forma(r$valor), paste0("avisos=", recortar(paste(r$avisos, collapse = " // "), 200)),
             paste0("mensajes=", recortar(paste(r$mensajes, collapse = " // "), 300)))
    }
  }
  for (pagina in paginas) {
    tryCatch({
      codigo <- tempfile(fileext = ".R")
      tools::Rd2ex(tools::parse_Rd(file.path("man", paste0(pagina, ".Rd"))), codigo, commentDontrun = FALSE)
      correr(paste0("ayuda:", pagina), parse(codigo, keep.source = FALSE), new.env(parent = globalenv()))
    }, error = function(e) emitir("ej", paste0("ayuda:", pagina), "ERROR", recortar(conditionMessage(e), 300)))
  }
  tryCatch({
    lineas <- readLines(file.path("vignettes", paste0(vineta, ".Rmd")), encoding = "UTF-8", warn = FALSE)
    siguientes <- grep("^## ", lineas)
    seccion <- if (is.null(titulos)) lineas else unlist(lapply(titulos, function(titulo) {
      desde <- grep(titulo, lineas)[1]
      lineas[desde:min(c(siguientes[siguientes > desde] - 1, length(lineas)))]
    }))
    abre <- grep("^```\\{r(?! setup)", seccion, perl = TRUE)
    cierra <- grep("^```\\s*$", seccion)
    entorno <- new.env(parent = globalenv())
    for (i in seq_along(abre)) {
      fin <- cierra[cierra > abre[i]][1]
      correr(paste0("vineta:bloque", i), parse(text = seccion[(abre[i] + 1):(fin - 1)], keep.source = FALSE), entorno)
    }
    emitir("ej", "vineta", paste0("bloques=", length(abre)), paste0("objetos=", paste(sort(ls(entorno)), collapse = ",")))
  }, error = function(e) emitir("ej", "vineta", "ERROR", recortar(conditionMessage(e), 300)))
  emitir("fin", familia)
}

# Familias: poblacion_ejemplos y gobierno_ejemplos ----------------------------------------
#
# Los ejemplos de la ayuda y de la vineta de cpv_*() y de cngmd() y cndhf(), con
# los archivos reales (lote E de la fase 6).
fidelidad_poblacion_ejemplos <- function() {
  ejemplos_de("poblacion_ejemplos", c("cpv_censo", "cpv_conteo", "cpv_intercensal"),
              c("^## Censo de Poblacion y Vivienda", "^## Conteo de Poblacion y Vivienda", "^## Encuesta Intercensal"),
              cache = "cache_poblacion")
}

fidelidad_gobierno_ejemplos <- function() {
  ejemplos_de("gobierno_ejemplos", c("cngmd", "cndhf"),
              c("^## Censo Nacional de Gobiernos Municipales", "^## Censo Nacional de Derechos Humanos Federal"),
              cache = "cache_gobierno")
}

# Familia: ce_ejemplos -------------------------------------------------------------------
#
# Los ejemplos de la ayuda y de la vineta de ce(), con los archivos reales, y las
# clases de actividad por municipio que tienen datos en cada edicion: la vineta
# da el caso de Aguascalientes en 2014.
fidelidad_ce_ejemplos <- function() {
  ejemplos_de("ce_ejemplos", "ce", cache = "cache_ce", vineta = "censos-economicos")
  casos <- list(list(2014, "Aguascalientes"), list(2019, "Aguascalientes"), list(2019, "Colima"), list(2019, "Tlaxcala"))
  for (caso in casos) {
    for (scian in c(2018, 2023)) {
      r <- tryCatch(suppressMessages(ce(caso[[1]], caso[[2]], nivel = c("municipio", "clase"), scian = scian)), error = function(e) NULL)
      emitir("ediciones", caso[[2]], caso[[1]], paste0("scian=", scian), paste0("filas=", NROW(r)),
             paste0("con datos=", if (is.null(r)) NA else sum(!is.na(r$H001A))))
    }
  }
}

# Familia: denue_ejemplos ----------------------------------------------------------------
#
# Los ejemplos de la ayuda y de la vineta de denue_tablas() y denue_mapas(), con los
# archivos reales, y que parte de los establecimientos de Aguascalientes de cada
# edicion ya estaba en la anterior, desde 2015: la vineta da esas cifras.
fidelidad_denue_ejemplos <- function() {
  ejemplos_de("denue_ejemplos", c("denue_tablas", "denue_mapas"), cache = "cache_denue", vineta = "denue")
  ediciones <- bases_importinegi("denue_tablas")
  ediciones <- ediciones[ediciones$year >= 2015, ]
  anterior <- NULL
  for (i in seq_len(nrow(ediciones))) {
    r <- tryCatch(
      suppressMessages(denue_tablas(ediciones$year[i], ediciones$base[i], "Aguascalientes")), error = function(e) NULL
    )
    emitir("permanencia", ediciones$year[i], ediciones$base[i], paste0("filas=", NROW(r)), paste0("ID repetidos=", sum(duplicated(r$ID))),
           paste0("ya estaban=", if (is.null(r) || is.null(anterior)) NA else sprintf("%.1f %%", 100 * mean(r$ID %in% anterior))))
    anterior <- r$ID
  }
}

fidelidad_enigh_ejemplos <- function() {
  ejemplos_de("enigh_ejemplos", c("enigh_tradicional", "enigh_nc", "enigh_ns"),
              "^## Encuesta Nacional de Ingresos y Gastos de los Hogares", cache = "cache_enigh")
}

# Familia: enigh_detalle ---------------------------------------------------------------
#
# ENIGH, de cerca: lo que salio distinto en la familia "enigh".
#   d1  serie tradicional de 2000: la columna FACTOR de ingresos y de erogaciones
#       contra el factor de hogares y del concentrado
#   d2  serie tradicional de 1992: el hogar de ingresos que no esta en el concentrado
#   d3  EST_DIS y UPM del concentrado contra los de hogares (2008 y 2010, las dos series)
#   d4  nombres de fila: clase y memoria con y sin ellos, en una tabla mediana
#   d5  memoria de la tabla de gastos del hogar (filtro "memoria")
#   d6  clave de la entidad en cada tabla de la serie tradicional y de la Nueva
#       construccion (filtro "entidad"; regla E-6)
#   d7  `estado` en enigh_tradicional() y enigh_nc(): las filas que devuelve la
#       funcion contra las que se eligen a mano con UBICA_GEO del concentrado
#       (filtro "estado" o "estado-<serie>-<año>-<año>")
fidelidad_enigh_detalle <- function() {
  emitir("inicio", "enigh_detalle", R.version.string)
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_enigh"))
  callado <- function(expr) suppressMessages(expr)
  resumen <- function(x) paste(sprintf("%.4f", stats::quantile(x, c(0, 0.01, 0.25, 0.5, 0.75, 0.99, 1), na.rm = TRUE)), collapse = "/")
  solo_memoria <- !is.na(filtro)
  if (!solo_memoria) tryCatch({
    t <- callado(enigh_tradicional(2000, tabla = c("concentrado", "hogares", "ingresos", "erogaciones")))
    h <- stats::setNames(t$hogares$FACTOR, t$hogares$FOLIO)
    emitir("d1", "hogares", paste0("clase=", class(t$hogares$FACTOR)[1]), paste0("suma=", sprintf("%.2f", sum(h))),
           paste0("enteros=", all(h == round(h))), paste0("concentrado HOG igual=", isTRUE(all.equal(unname(h[t$concentrado$FOLIO]), t$concentrado$HOG))),
           paste0("ejemplos=", paste(utils::head(format(h, digits = 12), 5), collapse = " ")))
    for (nombre in c("ingresos", "erogaciones")) {
      d <- t[[nombre]]
      por_hogar <- tapply(d$FACTOR, d$FOLIO, function(x) x[1])
      constante <- all(tapply(d$FACTOR, d$FOLIO, function(x) length(unique(x)) == 1))
      del_hogar <- h[names(por_hogar)]
      razon <- as.numeric(por_hogar) / as.numeric(del_hogar)
      emitir("d1", nombre, paste0("clase=", class(d$FACTOR)[1]), paste0("hogares=", length(por_hogar)), paste0("constante_en_el_hogar=", constante),
             paste0("iguales=", sum(por_hogar == del_hogar)), paste0("distintos=", sum(por_hogar != del_hogar)),
             paste0("enteros=", all(por_hogar == round(por_hogar))),
             paste0("suma_por_hogar=", sprintf("%.2f", sum(por_hogar)), " suma_factor_hogares_mismos=", sprintf("%.2f", sum(del_hogar))),
             paste0("razon(min/p1/p25/med/p75/p99/max)=", resumen(razon)),
             paste0("ejemplos=", paste(utils::head(sprintf("%s:%s/%s", names(por_hogar), format(por_hogar), format(del_hogar, digits = 10)), 4), collapse = " ")))
    }
    # Columnas de ingresos y erogaciones de 2000 frente a las de 1998 y 2002
    for (y in c(1998, 2002)) {
      o <- callado(enigh_tradicional(y, tabla = c("ingresos", "erogaciones")))
      emitir("d1", paste0("columnas ", y), paste0("ingresos=", paste(names(o$ingresos), collapse = ",")), paste0("erogaciones=", paste(names(o$erogaciones), collapse = ",")))
    }
    emitir("d1", "columnas 2000", paste0("ingresos=", paste(names(t$ingresos), collapse = ",")), paste0("erogaciones=", paste(names(t$erogaciones), collapse = ",")))
  }, error = function(e) emitir("d1", "ERROR", recortar(conditionMessage(e), 300)))

  if (!solo_memoria) tryCatch({
    t <- callado(enigh_tradicional(1992, tabla = c("concentrado", "hogares", "poblacion", "ingresos", "gastos", "nomonetario")))
    ajenos <- setdiff(unique(t$ingresos$FOLIO), t$concentrado$FOLIO)
    emitir("d2", "1992", paste0("folios de ingresos fuera del concentrado=", paste(ajenos, collapse = ",")),
           paste0("filas=", sum(t$ingresos$FOLIO %in% ajenos)),
           paste0("en hogares=", sum(ajenos %in% t$hogares$FOLIO), " en poblacion=", sum(ajenos %in% t$poblacion$FOLIO),
                  " en gastos=", sum(ajenos %in% t$gastos$FOLIO), " en nomonetario=", sum(ajenos %in% t$nomonetario$FOLIO)),
           paste0("anchos de FOLIO: concentrado=", paste(sort(unique(nchar(t$concentrado$FOLIO))), collapse = "/"),
                  " ingresos=", paste(sort(unique(nchar(t$ingresos$FOLIO))), collapse = "/")),
           paste0("parecidos en el concentrado=", paste(utils::head(t$concentrado$FOLIO[substr(t$concentrado$FOLIO, 1, 9) %in% substr(ajenos, 1, 9)], 6), collapse = ",")),
           paste0("filas del folio=", recortar(paste(utils::capture.output(print(t$ingresos[t$ingresos$FOLIO %in% ajenos, ], row.names = FALSE)), collapse = " // "), 600)))
  }, error = function(e) emitir("d2", "ERROR", recortar(conditionMessage(e), 300)))

  for (caso in if (solo_memoria) list() else list(list("enigh_nc", 2008), list("enigh_tradicional", 2008), list("enigh_nc", 2010), list("enigh_tradicional", 2010))) {
    tryCatch({
      t <- callado(interno(caso[[1]])(caso[[2]], tabla = c("concentrado", "hogares")))
      llave <- function(d) paste(d$FOLIOVIV, d$FOLIOHOG)
      orden <- match(llave(t$concentrado), llave(t$hogares))
      campos <- character()
      for (columna in c("EST_DIS", "UPM", "UBICA_GEO", "FACTOR")) {
        a <- as.character(t$concentrado[[columna]])
        b <- as.character(t$hogares[[columna]])[orden]
        ancho <- max(nchar(b), na.rm = TRUE)
        relleno <- ifelse(is.na(a), NA, formatC(a, width = ancho, flag = "0"))
        relleno <- gsub(" ", "0", relleno)
        campos <- c(campos, sprintf("%s: clase %s/%s anchos %s|%s iguales=%d iguales_con_ceros=%d de %d ej=%s|%s", columna,
                                    class(t$concentrado[[columna]])[1], class(t$hogares[[columna]])[1],
                                    paste(sort(unique(nchar(a))), collapse = "/"), paste(sort(unique(nchar(b))), collapse = "/"),
                                    sum(a == b, na.rm = TRUE), sum(relleno == b, na.rm = TRUE), length(a),
                                    paste(utils::head(a[a != b], 3), collapse = ","), paste(utils::head(b[a != b], 3), collapse = ",")))
      }
      do.call(emitir, c(list("d3", paste(caso[[1]], caso[[2]], sep = "/")), as.list(campos)))
    }, error = function(e) emitir("d3", paste(caso[[1]], caso[[2]], sep = "/"), "ERROR", recortar(conditionMessage(e), 300)))
  }

  if (!solo_memoria) tryCatch({
    d <- callado(enigh_ns(2024, tabla = "ingresos"))
    antes <- as.numeric(utils::object.size(d))
    nombres <- attr(d, "row.names")
    sin <- d
    rownames(sin) <- NULL
    despues <- as.numeric(utils::object.size(sin))
    emitir("d4", "enigh_ns/2024/ingresos", paste0("filas=", nrow(d)), paste0("clase de los nombres de fila=", class(nombres)[1]),
           paste0("MB con=", sprintf("%.1f", antes / 1024^2), " sin=", sprintf("%.1f", despues / 1024^2),
                  " por millon de filas=", sprintf("%.1f", (antes - despues) / 1024^2 / (nrow(d) / 1e6))),
           paste0("iguales sin los nombres=", isTRUE(all.equal(d, sin, check.attributes = FALSE))))
  }, error = function(e) emitir("d4", "ERROR", recortar(conditionMessage(e), 300)))
  # d5: memoria de la tabla de gastos del hogar (la mas chica y la mas grande),
  # con la numeracion automatica de las filas. Solo con el filtro "memoria".
  if (identical(filtro, "memoria")) {
    pico_proceso <- function() {
      linea <- grep("^VmHWM", readLines("/proc/self/status"), value = TRUE)
      if (length(linea) == 0) NA_real_ else as.numeric(gsub("[^0-9]", "", linea)) / 1024
    }
    for (caso in list(list(2016, NULL), list(2024, NULL), list(2024, "Jalisco"))) {
      tryCatch({
        argumentos <- list(year = caso[[1]], tabla = "gastohogar")
        if (!is.null(caso[[2]])) {
          argumentos$estado <- caso[[2]]
        }
        r <- medir(enigh_ns, argumentos)
        if (inherits(r$valor, "error")) {
          stop(conditionMessage(r$valor))
        }
        d <- r$valor
        emitir("d5", texto_llamada("enigh_ns", argumentos), paste0("forma=", nrow(d), "x", ncol(d)),
               paste0("tabla_mb=", sprintf("%.0f", as.numeric(utils::object.size(d)) / 1024^2)),
               paste0("max_gc_mb=", sprintf("%.0f", r$mb_max)), paste0("pico_proceso_mb=", sprintf("%.0f", pico_proceso())),
               paste0("filas_r=", if (.row_names_info(d) < 0) "automaticas" else "explicitas"),
               paste0("segundos=", sprintf("%.0f", r$segundos)),
               paste0("mensajes=", recortar(paste(r$mensajes, collapse = " // "), 400)))
        rm(d, r)
        invisible(gc())
      }, error = function(e) emitir("d5", paste(caso[[1]], "gastohogar"), "ERROR", recortar(conditionMessage(e), 300)))
    }
  }
  # d6: donde esta la clave de la entidad. Para cada edicion: la entidad de cada
  # vivienda segun UBICA_GEO (del concentrado, de hogares o de viviendas) y, en
  # cada tabla, las columnas con geografia, el folio y si sus dos primeros
  # digitos (o los de otra posicion) son la entidad.
  if (identical(filtro, "entidad")) {
    geo <- "UBICA|^ENT|ENTIDAD|^EDO|ESTADO|^MUN|GEO|^LOC$|^CVE"
    validas <- sprintf("%02d", 1:32)
    anchos <- function(x) paste(utils::head(sort(unique(nchar(x[!is.na(x)]))), 5), collapse = "/")
    con_ceros <- function(x) {
      x <- trimws(as.character(x))
      ancho <- suppressWarnings(max(nchar(x), na.rm = TRUE))
      ifelse(is.na(x), NA_character_, gsub(" ", "0", formatC(x, width = ancho, flag = " ")))
    }
    folio_de <- function(d) {
      if ("FOLIOVIV" %in% names(d)) return(list(nombre = "FOLIOVIV", valor = as.character(d$FOLIOVIV)))
      if ("FOLIO" %in% names(d)) return(list(nombre = "FOLIO", valor = as.character(d$FOLIO)))
      NULL
    }
    for (programa in c("enigh_tradicional", "enigh_nc")) {
      archivos <- interno("enigh_archivos")(programa)
      for (y in sort(unique(archivos$year))) {
        tryCatch({
          tablas <- archivos$tabla[archivos$year == y]
          # Tabla por tabla, con la copia local: asi una tabla que falle no
          # impide ver las demas
          t <- list()
          for (tabla in tablas) {
            leida <- tryCatch(callado(interno(programa)(y, tabla = tabla)), error = function(e) e)
            if (inherits(leida, "error")) {
              emitir("d6", paste(programa, y, tabla, sep = "/"), "ERROR", recortar(conditionMessage(leida), 120))
            } else {
              t[[tabla]] <- leida
            }
          }
          # Entidad de cada vivienda segun UBICA_GEO
          referencia <- NULL
          origenes <- character()
          for (origen in c("concentrado", "hogares", "viviendas")) {
            d <- t[[origen]]
            folio <- if (is.null(d)) NULL else folio_de(d)
            if (is.null(d) || !"UBICA_GEO" %in% names(d) || is.null(folio)) {
              next
            }
            u <- d$UBICA_GEO
            entidad <- substr(con_ceros(u), 1, 2)
            propia <- stats::setNames(entidad, folio$valor)
            propia <- propia[!duplicated(names(propia))]
            por_entidad <- table(entidad[!duplicated(folio$valor)])
            contra <- if (is.null(referencia)) "" else {
              comunes <- intersect(names(propia), names(referencia))
              sprintf(" comunes_con_referencia=%d iguales=%d", length(comunes), sum(propia[comunes] == referencia[comunes], na.rm = TRUE))
            }
            origenes <- c(origenes, sprintf(
              "%s.UBICA_GEO: clase=%s anchos=%s NA=%d entidades=%d validas=%d viviendas_por_entidad(min/max)=%d/%d ej=%s%s",
              origen, class(u)[1], anchos(as.character(u)), sum(is.na(u)), length(por_entidad),
              sum(names(por_entidad) %in% validas), min(por_entidad), max(por_entidad),
              paste(utils::head(unique(as.character(u)), 4), collapse = ","), contra
            ))
            if (is.null(referencia)) {
              referencia <- propia
            }
          }
          do.call(emitir, c(list("d6", paste(programa, y, sep = "/"), paste0("tablas=", length(t)),
                                 if (is.null(referencia)) "sin UBICA_GEO en concentrado, hogares ni viviendas" else paste0("viviendas_con_entidad=", length(referencia))),
                            as.list(origenes)))
          for (nombre in names(t)) {
            d <- t[[nombre]]
            columnas_geo <- grep(geo, names(d), value = TRUE)
            de_geo <- vapply(columnas_geo, function(columna) {
              valores <- d[[columna]]
              sprintf("%s:%s:%s:ej=%s", columna, class(valores)[1],
                      if (is.character(valores)) anchos(valores) else paste(range(valores, na.rm = TRUE), collapse = "..")
                      , paste(utils::head(unique(as.character(valores)), 3), collapse = ","))
            }, character(1))
            folio <- folio_de(d)
            campos <- c(paste0("forma=", nrow(d), "x", ncol(d)), paste0("primeras=", paste(utils::head(names(d), 8), collapse = ",")),
                        paste0("geo=", if (length(de_geo) == 0) "ninguna" else paste(de_geo, collapse = " ")))
            if (is.null(folio)) {
              campos <- c(campos, "folio=ninguno")
            } else {
              valor <- folio$valor
              prefijo <- substr(valor, 1, 2)
              campos <- c(campos, sprintf("folio=%s clase=%s anchos=%s NA=%d ej=%s", folio$nombre, class(d[[folio$nombre]])[1], anchos(valor),
                                          sum(is.na(valor)), paste(utils::head(unique(valor), 3), collapse = ",")),
                          sprintf("prefijo2: distintos=%d validos=%d filas_con_prefijo_valido=%d de %d", length(unique(prefijo)),
                                  sum(unique(prefijo) %in% validas), sum(prefijo %in% validas), length(prefijo)))
              if (!is.null(referencia)) {
                de_referencia <- unname(referencia[valor])
                con <- !is.na(de_referencia)
                ancho <- suppressWarnings(max(nchar(valor), na.rm = TRUE))
                por_posicion <- vapply(seq_len(max(ancho - 1, 1)), function(k) sum(substr(valor[con], k, k + 1) == de_referencia[con]), numeric(1))
                campos <- c(campos, sprintf("referencia: filas_con_vivienda_en_referencia=%d de %d prefijo_igual=%d mejor_posicion=%d (%d) por_posicion=%s",
                                            sum(con), length(con), sum(prefijo[con] == de_referencia[con]), which.max(por_posicion), max(por_posicion),
                                            paste(por_posicion, collapse = "/")))
                if ("UBICA_GEO" %in% names(d)) {
                  propia <- substr(con_ceros(d$UBICA_GEO), 1, 2)
                  campos <- c(campos, sprintf("propia: UBICA_GEO igual a referencia=%d de %d", sum(propia[con] == de_referencia[con], na.rm = TRUE), sum(con)))
                }
              }
            }
            do.call(emitir, c(list("d6", paste(programa, y, nombre, sep = "/")), as.list(campos)))
          }
          rm(t)
          invisible(gc())
        }, error = function(e) emitir("d6", paste(programa, y, sep = "/"), "ERROR", recortar(conditionMessage(e), 300)))
      }
    }
  }
  # d7: `estado` contra UBICA_GEO del concentrado. En cada edicion se leen todas
  # las tablas completas y se pide `estado` con tres entidades, una por una, y
  # con las 32 juntas. Cada tabla devuelta debe ser igual a las filas de la
  # tabla completa cuyo hogar (o vivienda) es de esa entidad segun el
  # concentrado.
  if (!is.na(filtro) && grepl("^estado", filtro)) {
    partes <- strsplit(filtro, "-", fixed = TRUE)[[1]]
    series <- if (length(partes) >= 2) partes[2] else c("enigh_tradicional", "enigh_nc")
    rango <- if (length(partes) >= 4) as.integer(partes[3:4]) else c(1900L, 2100L)
    todas_las_entidades <- sprintf("%02d", 1:32)
    llave_de <- function(d) {
      if ("FOLIOVIV" %in% names(d)) as.character(d$FOLIOVIV) else if ("FOLIO" %in% names(d)) as.character(d$FOLIO) else NULL
    }
    sin_atributos <- function(d) {
      attr(d, "fuente") <- NULL
      attr(d, "descriptor") <- NULL
      rownames(d) <- NULL
      d
    }
    for (programa in series) {
      archivos <- interno("enigh_archivos")(programa)
      for (y in sort(unique(archivos$year))) {
        if (y < rango[1] || y > rango[2]) {
          next
        }
        tryCatch({
          tablas <- archivos$tabla[archivos$year == y]
          if (en_local) {
            tablas <- intersect(tablas, c("concentrado", "poblacion", "hogares"))
          }
          completas <- list()
          for (tabla in tablas) {
            leida <- tryCatch(callado(interno(programa)(y, tabla = tabla)), error = function(e) e)
            if (!inherits(leida, "error")) {
              completas[[tabla]] <- leida
            }
          }
          if (is.null(completas$concentrado)) {
            stop("sin concentrado")
          }
          entidad <- substr(as.character(completas$concentrado$UBICA_GEO), 1, 2)
          names(entidad) <- llave_de(completas$concentrado)
          entidad <- entidad[!duplicated(names(entidad))]
          de_la_fila <- lapply(completas, function(d) unname(entidad[llave_de(d)]))
          huerfanas <- sum(vapply(de_la_fila, function(x) sum(is.na(x)), numeric(1)))
          emitir("d7", paste(programa, y, sep = "/"), paste0("tablas=", length(completas)), paste0("filas=", sum(vapply(completas, nrow, numeric(1)))),
                 paste0("filas_sin_hogar_en_el_concentrado=", huerfanas), paste0("viviendas=", length(entidad)))
          pedidos <- list("01", "15", "31", c("09", "20"), todas_las_entidades)
          if (en_local) {
            pedidos <- list("01", todas_las_entidades)
          }
          for (pedido in pedidos) {
            r <- llamar(interno(programa), list(y, estado = pedido, tabla = names(completas)))
            etiqueta <- paste0(programa, "/", y, "/estado=", if (length(pedido) > 2) "las 32" else paste(pedido, collapse = "+"))
            if (inherits(r$valor, "error")) {
              emitir("d7", etiqueta, "ERROR", recortar(conditionMessage(r$valor), 300))
              next
            }
            devueltas <- if (is.data.frame(r$valor)) stats::setNames(list(r$valor), names(completas)) else r$valor
            iguales <- 0
            distintas <- character()
            filas <- 0
            for (tabla in names(completas)) {
              esperada <- completas[[tabla]][!is.na(de_la_fila[[tabla]]) & de_la_fila[[tabla]] %in% pedido, , drop = FALSE]
              filas <- filas + nrow(devueltas[[tabla]])
              if (identical(sin_atributos(devueltas[[tabla]]), sin_atributos(esperada))) {
                iguales <- iguales + 1
              } else {
                distintas <- c(distintas, sprintf("%s:%d/%d", tabla, nrow(devueltas[[tabla]]), nrow(esperada)))
              }
            }
            emitir("d7", etiqueta, paste0("tablas_iguales=", iguales, " de ", length(completas)), paste0("filas=", filas),
                   paste0("orden=", identical(names(devueltas), names(completas))),
                   paste0("distintas=", paste(distintas, collapse = " ")),
                   paste0("avisa_concentrado=", sum(grepl("Hasta 2006", r$mensajes))), paste0("avisa_nacional=", sum(grepl("se conservan las filas", r$mensajes))),
                   paste0("segundos=", round(r$segundos)))
          }
          # Una tabla sola, sin el concentrado: en las ediciones hasta 2006 se
          # descarga tambien el concentrado y no se devuelve
          otra <- setdiff(names(completas), "concentrado")[1]
          if (!is.na(otra)) {
            r <- llamar(interno(programa), list(y, estado = "15", tabla = otra))
            if (inherits(r$valor, "error")) {
              emitir("d7", paste0(programa, "/", y, "/", otra, " sola"), "ERROR", recortar(conditionMessage(r$valor), 300))
            } else {
              esperada <- completas[[otra]][!is.na(de_la_fila[[otra]]) & de_la_fila[[otra]] %in% "15", , drop = FALSE]
              emitir("d7", paste0(programa, "/", y, "/", otra, " sola"), paste0("es_tabla=", is.data.frame(r$valor)),
                     paste0("igual=", is.data.frame(r$valor) && identical(sin_atributos(r$valor), sin_atributos(esperada))),
                     paste0("filas=", NROW(r$valor)), paste0("avisa_concentrado=", sum(grepl("Hasta 2006", r$mensajes))),
                     paste0("mensajes=", recortar(paste(r$mensajes[!grepl("^Descargando|^Usando", r$mensajes)], collapse = " // "), 400)))
            }
          }
          rm(completas)
          invisible(gc())
        }, error = function(e) emitir("d7", paste(programa, y, sep = "/"), "ERROR", recortar(conditionMessage(e), 300)))
      }
    }
  }
  emitir("fin", "enigh_detalle")
}

# Familia: ocupacion ---------------------------------------------------------------
#
# enoe() y etoe() con los archivos reales. Cada ejecucion lee un grupo de
# periodos: "ocupacion:enoe-2005-2006" lee los trimestres de esos años y
# "ocupacion:etoe", los seis archivos de la ETOE; se juntan con comas. Sin
# filtro lee todo (no cabe en una ejecucion de dos horas).
#   o0  el zip: bytes, tamaño segun el registro, archivos que contiene y nota
#   o1  cada tabla contra los bytes de su DBF (como en la familia enigh)
#   o2  cada tabla: llave, filas con la llave repetida, entidad y ponderadores
#   o3  el periodo: filas de cada tabla que no tienen su fila en la del nivel
#       superior, columnas repetidas entre tablas que no coinciden y
#       estimaciones (poblacion de 15 años y mas, economicamente activa,
#       ocupada y desocupada) con los criterios que da la ayuda
#   o4  integrar = TRUE: filas, nombres de las columnas y cada celda contra lo
#       que dicen las reglas de la ayuda, calculado aqui a partir de las cinco
#       tablas; memoria y tiempo
#   o5  estado: las mismas filas que elegirlas del archivo nacional, con las
#       cinco tablas y con la tabla integrada
ocup_clave <- function(d, columnas) {
  do.call(paste, c(unname(as.list(d[columnas])), sep = "\r"))
}

ocup_entidad <- function(d) {
  columna <- intersect(c("ENT", "CVE_ENT"), names(d))[1]
  valores <- d[[columna]]
  if (is.numeric(valores)) sprintf("%02d", as.integer(valores)) else sub("^([0-9])$", "0\\1", valores)
}

# Columnas que dos tablas repiten y cuyos valores no coinciden. `a` es la de
# mas detalle; sus filas se buscan en `b` con la llave de `b`.
ocup_difieren <- function(a, b, llave) {
  m <- match(ocup_clave(a, llave), ocup_clave(b, llave))
  con <- !is.na(m)
  comunes <- setdiff(intersect(names(a), names(b)), llave)
  cuenta <- vapply(comunes, function(columna) {
    x <- a[[columna]][con]
    y <- b[[columna]][m[con]]
    if (is.numeric(x) != is.numeric(y)) {
      x <- suppressWarnings(as.numeric(x))
      y <- suppressWarnings(as.numeric(y))
    }
    sum(xor(is.na(x), is.na(y)) | (!is.na(x) & !is.na(y) & x != y))
  }, numeric(1))
  distintas <- sort(cuenta[cuenta > 0], decreasing = TRUE)
  paste0(length(comunes), " comunes; difieren ", length(distintas),
         if (length(distintas) > 0) paste0(": ", paste(utils::head(paste0(names(distintas), "=", distintas), 14), collapse = " ")) else "")
}

# Tabla integrada que resulta de las reglas de la ayuda, columna por columna:
# para cada columna de `integrada`, las tablas de las que sale (en orden de
# detalle) y el valor que le toca a cada fila. Devuelve los nombres esperados
# y las celdas que no coinciden.
ocup_revisar_integrada <- function(tablas, integrada, llaves) {
  orden <- intersect(c("sdem", "coe1", "coe2", "hog", "viv"), names(tablas))
  es_ponderador <- function(x) grepl("^FAC[0-9]*(_[A-Z0-9]+)?$", x)
  fila <- lapply(stats::setNames(orden, orden), function(nombre) {
    columnas <- intersect(llaves[[nombre]], names(integrada))
    match(ocup_clave(integrada, columnas), ocup_clave(tablas[[nombre]], columnas))
  })
  fuentes <- list()
  for (nombre in orden) {
    for (columna in names(tablas[[nombre]])) {
      pregunta <- grepl("^P[0-9]", columna)
      propia <- nombre %in% c("hog", "viv") && (pregunta || es_ponderador(columna))
      repetida <- columna %in% names(fuentes)
      if (repetida && !pregunta && !propia) {
        fuentes[[columna]] <- c(fuentes[[columna]], nombre)
      } else {
        destino <- if (repetida || propia) paste0(columna, "_", toupper(nombre)) else columna
        destino <- make.unique(c(names(fuentes), destino), sep = "_")[length(fuentes) + 1L]
        fuentes[[destino]] <- structure(nombre, columna = columna)
      }
    }
  }
  celdas <- 0
  conversiones <- character()
  distintas <- numeric()
  for (destino in intersect(names(fuentes), names(integrada))) {
    origen <- fuentes[[destino]]
    columna <- attr(origen, "columna")
    if (is.null(columna)) {
      columna <- destino
    }
    modelo <- tablas[[origen[1]]][[columna]]
    esperado <- modelo[NA_integer_][rep(1L, nrow(integrada))]
    asignada <- rep(FALSE, nrow(integrada))
    for (nombre in origen) {
      toca <- !asignada & !is.na(fila[[nombre]])
      valores <- tablas[[nombre]][[columna]][fila[[nombre]][toca]]
      if (is.numeric(valores) != is.numeric(modelo)) {
        conversiones <- c(conversiones, paste0(destino, "(", nombre, ")"))
        valores <- if (is.numeric(modelo)) suppressWarnings(as.numeric(valores)) else as.character(valores)
      }
      esperado[toca] <- valores
      asignada <- asignada | toca
    }
    real <- integrada[[destino]]
    if (is.numeric(real) != is.numeric(esperado)) {
      real <- as.character(real)
      esperado <- as.character(esperado)
    }
    n <- sum(xor(is.na(real), is.na(esperado)) | (!is.na(real) & !is.na(esperado) & real != esperado))
    celdas <- celdas + length(real)
    if (n > 0) {
      distintas[destino] <- n
    }
  }
  sin_fila <- vapply(orden, function(nombre) sum(!seq_len(nrow(tablas[[nombre]])) %in% fila[[nombre]]), numeric(1))
  c(
    nombres_ok = as.character(identical(names(fuentes), names(integrada))),
    sobran = recortar(paste(setdiff(names(integrada), names(fuentes)), collapse = ","), 200),
    faltan = recortar(paste(setdiff(names(fuentes), names(integrada)), collapse = ","), 200),
    celdas = format(celdas, scientific = FALSE),
    celdas_distintas = if (length(distintas) == 0) "0" else
      paste0(sum(distintas), " en ", length(distintas), " col: ", paste(utils::head(paste0(names(distintas), "=", distintas), 12), collapse = " ")),
    filas_de_origen_sin_fila = paste(paste0(orden, "=", sin_fila), collapse = " "),
    conversiones = recortar(paste(unique(conversiones), collapse = ","), 200),
    con_sufijo = recortar(paste(grep("_(SDEM|COE1|COE2|HOG|VIV)$", setdiff(names(fuentes), "N_HOG"), value = TRUE), collapse = ","), 400)
  )
}

fidelidad_ocupacion <- function() {
  emitir("inicio", "ocupacion", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_ocupacion"))
  con_hash <- requireNamespace("rlang", quietly = TRUE)
  huella <- function(x) if (con_hash) substr(rlang::hash(x), 1, 12) else "(sin rlang)"
  campo <- function(nombres, valores) paste(nombres, valores, sep = "=")
  pedidos <- if (is.na(filtro)) c("enoe", "etoe") else strsplit(filtro, ",", fixed = TRUE)[[1]]
  periodos <- list()
  for (pedido in pedidos) {
    partes <- strsplit(pedido, "-", fixed = TRUE)[[1]]
    if (identical(partes[1], "enoe")) {
      t <- interno("enoe_trimestres")()
      if (length(partes) > 1) {
        t <- t[t$year %in% as.integer(partes[-1]), , drop = FALSE]
      }
      for (i in seq_len(nrow(t))) {
        periodos[[length(periodos) + 1L]] <- list(
          encuesta = "enoe", etiqueta = sprintf("enoe/%d-T%d", t$year[i], t$trimestre[i]),
          argumentos = list(year = t$year[i], trimestre = t$trimestre[i]), url = t$url[i], bytes = t$bytes[i]
        )
      }
    } else if (identical(partes[1], "etoe")) {
      m <- interno("etoe_meses")()
      for (i in seq_len(nrow(m))) {
        periodos[[length(periodos) + 1L]] <- list(
          encuesta = "etoe", etiqueta = sprintf("etoe/%d-%s-%s", m$year[i], m$nombre[i], m$poblacion[i]),
          argumentos = list(year = m$year[i], mes = m$mes[i], poblacion = m$poblacion[i]), url = m$url[i], bytes = m$bytes[i]
        )
      }
    } else {
      emitir("o0", pedido, "ERROR", "pedido desconocido")
    }
  }

  for (p in periodos) {
    tryCatch({
      funcion <- interno(p$encuesta)
      r <- llamar(funcion, p$argumentos)
      if (inherits(r$valor, "error")) {
        stop(conditionMessage(r$valor))
      }
      tablas <- r$valor
      zip <- interno("ruta_cache")(p$url)
      todo <- utils::unzip(zip, list = TRUE)
      nota <- attr(tablas, "nota")
      emitir("o0", p$etiqueta, paste0("bytes=", file.size(zip), " registro=", round(p$bytes)), paste0("miembros=", nrow(todo)),
             recortar(paste(sprintf("%s(%.1fMB)", todo$Name, todo$Length / 1024^2), collapse = " "), 700),
             paste0("tablas=", paste(names(tablas), collapse = ",")),
             paste0("segundos=", round(r$segundos)),
             paste0("avisos=", recortar(paste(r$avisos, collapse = " // "), 300)),
             paste0("nota=", if (is.null(nota)) "" else recortar(gsub("\\s+", " ", nota), 500)),
             paste0("mensajes=", recortar(paste(r$mensajes[!grepl("^Nota del INEGI", r$mensajes)], collapse = " // "), 300)))
      contenido <- interno("enoe_contenido")(zip, toupper(p$encuesta))
      llaves <- attr(tablas, "llave")

      # o1 y o2: tabla por tabla
      for (nombre in names(tablas)) {
        etiqueta <- paste(p$etiqueta, nombre, sep = "/")
        tryCatch({
          d <- tablas[[nombre]]
          carpeta <- tempfile("dbf_")
          dir.create(carpeta)
          archivo <- utils::unzip(zip, files = contenido$tablas[[nombre]], exdir = carpeta, junkpaths = TRUE)
          comparacion <- tryCatch(enigh_comparar_dbf(archivo[1], d), error = function(e) c(comparacion = paste("ERROR", conditionMessage(e))))
          md5 <- unname(tools::md5sum(archivo[1]))
          unlink(carpeta, recursive = TRUE)
          campos <- c(
            forma = paste0(nrow(d), "x", ncol(d)),
            miembro = basename(contenido$tablas[[nombre]]),
            comparacion,
            filas_r = if (.row_names_info(d) < 0) "automaticas" else "explicitas",
            atributos = paste(setdiff(names(attributes(d)), c("names", "row.names", "class")), collapse = ","),
            repetidos = as.character(sum(duplicated(names(d)))),
            md5 = substr(md5, 1, 12),
            h_nombres = huella(names(d)),
            h_clases = huella(unname(clases(d))),
            h_contenido = huella(unname(lapply(d, identity))),
            mb = sprintf("%.0f", as.numeric(utils::object.size(d)) / 1024^2)
          )
          campos <- campos[nzchar(campos)]
          do.call(emitir, c(list("o1", etiqueta), as.list(campo(names(campos), campos))))

          llave <- llaves[[nombre]]
          clave <- ocup_clave(d, llave)
          descritas <- vapply(llave, function(columna) {
            v <- d[[columna]]
            anchos <- if (is.character(v)) paste(utils::head(sort(unique(nchar(v[!is.na(v)]))), 4), collapse = "/") else ""
            sprintf("%s:%s%s", columna, substr(class(v)[1], 1, 3), if (nzchar(anchos)) paste0(":", anchos) else "")
          }, character(1))
          entidad <- ocup_entidad(d)
          ponderadores <- grep("^FAC", names(d), value = TRUE)
          sumas <- vapply(ponderadores, function(columna) {
            v <- d[[columna]]
            sprintf("%s:%s suma=%.0f NA=%d ceros=%d", columna, substr(class(v)[1], 1, 3), sum(as.numeric(v), na.rm = TRUE),
                    sum(is.na(v)), sum(v %in% 0))
          }, character(1))
          emitir("o2", etiqueta, paste0("llave=", paste(llave, collapse = "+")),
                 paste0("repetidas=", sum(duplicated(clave))),
                 paste0("na_en_llave=", sum(!stats::complete.cases(d[llave]))),
                 paste0("columnas_llave=", paste(descritas, collapse = " ")),
                 paste0("entidades=", length(unique(entidad)), " (", paste(range(entidad, na.rm = TRUE), collapse = " a "), ") NA=", sum(is.na(entidad))),
                 paste0("ponderadores=", paste(sumas, collapse = " ; ")))
        }, error = function(e) emitir("o1", etiqueta, "ERROR", recortar(conditionMessage(e), 400)))
      }

      # o3: relaciones entre tablas y estimaciones
      tryCatch({
        lv <- llaves$viv
        lh <- llaves$hog
        lp <- llaves$sdem
        viv_k <- ocup_clave(tablas$viv, lv)
        hog_v <- ocup_clave(tablas$hog, lv)
        hog_k <- ocup_clave(tablas$hog, lh)
        sdem_h <- ocup_clave(tablas$sdem, lh)
        sdem_k <- ocup_clave(tablas$sdem, lp)
        coe1_k <- ocup_clave(tablas$coe1, lp)
        coe2_k <- ocup_clave(tablas$coe2, lp)
        sin_residentes <- !hog_k %in% sdem_h
        resultado <- function(x) {
          cuenta <- sort(table(x, useNA = "ifany"), decreasing = TRUE)
          paste(utils::head(paste0(names(cuenta), "=", cuenta), 8), collapse = " ")
        }
        s <- tablas$sdem
        edad <- suppressWarnings(as.integer(s$EDA))
        emitir("o3", p$etiqueta,
               paste0("filas: viv=", nrow(tablas$viv), " hog=", nrow(tablas$hog), " sdem=", nrow(s), " coe1=", nrow(tablas$coe1),
                      " coe2=", nrow(tablas$coe2)),
               paste0("hog_sin_viv=", sum(!hog_v %in% viv_k), " viv_sin_hog=", sum(!viv_k %in% hog_v),
                      " sdem_sin_hog=", sum(!sdem_h %in% hog_k), " hog_sin_sdem=", sum(sin_residentes),
                      " coe1_sin_sdem=", sum(!coe1_k %in% sdem_k), " coe2_sin_sdem=", sum(!coe2_k %in% sdem_k),
                      " coe1_sin_coe2=", sum(!coe1_k %in% coe2_k), " coe2_sin_coe1=", sum(!coe2_k %in% coe1_k),
                      " coe_mismo_orden=", identical(coe1_k, coe2_k)),
               paste0("R_DEF de hog sin sdem: ", resultado(tablas$hog$R_DEF[sin_residentes])),
               paste0("R_DEF de hog con sdem: ", resultado(tablas$hog$R_DEF[!sin_residentes])),
               paste0("sdem de 12 y mas sin coe1=", sum(!is.na(edad) & edad >= 12 & !sdem_k %in% coe1_k),
                      " coe1 de menos de 12=", sum(coe1_k %in% sdem_k[!is.na(edad) & edad < 12])))
        emitir("o3r", p$etiqueta,
               paste0("sdem~hog: ", ocup_difieren(tablas$sdem, tablas$hog, lh)),
               paste0("hog~viv: ", ocup_difieren(tablas$hog, tablas$viv, lv)),
               paste0("coe1~sdem: ", ocup_difieren(tablas$coe1, tablas$sdem, lp)),
               paste0("coe2~sdem: ", ocup_difieren(tablas$coe2, tablas$sdem, lp)),
               paste0("coe2~coe1: ", ocup_difieren(tablas$coe2, tablas$coe1, lp)))
        ponderador <- intersect(c("FAC_TRI", "FAC", "FAC_NP"), names(s))[1]
        f <- as.numeric(s[[ponderador]])
        residente <- suppressWarnings(as.integer(s$R_DEF)) %in% 0L & as.character(s$C_RES) %in% c("1", "3")
        validos <- residente & !is.na(edad) & edad >= 15 & edad <= 98
        clase1 <- suppressWarnings(as.numeric(s$CLASE1))
        clase2 <- suppressWarnings(as.numeric(s$CLASE2))
        emitir("o3e", p$etiqueta, paste0("ponderador=", ponderador),
               sprintf("residentes=%.0f p15=%.0f pea=%.0f ocupada=%.0f desocupada=%.0f pnea=%.0f",
                       sum(f[residente]), sum(f[validos]), sum(f[validos & clase1 %in% 1]), sum(f[validos & clase2 %in% 1]),
                       sum(f[validos & clase2 %in% 2]), sum(f[validos & clase1 %in% 2])),
               paste0("muestra: residentes=", sum(residente), " p15=", sum(validos)),
               paste0("clases: R_DEF=", class(s$R_DEF)[1], " C_RES=", class(s$C_RES)[1], " EDA=", class(s$EDA)[1],
                      " CLASE1=", class(s$CLASE1)[1], " CLASE2=", class(s$CLASE2)[1], " ", ponderador, "=", class(s[[ponderador]])[1]),
               paste0("EDA: no numerica=", sum(is.na(edad) & !is.na(s$EDA)), " NA=", sum(is.na(s$EDA)), " anchos=",
                      paste(sort(unique(nchar(s$EDA[!is.na(s$EDA)]))), collapse = "/")))
      }, error = function(e) emitir("o3", p$etiqueta, "ERROR", recortar(conditionMessage(e), 400)))

      # o4: tabla integrada
      integrada <- NULL
      tryCatch({
        invisible(gc(reset = TRUE))
        ri <- llamar(funcion, c(p$argumentos, list(integrar = TRUE)))
        memoria <- gc()
        if (inherits(ri$valor, "error")) {
          stop(conditionMessage(ri$valor))
        }
        integrada <- ri$valor
        revision <- ocup_revisar_integrada(tablas, integrada, llaves)
        campos <- c(
          forma = paste0(nrow(integrada), "x", ncol(integrada)),
          revision,
          llave = paste(attr(integrada, "llave"), collapse = "+"),
          atributos = paste(setdiff(names(attributes(integrada)), c("names", "row.names", "class")), collapse = ","),
          filas_r = if (.row_names_info(integrada) < 0) "automaticas" else "explicitas",
          mb = sprintf("%.0f", as.numeric(utils::object.size(integrada)) / 1024^2),
          max_gc_mb = sprintf("%.0f", sum(memoria[, 6])),
          segundos = sprintf("%.0f", ri$segundos),
          avisos = recortar(paste(ri$avisos, collapse = " // "), 400),
          mensajes = recortar(paste(ri$mensajes[!grepl("^Nota del INEGI|^Usando la copia", ri$mensajes)], collapse = " // "), 400)
        )
        do.call(emitir, c(list("o4", p$etiqueta), as.list(campo(names(campos), campos))))
      }, error = function(e) emitir("o4", p$etiqueta, "ERROR", recortar(conditionMessage(e), 400)))

      # o5: estado
      tryCatch({
        claves <- c("06", "14")
        re <- llamar(funcion, c(p$argumentos, list(estado = c("Colima", "Jalisco"))))
        if (inherits(re$valor, "error")) {
          stop(conditionMessage(re$valor))
        }
        por_tabla <- vapply(names(tablas), function(nombre) {
          esperada <- tablas[[nombre]][ocup_entidad(tablas[[nombre]]) %in% claves, , drop = FALSE]
          obtenida <- re$valor[[nombre]]
          sprintf("%s=%d %s", nombre, nrow(obtenida),
                  if (identical(unname(as.list(esperada)), unname(as.list(obtenida))) && identical(names(esperada), names(obtenida))) "igual" else "DISTINTA")
        }, character(1))
        con_integrar <- "sin tabla integrada"
        if (!is.null(integrada)) {
          rie <- llamar(funcion, c(p$argumentos, list(integrar = TRUE, estado = c("Colima", "Jalisco"))))
          if (inherits(rie$valor, "error")) {
            con_integrar <- paste("ERROR", recortar(conditionMessage(rie$valor), 300))
          } else {
            esperada <- integrada[ocup_entidad(integrada) %in% claves, , drop = FALSE]
            iguales <- identical(unname(as.list(esperada)), unname(as.list(rie$valor))) && identical(names(esperada), names(rie$valor))
            con_integrar <- sprintf("integrada=%dx%d %s (esperada %dx%d) avisos=%s", nrow(rie$valor), ncol(rie$valor),
                                    if (iguales) "igual" else "DISTINTA", nrow(esperada), ncol(esperada),
                                    recortar(paste(rie$avisos, collapse = " // "), 200))
          }
        }
        emitir("o5", p$etiqueta, paste(por_tabla, collapse = " ; "), con_integrar,
               paste0("avisos=", recortar(paste(re$avisos, collapse = " // "), 200)),
               paste0("mensajes=", recortar(paste(re$mensajes[!grepl("^Nota del INEGI", re$mensajes)], collapse = " // "), 400)))
      }, error = function(e) emitir("o5", p$etiqueta, "ERROR", recortar(conditionMessage(e), 400)))

      rm(tablas, integrada)
      unlink(zip)
      invisible(gc())
    }, error = function(e) emitir("o0", p$etiqueta, "ERROR", recortar(conditionMessage(e), 500)))
  }
  emitir("fin", "ocupacion")
}

# Familia: ocupacion_ejemplos ------------------------------------------------------
#
# Ejecuta los ejemplos de la ayuda de enoe() y etoe() y los bloques de codigo
# de sus secciones de la viñeta, con los archivos reales.
fidelidad_ocupacion_ejemplos <- function() {
  ejemplos_de("ocupacion_ejemplos", c("enoe", "etoe"),
              c("^## Encuesta Nacional de Ocupacion y Empleo", "^## Encuesta Telefonica de Ocupacion y Empleo"))
}

# Familia: ocupacion_detalle --------------------------------------------------------
#
# ENOE, de cerca: lo que salio distinto en la familia "ocupacion".
#   d1  memoria: las cinco tablas y la tabla integrada de un trimestre, medidas
#       una por una, sin otras tablas en la memoria (filtro "memoria"; los
#       trimestres se pueden indicar: ocupacion_detalle:memoria-2024-1-2018-4)
#   d2  2020-T1: la columna UR del cuestionario contra la de la tabla
#       sociodemografica
#   d3  texto con letras que no son ASCII en las columnas descriptivas
#   d4  2009-T4: el residente cuya edad no coincide entre tablas
#   d5  2022-T1: la columna UR de cada tabla (filtro "ur2022")
fidelidad_ocupacion_detalle <- function() {
  emitir("inicio", "ocupacion_detalle", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_ocupacion"))
  enoe <- interno("enoe")
  pico_proceso <- function() {
    estado <- tryCatch(readLines("/proc/self/status"), error = function(e) character())
    linea <- grep("^VmHWM", estado, value = TRUE)
    if (length(linea) == 1) round(as.numeric(gsub("[^0-9]", "", linea)) / 1024) else NA
  }
  tamano <- function(x) {
    if (is.data.frame(x)) {
      return(sprintf("%dx%d %.0f MB", nrow(x), ncol(x), as.numeric(utils::object.size(x)) / 1024^2))
    }
    paste0(sprintf("%.0f MB en total: ", as.numeric(utils::object.size(x)) / 1024^2),
           paste(sprintf("%s %dx%d %.0f MB", names(x), vapply(x, nrow, 1L), vapply(x, ncol, 1L),
                         vapply(x, function(d) as.numeric(utils::object.size(d)) / 1024^2, numeric(1))), collapse = ", "))
  }

  if (!is.na(filtro) && grepl("^memoria", filtro)) {
    numeros <- suppressWarnings(as.integer(strsplit(filtro, "-", fixed = TRUE)[[1]][-1]))
    if (length(numeros) < 2) {
      numeros <- c(2024L, 1L)
    }
    pares <- split(numeros, rep(seq_len(length(numeros) %/% 2), each = 2))
    for (par in pares) {
      etiqueta <- sprintf("enoe/%d-T%d", par[1], par[2])
      # La primera llamada descarga el zip; las medidas son de las siguientes
      llamar(enoe, list(year = par[1], trimestre = par[2], tabla = "viv"))
      for (caso in list(list(nombre = "cinco tablas", extra = list()),
                        list(nombre = "sdem", extra = list(tabla = "sdem")),
                        list(nombre = "integrada", extra = list(integrar = TRUE)),
                        list(nombre = "integrada, Jalisco", extra = list(integrar = TRUE, estado = "Jalisco")))) {
        tryCatch({
          invisible(gc(reset = TRUE))
          antes <- sum(gc()[, 2])
          r <- llamar(enoe, c(list(year = par[1], trimestre = par[2]), caso$extra))
          memoria <- gc()
          if (inherits(r$valor, "error")) {
            stop(conditionMessage(r$valor))
          }
          emitir("d1", etiqueta, caso$nombre, tamano(r$valor), sprintf("antes_mb=%.0f", antes),
                 sprintf("max_gc_mb=%.0f", sum(memoria[, 6])), paste0("pico_proceso_mb=", pico_proceso()),
                 sprintf("segundos=%.0f", r$segundos))
          rm(r)
          invisible(gc())
        }, error = function(e) emitir("d1", etiqueta, caso$nombre, "ERROR", recortar(conditionMessage(e), 300)))
      }
    }
    emitir("fin", "ocupacion_detalle")
    return(invisible(NULL))
  }

  # d5: UR en 2022-T1 (filtro "ur2022"): cada tabla contra las demas y contra
  # el tamaño de localidad, con el trimestre anterior de referencia
  if (!is.na(filtro) && identical(filtro, "ur2022")) {
    cuenta <- function(x, n = 12) {
      t <- sort(table(x, useNA = "ifany"), decreasing = TRUE)
      paste(utils::head(paste0(names(t), "=", t), n), collapse = " ")
    }
    cruce <- function(a, b, na, nb) {
      t <- table(paste0(na, "=", a), paste0(nb, "=", b), useNA = "ifany")
      paste(sprintf("%s %s: %d", rep(rownames(t), ncol(t)), rep(colnames(t), each = nrow(t)), as.integer(t)), collapse = " ; ")
    }
    for (par in list(c(2021L, 4L), c(2022L, 1L), c(2022L, 2L))) {
      tryCatch({
        tablas <- llamar(enoe, list(year = par[1], trimestre = par[2]))$valor
        if (inherits(tablas, "error")) {
          stop(conditionMessage(tablas))
        }
        llaves <- attr(tablas, "llave")
        etiqueta <- sprintf("%d-T%d", par[1], par[2])
        emitir("d5", etiqueta, paste(vapply(names(tablas), function(n) paste0(n, ": ", cuenta(tablas[[n]]$UR)), character(1)), collapse = " | "))
        mh <- match(ocup_clave(tablas$sdem, llaves$hog), ocup_clave(tablas$hog, llaves$hog))
        mv <- match(ocup_clave(tablas$hog, llaves$viv), ocup_clave(tablas$viv, llaves$viv))
        emitir("d5", paste(etiqueta, "cruces"), cruce(tablas$sdem$UR, tablas$hog$UR[mh], "sdem", "hog"),
               cruce(tablas$hog$UR, tablas$viv$UR[mv], "hog", "viv"))
        for (n in c("viv", "hog", "sdem")) {
          d <- tablas[[n]]
          emitir("d5", paste(etiqueta, n, "UR por T_LOC_TRI"), cruce(d$UR, d$T_LOC_TRI, "UR", "T_LOC"))
        }
        distinto <- which(tablas$hog$UR != tablas$viv$UR[mv])
        if (length(distinto) > 0) {
          h <- tablas$hog[distinto, , drop = FALSE]
          emitir("d5", paste(etiqueta, "hogares cuyo UR no es el de su vivienda"), paste0("n=", length(distinto)),
                 paste0("ENT: ", length(unique(h$ENT)), " entidades"), paste0("T_LOC_TRI: ", cuenta(h$T_LOC_TRI)),
                 paste0("R_DEF: ", cuenta(h$R_DEF, 6)), paste0("MES_CAL: ", cuenta(h$MES_CAL)), paste0("TIPO: ", cuenta(h$TIPO)),
                 paste0("CD_A: ", cuenta(h$CD_A, 10)))
        }
        rm(tablas)
        invisible(gc())
      }, error = function(e) emitir("d5", paste(par, collapse = "-T"), "ERROR", recortar(conditionMessage(e), 300)))
    }
    emitir("fin", "ocupacion_detalle")
    return(invisible(NULL))
  }

  # d2: UR en 2020-T1
  tryCatch({
    tablas <- llamar(enoe, list(year = 2020, trimestre = 1, tabla = c("sdem", "coe1", "coe2", "hog", "viv")))$valor
    llave <- attr(tablas, "llave")$sdem
    for (nombre in c("coe1", "coe2")) {
      m <- match(ocup_clave(tablas[[nombre]], llave), ocup_clave(tablas$sdem, llave))
      cruce <- table(paste0(nombre, "=", tablas[[nombre]]$UR), paste0("sdem=", tablas$sdem$UR[m]), useNA = "ifany")
      emitir("d2", paste0("2020-T1 UR ", nombre, " contra sdem"),
             paste(sprintf("%s %s: %d", rep(rownames(cruce), ncol(cruce)), rep(colnames(cruce), each = nrow(cruce)), as.integer(cruce)), collapse = " ; "))
      distinto <- which(tablas[[nombre]]$UR != tablas$sdem$UR[m])
      if (length(distinto) > 0 && nombre == "coe1") {
        s <- tablas$sdem[m[distinto], , drop = FALSE]
        cuenta <- function(x, n = 12) {
          t <- sort(table(x, useNA = "ifany"), decreasing = TRUE)
          paste(utils::head(paste0(names(t), "=", t), n), collapse = " ")
        }
        emitir("d2", "filas que difieren", paste0("n=", length(distinto)),
               paste0("ENT: ", cuenta(s$ENT, 33)), paste0("T_LOC: ", cuenta(s$T_LOC)), paste0("CD_A: ", cuenta(s$CD_A, 8)),
               paste0("R_DEF: ", cuenta(s$R_DEF)), paste0("EST_D: ", cuenta(s$EST_D, 6)))
        hog <- tablas$hog
        mh <- match(ocup_clave(s, attr(tablas, "llave")$hog), ocup_clave(hog, attr(tablas, "llave")$hog))
        viv <- tablas$viv
        mv <- match(ocup_clave(s, attr(tablas, "llave")$viv), ocup_clave(viv, attr(tablas, "llave")$viv))
        emitir("d2", "UR de esas filas en las otras tablas",
               paste0("sdem: ", cuenta(s$UR)), paste0("coe1: ", cuenta(tablas$coe1$UR[distinto])),
               paste0("hog: ", cuenta(hog$UR[mh])), paste0("viv: ", if ("UR" %in% names(viv)) cuenta(viv$UR[mv]) else "(sin UR)"),
               paste0("T_LOC de sdem por UR de sdem: ", paste(utils::capture.output(print(table(UR = tablas$sdem$UR, T_LOC = tablas$sdem$T_LOC, useNA = "ifany"))), collapse = " / ")))
      }
    }
    rm(tablas)
    invisible(gc())
  }, error = function(e) emitir("d2", "ERROR", recortar(conditionMessage(e), 400)))

  # d3: texto con letras que no son ASCII
  for (par in list(c(2009L, 1L), c(2019L, 4L), c(2024L, 1L), c(2026L, 3L))) {
    tryCatch({
      sdem <- llamar(enoe, list(year = par[1], trimestre = par[2], tabla = "sdem"))$valor
      if (inherits(sdem, "error")) {
        stop(conditionMessage(sdem))
      }
      de_texto <- names(sdem)[vapply(sdem, is.character, logical(1))]
      for (columna in de_texto) {
        v <- sdem[[columna]]
        raros <- unique(v[!is.na(v) & grepl("[^\x01-\x7f]", v)])
        if (length(raros) > 0) {
          emitir("d3", sprintf("%d-T%d %s", par[1], par[2], columna), paste0("distintos=", length(raros)),
                 paste0("utf8_valido=", all(validUTF8(raros))), paste0("marcados=", paste(unique(Encoding(raros)), collapse = "/")),
                 paste(utils::head(raros, 14), collapse = " ; "))
        }
      }
      rm(sdem)
      invisible(gc())
    }, error = function(e) emitir("d3", paste(par, collapse = "-T"), "ERROR", recortar(conditionMessage(e), 300)))
  }

  # d4: 2009-T4, edad distinta entre tablas
  tryCatch({
    tablas <- llamar(enoe, list(year = 2009, trimestre = 4, tabla = c("sdem", "coe1")))$valor
    llave <- attr(tablas, "llave")$sdem
    m <- match(ocup_clave(tablas$coe1, llave), ocup_clave(tablas$sdem, llave))
    distinto <- which(tablas$coe1$EDA != tablas$sdem$EDA[m])
    emitir("d4", "2009-T4 EDA", paste0("n=", length(distinto)),
           paste(sprintf("coe1=%s sdem=%s NAC_ANIO=%s", tablas$coe1$EDA[distinto], tablas$sdem$EDA[m[distinto]],
                         if ("NAC_ANIO" %in% names(tablas$sdem)) tablas$sdem$NAC_ANIO[m[distinto]] else "?"), collapse = " ; "))
  }, error = function(e) emitir("d4", "ERROR", recortar(conditionMessage(e), 300)))
  emitir("fin", "ocupacion_detalle")
}

# Mapas: sig_mg() y sig_rnc(). Lee cada capa con la funcion del paquete y la
# compara con una lectura propia de los archivos: los atributos, celda por
# celda, con los bytes del DBF (sin GDAL ni foreign), y la geometria, con el
# encabezado del .shp y el numero de registros del .shx. El GeoPackage de la
# Red Nacional de Caminos de 2025 se coteja con una lectura hecha con el modulo
# sqlite3 de Python.
#
# Lineas:
#   g1  geometria de una capa: forma, tipo, vacias, invalidas, proyeccion que
#       declara el archivo, caja y encabezado del .shp
#   g2  atributos de una capa: columnas, comparacion con los bytes del DBF,
#       codificacion del texto, claves y entidad de cada fila
#   g3  resumen de una capa de una edicion: entre los archivos de las entidades
#       (columnas, clases y escrituras de la proyeccion) o, en los productos
#       de todo el pais, lo que conserva `estado`
#   g4  archivo de todo el pais contra los archivos de las entidades
#   g5  cotejos de la edicion: numero de entidades y de municipios, y area
#   r3  relaciones entre las capas de una edicion de la Red Nacional de Caminos
#
# El filtro elige el proyecto y las ediciones: "mg-1995-2000", "mg-2010.2"
# (segunda edicion de 2010), "mg-2025/ENT+MUN" (solo esas capas),
# "mg-2018.1//01:16" o "mg-2025/M+FM/01:16" (solo esas entidades), "rnc-2014-2015". La variable
# IMPORTINEGI_FIDELIDAD_ENTIDADES ("01 06") tambien limita las entidades.
#
# mapas_detalle mide la memoria de una sola llamada, en un proceso que no hace
# nada mas: "mapas_detalle:mg-2025-manzanas" (todo el pais) o
# "mapas_detalle:rnc-2024-red_vial". "mapas_detalle:indice-mg-2026.2-06+00" imprime el indice
# del producto de una edicion y el del zip de cada entidad pedida ("00": todo el pais).

mapas_tipos_shp <- function(codigo) {
  nombres <- c("0" = "nulo", "1" = "punto", "3" = "linea", "5" = "poligono", "8" = "multipunto",
               "11" = "puntoZ", "13" = "lineaZ", "15" = "poligonoZ", "18" = "multipuntoZ",
               "21" = "puntoM", "23" = "lineaM", "25" = "poligonoM", "28" = "multipuntoM", "31" = "multipatch")
  valor <- nombres[as.character(codigo)]
  if (is.na(valor)) paste0("tipo", codigo) else unname(valor)
}

# Archivos de una capa (misma carpeta y mismo nombre que el .shp), por extension.
mapas_hermanos <- function(shp) {
  carpeta <- dirname(shp)
  base <- tolower(tools::file_path_sans_ext(basename(shp)))
  archivos <- list.files(carpeta)
  archivos <- archivos[tolower(tools::file_path_sans_ext(archivos)) == base]
  stats::setNames(file.path(carpeta, archivos), tolower(tools::file_ext(archivos)))
}

# Encabezado de un .shp y numero de registros segun el .shx.
mapas_encabezado <- function(archivos) {
  enc <- readBin(archivos[["shp"]], what = "raw", n = 100)
  tipo <- readBin(enc[33:36], what = "integer", size = 4, endian = "little")
  caja <- readBin(enc[37:68], what = "double", n = 4, size = 8, endian = "little")
  n <- if ("shx" %in% names(archivos)) (file.size(archivos[["shx"]]) - 100) / 8 else NA_real_
  list(tipo = tipo, caja = caja, n = n)
}

# Nombre del sistema de coordenadas y del datum en un archivo .prj.
mapas_prj <- function(archivos) {
  if (!"prj" %in% names(archivos)) {
    return(c(prj = "prj=(sin .prj)", datum = "datum="))
  }
  texto <- paste(readLines(archivos[["prj"]], warn = FALSE), collapse = "")
  nombre <- regmatches(texto, regexpr("^[A-Z_]+\\[\"[^\"]*\"", texto))
  datum <- regmatches(texto, regexpr("DATUM\\[\"[^\"]*\"", texto))
  c(prj = paste0("prj=", if (length(nombre)) nombre else substr(texto, 1, 40)), datum = paste0("datum=", if (length(datum)) datum else ""))
}

# Quita espacios de un texto que se maneja por bytes y lo deja marcado como
# Latin-1 (un caracter por byte). Las expresiones regulares de R no aceptan
# texto en Latin-1 con los bytes 0x80 a 0x9F, que son los de continuacion de
# UTF-8: por eso se trabaja con useBytes.
mapas_recortar_bytes <- function(x, lado = c("ambos", "derecha", "izquierda")) {
  lado <- match.arg(lado)
  patron <- switch(lado, ambos = "^ +| +$", derecha = " +$", izquierda = "^ +")
  x <- gsub(patron, "", x, useBytes = TRUE)
  Encoding(x) <- "latin1"
  x
}

# Marcas que sig_mg() y sig_rnc() convierten en NA: el texto "NULL" y las de
# marcas_no_aplica(), sin distinguir mayusculas ni espacios en los extremos.
# "N/D" y "No disponible" se conservan como texto (mapas_conservadas()).
mapas_marcas <- function() {
  c("NULL", "N/A", "NO APLICA")
}

mapas_conservadas <- function() {
  c("N/D", "NO DISPONIBLE")
}

# Compara los atributos de `d` con los bytes del DBF. Devuelve un vector con nombre.
mapas_comparar_dbf <- function(dbf, d, marcas = mapas_marcas(), por_bloque = 200000) {
  entero <- function(b) sum(as.numeric(b) * 256^(seq_along(b) - 1))
  con <- file(dbf, open = "rb")
  on.exit(close(con))
  enc <- readBin(con, what = "raw", n = 32)
  registros <- entero(enc[5:8])
  largo_enc <- entero(enc[9:10])
  largo_reg <- entero(enc[11:12])
  ldid <- as.integer(enc[30])
  resto <- readBin(con, what = "raw", n = largo_enc - 32)
  fin <- which(resto[seq(1, length(resto), by = 32)] == as.raw(0x0d))[1]
  ncampos <- if (is.na(fin)) length(resto) %/% 32 else fin - 1
  desc <- matrix(resto[seq_len(ncampos * 32)], ncol = 32, byrow = TRUE)
  nombre <- vapply(seq_len(ncampos), function(i) {
    b <- desc[i, 1:11]
    rawToChar(b[seq_len(match(as.raw(0), b, nomatch = 12L) - 1L)])
  }, character(1))
  tipo <- vapply(seq_len(ncampos), function(i) rawToChar(desc[i, 12]), character(1))
  ancho <- as.integer(desc[, 17])
  decimales <- as.integer(desc[, 18])
  if (sum(ancho) + 1 != largo_reg) {
    largos <- tipo == "C"
    ancho[largos] <- ancho[largos] + 256L * decimales[largos]
    decimales[largos] <- 0L
  }
  inicio <- cumsum(c(2L, ancho))[seq_len(ncampos)]
  atributos <- if (inherits(d, "sf")) sf::st_drop_geometry(d) else d
  columna <- match(nombre, names(atributos))
  sin_par <- is.na(columna)
  columna[sin_par] <- match(toupper(nombre[sin_par]), toupper(names(atributos)))
  clase <- ifelse(is.na(columna), "(falta)", clases(atributos)[columna])
  variante <- ifelse(tipo %in% c("N", "F"), ifelse(decimales > 0, "d", ifelse(ancho > 9, "L", "")), "")
  mapa_tipos <- table(paste0(tipo, variante, ">", clase))

  cuenta <- c(celdas = 0, dif = 0, vacias = 0, marcas = 0, izq = 0, no_ascii = 0, utf8 = 0, latin1 = 0, cp1252 = 0,
              mojibake = 0, asteriscos = 0, sucios = 0, marcas_otra_forma = 0, invalidos_r = 0, bytes_no_utf8 = 0, cp850 = 0)
  ejemplos_invalidos <- character()
  ejemplos <- character()
  ejemplo <- function(etiqueta, campo, crudo, valor) {
    if (length(ejemplos) < 10) {
      ejemplos <<- c(ejemplos, sprintf("%s %s '%s'>'%s'", etiqueta, campo, crudo, valor))
    }
  }
  no_ascii_texto <- character()
  borrados <- 0
  leidos <- 0
  fila <- 0
  alineado <- nrow(atributos) <= registros
  while (leidos < registros) {
    k <- min(por_bloque, registros - leidos)
    bytes <- readBin(con, what = "raw", n = k * largo_reg)
    if (length(bytes) < largo_reg) {
      break
    }
    k <- length(bytes) %/% largo_reg
    bytes <- bytes[seq_len(k * largo_reg)]
    bytes[bytes == as.raw(0)] <- as.raw(0x20)
    flujo <- rawConnection(bytes)
    reg <- readChar(flujo, nchars = rep(largo_reg, k), useBytes = TRUE)
    close(flujo)
    leidos <- leidos + k
    Encoding(reg) <- "latin1"
    vigentes <- bytes[seq(1, by = largo_reg, length.out = k)] != as.raw(0x2a)
    borrados <- borrados + sum(!vigentes)
    filas_d <- fila + seq_len(sum(vigentes))
    fila <- fila + sum(vigentes)
    reg <- reg[vigentes]
    if (length(filas_d) == 0 || max(filas_d) > nrow(atributos)) {
      alineado <- FALSE
      next
    }
    for (j in seq_len(ncampos)) {
      if (is.na(columna[j])) {
        next
      }
      crudo <- substr(reg, inicio[j], inicio[j] + ancho[j] - 1L)
      valor <- atributos[[columna[j]]][filas_d]
      cuenta["celdas"] <- cuenta["celdas"] + length(crudo)
      if (tipo[j] %in% c("N", "F")) {
        limpio <- mapas_recortar_bytes(crudo)
        limpio[grepl("[^ -~]", limpio, useBytes = TRUE)] <- "?"
        en_blanco <- limpio == ""
        con_asterisco <- grepl("*", limpio, fixed = TRUE, useBytes = TRUE)
        numero <- suppressWarnings(as.numeric(limpio))
        sucio <- !en_blanco & !con_asterisco & is.na(numero)
        v <- suppressWarnings(as.numeric(valor))
        esperado_na <- en_blanco | con_asterisco | sucio
        mal <- (esperado_na & !is.na(v)) | (!esperado_na & (is.na(v) | abs(v - numero) > 1e-9 * pmax(1, abs(numero))))
        cuenta["vacias"] <- cuenta["vacias"] + sum(en_blanco)
        cuenta["asteriscos"] <- cuenta["asteriscos"] + sum(con_asterisco)
        cuenta["sucios"] <- cuenta["sucios"] + sum(sucio)
      } else if (tipo[j] == "D") {
        limpio <- mapas_recortar_bytes(crudo)
        limpio[grepl("[^ -~]", limpio, useBytes = TRUE)] <- "?"
        esperado_na <- limpio == "" | limpio == "00000000"
        v <- if (inherits(valor, "Date")) format(valor, "%Y%m%d") else gsub("[^0-9]", "", as.character(valor))
        mal <- (esperado_na & !is.na(v)) | (!esperado_na & (is.na(v) | v != limpio))
        cuenta["vacias"] <- cuenta["vacias"] + sum(esperado_na)
      } else {
        derecha <- mapas_recortar_bytes(crudo, "derecha")
        ambos <- mapas_recortar_bytes(derecha, "izquierda")
        raro <- grepl("[^ -~]", derecha, useBytes = TRUE)
        v <- enc2utf8(as.character(valor))
        # Texto que el paquete entrego marcado como UTF-8 sin serlo: no se puede
        # comparar con expresiones regulares; se cuenta y se aparta
        invalido <- !is.na(v) & !validUTF8(v)
        if (any(invalido)) {
          cuenta["invalidos_r"] <- cuenta["invalidos_r"] + sum(invalido)
          if (length(ejemplos_invalidos) < 6) {
            ejemplos_invalidos <- c(ejemplos_invalidos, sprintf("%s '%s'", nombre[j], utils::head(derecha[invalido], 2)))
          }
          v[invalido] <- "(texto invalido)"
        }
        # Las celdas con bytes fuera de ASCII se comparan aparte, por bytes
        simple <- ambos
        simple[raro] <- "x"
        simple_derecha <- derecha
        simple_derecha[raro] <- "x"
        es_marca <- !raro & toupper(simple) %in% marcas
        cuenta["marcas_otra_forma"] <- cuenta["marcas_otra_forma"] + sum(es_marca & !simple %in% marcas)
        esperado_na <- simple == "" | es_marca
        igual <- !raro & !is.na(v) & v == simple_derecha
        igual_izq <- !raro & !igual & !is.na(v) & v == simple
        mal <- (esperado_na & !is.na(v)) | (!esperado_na & !raro & !igual & !igual_izq)
        mal[invalido] <- FALSE
        cuenta["vacias"] <- cuenta["vacias"] + sum(simple == "")
        cuenta["marcas"] <- cuenta["marcas"] + sum(es_marca)
        cuenta["izq"] <- cuenta["izq"] + sum(igual_izq & !esperado_na)
        if (any(raro)) {
          cuales <- which(raro)
          # Los bytes del campo, sin marca de codificacion, y sus tres lecturas
          suelto <- ambos[cuales]
          Encoding(suelto) <- "unknown"
          utf <- suelto
          Encoding(utf) <- "UTF-8"
          valido <- validUTF8(utf)
          latin <- suppressWarnings(iconv(suelto, from = "ISO-8859-1", to = "UTF-8"))
          cp <- suppressWarnings(iconv(suelto, from = "CP1252", to = "UTF-8"))
          dos <- suppressWarnings(iconv(suelto, from = "CP850", to = "UTF-8"))
          vv <- gsub("^ +", "", v[cuales], useBytes = TRUE)
          Encoding(vv) <- "UTF-8"
          ok_u <- valido & !is.na(vv) & vv == ifelse(valido, utf, "")
          ok_l <- !is.na(vv) & !is.na(latin) & vv == latin
          ok_w <- !is.na(vv) & !is.na(cp) & vv == cp
          # Pagina de codigos de DOS: solo cuenta si el DBF la declara (LDID 1, 2 o 0x64 a 0x6B)
          ok_d <- rep(ldid %in% c(1L, 2L, 100L:107L), length(cuales)) & !is.na(vv) & !is.na(dos) & vv == dos
          cuenta["no_ascii"] <- cuenta["no_ascii"] + length(cuales)
          cuenta["utf8"] <- cuenta["utf8"] + sum(ok_u)
          cuenta["latin1"] <- cuenta["latin1"] + sum(ok_l & !ok_u)
          cuenta["cp1252"] <- cuenta["cp1252"] + sum(ok_w & !ok_l & !ok_u)
          cuenta["cp850"] <- cuenta["cp850"] + sum(ok_d & !ok_w & !ok_l & !ok_u)
          # Bytes que son UTF-8 valido de varios bytes y que el paquete entrego con otra lectura
          cuenta["mojibake"] <- cuenta["mojibake"] + sum(valido & !ok_u)
          # Bytes que no son UTF-8 valido, en un archivo que declara UTF-8, se ven en el resumen por capa
          cuenta["bytes_no_utf8"] <- cuenta["bytes_no_utf8"] + sum(!valido)
          mal[cuales] <- !(ok_u | ok_l | ok_w | ok_d) & !invalido[cuales]
          if (length(no_ascii_texto) < 6) {
            no_ascii_texto <- unique(c(no_ascii_texto, utils::head(vv[!is.na(vv)], 3)))
          }
        }
      }
      if (any(mal)) {
        cuenta["dif"] <- cuenta["dif"] + sum(mal)
        primero <- which(mal)[1]
        ejemplo("dif", nombre[j], mapas_recortar_bytes(crudo[primero]), as.character(valor[primero]))
      }
    }
  }
  sobran <- setdiff(names(atributos), names(atributos)[columna[!is.na(columna)]])
  c(dbf = sprintf("registros=%.0f borrados=%.0f campos=%d largo=%.0f ldid=%d", registros, borrados, ncampos, largo_reg, ldid),
    filas_ok = paste0("filas_ok=", alineado && nrow(atributos) == registros - borrados),
    tipos = paste0("tipos=", paste(names(mapa_tipos), mapa_tipos, sep = ":", collapse = " ")),
    faltan = paste0("faltan=", paste(nombre[is.na(columna)], collapse = ",")),
    sobran = paste0("sobran=", paste(sobran, collapse = ",")),
    cuenta = paste(names(cuenta), format(cuenta, scientific = FALSE, trim = TRUE), sep = "=", collapse = " "),
    ejemplos = paste0("ejemplos=", recortar(paste(ejemplos, collapse = " ; "), 500)),
    texto = paste0("texto=", recortar(paste(no_ascii_texto, collapse = " ; "), 200)),
    invalidos = paste0("ejemplos_invalidos=", recortar(paste(ejemplos_invalidos, collapse = " ; "), 400)))
}

# Texto de un dato del sistema de coordenadas, que puede faltar.
mapas_o_na <- function(x) if (is.null(x) || length(x) == 0 || is.na(x)) "NA" else as.character(x)

# Escribe una linea con un campo por elemento.
emitir_campos <- function(...) do.call(emitir, as.list(c(...)))

# Geometria sin sistema de coordenadas, para medir en el plano de las coordenadas.
mapas_plana <- function(d) sf::st_set_crs(sf::st_geometry(d), NA)

# Medida de la geometria: area, longitud o suma de coordenadas.
mapas_medida <- function(geometria) {
  if (length(geometria) == 0) {
    return(0)
  }
  tipo <- as.character(sf::st_geometry_type(geometria, by_geometry = FALSE))
  if (grepl("POLYGON", tipo)) {
    sum(as.numeric(sf::st_area(geometria)))
  } else if (grepl("LINE", tipo)) {
    sum(as.numeric(sf::st_length(geometria)))
  } else {
    caja <- sf::st_bbox(geometria)
    sum(as.numeric(caja)) + length(geometria)
  }
}

# Columna que identifica cada elemento y entidad de cada fila.
mapas_entidad <- function(d) {
  columnas <- c("CVE_ENT", "CVE_EDO", "CVEGEO", "CVE_GEO", "CVEMUNI", "CVE_CONCA", "CLVAGB", "CLAVE")
  posicion <- match(columnas, toupper(names(d)))
  posicion <- posicion[!is.na(posicion)][1]
  if (is.na(posicion)) {
    return(NULL)
  }
  list(columna = names(d)[posicion], entidad = substr(trimws(as.character(d[[posicion]])), 1, 2))
}

# Numero de claves distintas de una capa de entidades o de municipios.
mapas_distintos <- function(atributos) {
  nombres <- toupper(names(atributos))
  de <- function(columna) trimws(as.character(atributos[[match(columna, nombres)]]))
  entidad <- intersect(c("CVE_ENT", "CVE_EDO"), nombres)[1]
  clave <- if ("CVE_MUN" %in% nombres && !is.na(entidad)) {
    paste0(de(entidad), de("CVE_MUN"))
  } else if (any(c("CVEGEO", "CVE_GEO", "CVEMUNI", "CVE_CONCA", "CLAVE") %in% nombres)) {
    de(intersect(c("CVEGEO", "CVE_GEO", "CVEMUNI", "CVE_CONCA", "CLAVE"), nombres)[1])
  } else if (!is.na(entidad)) {
    de(entidad)
  } else {
    return(NA_integer_)
  }
  length(unique(clave))
}

# Huella de los atributos de un conjunto de filas, sin importar su orden.
mapas_huella <- function(atributos) {
  if (!requireNamespace("rlang", quietly = TRUE)) {
    return("(sin rlang)")
  }
  if (nrow(atributos) == 0) {
    return("vacio")
  }
  texto <- do.call(paste, c(unname(lapply(atributos, function(x) as.character(x))), sep = "\037"))
  substr(rlang::hash(sort(texto, method = "radix")), 1, 12)
}

# Describe una capa. `shp` es la ruta del .shp extraido aparte (o NULL).
mapas_describir <- function(d, shp = NULL, marcas = mapas_marcas(), validar = TRUE) {
  campo <- function(nombre, valor) paste0(nombre, "=", valor)
  es_sf <- inherits(d, "sf")
  atributos <- if (es_sf) sf::st_drop_geometry(d) else d
  geo <- character()
  resumen <- list(n = nrow(d), nombres = names(atributos), clases = unname(clases(atributos)))
  if (es_sf) {
    geometria <- sf::st_geometry(d)
    tipos <- table(as.character(sf::st_geometry_type(geometria)))
    crs <- sf::st_crs(d)
    plana <- mapas_plana(d)
    vacias <- sum(sf::st_is_empty(plana))
    poligonos <- any(grepl("POLYGON", names(tipos)))
    invalidas <- if (validar && poligonos && nrow(d) <= 700000) {
      validez <- tryCatch(sf::st_is_valid(plana), error = function(e) NA)
      sprintf("%d (NA %d)", sum(!validez, na.rm = TRUE), sum(is.na(validez)))
    } else {
      "(sin revisar)"
    }
    caja <- as.numeric(sf::st_bbox(plana))
    dimension <- if (length(geometria) > 0) class(geometria[[1]])[1] else "?"
    medida <- tryCatch(mapas_medida(plana), error = function(e) NA_real_)
    geo <- c(campo("geom", paste(names(tipos), tipos, sep = ":", collapse = " ")), campo("dim", dimension),
             campo("columna_geom", attr(d, "sf_column")), campo("vacias", vacias), campo("invalidas", invalidas),
             campo("crs", recortar(mapas_o_na(crs$input), 70)), campo("epsg", mapas_o_na(crs$epsg)),
             campo("geografico", isTRUE(sf::st_is_longlat(d))),
             campo("proj4", recortar(mapas_o_na(crs$proj4string), 200)),
             campo("caja", paste(signif(caja, 9), collapse = " ")), campo("medida", signif(medida, 10)))
    resumen$crs <- mapas_o_na(crs$input)
    resumen$proj4 <- mapas_o_na(crs$proj4string)
    resumen$medida <- medida
    resumen$caja <- caja
    resumen$tipos <- paste(names(tipos), collapse = "+")
  }
  comparacion <- character()
  if (!is.null(shp)) {
    archivos <- mapas_hermanos(shp)
    if (es_sf && "shp" %in% names(archivos)) {
      enc <- mapas_encabezado(archivos)
      caja_ok <- if (nrow(d) == 0 || all(is.na(caja))) NA else all(abs(caja - enc$caja) <= 1e-7 * pmax(1, abs(enc$caja)))
      geo <- c(geo, campo("shp_tipo", mapas_tipos_shp(enc$tipo)), campo("shx_n", enc$n), campo("n_ok", isTRUE(enc$n == nrow(d))),
               campo("caja_ok", caja_ok), mapas_prj(archivos))
    }
    cpg <- if ("cpg" %in% names(archivos)) paste(readLines(archivos[["cpg"]], warn = FALSE), collapse = " ") else "(sin .cpg)"
    comparacion <- c(campo("cpg", cpg), campo("archivos", paste(sort(names(archivos)), collapse = "+")))
    if ("dbf" %in% names(archivos)) {
      comparacion <- c(comparacion, tryCatch(mapas_comparar_dbf(archivos[["dbf"]], d, marcas = marcas),
                                             error = function(e) c(comparacion = paste("ERROR", recortar(conditionMessage(e), 200)))))
    }
  }
  texto <- vapply(atributos, is.character, logical(1))
  valores <- as.character(unlist(lapply(atributos[texto], function(x) x[!is.na(x)]), use.names = FALSE))
  invalidos <- !validUTF8(valores)
  no_ascii <- valores[!invalidos]
  no_ascii <- no_ascii[grepl("[^ -~]", no_ascii, useBytes = TRUE)]
  valores[invalidos] <- "(texto invalido)"
  entidad <- mapas_entidad(atributos)
  claves <- intersect(c("CVEGEO", "CVE_GEO", "CLAVE"), toupper(names(atributos)))
  repetidas <- if (length(claves) > 0) {
    clave <- atributos[[match(claves[1], toupper(names(atributos)))]]
    sprintf("%s:%d", claves[1], sum(duplicated(clave)))
  } else {
    "(sin clave)"
  }
  atr <- c(campo("columnas", recortar(paste(names(atributos), substr(clases(atributos), 1, 3), sep = ":", collapse = " "), 700)),
           campo("texto_no_ascii", length(no_ascii)), campo("utf8_invalido", sum(invalidos)),
           campo("sospechoso", sum(grepl(enc2utf8("\u00c3|\u00c2|\ufffd"), enc2utf8(no_ascii), useBytes = TRUE))),
           campo("marcas_restantes", sum(toupper(trimws(valores)) %in% mapas_marcas())),
           campo("marcas_conservadas", sum(toupper(trimws(valores)) %in% mapas_conservadas())),
           campo("marcas_parecidas", sum(valores %in% c("NA", "N.D.", "ND"))),
           campo("con_espacios", sum(startsWith(valores, " ") | endsWith(valores, " "))),
           campo("na", sum(vapply(atributos, function(x) sum(is.na(x)), numeric(1)))),
           campo("repetidas", repetidas),
           campo("columna_entidad", if (is.null(entidad)) "(ninguna)" else entidad$columna),
           campo("entidades", if (is.null(entidad)) "" else paste(names(table(entidad$entidad)), table(entidad$entidad), sep = ":", collapse = " ")),
           campo("nombres_fila", paste(utils::head(rownames(d), 2), collapse = ",")),
           campo("mb", round(as.numeric(utils::object.size(d)) / 1024^2, 1)))
  resumen$entidad <- if (is.null(entidad)) NULL else entidad$entidad
  list(geo = geo, atr = c(atr, comparacion), resumen = resumen, atributos = atributos)
}

# Ediciones del Marco Geoestadistico que pide el filtro: "2010.2" es la segunda de 2010.
mapas_ediciones_mg <- function(fichas) {
  ediciones <- interno("marcogeo_ediciones")()
  ediciones$orden <- stats::ave(seq_len(nrow(ediciones)), ediciones$year, FUN = seq_along)
  if (length(fichas) == 0) {
    return(list(ediciones = ediciones, capas = list(), entidades = list()))
  }
  elegidas <- list()
  capas <- list()
  entidades <- list()
  for (ficha in fichas) {
    partes <- strsplit(ficha, "/", fixed = TRUE)[[1]]
    numero <- strsplit(partes[1], ".", fixed = TRUE)[[1]]
    filas <- ediciones$year == as.integer(numero[1])
    if (length(numero) > 1) {
      filas <- filas & ediciones$orden == as.integer(numero[2])
    }
    elegidas[[length(elegidas) + 1L]] <- ediciones[filas, ]
    if (length(partes) > 1 && nzchar(partes[2])) {
      for (clave in ediciones$clave[filas]) {
        capas[[clave]] <- strsplit(partes[2], "+", fixed = TRUE)[[1]]
      }
    }
    if (length(partes) > 2) {
      pedidas <- if (grepl(":", partes[3], fixed = TRUE)) {
        limites <- as.integer(strsplit(partes[3], ":", fixed = TRUE)[[1]])
        sprintf("%02d", seq(limites[1], limites[2]))
      } else {
        strsplit(partes[3], "+", fixed = TRUE)[[1]]
      }
      for (clave in ediciones$clave[filas]) {
        entidades[[clave]] <- pedidas
      }
    }
  }
  list(ediciones = do.call(rbind, elegidas), capas = capas, entidades = entidades)
}

# Ruta del .shp de una capa, extraido aparte del archivo que el paquete conservo.
mapas_extraer_mg <- function(edicion, mapa, clave) {
  mapas <- interno("marcogeo_mapas")()
  if (edicion$via == "A") {
    zip <- interno("marcogeo_ruta_local")(basename(interno("marcogeo_url_producto")(edicion)))
    ruta <- strsplit(interno("marcogeo_capas_producto")(edicion$clave)[[mapa]], "!/", fixed = TRUE)[[1]]
    if (length(ruta) == 2) {
      indice <- interno("zip_indice_local")(zip)
      dentro <- indice[tolower(basename(indice$nombre)) == tolower(ruta[1]), ]
      carpeta <- tempfile("mapas_interno_")
      dir.create(carpeta)
      interno("extraer_zip")(zip, carpeta, archivos = dentro$original)
      zip <- list.files(carpeta, recursive = TRUE, full.names = TRUE)[1]
      ruta <- ruta[2]
    }
    return(interno("marcogeo_extraer_shp")(zip, ruta = ruta))
  }
  if (edicion$via == "B") {
    capa <- mapas$capa[mapas$mapa == mapa]
    zip <- interno("ruta_cache")(interno("marcogeo_url_capa")(edicion$year, clave, capa))
    return(interno("marcogeo_extraer_shp")(zip))
  }
  carpeta <- dirname(interno("marcogeo_ruta_local")("x"))
  patron <- if (clave == "00") paste0("^", edicion$clave, "_.*integrad.*[.]zip$") else paste0("^", edicion$clave, "_", clave, "_.*[.]zip$")
  zip <- list.files(carpeta, pattern = patron, full.names = TRUE, ignore.case = TRUE)[1]
  sufijos <- strsplit(mapas$sufijo[mapas$mapa == mapa], "|", fixed = TRUE)[[1]]
  interno("marcogeo_extraer_shp")(zip, base = paste0(clave, sufijos), exigir = FALSE)
}

# Lee una capa del Marco Geoestadistico y escribe sus lineas g1 y g2.
mapas_leer_mg <- function(edicion, mapa, clave, etiqueta, validar = TRUE, extraer = TRUE) {
  argumentos <- list(year = edicion$year, capa = mapa, estado = clave)
  if (nzchar(edicion$version)) {
    argumentos$version <- edicion$version
  }
  r <- llamar(interno("sig_mg"), argumentos)
  if (inherits(r$valor, "error")) {
    emitir("g1", etiqueta, "ERROR", recortar(conditionMessage(r$valor), 400), paste0("mensajes=", recortar(paste(r$mensajes, collapse = " // "), 300)))
    return(NULL)
  }
  d <- r$valor
  shp <- if (extraer) tryCatch(mapas_extraer_mg(edicion, mapa, clave), error = function(e) NULL) else NULL
  descripcion <- mapas_describir(d, shp, validar = validar)
  if (!is.null(shp)) {
    unlink(dirname(shp), recursive = TRUE)
  }
  emitir_campos("g1", etiqueta, sprintf("forma=%dx%d", nrow(d), ncol(d)), descripcion$geo, paste0("segundos=", round(r$segundos, 1)),
                paste0("avisos=", recortar(paste(r$avisos, collapse = " // "), 300)),
                paste0("mensajes=", recortar(paste(r$mensajes, collapse = " // "), 500)))
  fuente <- attr(d, "fuente")
  emitir_campos("g2", etiqueta, descripcion$atr, paste0("fuente=", recortar(paste(basename(if (is.null(fuente)) "" else fuente), collapse = ","), 80)))
  descripcion$d <- d
  descripcion
}

# Area en kilometros cuadrados de una capa de poligonos.
mapas_area_km2 <- function(d) {
  tryCatch({
    if (isTRUE(sf::st_is_longlat(d))) {
      d <- sf::st_transform(d, 6372)
    }
    round(sum(as.numeric(sf::st_area(mapas_plana(d)))) / 1e6)
  }, error = function(e) NA_real_)
}

mapas_entidades_pedidas <- function() {
  pedidas <- Sys.getenv("IMPORTINEGI_FIDELIDAD_ENTIDADES")
  if (nzchar(pedidas)) strsplit(trimws(pedidas), " +")[[1]] else sprintf("%02d", 1:32)
}

fidelidad_mapas_mg <- function(fichas) {
  pedido <- mapas_ediciones_mg(fichas)
  ediciones <- pedido$ediciones
  mapas <- interno("marcogeo_mapas")()
  entidades_pedidas <- mapas_entidades_pedidas()
  carpeta_cache <- getOption("importinegi.cache_dir")
  for (i in seq_len(nrow(ediciones))) {
    edicion <- ediciones[i, ]
    nombre_edicion <- gsub(" ", "", paste0("mg/", edicion$year, if (nzchar(edicion$version)) paste0("(", edicion$version, ")")))
    de_la_edicion <- interno("marcogeo_mapas_edicion")(edicion)
    if (!is.null(pedido$capas[[edicion$clave]])) {
      codigos <- pedido$capas[[edicion$clave]]
      de_la_edicion <- de_la_edicion[de_la_edicion %in% c(codigos, mapas$mapa[mapas$capa %in% codigos])]
    }
    emitir("g0", nombre_edicion, paste0("via=", edicion$via), paste0("clave=", edicion$clave), paste0("mapas=", paste(de_la_edicion, collapse = ",")))
    cotejo <- list()
    for (mapa in de_la_edicion) {
      tryCatch({
        if (edicion$via == "A") {
          etiqueta <- paste(nombre_edicion, mapa, "00", sep = "/")
          nacional <- mapas_leer_mg(edicion, mapa, "00", etiqueta)
          if (is.null(nacional)) {
            next
          }
          d <- nacional$d
          if (mapa %in% c("entidades", "municipios")) {
            cotejo[[mapa]] <- c(n = nrow(d), km2 = mapas_area_km2(d), entidades = length(unique(nacional$resumen$entidad)),
                                distintos = mapas_distintos(nacional$atributos))
          }
          # g3: lo que conserva `estado`
          if (!startsWith(mapa, "zonas_")) {
            dos <- c("06", "18")
            argumentos <- list(year = edicion$year, capa = mapa, estado = dos)
            if (nzchar(edicion$version)) {
              argumentos$version <- edicion$version
            }
            r <- llamar(interno("sig_mg"), argumentos)
            entidad <- nacional$resumen$entidad
            fuera <- if (is.null(entidad)) NA else sum(!entidad %in% sprintf("%02d", 1:32))
            if (inherits(r$valor, "error")) {
              emitir("g3", paste(nombre_edicion, mapa, sep = "/"), "estado=ERROR", recortar(conditionMessage(r$valor), 300),
                     paste0("filas_sin_entidad=", fuera))
            } else {
              esperadas <- d[!is.null(entidad) & entidad %in% dos, ]
              iguales <- nrow(esperadas) == nrow(r$valor) &&
                identical(mapas_huella(sf::st_drop_geometry(esperadas)), mapas_huella(sf::st_drop_geometry(r$valor))) &&
                isTRUE(all.equal(mapas_medida(mapas_plana(esperadas)), mapas_medida(mapas_plana(r$valor))))
              emitir("g3", paste(nombre_edicion, mapa, sep = "/"), paste0("estado=", if (iguales) "igual" else "DISTINTO"),
                     sprintf("filas=%d de %d", nrow(r$valor), nrow(d)), paste0("filas_sin_entidad=", fuera),
                     paste0("valores_fuera=", recortar(paste(utils::head(unique(entidad[!entidad %in% sprintf("%02d", 1:32)]), 8), collapse = ","), 60)),
                     paste0("mensajes=", recortar(paste(r$mensajes, collapse = " // "), 300)))
            }
          }
          rm(nacional, d)
          invisible(gc())
          next
        }

        # Vias B y P: un archivo por entidad
        capa <- mapas$capa[mapas$mapa == mapa]
        faltan <- character()
        con_nacional <- FALSE
        if (edicion$via == "B") {
          registro <- interno("registro_tabla")("mg_capas")
          registro <- registro[registro$year == edicion$year & registro$capa == capa, ]
          faltan <- strsplit(registro$faltan, " ", fixed = TRUE)[[1]]
          con_nacional <- !is.na(registro$bytes) && !capa %in% c("M", "FM", "E")
        } else {
          con_nacional <- interno("marcogeo_tiene_nacional")(edicion) && mapa %in% interno("marcogeo_mapas_nacional")()
        }
        resumenes <- list()
        de_la_ficha <- pedido$entidades[[edicion$clave]]
        parcial <- !is.null(de_la_ficha) || nzchar(Sys.getenv("IMPORTINEGI_FIDELIDAD_ENTIDADES"))
        for (clave in setdiff(if (is.null(de_la_ficha)) entidades_pedidas else de_la_ficha, faltan)) {
          etiqueta <- paste(nombre_edicion, mapa, clave, sep = "/")
          leida <- tryCatch(mapas_leer_mg(edicion, mapa, clave, etiqueta), error = function(e) {
            emitir("g1", etiqueta, "ERROR", recortar(conditionMessage(e), 400))
            NULL
          })
          if (edicion$via == "B") {
            unlink(interno("ruta_cache")(interno("marcogeo_url_capa")(edicion$year, clave, capa)))
          }
          if (is.null(leida)) {
            next
          }
          resumen <- leida$resumen
          resumen$huella <- mapas_huella(leida$atributos)
          resumen$propia <- is.null(resumen$entidad) || all(resumen$entidad == clave)
          resumen$entidad <- NULL
          resumenes[[clave]] <- resumen
          rm(leida)
        }
        invisible(gc())
        if (length(resumenes) > 0) {
          firma <- vapply(resumenes, function(x) paste(x$nombres, collapse = ","), character(1))
          firma_clases <- vapply(resumenes, function(x) paste(x$nombres, x$clases, sep = ":", collapse = ","), character(1))
          escrituras <- vapply(resumenes, function(x) mapas_o_na(x$crs), character(1))
          parametros <- vapply(resumenes, function(x) trimws(gsub(" +", " ", gsub("[+]towgs84=[^ ]*", "", mapas_o_na(x$proj4)))), character(1))
          tipos <- vapply(resumenes, function(x) mapas_o_na(x$tipos), character(1))
          grupos <- function(valores) {
            partes <- split(names(valores), valores)
            partes <- partes[order(-lengths(partes))]
            paste(vapply(seq_along(partes), function(k) {
              sprintf("[%d: %s]", length(partes[[k]]), if (k == 1) "..." else paste(partes[[k]], collapse = " "))
            }, character(1)), collapse = " ")
          }
          distintas <- function(valores) {
            comun <- names(sort(table(valores), decreasing = TRUE))[1]
            otras <- unique(valores[valores != comun])
            if (length(otras) == 0) "" else recortar(paste(c(paste0("comun: ", comun), paste0("otra: ", otras)), collapse = " || "), 600)
          }
          emitir("g3", paste(nombre_edicion, mapa, sep = "/"), paste0("entidades=", length(resumenes)),
                 sprintf("filas=%.0f", sum(vapply(resumenes, function(x) x$n, numeric(1)))),
                 paste0("firmas=", length(unique(firma)), " ", grupos(firma)),
                 paste0("clases=", length(unique(firma_clases)), " ", grupos(firma_clases)),
                 paste0("escrituras_crs=", length(unique(escrituras)), " ", grupos(escrituras)),
                 paste0("parametros_crs=", length(unique(parametros)), " ", grupos(parametros)),
                 paste0("tipos_geom=", length(unique(tipos)), " ", grupos(tipos)),
                 paste0("ajena=", paste(names(resumenes)[!vapply(resumenes, function(x) x$propia, logical(1))], collapse = " ")),
                 paste0("dif_firmas=", distintas(firma)), paste0("dif_clases=", distintas(firma_clases)),
                 paste0("dif_crs=", distintas(escrituras)))
          # g6: dos entidades con tipos de geometria distintos se combinan en un solo tipo
          if (length(unique(tipos)) > 1) {
            par <- c(names(tipos)[1], names(tipos)[tipos != tipos[1]][1])
            argumentos <- list(year = edicion$year, capa = mapa, estado = par)
            if (nzchar(edicion$version)) {
              argumentos$version <- edicion$version
            }
            r <- llamar(interno("sig_mg"), argumentos)
            if (inherits(r$valor, "error")) {
              emitir("g6", paste(nombre_edicion, mapa, sep = "/"), "ERROR", recortar(conditionMessage(r$valor), 300))
            } else {
              filas <- sum(vapply(resumenes[par], function(x) x$n, numeric(1)))
              medida <- sum(vapply(resumenes[par], function(x) x$medida, numeric(1)))
              emitir("g6", paste(nombre_edicion, mapa, sep = "/"), paste0("entidades=", paste(par, collapse = "+")),
                     paste0("tipos=", paste(tipos[par], collapse = " y ")),
                     paste0("clase=", class(sf::st_geometry(r$valor))[1]),
                     paste0("filas_ok=", nrow(r$valor) == filas),
                     paste0("medida_ok=", if (grepl("POINT", tipos[par[1]])) {
                       "(puntos)"
                     } else {
                       isTRUE(all.equal(mapas_medida(mapas_plana(r$valor)), medida))
                     }))
            }
            if (edicion$via == "B") {
              for (clave in par) {
                unlink(interno("ruta_cache")(interno("marcogeo_url_capa")(edicion$year, clave, capa)))
              }
            }
            rm(r)
            invisible(gc())
          }
        }

        # g4: archivo de todo el pais contra los de las entidades
        if (con_nacional && (!parcial || nzchar(Sys.getenv("IMPORTINEGI_FIDELIDAD_ENTIDADES")))) {
          etiqueta <- paste(nombre_edicion, mapa, "00", sep = "/")
          nacional <- mapas_leer_mg(edicion, mapa, "00", etiqueta)
          if (edicion$via == "B") {
            unlink(interno("ruta_cache")(interno("marcogeo_url_capa")(edicion$year, "00", capa)))
          }
          if (!is.null(nacional)) {
            d <- nacional$d
            if (mapa %in% c("entidades", "municipios")) {
              cotejo[[mapa]] <- c(n = nrow(d), km2 = mapas_area_km2(d), entidades = length(unique(nacional$resumen$entidad)),
                                  distintos = mapas_distintos(nacional$atributos))
            }
            entidad <- nacional$resumen$entidad
            if (!is.null(entidad) && length(resumenes) > 0) {
              plana <- mapas_plana(d)
              distintas_n <- character()
              distintas_atr <- character()
              distintas_geo <- character()
              for (clave in names(resumenes)) {
                filas <- which(entidad == clave)
                if (length(filas) != resumenes[[clave]]$n) {
                  distintas_n <- c(distintas_n, sprintf("%s:%d/%d", clave, length(filas), resumenes[[clave]]$n))
                }
                if (!identical(mapas_huella(nacional$atributos[filas, , drop = FALSE]), resumenes[[clave]]$huella)) {
                  distintas_atr <- c(distintas_atr, clave)
                }
                medida <- mapas_medida(plana[filas])
                if (!isTRUE(all.equal(medida, resumenes[[clave]]$medida, tolerance = 1e-9))) {
                  distintas_geo <- c(distintas_geo, sprintf("%s:%.6g", clave, medida / resumenes[[clave]]$medida - 1))
                }
              }
              emitir("g4", paste(nombre_edicion, mapa, sep = "/"), sprintf("nacional=%d", nrow(d)),
                     sprintf("entidades=%.0f", sum(vapply(resumenes, function(x) x$n, numeric(1)))),
                     paste0("sin_archivo=", sum(!entidad %in% names(resumenes))),
                     paste0("mismas_columnas=", all(vapply(resumenes, function(x) identical(x$nombres, names(nacional$atributos)), logical(1)))),
                     paste0("filas_distintas=", recortar(paste(distintas_n, collapse = " "), 400)),
                     paste0("atributos_distintos=", length(distintas_atr), " ", recortar(paste(distintas_atr, collapse = " "), 120)),
                     paste0("geometria_distinta=", length(distintas_geo), " ", recortar(paste(distintas_geo, collapse = " "), 400)),
                     paste0("crs_nacional=", recortar(nacional$resumen$crs, 60)))
            }
            rm(nacional, d)
            invisible(gc())
          }
        }
      }, error = function(e) emitir("g3", paste(nombre_edicion, mapa, sep = "/"), "ERROR", recortar(conditionMessage(e), 400)))
    }
    if (length(cotejo) > 0) {
      emitir("g5", nombre_edicion, paste(vapply(names(cotejo), function(m) {
        sprintf("%s: n=%.0f distintos=%.0f km2=%.0f entidades=%.0f", m, cotejo[[m]][["n"]], cotejo[[m]][["distintos"]], cotejo[[m]][["km2"]], cotejo[[m]][["entidades"]])
      }, character(1)), collapse = " ; "))
    }
    # Los productos se borran al terminar la edicion: el disco del servidor es limitado
    unlink(file.path(carpeta_cache, "marcogeo"), recursive = TRUE)
    unlink(file.path(tempdir(), "importinegi"), recursive = TRUE)
  }
}

# Lectura del GeoPackage con el modulo sqlite3 de Python: filas y, por columna,
# nulos, marcas, suma de los numeros y bytes del texto.
mapas_gpkg_python <- function(gpkg, capa) {
  codigo <- '
import sqlite3, sys
con = sqlite3.connect(sys.argv[1])
capa = sys.argv[2]
nombres = [r[0] for r in con.execute("select table_name from gpkg_contents")]
tabla = [n for n in nombres if n.lower() == capa]
if not tabla:
    print("ERROR|no esta|" + ",".join(nombres)); sys.exit()
tabla = tabla[0]
geo = [r[0] for r in con.execute("select column_name from gpkg_geometry_columns where table_name = ?", (tabla,))]
srs = [r for r in con.execute("select s.organization, s.organization_coordsys_id, s.srs_name from gpkg_geometry_columns g join gpkg_spatial_ref_sys s on g.srs_id = s.srs_id where g.table_name = ?", (tabla,))]
columnas = [(r[1], r[2], r[5]) for r in con.execute("pragma table_info(\\"%s\\")" % tabla)]
n = con.execute("select count(*) from \\"%s\\"" % tabla).fetchone()[0]
print("tabla|%s|%d|%s|%s" % (tabla, n, ",".join(geo), ";".join("%s:%s %s" % s for s in srs)))
for nombre, tipo, pk in columnas:
    if nombre in geo:
        nulos = con.execute("select count(*) from \\"%s\\" where \\"%s\\" is null" % (tabla, nombre)).fetchone()[0]
        print("geom|%s|%s|%d" % (nombre, tipo, nulos)); continue
    nulos = 0; marcas = 0; suma = 0.0; largo = 0; texto = 0; vacios = 0
    for (v,) in con.execute("select \\"%s\\" from \\"%s\\"" % (nombre, tabla)):
        if v is None:
            nulos += 1
        elif isinstance(v, str):
            texto += 1
            if v.strip().upper() in ("NULL", "N/A", "NO APLICA"): marcas += 1
            elif v == "": vacios += 1
            else: largo += len(v.encode("utf-8"))
        else:
            suma += float(v)
    print("col|%s|%s|%d|%d|%d|%d|%d|%.6f|%d" % (nombre, tipo, pk, nulos, marcas, vacios, largo, suma, texto))
'
  guion <- tempfile(fileext = ".py")
  writeLines(codigo, guion)
  on.exit(unlink(guion))
  salida <- tryCatch(system2("python3", c("-I", guion, shQuote(gpkg), shQuote(capa)), stdout = TRUE, stderr = TRUE), error = function(e) paste("ERROR|", conditionMessage(e)))
  strsplit(salida, "|", fixed = TRUE)
}

# Compara una capa leida del GeoPackage con la lectura hecha con Python.
mapas_comparar_gpkg <- function(gpkg, capa, d) {
  lineas <- mapas_gpkg_python(gpkg, capa)
  primera <- lineas[[1]]
  if (!identical(primera[1], "tabla")) {
    return(c(comparacion = paste("python:", recortar(paste(unlist(lineas), collapse = " "), 300))))
  }
  atributos <- if (inherits(d, "sf")) sf::st_drop_geometry(d) else d
  columnas <- Filter(function(x) identical(x[1], "col"), lineas)
  dif <- character()
  revisadas <- 0
  for (columna in columnas) {
    nombre <- columna[2]
    es_pk <- columna[4] != "0"
    if (!nombre %in% names(atributos)) {
      if (!es_pk) {
        dif <- c(dif, paste0(nombre, ":falta"))
      }
      next
    }
    revisadas <- revisadas + 1
    v <- atributos[[nombre]]
    nulos <- as.numeric(columna[5]) + as.numeric(columna[6])
    if (sum(is.na(v)) != nulos) {
      dif <- c(dif, sprintf("%s:NA %d/%0.f", nombre, sum(is.na(v)), nulos))
    }
    if (is.character(v)) {
      bytes <- sum(nchar(enc2utf8(v[!is.na(v)]), type = "bytes"))
      if (bytes != as.numeric(columna[8])) {
        dif <- c(dif, sprintf("%s:bytes %.0f/%s", nombre, bytes, columna[8]))
      }
    } else {
      suma <- sum(as.numeric(v), na.rm = TRUE)
      esperada <- as.numeric(columna[9])
      if (abs(suma - esperada) > 1e-6 * max(1, abs(esperada))) {
        dif <- c(dif, sprintf("%s:suma %.6f/%s", nombre, suma, columna[9]))
      }
    }
  }
  geom <- Filter(function(x) identical(x[1], "geom"), lineas)
  c(gpkg = sprintf("tabla=%s filas=%s geom=%s srs=%s", primera[2], primera[3], primera[4], if (length(primera) >= 5) primera[5] else ""),
    filas_ok = paste0("filas_ok=", identical(as.numeric(primera[3]), as.numeric(nrow(d)))),
    columnas = paste0("columnas_revisadas=", revisadas, " de ", length(columnas)),
    marcas = paste0("marcas=", sum(vapply(columnas, function(x) as.numeric(x[6]), numeric(1)))),
    vacios = paste0("vacios=", sum(vapply(columnas, function(x) as.numeric(x[7]), numeric(1)))),
    geom_nulas = paste0("geom_nulas=", if (length(geom)) geom[[1]][4] else "(tabla)"),
    sobran = paste0("sobran=", paste(setdiff(names(atributos), vapply(columnas, function(x) x[2], character(1))), collapse = ",")),
    dif = paste0("dif=", length(dif), " ", recortar(paste(dif, collapse = " ; "), 500)))
}

fidelidad_mapas_rnc <- function(fichas) {
  ediciones <- interno("rnc_ediciones")()
  if (length(fichas) > 0) {
    ediciones <- ediciones[ediciones$year %in% as.integer(sub("/.*$", "", fichas)), ]
  }
  solo <- NULL
  con_capas <- grep("/", fichas, fixed = TRUE, value = TRUE)
  if (length(con_capas) > 0) {
    solo <- unique(unlist(strsplit(sub("^[^/]*/", "", con_capas), "+", fixed = TRUE)))
  }
  vocabulario <- interno("rnc_vocabulario")()
  for (i in seq_len(nrow(ediciones))) {
    edicion <- ediciones[i, ]
    year <- edicion$year
    capas <- interno("rnc_capas_edicion")(year)$capa
    # La red vial, al final: es la mas pesada
    capas <- c(setdiff(capas, "red_vial"), intersect(capas, "red_vial"))
    if (!is.null(solo)) {
      capas <- intersect(capas, solo)
    }
    emitir("g0", paste0("rnc/", year), paste0("formato=", edicion$formato), paste0("capas=", paste(capas, collapse = ",")))
    llaves <- list()
    for (capa in capas) {
      etiqueta <- paste0("rnc/", year, "/", capa)
      tryCatch({
        r <- llamar(interno("sig_rnc"), list(year = year, capa = capa))
        if (inherits(r$valor, "error")) {
          emitir("g1", etiqueta, "ERROR", recortar(conditionMessage(r$valor), 400), paste0("mensajes=", recortar(paste(r$mensajes, collapse = " // "), 300)))
          next
        }
        d <- r$valor
        marcas <- mapas_marcas()
        if (edicion$formato == "gpkg") {
          gpkg <- interno("rnc_ruta_local")(paste0("rnc_", year, ".gpkg"))
          descripcion <- mapas_describir(d, NULL, marcas = marcas, validar = FALSE)
          comparacion <- tryCatch(mapas_comparar_gpkg(gpkg, if (capa == "union") "union_p" else capa, d),
                                  error = function(e) c(comparacion = paste("ERROR", recortar(conditionMessage(e), 200))))
          if (grepl("no esta", comparacion[1], fixed = TRUE)) {
            comparacion <- mapas_comparar_gpkg(gpkg, capa, d)
          }
          descripcion$atr <- c(descripcion$atr, comparacion)
        } else {
          paquete <- interno("rnc_ruta_local")(paste0("rnc_", year, "_", capa, ".zip"))
          carpeta <- tempfile("mapas_rnc_")
          dir.create(carpeta)
          utils::unzip(paquete, exdir = carpeta)
          contenido <- list.files(carpeta, full.names = TRUE)
          principal <- contenido[grepl("[.](shp|dbf)$", contenido, ignore.case = TRUE)]
          principal <- principal[order(!grepl("[.]shp$", principal, ignore.case = TRUE))][1]
          descripcion <- mapas_describir(d, principal, marcas = marcas, validar = FALSE)
          descripcion$atr <- c(descripcion$atr, paste0("zip_mb=", round(file.size(paquete) / 1024^2, 1)),
                               paste0("extraido_mb=", round(sum(file.size(contenido)) / 1024^2, 1)))
          unlink(carpeta, recursive = TRUE)
          unlink(paquete)
        }
        emitir_campos("g1", etiqueta, sprintf("forma=%dx%d", nrow(d), ncol(d)), paste0("clase=", class(d)[1]), descripcion$geo,
                      paste0("segundos=", round(r$segundos, 1)), paste0("avisos=", recortar(paste(r$avisos, collapse = " // "), 300)),
                      paste0("mensajes=", recortar(paste(r$mensajes, collapse = " // "), 600)))
        emitir_campos("g2", etiqueta, descripcion$atr, paste0("atributos=", paste(setdiff(names(attributes(d)), c("names", "row.names", "class", "sf_column", "agr")), collapse = ",")))
        # Columnas que relacionan las capas
        atributos <- descripcion$atributos
        relacion <- grep("^(ID_|UNION_|CVE_?GEO$)", names(atributos), value = TRUE)
        llaves[[capa]] <- lapply(stats::setNames(relacion, relacion), function(columna) atributos[[columna]])
        if (capa == "red_vial" && "LONGITUD" %in% names(atributos) && inherits(d, "sf")) {
          muestra <- d[seq(1, nrow(d), length.out = min(nrow(d), 20000)), ]
          medida <- tryCatch(as.numeric(sf::st_length(muestra)), error = function(e) rep(NA_real_, nrow(muestra)))
          razon <- medida / as.numeric(muestra$LONGITUD)
          emitir("r3", paste0("rnc/", year), "LONGITUD de red_vial contra st_length()", paste0("muestra=", nrow(muestra)),
                 sprintf("mediana=%.4f p05=%.4f p95=%.4f", stats::median(razon, na.rm = TRUE), stats::quantile(razon, 0.05, na.rm = TRUE), stats::quantile(razon, 0.95, na.rm = TRUE)))
        }
        rm(d, r, descripcion, atributos)
        invisible(gc())
      }, error = function(e) emitir("g1", etiqueta, "ERROR", recortar(conditionMessage(e), 400)))
    }

    # r3: relaciones entre capas
    tryCatch({
      de <- function(capa, columna) {
        valores <- llaves[[capa]][[columna]]
        if (is.null(valores)) NULL else valores
      }
      contenida <- function(hija, columna_hija, madre, columna_madre) {
        a <- de(hija, columna_hija)
        b <- de(madre, columna_madre)
        if (is.null(a) || is.null(b)) {
          return(NULL)
        }
        a <- trimws(as.character(a[!is.na(a)]))
        a <- a[nzchar(a) & a != "0"]
        b <- trimws(as.character(b))
        sprintf("%s$%s en %s$%s: %d de %d valores (%d distintos sin par)", hija, columna_hija, madre, columna_madre,
                sum(a %in% b), length(a), length(unique(a[!a %in% b])))
      }
      unica <- function(capa, columna) {
        v <- de(capa, columna)
        if (is.null(v)) NULL else sprintf("%s$%s: %d filas, %d repetidas, %d NA", capa, columna, length(v), sum(duplicated(v[!is.na(v)])), sum(is.na(v)))
      }
      emitir("r3", paste0("rnc/", year), "llaves", paste(c(unica("red_vial", "ID_RED"), unica("union", "ID_UNION"), unica("localidad", "ID_LOC"),
             unica("sitio_de_interes", "ID_PI"), unica("plaza_cobro", "ID_PLAZA"), unica("estructura", "ID_ESTRUCT"), unica("puente", "ID_PUENTE"),
             unica("transbordador", "ID_TRANS"), unica("maniobra_prohibida", "ID_MAN"), unica("poste_de_referencia", "ID_POSTE")), collapse = " | "))
      emitir("r3", paste0("rnc/", year), "columnas", paste(vapply(names(llaves), function(capa) paste0(capa, ": ", paste(names(llaves[[capa]]), collapse = ",")), character(1)), collapse = " | "))
      pares <- list(
        c("red_vial", "UNION_INI", "union", "ID_UNION"), c("red_vial", "UNION_FIN", "union", "ID_UNION"),
        c("tred_localidad", "ID_RED", "red_vial", "ID_RED"), c("tred_localidad", "ID_LOC", "localidad", "ID_LOC"),
        c("tred_sitio_de_interes", "ID_RED", "red_vial", "ID_RED"), c("tred_sitio_de_interes", "ID_PI", "sitio_de_interes", "ID_PI"),
        c("maniobra_prohibida", "ID_UNION", "union", "ID_UNION"), c("maniobra_prohibida", "ID_RED1", "red_vial", "ID_RED"),
        c("maniobra_prohibida", "ID_RED2", "red_vial", "ID_RED"), c("maniobra_prohibida", "ID_RED3", "red_vial", "ID_RED"),
        c("estructura", "ID_RED", "red_vial", "ID_RED"), c("plaza_cobro", "ID_RED", "red_vial", "ID_RED"),
        c("tarifas", "ID_PLAZA", "plaza_cobro", "ID_PLAZA"), c("tarifas", "ID_PLAZA_E", "plaza_cobro", "ID_PLAZA"),
        c("poste_de_referencia", "ID_RED", "red_vial", "ID_RED"), c("puente", "ID_RED", "red_vial", "ID_RED"),
        c("transbordador", "UNION_INI", "union", "ID_UNION"), c("transbordador", "UNION_FIN", "union", "ID_UNION"),
        c("localidad", "ID_RED", "red_vial", "ID_RED"), c("sitio_de_interes", "ID_RED", "red_vial", "ID_RED")
      )
      textos <- unlist(lapply(pares, function(par) contenida(par[1], par[2], par[3], par[4])))
      emitir("r3", paste0("rnc/", year), "relaciones", paste(textos, collapse = " | "))
    }, error = function(e) emitir("r3", paste0("rnc/", year), "ERROR", recortar(conditionMessage(e), 300)))
    rm(llaves)
    invisible(gc())
    unlink(file.path(getOption("importinegi.cache_dir"), "rnc"), recursive = TRUE)
  }
}

fidelidad_mapas <- function() {
  emitir("inicio", "mapas", R.version.string, paste0("filtro=", filtro),
         paste0("sf=", as.character(utils::packageVersion("sf"))), paste0("gdal=", sf::sf_extSoftVersion()[["GDAL"]]),
         paste0("geos=", sf::sf_extSoftVersion()[["GEOS"]]), paste0("proj=", sf::sf_extSoftVersion()[["PROJ"]]))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_mapas"))
  pedidos <- if (is.na(filtro)) c("mg", "rnc") else strsplit(filtro, ",", fixed = TRUE)[[1]]
  for (pedido in pedidos) {
    partes <- strsplit(pedido, "-", fixed = TRUE)[[1]]
    tryCatch({
      if (identical(partes[1], "mg")) {
        fidelidad_mapas_mg(partes[-1])
      } else if (identical(partes[1], "rnc")) {
        fidelidad_mapas_rnc(partes[-1])
      } else {
        emitir("g0", pedido, "ERROR", "pedido desconocido")
      }
    }, error = function(e) emitir("g0", pedido, "ERROR", recortar(conditionMessage(e), 400)))
  }
  emitir("fin", "mapas")
}

fidelidad_mapas_detalle <- function() {
  emitir("inicio", "mapas_detalle", R.version.string, paste0("filtro=", filtro))
  pico_proceso <- function() {
    estado <- tryCatch(readLines("/proc/self/status"), error = function(e) character())
    linea <- grep("^VmHWM", estado, value = TRUE)
    if (length(linea) == 1) round(as.numeric(gsub("[^0-9]", "", linea)) / 1024) else NA
  }
  partes <- strsplit(if (is.na(filtro)) "mg-2025-manzanas" else filtro, "-", fixed = TRUE)[[1]]
  if (identical(partes[1], "catalogo")) {
    # Proyectos de la Red Nacional de Metadatos que mencionan los dos productos
    for (texto in c("marco geoestadistico", "geoestadistic", "red nacional de caminos", "caminos", "cartograf")) {
      r <- llamar(interno("catalogo_inegi"), list(buscar = texto))
      if (inherits(r$valor, "error")) {
        emitir("d3", texto, "ERROR", recortar(conditionMessage(r$valor), 300))
      } else {
        emitir("d3", texto, paste0("proyectos=", nrow(r$valor)), paste0("columnas=", paste(names(r$valor), collapse = ",")),
               recortar(paste(utils::head(do.call(paste, c(r$valor[intersect(c("id", "title", "year_start", "year_end"), names(r$valor))], sep = " ")), 12), collapse = " ; "), 900))
      }
    }
    emitir("fin", "mapas_detalle")
    return(invisible())
  }
  if (identical(partes[1], "indice")) {
    # Indice del producto de una edicion del Marco Geoestadistico y del zip de
    # una entidad: "indice-mg-2026.2" (Colima) o "indice-mg-2026.2-06+00"
    # ("00" es el zip de todo el pais). Sirve para conocer la forma de un
    # producto nuevo sin descargarlo completo.
    edicion <- mapas_ediciones_mg(partes[3])$ediciones[1, ]
    url <- interno("marcogeo_url_producto")(edicion)
    completo <- file.path(tempdir(), basename(url))
    fuente <- interno("zip_fuente_remota")(url, completo)
    indice <- interno("zip_fuente_indice")(fuente)
    emitir("d5", basename(url), paste0("tipo=", fuente$tipo), paste0("bytes=", fuente$tamano), paste0("archivos=", nrow(indice)),
           paste0("metodos=", paste(names(table(indice$metodo)), as.integer(table(indice$metodo)), sep = ":", collapse = ",")))
    for (i in seq_len(nrow(indice))) {
      emitir("d5", "producto", indice$nombre[i], paste0("metodo=", indice$metodo[i]), paste0("comprimido=", indice$comprimido[i]),
             paste0("tamano=", indice$tamano[i]))
    }
    pedidas <- if (length(partes) >= 4) strsplit(partes[4], "+", fixed = TRUE)[[1]] else "06"
    for (clave in pedidas) {
      patron <- if (clave == "00") "integrad[^/]*[.]zip$" else paste0("^", clave, "_[^/]*[.]zip$")
      entrada <- indice[grepl(patron, indice$nombre, ignore.case = TRUE), ]
      if (nrow(entrada) != 1) {
        emitir("d5", clave, "ERROR", paste0("entradas=", nrow(entrada)))
        next
      }
      tryCatch({
        carpeta <- tempfile("indice_")
        dir.create(carpeta)
        interno_zip <- file.path(carpeta, "interno.zip")
        segundos <- system.time({
          if (entrada$metodo == 0) {
            interno("zip_remoto_entrada")(url, entrada, interno_zip, silencioso = TRUE)
          } else {
            paquete <- file.path(carpeta, "paquete.zip")
            interno("zip_fuente_empacar")(fuente, entrada, "interno.zip", paquete)
            interno("zip_extraer_completo")(paquete, carpeta)
            unlink(paquete)
          }
        })[["elapsed"]]
        dentro <- interno("zip_indice_local")(interno_zip)
        emitir("d5", clave, entrada$nombre, paste0("metodo=", entrada$metodo), paste0("bytes=", file.size(interno_zip)),
               paste0("segundos=", round(segundos, 1)), paste0("archivos=", nrow(dentro)),
               paste0("metodos=", paste(names(table(dentro$metodo)), as.integer(table(dentro$metodo)), sep = ":", collapse = ",")))
        for (i in seq_len(nrow(dentro))) {
          emitir("d5", clave, dentro$nombre[i], paste0("metodo=", dentro$metodo[i]), paste0("comprimido=", dentro$comprimido[i]),
                 paste0("tamano=", dentro$tamano[i]))
        }
        unlink(carpeta, recursive = TRUE)
      }, error = function(e) emitir("d5", clave, "ERROR", recortar(conditionMessage(e), 400)))
    }
    emitir("fin", "mapas_detalle")
    return(invisible())
  }
  if (identical(partes[1], "marcas")) {
    # Valores de texto que parecen marcas de dato faltante, por columna, en lo
    # que devuelve la funcion ("marcas-mg-2025") o, en la Red Nacional de
    # Caminos, antes de convertir sus marcas ("marcas-rnc-2024").
    options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_mapas"))
    patron <- paste0("^(N/?[AD]|N[.][AD][.]?|NULL|S/?N|S[.]N[.]?|NINGUN[OA]|SIN NOMBRE|SIN DATO|SIN INFORMACI.N|NO APLICA|",
                     "NO ESPECIFICAD[OA]|NO DISPONIBLE|DESCONOCID[OA]|-+|[*]+|[.]+|0+|9+|[?]+)$")
    tabular <- function(etiqueta, d) {
      atributos <- if (inherits(d, "sf")) sf::st_drop_geometry(d) else d
      for (columna in names(atributos)[vapply(atributos, is.character, logical(1))]) {
        valores <- atributos[[columna]]
        valores <- valores[!is.na(valores)]
        valores <- valores[validUTF8(valores)]
        marcas <- valores[grepl(patron, trimws(valores), ignore.case = TRUE, perl = TRUE)]
        if (length(marcas) > 0) {
          cuenta <- sort(table(marcas), decreasing = TRUE)
          emitir("d2", etiqueta, columna, paste0("filas=", nrow(atributos)), paste0("con_marca=", length(marcas)),
                 recortar(paste(sprintf("'%s':%d", names(cuenta), as.integer(cuenta)), collapse = " "), 500))
        }
      }
    }
    year <- as.integer(partes[3])
    if (identical(partes[2], "rnc")) {
      edicion <- interno("rnc_edicion")(year)
      for (capa in interno("rnc_capas_edicion")(year)$capa) {
        tryCatch({
          tabla <- interno("rnc_vocabulario")()
          tabla <- tabla$tabla[tabla$capa == capa]
          d <- suppressMessages(if (edicion$formato == "gpkg") interno("rnc_leer_gpkg")(edicion, capa) else interno("rnc_leer_shp")(edicion, capa, tabla))
          tabular(paste0("rnc/", year, "/", capa), d)
          emitir("d2", paste0("rnc/", year, "/", capa), "(leida)", paste0("filas=", nrow(d)))
          rm(d)
          invisible(gc())
        }, error = function(e) emitir("d2", paste0("rnc/", year, "/", capa), "ERROR", recortar(conditionMessage(e), 300)))
      }
    } else {
      edicion <- interno("marcogeo_edicion")(year, NULL)
      for (mapa in interno("marcogeo_mapas_edicion")(edicion)) {
        tryCatch({
          estado <- if (edicion$via == "B" && mapa %in% c("manzanas", "frentes", "vialidades")) "09" else "nacional"
          d <- suppressMessages(interno("sig_mg")(year, mapa, estado = estado))
          tabular(paste0("mg/", year, "/", mapa, "/", estado), d)
          emitir("d2", paste0("mg/", year, "/", mapa, "/", estado), "(leida)", paste0("filas=", nrow(d)))
          rm(d)
          invisible(gc())
        }, error = function(e) emitir("d2", paste0("mg/", year, "/", mapa), "ERROR", recortar(conditionMessage(e), 300)))
      }
    }
    emitir("fin", "mapas_detalle")
    return(invisible())
  }
  tryCatch({
    invisible(gc(reset = TRUE))
    antes <- sum(gc()[, 2])
    base <- pico_proceso()
    r <- if (identical(partes[1], "rnc")) {
      llamar(interno("sig_rnc"), list(year = as.integer(partes[2]), capa = partes[3]))
    } else {
      llamar(interno("sig_mg"), list(year = as.integer(partes[2]), capa = partes[3], estado = if (length(partes) > 3) partes[4] else "nacional"))
    }
    memoria <- gc()
    if (inherits(r$valor, "error")) {
      stop(conditionMessage(r$valor))
    }
    d <- r$valor
    emitir("d1", paste(partes, collapse = "-"), sprintf("forma=%dx%d", nrow(d), ncol(d)),
           sprintf("objeto_mb=%.0f", as.numeric(utils::object.size(d)) / 1024^2), sprintf("antes_mb=%.0f", antes),
           sprintf("max_gc_mb=%.0f", sum(memoria[, 6])), paste0("pico_inicial_mb=", base), paste0("pico_proceso_mb=", pico_proceso()),
           sprintf("segundos=%.0f", r$segundos), paste0("mensajes=", recortar(paste(r$mensajes, collapse = " // "), 900)),
           paste0("avisos=", recortar(paste(r$avisos, collapse = " // "), 300)))
  }, error = function(e) emitir("d1", paste(partes, collapse = "-"), "ERROR", recortar(conditionMessage(e), 400), paste0("pico_proceso_mb=", pico_proceso())))
  emitir("fin", "mapas_detalle")
}

fidelidad_mapas_ejemplos <- function() {
  ejemplos_de("mapas_ejemplos", c("sig_mg", "sig_rnc"), c("^## Marco Geoestadistico", "^## Red Nacional de Caminos"), cache = "cache_mapas")
}

# Familia: consulta ------------------------------------------------------------------
#
# catalogo_inegi() contra la Red Nacional de Metadatos del INEGI. Bloques:
#   c1  la exportacion CSV tal como llega (bytes, cabeceras, final del archivo)
#       y lo que entrega con otros valores de `ps`
#   c2  catalogo_inegi() contra una lectura aparte del CSV (python3, modulo csv)
#   c3  contra el servicio JSON del catalogo: total, proyectos, periodo y fechas
#   c4  columnas: clases, vacios, repetidos, periodo, texto y orden
#   c5  buscar: ejemplos, acentos, vector y coincidencia por fragmento
#   c6  year: proyectos por anio y proyectos sin periodo
#   c7  fichas: lo que responde el sitio en la direccion de `url` y con
#       identificadores que no existen
#   c8  respuesta recortada (H-19) con el CSV real
#   c9  tiempos y memoria
# consulta_ejemplos corre los ejemplos de la ayuda de catalogo_inegi() y de
# bases_importinegi(), y los de sus dos secciones de la vineta.

consulta_py_csv <- function(archivo) {
  codigo <- '
import csv, json, sys, datetime
filas = list(csv.reader(open(sys.argv[1], encoding="utf-8-sig", newline="")))
cab = filas[0]
print(json.dumps({"cab": cab, "n": len(filas) - 1, "anchos": sorted(set(len(f) for f in filas))}))
for f in filas[1:]:
    d = dict(zip(cab, f))
    for c in ("created", "changed"):
        try:
            d[c + "_iso"] = datetime.datetime.strptime(d.get(c, ""), "%b-%d-%y").strftime("%Y-%m-%d")
        except Exception:
            d[c + "_iso"] = None
    print(json.dumps(d))
'
  guion <- tempfile(fileext = ".py")
  writeLines(codigo, guion)
  on.exit(unlink(guion))
  salida <- system2("python3", c("-I", guion, shQuote(archivo)), stdout = TRUE, stderr = TRUE)
  cabecera <- jsonlite::fromJSON(salida[1])
  filas <- lapply(salida[-1], jsonlite::fromJSON)
  columnas <- unique(unlist(lapply(filas, names)))
  tabla <- as.data.frame(lapply(stats::setNames(columnas, columnas), function(columna) {
    vapply(filas, function(fila) { valor <- fila[[columna]]; if (is.null(valor) || length(valor) == 0 || is.na(valor)) NA_character_ else as.character(valor) }, character(1))
  }), stringsAsFactors = FALSE, check.names = FALSE)
  list(cabecera = cabecera, tabla = tabla)
}

consulta_pedir <- function(url) {
  url <- interno("inegi_url")(url)
  tryCatch({
    inicio <- Sys.time()
    respuesta <- httr2::req_perform(interno("inegi_solicitud")(url))
    list(estado = httr2::resp_status(respuesta), url = httr2::resp_url(respuesta), cabeceras = httr2::resp_headers(respuesta),
         cuerpo = tryCatch(httr2::resp_body_raw(respuesta), error = function(e) raw()),
         segundos = as.numeric(difftime(Sys.time(), inicio, units = "secs")), error = NA_character_)
  }, error = function(e) list(estado = NA, url = url, cabeceras = list(), cuerpo = raw(), segundos = NA, error = conditionMessage(e)))
}
consulta_texto <- function(bytes) {
  texto <- rawToChar(bytes[bytes != as.raw(0)])
  Encoding(texto) <- "UTF-8"
  if (!validUTF8(texto)) texto <- iconv(texto, "latin1", "UTF-8")
  texto
}
consulta_filas_csv <- function(texto) {
  tryCatch(nrow(utils::read.csv(text = texto, check.names = FALSE, colClasses = "character", encoding = "UTF-8")), error = function(e) paste("ERROR:", recortar(conditionMessage(e), 120)))
}

fidelidad_consulta <- function() {
  emitir("inicio", "consulta", R.version.string, format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z", tz = "America/Mexico_City"))
  ruta <- interno("catalogo_url_exportacion")()

  # c1 -----------------------------------------------------------------------------
  cruda <- consulta_pedir(ruta)
  bytes <- cruda$cuerpo
  emitir("c1", "csv", paste0("estado=", cruda$estado), paste0("bytes=", length(bytes)), paste0("segundos=", sprintf("%.2f", cruda$segundos)),
         paste0("bom=", length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))),
         paste0("lf=", sum(bytes == as.raw(0x0a))), paste0("cr=", sum(bytes == as.raw(0x0d))),
         paste0("ultimos_bytes=", paste(as.character(utils::tail(bytes, 6)), collapse = " ")),
         paste0("error=", cruda$error))
  cab <- cruda$cabeceras
  emitir("c1", "cabeceras", paste(paste0(names(cab), ": ", recortar(unlist(lapply(cab, function(x) paste(x, collapse = ","))), 90)), collapse = " ;; "))
  crudo <- tempfile(fileext = ".csv")
  writeBin(bytes, crudo)
  for (ps in c("", "?ps=15", "?ps=500", "?ps=825", "?ps=826", "?ps=1000", "?ps=5000", "?ps=100000", "?ps=0")) {
    r <- consulta_pedir(paste0("/rnm/index.php/catalog/export/csv", ps))
    emitir("c1", "ps", if (nzchar(ps)) ps else "(sin ps)", paste0("estado=", r$estado), paste0("bytes=", length(r$cuerpo)),
           paste0("proyectos=", if (length(r$cuerpo) > 0) consulta_filas_csv(consulta_texto(r$cuerpo)) else NA), paste0("segundos=", sprintf("%.2f", r$segundos)),
           paste0("igual_a_ps5000=", identical(r$cuerpo, bytes)))
  }

  # c2 -----------------------------------------------------------------------------
  interno("memoria_borrar")("catalogo_rnm")
  primera <- llamar(catalogo_inegi, list())
  catalogo <- primera$valor
  if (inherits(catalogo, "error")) {
    emitir("c2", "ERROR", recortar(conditionMessage(catalogo), 400))
    return(invisible(NULL))
  }
  emitir("c2", "paquete", paste0("filas=", nrow(catalogo)), paste0("columnas=", paste(names(catalogo), clases(catalogo), sep = ":", collapse = " ")),
         paste0("mensajes=", recortar(paste(primera$mensajes, collapse = " // "), 200)), paste0("avisos=", recortar(paste(primera$avisos, collapse = " // "), 200)))
  py <- tryCatch(consulta_py_csv(crudo), error = function(e) e)
  if (inherits(py, "error")) {
    emitir("c2", "python", "ERROR", recortar(conditionMessage(py), 300))
    py <- NULL
  } else {
    emitir("c2", "python", paste0("filas=", py$cabecera$n), paste0("cabecera=", paste(py$cabecera$cab, collapse = ",")), paste0("campos_por_fila=", paste(py$cabecera$anchos, collapse = ",")),
           paste0("mismo_orden_de_id=", identical(as.character(catalogo$id), trimws(py$tabla$id))))
    aparte <- py$tabla
    if (nrow(aparte) == nrow(catalogo)) {
      total <- 0
      for (columna in intersect(c("id", "idno", "title", "nation", "authoring_entity", "year_start", "year_end"), names(aparte))) {
        a <- as.character(catalogo[[columna]])
        crudos <- aparte[[columna]]
        b <- trimws(crudos)
        b[!is.na(b) & b == ""] <- NA
        distintas <- which(!((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)))
        total <- total + length(distintas)
        emitir("c2", "columna", columna, paste0("celdas=", length(a)), paste0("distintas=", length(distintas)),
               paste0("con_espacios_al_inicio_o_al_final=", sum(!is.na(crudos) & crudos != trimws(crudos))),
               paste0("vacias_en_el_csv=", sum(is.na(crudos) | !nzchar(trimws(crudos)))), paste0("na_en_el_paquete=", sum(is.na(a))),
               paste0("ejemplos=", paste(utils::head(sprintf("id %s: [%s] / [%s]", catalogo$id[distintas], recortar(a[distintas], 60), recortar(b[distintas], 60)), 4), collapse = " ;; ")))
      }
      for (columna in c("created", "changed")) {
        a <- if (inherits(catalogo[[columna]], "Date")) format(catalogo[[columna]]) else as.character(catalogo[[columna]])
        b <- aparte[[paste0(columna, "_iso")]]
        distintas <- which(!((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)))
        total <- total + length(distintas)
        formas <- table(gsub("[0-9]", "9", gsub("[A-Za-z]", "a", aparte[[columna]])))
        emitir("c2", "fecha", columna, paste0("clase=", class(catalogo[[columna]])[1]), paste0("distintas=", length(distintas)),
               paste0("formas_en_el_csv=", paste(names(formas), as.integer(formas), sep = " x", collapse = ", ")),
               paste0("rango=", paste(range(a, na.rm = TRUE), collapse = " a ")),
               paste0("ejemplos=", paste(utils::head(sprintf("id %s: %s / %s / %s", catalogo$id[distintas], aparte[[columna]][distintas], a[distintas], b[distintas]), 4), collapse = " ;; ")))
      }
      esperada <- paste0(interno("inegi_base")(), "/rnm/index.php/catalog/", catalogo$id)
      emitir("c2", "url", paste0("distintas=", sum(catalogo$url != esperada)), catalogo$url[1])
      emitir("c2", "total", paste0("celdas_comparadas=", nrow(catalogo) * 9), paste0("distintas=", total))
    }
  }

  # c3 -----------------------------------------------------------------------------
  json <- tryCatch({
    filas <- list()
    encontrado <- NA
    resumen <- ""
    for (pagina in 1:30) {
      texto <- interno("inegi_texto")(paste0("/rnm/index.php/api/catalog/search?ps=500&page=", pagina))
      contenido <- jsonlite::fromJSON(texto)
      resultado <- contenido$result
      if (pagina == 1) {
        escalares <- resultado[vapply(resultado, function(x) is.atomic(x) && length(x) == 1, logical(1))]
        resumen <- paste(names(escalares), unlist(escalares), sep = "=", collapse = " ")
        encontrado <- suppressWarnings(as.integer(resultado$found %||% resultado$total))
      }
      parte <- resultado$rows
      if (!is.data.frame(parte) || nrow(parte) == 0) break
      filas[[length(filas) + 1]] <- parte
      if (sum(vapply(filas, nrow, 1L)) >= encontrado) break
    }
    comunes <- Reduce(intersect, lapply(filas, names))
    list(resumen = resumen, encontrado = encontrado, paginas = length(filas), filas = do.call(rbind, lapply(filas, function(x) x[, comunes, drop = FALSE])))
  }, error = function(e) e)
  if (inherits(json, "error")) {
    emitir("c3", "ERROR", recortar(conditionMessage(json), 400))
  } else {
    servicio <- json$filas
    servicio <- servicio[!duplicated(servicio$id), , drop = FALSE]
    emitir("c3", "servicio", json$resumen, paste0("paginas=", json$paginas), paste0("filas=", nrow(json$filas)), paste0("id_distintos=", nrow(servicio)),
           paste0("campos=", paste(names(servicio), collapse = ",")))
    emitir("c3", "total", paste0("encontrados_segun_el_servicio=", json$encontrado), paste0("proyectos_del_paquete=", nrow(catalogo)),
           paste0("en_el_paquete_y_no_en_el_servicio=", length(setdiff(catalogo$id, as.integer(servicio$id)))),
           paste0("en_el_servicio_y_no_en_el_paquete=", length(setdiff(as.integer(servicio$id), catalogo$id))),
           paste0("ejemplos=", paste(utils::head(setdiff(as.integer(servicio$id), catalogo$id), 8), collapse = ",")))
    orden <- match(catalogo$id, as.integer(servicio$id))
    hay <- !is.na(orden)
    for (columna in intersect(c("idno", "title", "nation", "authoring_entity", "year_start", "year_end"), names(servicio))) {
      a <- as.character(catalogo[[columna]])[hay]
      b <- trimws(as.character(servicio[[columna]])[orden[hay]])
      b[!is.na(b) & b == ""] <- NA
      distintas <- which(!((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)))
      emitir("c3", "columna", columna, paste0("comparadas=", length(a)), paste0("distintas=", length(distintas)),
             paste0("ejemplos=", paste(utils::head(sprintf("id %s: [%s] / [%s]", catalogo$id[hay][distintas], recortar(a[distintas], 70), recortar(b[distintas], 70)), 3), collapse = " ;; ")))
    }
    for (columna in intersect(c("created", "changed"), names(servicio))) {
      crudas <- as.character(servicio[[columna]])[orden[hay]]
      a <- if (inherits(catalogo[[columna]], "Date")) format(catalogo[[columna]])[hay] else as.character(catalogo[[columna]])[hay]
      numericas <- all(grepl("^[0-9]+$", crudas[!is.na(crudas)]))
      b <- if (numericas) format(as.Date(as.POSIXct(as.numeric(crudas), origin = "1970-01-01", tz = "UTC"), tz = "America/Mexico_City")) else substr(crudas, 1, 10)
      distintas <- which(!((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)))
      dias <- suppressWarnings(as.integer(as.Date(a[distintas]) - as.Date(b[distintas])))
      emitir("c3", "fecha", columna, paste0("muestra_del_servicio=", paste(utils::head(crudas, 2), collapse = " , ")), paste0("comparadas=", length(a)), paste0("distintas=", length(distintas)),
             paste0("diferencia_en_dias=", paste(names(table(dias)), as.integer(table(dias)), sep = " x", collapse = ", ")),
             paste0("ejemplos=", paste(utils::head(sprintf("id %s: %s / %s", catalogo$id[hay][distintas], a[distintas], crudas[distintas]), 4), collapse = " ;; ")))
    }
  }

  # c4 -----------------------------------------------------------------------------
  for (columna in names(catalogo)) {
    valores <- catalogo[[columna]]
    campos <- c(paste0("clase=", class(valores)[1]), paste0("na=", sum(is.na(valores))), paste0("distintos=", length(unique(valores[!is.na(valores)]))))
    if (is.character(valores)) {
      presentes <- valores[!is.na(valores)]
      campos <- c(campos, paste0("vacios=", sum(!nzchar(presentes))), paste0("largo_max=", max(nchar(presentes))), paste0("no_ascii=", sum(grepl("[^\x01-\x7f]", presentes, useBytes = TRUE))),
                  paste0("utf8_invalido=", sum(!validUTF8(presentes))), paste0("danados=", length(danados_de(presentes))),
                  paste0("con_salto_de_linea=", sum(grepl("[\r\n]", presentes))), paste0("con_dos_espacios=", sum(grepl("  ", presentes, fixed = TRUE))),
                  paste0("espacios_en_los_extremos=", sum(presentes != trimws(presentes))), paste0("entidades_html=", sum(grepl("&[a-zA-Z]+;|&#[0-9]+;", presentes))),
                  paste0("marcas=", paste(names(table(presentes[toupper(presentes) %in% c("NULL", "NA", "N/A", "N/D", "ND", "S/D")])), collapse = ",")))
    } else {
      campos <- c(campos, paste0("rango=", paste(format(range(valores, na.rm = TRUE)), collapse = " a ")))
    }
    do.call(emitir, c(list("c4", "columna", columna), as.list(campos)))
  }
  repetidos <- function(columna) sum(duplicated(catalogo[[columna]][!is.na(catalogo[[columna]])]))
  titulo_rep <- catalogo$title[duplicated(catalogo$title)]
  emitir("c4", "repetidos", paste0("id=", repetidos("id")), paste0("idno=", repetidos("idno")), paste0("title=", repetidos("title")),
         paste0("ejemplos_title=", paste(recortar(utils::head(unique(titulo_rep), 3), 90), collapse = " ;; ")))
  inicio <- catalogo$year_start
  fin <- catalogo$year_end
  duracion <- fin - inicio
  emitir("c4", "periodo", paste0("sin_inicio=", sum(is.na(inicio))), paste0("sin_fin=", sum(is.na(fin))), paste0("sin_ninguno=", sum(is.na(inicio) & is.na(fin))),
         paste0("fin_antes_del_inicio=", sum(duracion < 0, na.rm = TRUE)), paste0("ceros=", sum(inicio == 0 | fin == 0, na.rm = TRUE)),
         paste0("duracion=", paste(names(table(cut(duracion, c(-Inf, -1, 0, 1, 5, 10, Inf), labels = c("<0", "0", "1", "2-5", "6-10", ">10")))),
                                   as.integer(table(cut(duracion, c(-Inf, -1, 0, 1, 5, 10, Inf)))), sep = ":", collapse = " ")),
         paste0("mas_largos=", paste(utils::head(sprintf("id %d %d-%d", catalogo$id, inicio, fin)[order(-duracion)], 4), collapse = " ;; ")))
  emitir("c4", "nation", paste(names(table(catalogo$nation, useNA = "ifany")), as.integer(table(catalogo$nation, useNA = "ifany")), sep = " x", collapse = " ;; "))
  autor <- sort(table(catalogo$authoring_entity), decreasing = TRUE)
  emitir("c4", "authoring_entity", paste0("distintos=", length(autor)), paste(recortar(names(autor)[1:3], 110), as.integer(autor)[1:3], sep = " x", collapse = " ;; "))
  ordenes <- c(id_desc = !is.unsorted(rev(catalogo$id)), id_asc = !is.unsorted(catalogo$id), year_start_desc = !is.unsorted(rev(catalogo$year_start), na.rm = TRUE),
               year_end_desc = !is.unsorted(rev(catalogo$year_end), na.rm = TRUE), title_asc = !is.unsorted(catalogo$title))
  if (inherits(catalogo$created, "Date")) ordenes <- c(ordenes, created_desc = !is.unsorted(rev(catalogo$created)), changed_desc = !is.unsorted(rev(catalogo$changed)))
  emitir("c4", "orden", paste(names(ordenes), ordenes, sep = "=", collapse = " "), paste0("primeros_id=", paste(utils::head(catalogo$id, 6), collapse = ",")),
         paste0("primeros_periodos=", paste(utils::head(paste0(inicio, "-", fin), 6), collapse = ",")))
  emitir("c4", "id", paste0("min=", min(catalogo$id)), paste0("max=", max(catalogo$id)), paste0("ausentes_entre_1_y_el_max=", max(catalogo$id) - nrow(catalogo)))
  if (inherits(catalogo$created, "Date") && inherits(catalogo$changed, "Date")) {
    emitir("c4", "fechas", paste0("changed_antes_de_created=", sum(catalogo$changed < catalogo$created, na.rm = TRUE)),
           paste0("created_por_anio=", paste(names(table(format(catalogo$created, "%Y"))), as.integer(table(format(catalogo$created, "%Y"))), sep = ":", collapse = " ")),
           paste0("changed_por_anio=", paste(names(table(format(catalogo$changed, "%Y"))), as.integer(table(format(catalogo$changed, "%Y"))), sep = ":", collapse = " ")))
  }

  # c5 -----------------------------------------------------------------------------
  cuantos <- function(...) {
    r <- llamar(catalogo_inegi, list(...))
    if (inherits(r$valor, "error")) paste("ERROR:", recortar(conditionMessage(r$valor), 150)) else nrow(r$valor)
  }
  ene <- intToUtf8(0xf1)
  o_ac <- intToUtf8(0xf3)
  for (termino in c("enoe", "ocupacion y empleo", "ocupacion empleo", "enigh", "ciberacoso", "empleo", "censo")) {
    emitir("c5", "ejemplo", termino, paste0("proyectos=", cuantos(buscar = termino)))
  }
  pares <- list(c(paste0("ocupaci", o_ac, "n"), "ocupacion"), c(paste0("POBLACI", intToUtf8(0xd3), "N"), "poblacion"), c(paste0("ni", ene, "as"), "ninas"),
                c("ENOE", "enoe"), c("  Enoe  ", "enoe"), c("censo.*2020", "censo 2020"), c("MEX-INEGI.ESD3.03-ENOE", "mex inegi esd3 03 enoe"))
  for (par in pares) {
    emitir("c5", "equivalentes", par[1], par[2], paste0("proyectos=", cuantos(buscar = par[1]), "/", cuantos(buscar = par[2])),
           paste0("mismos=", identical(tryCatch(catalogo_inegi(buscar = par[1])$id, error = function(e) NULL), tryCatch(catalogo_inegi(buscar = par[2])$id, error = function(e) NULL))))
  }
  emitir("c5", "vector", paste0("c(enoe, enigh)=", cuantos(buscar = c("enoe", "enigh"))), paste0("c(ocupacion, empleo)=", cuantos(buscar = c("ocupacion", "empleo"))),
         paste0("ocupacion empleo=", cuantos(buscar = "ocupacion empleo")))
  donde <- interno("normalizar_texto")(paste(ifelse(is.na(catalogo$title), "", catalogo$title), ifelse(is.na(catalogo$idno), "", catalogo$idno)))
  terminos <- c("enoe", "enigh", "enut", "endireh", "envipe", "denue", "censo", "empleo", "salud", "agua", "ano", paste0("a", ene, "o"), "ene", "ti", "mujeres", "hogares", "violencia",
                "gobierno", "ingresos", "2020", "y", "de", "a", "inegi", "mexico")
  for (termino in terminos) {
    normal <- interno("normalizar_texto")(termino)
    por_fragmento <- grepl(normal, donde, fixed = TRUE)
    palabra <- grepl(paste0("(^| )", normal, "( |$)"), donde)
    inicio_palabra <- grepl(paste0("(^| )", normal), donde)
    emitir("c5", "fragmento", termino, paste0("funcion=", cuantos(buscar = termino)), paste0("por_fragmento=", sum(por_fragmento)), paste0("al_inicio_de_palabra=", sum(inicio_palabra)),
           paste0("palabra_completa=", sum(palabra)),
           paste0("solo_por_fragmento=", recortar(paste(utils::head(catalogo$title[por_fragmento & !inicio_palabra], 2), collapse = " ;; "), 240)))
  }
  con_ene <- grepl(paste0("a", ene, "o"), tolower(catalogo$title), fixed = TRUE)
  emitir("c5", "ene", paste0("buscar_a", "n", "o_con_ene=", cuantos(buscar = paste0("a", ene, "o"))), paste0("titulos_con_la_palabra_con_ene=", sum(con_ene)),
         paste0("titulos_con_ene=", sum(grepl(ene, tolower(catalogo$title), fixed = TRUE))))
  proyectos <- c(cpv_censo = "censo de poblacion y vivienda", cpv_conteo = "conteo de poblacion y vivienda", cpv_intercensal = "encuesta intercensal",
                 denue = "directorio estadistico nacional de unidades economicas",
                 enigh = "ingresos y gastos de los hogares", enoe = "encuesta nacional de ocupacion y empleo", etoe = "telefonica de ocupacion y empleo",
                 cngmd = "gobiernos municipales", cnge = "gobiernos estatales", cngspspe = "sistema penitenciario estatales",
                 cngf = "nacional de gobierno federal", cnije = "imparticion de justicia estatal",
                 cndhe = "derechos humanos estatal", cndhf = "derechos humanos federal",
                 cntaippdpe = "datos personales estatal", cntaippdpf = "datos personales federal", sig_mg = "marco geoestadistico", sig_rnc = "red nacional de caminos",
                 ce = "censos economicos")
  for (nombre in names(proyectos)) {
    r <- tryCatch(suppressMessages(catalogo_inegi(buscar = proyectos[[nombre]])), error = function(e) NULL)
    emitir("c5", "proyecto", nombre, proyectos[[nombre]], paste0("proyectos=", if (is.null(r)) NA else nrow(r)),
           paste0("periodo=", if (is.null(r) || nrow(r) == 0) "" else paste(range(c(r$year_start, r$year_end), na.rm = TRUE), collapse = "-")),
           paste0("ejemplo=", if (is.null(r) || nrow(r) == 0) "" else recortar(paste0(r$title[1], " (id ", r$id[1], ")"), 160)))
  }

  # c6 -----------------------------------------------------------------------------
  por_anio <- vapply(1980:2028, function(anio) {
    r <- tryCatch(suppressMessages(catalogo_inegi(year = anio)), error = function(e) NULL)
    if (is.null(r)) NA_integer_ else nrow(r)
  }, integer(1))
  aparte_anio <- vapply(1980:2028, function(anio) {
    a <- ifelse(is.na(inicio), fin, inicio)
    b <- ifelse(is.na(fin), inicio, fin)
    sum(!is.na(a) & a <= anio & b >= anio)
  }, integer(1))
  emitir("c6", "por_anio", paste(1980:2028, por_anio, sep = ":", collapse = " "))
  emitir("c6", "cotejo", paste0("iguales_a_la_cuenta_aparte=", identical(por_anio, aparte_anio)), paste0("year_2020=", por_anio[1980:2028 == 2020]),
         paste0("proyectos_que_ningun_anio_encuentra=", sum(is.na(inicio) & is.na(fin))),
         paste0("c(2019,2020)=", cuantos(year = c(2019, 2020))), paste0("2019:2021=", cuantos(year = 2019:2021)),
         paste0("texto_2020=", cuantos(year = "2020")), paste0("1800=", cuantos(year = 1800)))

  # c7 -----------------------------------------------------------------------------
  set.seed(6)
  ciber <- tryCatch(suppressMessages(catalogo_inegi(buscar = "ciberacoso"))$id, error = function(e) integer())
  muestra_id <- unique(c(489L, 443L, min(catalogo$id), max(catalogo$id), utils::head(ciber, 2), sample(catalogo$id, min(14, nrow(catalogo)))))
  muestra_id <- intersect(muestra_id, catalogo$id)
  ausente <- setdiff(seq_len(max(catalogo$id)), catalogo$id)
  titulo_html <- function(texto) recortar(sub("^.*?<title[^>]*>\\s*(.*?)\\s*</title>.*$", "\\1", texto, perl = TRUE), 110)
  bien <- 0
  for (id in muestra_id) {
    fila <- catalogo[catalogo$id == id, ]
    r <- consulta_pedir(fila$url)
    texto <- if (length(r$cuerpo) > 0) consulta_texto(r$cuerpo) else ""
    tiene_clave <- grepl(fila$idno, texto, fixed = TRUE)
    bien <- bien + (identical(as.integer(r$estado), 200L) && tiene_clave)
    emitir("c7", "ficha", id, paste0("estado=", r$estado), paste0("bytes=", length(r$cuerpo)), paste0("segundos=", sprintf("%.2f", r$segundos)), paste0("misma_direccion=", identical(r$url, fila$url)),
           paste0("contiene_la_clave=", tiene_clave), paste0("titulo_de_la_pagina=", if (nzchar(texto)) titulo_html(texto) else ""), paste0("title=", recortar(fila$title, 80)))
  }
  emitir("c7", "resumen", paste0("fichas=", length(muestra_id)), paste0("con_estado_200_y_la_clave_del_proyecto=", bien))
  for (id in c(utils::head(ausente, 1), utils::tail(ausente, 1), max(catalogo$id) + 1L, 2020L, 99999L)) {
    r <- consulta_pedir(interno("catalogo_ficha")(id))
    texto <- if (length(r$cuerpo) > 0) consulta_texto(r$cuerpo) else ""
    emitir("c7", "no_existe", id, paste0("estado=", r$estado), paste0("bytes=", length(r$cuerpo)), paste0("direccion_final=", r$url),
           paste0("titulo_de_la_pagina=", if (nzchar(texto)) titulo_html(texto) else ""),
           paste0("texto=", recortar(gsub("\\s+", " ", gsub("<[^>]+>", " ", sub("^.*?<body[^>]*>", "", gsub("<(script|style)[^>]*>.*?</(script|style)>", " ", texto, perl = TRUE), perl = TRUE))), 260)))
  }

  # c8 -----------------------------------------------------------------------------
  encabezado <- utils::count.fields(crudo, sep = ",", quote = "\"")[1]
  probar_recorte <- function(etiqueta, parte) {
    archivo <- tempfile(fileext = ".csv")
    on.exit(unlink(archivo))
    writeBin(parte, archivo)
    leido <- tryCatch(suppressWarnings(interno("leer_tabla")(archivo, convertir = TRUE)), error = function(e) NULL)
    aceptado <- is.data.frame(leido) && nrow(leido) > 0 && all(c("id", "idno", "title") %in% names(leido))
    campos <- tryCatch(suppressWarnings(utils::count.fields(archivo, sep = ",", quote = "\"")), error = function(e) NA)
    # La funcion completa, con el archivo recortado en el lugar de la descarga. El numero
    # de proyectos que declara el servicio del INEGI se consulta de verdad.
    interno("memoria_borrar")("catalogo_rnm")
    funcion <- tryCatch(
      suppressMessages(suppressWarnings(testthat::with_mocked_bindings(
        catalogo_inegi(),
        inegi_descargar = function(ruta, destino = tempfile(fileext = ".csv"), ...) {
          file.copy(archivo, destino, overwrite = TRUE)
          destino
        },
        .package = "importinegi"
      ))),
      error = function(e) e
    )
    en_memoria <- !is.null(interno("memoria_obtener")("catalogo_rnm"))
    interno("memoria_borrar")("catalogo_rnm")
    emitir("c8", etiqueta, paste0("bytes=", length(parte)), paste0("lo_lee_el_lector=", aceptado), paste0("filas=", if (is.data.frame(leido)) nrow(leido) else NA),
           paste0("termina_en_salto=", utils::tail(parte, 1) == as.raw(0x0a)), paste0("ultima_fila_completa=", isTRUE(utils::tail(campos, 1) == encabezado)),
           paste0("id_como=", if (is.data.frame(leido) && "id" %in% names(leido)) class(leido$id)[1] else NA),
           paste0("lo_acepta_la_funcion=", is.data.frame(funcion)), paste0("queda_en_memoria=", en_memoria),
           paste0("error=", if (inherits(funcion, "error")) recortar(conditionMessage(funcion), 150) else ""))
  }
  probar_recorte("completo", bytes)
  for (fraccion in c(0.99, 0.9, 0.5, 0.1)) {
    probar_recorte(paste0("recortado_al_", fraccion * 100), bytes[seq_len(floor(length(bytes) * fraccion))])
  }
  saltos <- which(bytes == as.raw(0x0a))
  mitad <- saltos[which.min(abs(saltos - length(bytes) / 2))]
  probar_recorte("recortado_en_un_fin_de_linea", bytes[seq_len(mitad)])
  probar_recorte("sin_el_ultimo_byte", bytes[-length(bytes)])

  # c9 -----------------------------------------------------------------------------
  interno("memoria_borrar")("catalogo_rnm")
  uno <- llamar(catalogo_inegi, list())
  dos <- llamar(catalogo_inegi, list())
  tres <- llamar(catalogo_inegi, list(buscar = "ocupacion y empleo", year = 2020))
  emitir("c9", "tiempos", paste0("primera_llamada=", sprintf("%.2f", uno$segundos)), paste0("segunda=", sprintf("%.3f", dos$segundos)), paste0("busqueda=", sprintf("%.3f", tres$segundos)),
         paste0("memoria_kb=", round(as.numeric(utils::object.size(uno$valor)) / 1024)), paste0("iguales=", identical(uno$valor, dos$valor)),
         paste0("mensajes_primera=", recortar(paste(uno$mensajes, collapse = " // "), 120)), paste0("mensajes_segunda=", recortar(paste(dos$mensajes, collapse = " // "), 120)))
  emitir("fin", "consulta")
}

fidelidad_consulta_ejemplos <- function() {
  ejemplos_de("consulta_ejemplos", c("catalogo_inegi", "bases_importinegi"), c("^## Catalogo de proyectos estadisticos", "^## Bases de datos disponibles"), cache = "cache_consulta")
}

# consulta_detalle mira de cerca lo que dejo abierto la familia consulta:
#   d1  busquedas por siglas y por nombre de los proyectos del paquete
#   d2  el servicio JSON con ps=1 (tamano, tiempo y total), como comprobacion de
#       que el catalogo llego completo
#   d3  espacios en authoring_entity y en title
#   d4  proyectos del catalogo que corresponden a las funciones de poblacion
fidelidad_consulta_detalle <- function() {
  emitir("inicio", "consulta_detalle", R.version.string)
  catalogo <- tryCatch(suppressMessages(catalogo_inegi()), error = function(e) e)
  if (inherits(catalogo, "error")) {
    emitir("ERROR", recortar(conditionMessage(catalogo), 300))
    return(invisible(NULL))
  }
  for (termino in c("etoe", "telefonica", "geoestadistico", "marco geo", "caminos", "red nacional", "intercensal", "conteo", "censo general", "censo de poblacion", "nueva serie",
                    "nueva construccion", "ingresos y gastos", "1990", "1995", "2025 intercensal", "cngmd", "cndhf", "cpv")) {
    r <- tryCatch(suppressMessages(catalogo_inegi(buscar = termino)), error = function(e) NULL)
    emitir("d1", termino, paste0("proyectos=", if (is.null(r)) NA else nrow(r)),
           paste0("ejemplos=", if (is.null(r) || nrow(r) == 0) "" else recortar(paste(utils::head(sprintf("%s (id %d, %d-%d)", r$title, r$id, r$year_start, r$year_end), 3), collapse = " ;; "), 420)))
  }
  for (ruta in c("/rnm/index.php/api/catalog/search?ps=1", "/rnm/index.php/api/catalog/search?ps=1&page=1", "/rnm/index.php/api/catalog/search?ps=0")) {
    r <- consulta_pedir(ruta)
    texto <- if (length(r$cuerpo) > 0) consulta_texto(r$cuerpo) else ""
    contenido <- tryCatch(jsonlite::fromJSON(texto), error = function(e) NULL)
    emitir("d2", ruta, paste0("estado=", r$estado), paste0("bytes=", length(r$cuerpo)), paste0("segundos=", sprintf("%.2f", r$segundos)),
           paste0("found=", contenido$result$found), paste0("total=", contenido$result$total), paste0("filas=", if (is.data.frame(contenido$result$rows)) nrow(contenido$result$rows) else NA),
           paste0("tipo=", paste(r$cabeceras[["Content-Type"]], collapse = ",")))
  }
  autor <- catalogo$authoring_entity
  emitir("d3", "authoring_entity", paste0("con_espacio_al_inicio=", sum(grepl("^\\s", autor))), paste0("con_espacio_al_final=", sum(grepl("\\s$", autor))),
         paste0("distintos=", length(unique(autor))), paste0("distintos_sin_los_espacios=", length(unique(trimws(autor)))),
         paste0("distintos_sin_espacios_dobles=", length(unique(gsub("\\s+", " ", trimws(autor))))),
         paste0("ejemplo=[", recortar(autor[grepl("^\\s|\\s$", autor)][1], 200), "]"))
  emitir("d3", "title", paste0("con_dos_espacios=", sum(grepl("  ", catalogo$title, fixed = TRUE))),
         paste0("ejemplos=", paste(sprintf("[%s]", recortar(utils::head(catalogo$title[grepl("  ", catalogo$title, fixed = TRUE)], 2), 150)), collapse = " ;; ")))
  for (termino in c("censo de poblacion y vivienda", "conteo de poblacion", "intercensal", "censo general de poblacion")) {
    r <- tryCatch(suppressMessages(catalogo_inegi(buscar = termino)), error = function(e) NULL)
    if (!is.null(r) && nrow(r) > 0) {
      for (i in seq_len(min(nrow(r), 8))) emitir("d4", termino, r$id[i], r$title[i], paste0(r$year_start[i], "-", r$year_end[i]), r$idno[i])
    }
  }
  r <- tryCatch(suppressMessages(catalogo_inegi(buscar = "censo de poblacion y vivienda", year = 2017)), error = function(e) NULL)
  emitir("d4", "censo de poblacion y vivienda, year = 2017", paste0("proyectos=", if (is.null(r)) NA else nrow(r)), if (!is.null(r) && nrow(r) > 0) paste(r$title, collapse = " ;; ") else "")
  emitir("fin", "consulta_detalle")
}

# Familia: poblacion_nd ---------------------------------------------------------------
#
# Efecto de conservar "N/D" como texto en cpv_censo() y cpv_conteo() (regla
# general del autor, 11-dic). Por tabla: las columnas de texto que traen
# "N/D", cuantas celdas, si serian numero sin la marca y en cuantas entidades
# aparece. Filtros: "nacional" (ITER, localidades y viviendas, con el archivo
# nacional), "ageb-2010" y "ageb-2020" (las 32 entidades).
#   Rscript data-raw/fidelidad.R poblacion_nd:nacional
poblacion_nd_numero <- function(x) grepl("^-?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)$", x)
poblacion_nd_tabla <- function(d) {
  entidad <- interno("columna_clave")(d, "ent")
  texto <- names(d)[vapply(d, is.character, logical(1))]
  filas <- list()
  otras <- c("*" = 0, "N/A" = 0, "NA" = 0)
  for (columna in texto) {
    valores <- trimws(d[[columna]])
    presentes <- !is.na(valores)
    for (marca in names(otras)) {
      otras[[marca]] <- otras[[marca]] + sum(presentes & valores == marca)
    }
    nd <- presentes & valores == "N/D"
    if (!any(nd)) {
      next
    }
    resto <- valores[presentes & !nd]
    filas[[length(filas) + 1]] <- data.frame(
      columna = columna, celdas = sum(nd), seria_numero = length(resto) == 0 || all(poblacion_nd_numero(resto)),
      entidades = if (is.na(entidad)) NA_integer_ else length(unique(d[[entidad]][nd])), stringsAsFactors = FALSE
    )
  }
  list(columnas = if (length(filas) > 0) do.call(rbind, filas) else NULL, otras = otras,
       entidades = if (is.na(entidad)) NA_integer_ else length(unique(d[[entidad]])))
}
poblacion_nd_emitir <- function(etiqueta, d, r, resumen) {
  columnas <- resumen$columnas
  altitud <- if ("ALTITUD" %in% names(d)) paste0(class(d$ALTITUD)[1], ", NA=", sum(is.na(d$ALTITUD))) else "sin columna"
  emitir("nd", etiqueta, paste0("filas=", nrow(d)), paste0("columnas=", ncol(d)),
         paste0("clases=", paste(names(table(clases(d))), as.integer(table(clases(d))), sep = ":", collapse = " ")),
         paste0("entidades=", resumen$entidades),
         paste0("columnas_con_nd=", if (is.null(columnas)) 0 else nrow(columnas)),
         paste0("celdas_nd=", if (is.null(columnas)) 0 else sum(columnas$celdas)),
         paste0("serian_numero=", if (is.null(columnas)) 0 else sum(columnas$seria_numero)),
         paste0("celdas_en_esas=", if (is.null(columnas)) 0 else sum(columnas$celdas[columnas$seria_numero])),
         paste0("otras_marcas=", paste(names(resumen$otras), resumen$otras, sep = ":", collapse = " ")),
         paste0("altitud=", altitud),
         paste0("avisos=", recortar(paste(r$avisos, collapse = " // "), 400)))
  if (!is.null(columnas)) {
    partes <- sprintf("%s:%d:%s:%s", columnas$columna, columnas$celdas, ifelse(columnas$seria_numero, "num", "txt"), columnas$entidades)
    for (inicio in seq(1, length(partes), by = 60)) {
      emitir("nd_col", etiqueta, paste(partes[inicio:min(inicio + 59, length(partes))], collapse = " "))
    }
  }
}
fidelidad_poblacion_nd <- function() {
  emitir("inicio", "poblacion_nd", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_nd"))
  pedido <- if (is.na(filtro)) "nacional" else filtro
  if (pedido == "nacional") {
    combinaciones <- list(
      list("cpv_censo", 1990, "iter"), list("cpv_censo", 2000, "iter"), list("cpv_censo", 2010, "iter"), list("cpv_censo", 2020, "iter"),
      list("cpv_conteo", 1995, "iter"), list("cpv_conteo", 2005, "iter"), list("cpv_conteo", 2005, "viviendas"),
      list("cpv_censo", 2010, "localidades"), list("cpv_censo", 2020, "localidades")
    )
    for (combinacion in combinaciones) {
      argumentos <- list(year = combinacion[[2]], base = combinacion[[3]], estado = "nacional")
      if (combinacion[[3]] == "iter") {
        argumentos$nivel <- "todos"
      }
      etiqueta <- paste(combinacion[[1]], combinacion[[2]], combinacion[[3]])
      r <- llamar(get(combinacion[[1]]), argumentos)
      if (inherits(r$valor, "error")) {
        emitir("nd", etiqueta, "ERROR", recortar(conditionMessage(r$valor), 300))
        next
      }
      poblacion_nd_emitir(etiqueta, r$valor, r, poblacion_nd_tabla(r$valor))
      rm(r)
      gc()
    }
  } else {
    year <- as.integer(sub("^ageb-", "", pedido))
    acumulado <- list()
    for (clave in sprintf("%02d", 1:32)) {
      etiqueta <- paste("cpv_censo", year, "ageb", clave)
      r <- llamar(cpv_censo, list(year = year, base = "ageb", estado = clave, nivel = "todos"))
      if (inherits(r$valor, "error")) {
        emitir("nd", etiqueta, "ERROR", recortar(conditionMessage(r$valor), 300))
        next
      }
      resumen <- poblacion_nd_tabla(r$valor)
      poblacion_nd_emitir(etiqueta, r$valor, r, resumen)
      if (!is.null(resumen$columnas)) {
        acumulado[[clave]] <- cbind(entidad = clave, resumen$columnas, stringsAsFactors = FALSE)
      }
      rm(r)
      gc()
    }
    if (length(acumulado) > 0) {
      todo <- do.call(rbind, acumulado)
      por_columna <- split(todo, todo$columna)
      partes <- vapply(por_columna, function(x) sprintf("%s:%d:%s:%d", x$columna[1], sum(x$celdas), if (all(x$seria_numero)) "num" else "txt", nrow(x)), character(1))
      emitir("nd_resumen", pedido, paste0("columnas_con_nd=", length(partes)), paste0("celdas_nd=", sum(todo$celdas)),
             paste0("serian_numero=", sum(vapply(por_columna, function(x) all(x$seria_numero), logical(1)))),
             paste0("entidades_con_nd=", length(unique(todo$entidad))))
      for (inicio in seq(1, length(partes), by = 60)) {
        emitir("nd_resumen_col", pedido, paste(partes[inicio:min(inicio + 59, length(partes))], collapse = " "))
      }
    } else {
      emitir("nd_resumen", pedido, "columnas_con_nd=0")
    }
  }
  emitir("fin", "poblacion_nd")
}

# Forma de los archivos de Poblacion ----------------------------------------------
# Para escribir las muestras de las pruebas sin red (data-raw/muestras_censo.R) con
# la forma real: entradas del zip, codificacion, fin de linea, encabezado y dos
# filas de cada tabla. Filtro: "<programa>-<año>-<base>-<clave>", separados por comas.

fidelidad_poblacion_forma <- function() {
  emitir("inicio", "poblacion_forma", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_forma"))
  pedidos <- if (is.na(filtro)) "censo-2020-ageb-06,censo-2020-muestra-06,censo-2020-localidades-06,censo-2020-localidades-00" else filtro
  for (pedido in strsplit(pedidos, ",", fixed = TRUE)[[1]]) {
    partes <- strsplit(pedido, "-", fixed = TRUE)[[1]]
    r <- tryCatch({
      archivos <- interno("poblacion_archivos")(partes[1], as.integer(partes[2]), partes[3])
      fila <- archivos[archivos$clave == partes[4], ]
      emitir("forma_zip", pedido, basename(fila$url), fila$formato, paste0("bytes=", fila$bytes))
      zip <- suppressMessages(interno("inegi_descargar")(fila$url))
      entradas <- utils::unzip(zip, list = TRUE)
      emitir("forma_entradas", pedido, paste0("n=", nrow(entradas)), paste(sprintf("%s (%s)", entradas$Name, entradas$Length), collapse = " ; "))
      carpeta <- tempfile("forma")
      dir.create(carpeta)
      tablas <- entradas$Name[grepl("[.](csv|txt)$", entradas$Name, ignore.case = TRUE)]
      for (nombre in utils::head(tablas, 8)) {
        utils::unzip(zip, files = nombre, exdir = carpeta, junkpaths = TRUE)
        archivo <- file.path(carpeta, basename(nombre))
        crudo <- readBin(archivo, "raw", n = 200000)
        bom <- length(crudo) >= 3 && identical(crudo[1:3], as.raw(c(0xef, 0xbb, 0xbf)))
        texto <- rawToChar(crudo[crudo != as.raw(0)])
        lineas <- strsplit(texto, "\n", fixed = TRUE)[[1]]
        crlf <- grepl("\r$", lineas[1])
        lineas <- sub("\r$", "", lineas)
        alto <- sum(crudo >= as.raw(0x80))
        emitir("forma_tabla", pedido, nombre, paste0("bom=", bom), paste0("crlf=", crlf), paste0("utf8_valido=", validUTF8(texto)),
               paste0("bytes_altos=", alto), paste0("campos=", length(strsplit(lineas[1], ",", fixed = TRUE)[[1]])),
               paste0("comillas_en_encabezado=", grepl("\"", lineas[1], fixed = TRUE)), paste0("lineas_leidas=", length(lineas)))
        encabezado <- lineas[1]
        for (inicio in seq(1, nchar(encabezado), by = 2400)) {
          emitir("forma_encabezado", pedido, basename(nombre), inicio, substr(encabezado, inicio, inicio + 2399))
        }
        for (k in 2:4) {
          if (k <= length(lineas)) emitir("forma_fila", pedido, basename(nombre), k - 1, substr(lineas[k], 1, 2400))
        }
        con_acento <- grep("[^\x01-\x7f]", lineas, useBytes = TRUE, value = TRUE)
        if (length(con_acento) > 0) emitir("forma_acento", pedido, basename(nombre), substr(con_acento[1], 1, 300))
        unlink(archivo)
      }
      NULL
    }, error = function(e) emitir("forma_error", pedido, recortar(conditionMessage(e), 400)))
  }
  emitir("fin", "poblacion_forma")
}

# Texto de cualquier base -----------------------------------------------------------
#
# Lee las bases del registro y escribe los textos que siguen dañados despues de
# leerlos (danados_de()), con los catalogos y los diccionarios de los censos de
# gobierno. Una linea por tabla o por tema (bloque "tx"). Despues de dos puntos se
# indican las funciones y, si se quiere, la edicion:
#
#   Rscript data-raw/fidelidad.R texto:cngmd-2025,sig_rnc
#
# Se corre con las ediciones que se agregan al registro, antes de publicarlo. Una
# base por entidad se lee con la que la funcion descarga por omision. De la ENASEM solo
# dice cuantos textos siguen dañados, y no cuales: sus datos no se escriben en un registro
# publico (ver tests/testthat/test-en-vivo-enasem.R).
texto_sin_ejemplos <- "enasem"

# Llamadas que leen una fila de bases_importinegi(), como listas de argumentos.
texto_pedidos <- function(fila) {
  tablas <- if (is.na(fila$tablas)) NULL else strsplit(fila$tablas, ", ", fixed = TRUE)[[1]]
  familia <- sub("_.*$", "", fila$proyecto)
  base <- switch(
    familia,
    cpv = list(fila$year, fila$base),
    enoe = list(fila$year, fila$base),
    etoe = list(fila$year, fila$base),
    enut = list(fila$year, base = fila$base),
    enadid = list(fila$year),
    endutih = list(fila$year),
    enasem = list(fila$year),
    enif = list(fila$year),
    ca = list(fila$year),
    ena = list(fila$year),
    enaproce = list(fila$year, fila$base),
    ce = list(fila$year, scian = as.integer(fila$base)),
    denue = list(fila$year, fila$base),
    enigh = list(fila$year),
    sig = list(fila$year),
    list(fila$year, fila$modulo, tema = fila$base)
  )
  if (fila$proyecto == "sig_mg") {
    varias <- interno("marcogeo_ediciones")()
    varias <- varias$version[varias$year == fila$year & nzchar(varias$version)]
    base <- c(base, if (length(varias) > 0) list(version = fila$base))
  }
  if (familia %in% c("cngmd", "cnge", "cngspspe", "cngf", "cnije", "cndhf", "cndhe", "cntaippdpe", "cntaippdpf")) {
    return(list(base, c(base, list(tabla = "catalogos")), c(base, list(tabla = "diccionario"))))
  }
  # Las tablas del Censo Agropecuario, de la ENA y de la ENAPROCE estan en su indice
  if (familia %in% c("ca", "ena", "enaproce")) {
    tablas <- do.call(interno(familia), c(base, list(tabla = "indice")))$TABLA
  }
  # Una base de una sola tabla, o de una sola capa, no la nombra
  if (is.null(tablas)) {
    return(list(base))
  }
  lapply(tablas, function(tabla) c(base, stats::setNames(list(tabla), if (familia == "sig") "capa" else "tabla")))
}

fidelidad_texto <- function() {
  emitir("inicio", "texto", R.version.string, paste0("filtro=", filtro))
  options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(tempdir(), "cache_texto"))
  bases <- suppressMessages(interno("bases_importinegi")())
  if (!is.na(filtro)) {
    pedidas <- strsplit(filtro, ",", fixed = TRUE)[[1]]
    bases <- bases[bases$proyecto %in% pedidas | paste(bases$proyecto, bases$year, sep = "-") %in% pedidas, ]
  }
  total <- c(lecturas = 0, errores = 0, textos = 0, con_acento = 0, danados = 0)
  for (i in seq_len(nrow(bases))) {
    fila <- bases[i, ]
    for (argumentos in texto_pedidos(fila)) {
      resultado <- llamar(interno(fila$proyecto), argumentos)
      llamada <- texto_llamada(fila$proyecto, argumentos)
      sin_tabla <- inherits(resultado$valor, "error") &&
        grepl("no incluye cat\u00e1logos|no es una tabla|no incluye", conditionMessage(resultado$valor))
      if (inherits(resultado$valor, "error")) {
        total[["errores"]] <- total[["errores"]] + !sin_tabla
        emitir("tx", llamada, if (sin_tabla) "no existe" else "ERROR", recortar(conditionMessage(resultado$valor), 200))
        next
      }
      textos <- textos_de(resultado$valor)
      danados <- danados_de(textos)
      con_acento <- sum(grepl("[^ -~]", textos))
      total <- total + c(1, 0, length(textos), con_acento, length(danados))
      emitir("tx", llamada, paste0("textos=", length(textos)), paste0("con_acento=", con_acento), paste0("danados=", length(danados)),
             if (fila$proyecto %in% texto_sin_ejemplos) "" else recortar(paste(utils::head(danados, 8), collapse = " ; "), 700))
      rm(resultado)
      invisible(gc())
    }
    unlink(getOption("importinegi.cache_dir"), recursive = TRUE)
  }
  emitir("tx_total", paste(names(total), total, sep = "=", collapse = " "))
  emitir("fin", "texto")
}

# Ejecucion -----------------------------------------------------------------------

familias <- list(poblacion_ejemplos = fidelidad_poblacion_ejemplos, gobierno_ejemplos = fidelidad_gobierno_ejemplos,
                 poblacion = fidelidad_poblacion, poblacion_detalle = fidelidad_poblacion_detalle,
                 poblacion_barrido = fidelidad_poblacion_barrido, poblacion_llaves = fidelidad_poblacion_llaves,
                 poblacion_detalle2 = fidelidad_poblacion_detalle2,
                 poblacion_correcciones = fidelidad_poblacion_correcciones,
                 poblacion_muestra2020 = fidelidad_poblacion_muestra2020,
                 gobierno = fidelidad_gobierno, gobierno_detalle = fidelidad_gobierno_detalle,
                 gobierno_detalle2 = fidelidad_gobierno_detalle2,
                 gobierno_detalle3 = fidelidad_gobierno_detalle3,
                 gobierno_columnas = fidelidad_gobierno_columnas,
                 gobierno_explora = fidelidad_gobierno_explora,
                 gobierno_correcciones = fidelidad_gobierno_correcciones,
                 ce_ejemplos = fidelidad_ce_ejemplos, denue_ejemplos = fidelidad_denue_ejemplos,
                 enigh = fidelidad_enigh, enigh_ejemplos = fidelidad_enigh_ejemplos,
                 enigh_detalle = fidelidad_enigh_detalle,
                 ocupacion = fidelidad_ocupacion, ocupacion_ejemplos = fidelidad_ocupacion_ejemplos,
                 ocupacion_detalle = fidelidad_ocupacion_detalle,
                 mapas = fidelidad_mapas, mapas_ejemplos = fidelidad_mapas_ejemplos,
                 mapas_detalle = fidelidad_mapas_detalle,
                 consulta = fidelidad_consulta, consulta_ejemplos = fidelidad_consulta_ejemplos,
                 consulta_detalle = fidelidad_consulta_detalle, poblacion_nd = fidelidad_poblacion_nd,
                 poblacion_forma = fidelidad_poblacion_forma, texto = fidelidad_texto)
if (!familia %in% names(familias)) {
  stop("Familia desconocida: ", familia, ". Familias: ", paste(names(familias), collapse = ", "), ".")
}
if (en_local) {
  # Para probar el script sin red: los servidores locales de las pruebas
  sys.source(file.path("tests", "testthat", "helper-muestras.R"), envir = globalenv())
  censo_local(globalenv())
}
tryCatch(familias[[familia]](), error = function(e) emitir("ERROR FATAL", recortar(conditionMessage(e), 500)))

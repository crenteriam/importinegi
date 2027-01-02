# Genera los datos de la Encuesta Nacional sobre Productividad y Competitividad de las Micro, Pequeñas y
# Medianas Empresas (ENAPROCE) que usa enaproce(), con los archivos del INEGI.
#
# Uso, desde la carpeta raiz del paquete, en una sesion en UTF-8:
#
#   Rscript data-raw/enaproce.R 2018
#   Rscript data-raw/armar.R
#
# Admite varias ediciones: Rscript data-raw/enaproce.R 2015 2018. Para una nueva hay que anotarla
# antes en data-raw/proyectos.csv y correr data-raw/registro.R, que agrega sus archivos a
# data-raw/registro_inegi.csv.
#
# Requiere el paquete readxl y conexion a internet con acceso a https://www.inegi.org.mx. De cada base,
# el INEGI publica dos libros de Excel con las mismas cifras: uno trae su precision y el otro no. El
# script descarga los dos juegos de cada edicion (18 MB en 2015 y 41 MB en 2018) y tarda unos diez
# minutos por edicion: por eso no corre en registro-inegi.yaml. Rehace las filas de la edicion en
# tres archivos, cuyas columnas se explican en R/enaproce.R:
#
#   enaproce_bases.csv         Las bases, con el libro que trae la precision.
#   enaproce_cuadros.csv       Los cuadros, con lo que dicen la hoja "Índice" y la del cuadro.
#   enaproce_correcciones.csv  Las cifras que no son las mismas en los dos libros.
#
# Que se rehace y que no:
#
#   - De las bases se conserva lo que se escribio a mano: `grupo`, `titulo` y `aviso`. Una edicion
#     nueva toma los de la anterior, y el script pide revisarlos.
#   - Las correcciones ponen la cifra del libro sin la precision. En una nueva hay que revisar cual de
#     las dos es la correcta y escribir en `trae` de que son las que trae el otro libro.
#   - Los sectores estrategicos se anotan a mano en enaproce_sectores.csv.
#
# El script lee todos los cuadros de todos los libros con las funciones del paquete. Se detiene, sin
# escribir nada, si alguno no tiene la forma que esperan, si trae un sector que no esta anotado o si
# una cifra nacional no es la misma en los dos libros, que es algo que enaproce() no corrige. Al
# final dice lo que la funcion trata aparte: las claves que son otra variable en otra base
# (enaproce_avisar_datos()) y los cuadros con indicadores de precision que no son los de su cifra
# (enaproce_revisar()).

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/enaproce_bases.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  stop("Esta sesion de R no trabaja en UTF-8 (", Sys.getlocale("LC_CTYPE"), "). Ejecuta el script con LC_ALL=C.UTF-8.")
}
years <- suppressWarnings(as.integer(commandArgs(trailingOnly = TRUE)))
if (length(years) == 0 || anyNA(years)) {
  stop("Indica la edicion o las ediciones: Rscript data-raw/enaproce.R 2018")
}
if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")
normalizar <- interna("normalizar_texto")
leer_hoja <- interna("leer_hoja_xlsx")

leer <- function(nombre) {
  utils::read.csv(
    file.path("data-raw", paste0(nombre, ".csv")), encoding = "UTF-8", colClasses = "character",
    na.strings = character(), stringsAsFactors = FALSE
  )
}
# Lo que detiene el script y lo que hay que revisar a mano
problemas <- por_revisar <- character()
anotar_problema <- function(...) problemas <<- c(problemas, paste0(...))
anotar_revision <- function(...) por_revisar <<- c(por_revisar, paste0(...))
un_espacio <- function(x) trimws(gsub("[[:space:]\u00a0]+", " ", x))
con_mayuscula <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
# Un numero con las cifras necesarias para que sea el mismo al leerlo, sin notacion cientifica
en_texto <- function(x) {
  vapply(x, function(uno) {
    for (cifras in 15:17) {
      texto <- format(uno, digits = cifras, scientific = FALSE, trim = TRUE)
      if (as.numeric(texto) == uno) break
    }
    texto
  }, character(1), USE.NAMES = FALSE)
}

carpeta <- tempfile("enaproce_")
dir.create(carpeta)
descargar <- function(url) {
  destino <- file.path(carpeta, basename(url))
  if (!file.exists(destino)) {
    interna("inegi_descargar")(url, destino = destino, silencioso = TRUE, cache = FALSE)
  }
  destino
}

# Lo que publica el INEGI ---------------------------------------------------------------

# Los dos libros de cada base, que se reconocen por su titulo en el listado: "Tabulados básicos con
# indicadores de precisión estadística|Empresas grandes" y "Tabulados básicos|Empresas grandes (total
# nacional)".
listar_libros <- function(year) {
  lista <- archivos[archivos$proyecto == "enaproce" & archivos$edicion == year, ]
  titulo <- normalizar(lista$titulo)
  formas <- c(
    entidad = "por entidad federativa", grandes = "empresas grandes", tamano = "empresas por tamano",
    sector = "empresas por sector", micro = "microempresas"
  )
  lista$base <- names(formas)[apply(vapply(formas, grepl, logical(nrow(lista)), x = titulo), 1, function(x) which(x)[1])]
  lista$precision <- grepl("indicadores de precision", titulo)
  lista$direccion <- paste0("/contenidos", lista$ruta, lista$sufijo)
  lista
}

# Descarga el libro de una base. En "entidad" son varios, en un zip, y el numero de cada una esta al
# final de su nombre. Devuelve las rutas con la clave de la entidad por nombre, o "" en las demas.
abrir_libros <- function(lista, base, precision) {
  suyo <- lista[lista$base %in% base & lista$precision == precision, ]
  if (nrow(suyo) != 1) {
    stop(
      "El listado de ", lista$edicion[1], " tiene ", nrow(suyo), " archivos de la base \"", base, "\" ",
      if (precision) "con" else "sin", " la precision, y se espera uno.", call. = FALSE
    )
  }
  archivo <- descargar(suyo$direccion)
  if (base != "entidad") {
    return(stats::setNames(archivo, ""))
  }
  destino <- file.path(carpeta, sub("[.]zip$", "", basename(archivo)))
  libros <- utils::unzip(archivo, exdir = destino)
  claves <- sub("^.*([0-9]{2})[.]xlsx$", "\\1", libros)
  esperadas <- setdiff(interna("inegi_estados")()$clave, "00")
  if (!setequal(claves, esperadas)) {
    anotar_problema("El archivo ", basename(archivo), " no trae un libro por entidad")
  }
  stats::setNames(libros, claves)[intersect(esperadas, claves)]
}

# Cuadros -----------------------------------------------------------------------------------

# Un titulo termina con los años de sus datos ("Capacitacion. 2013 y 2014"). Si son parte de una fecha
# ("al 31 de diciembre de 2017"), el titulo la conserva.
partir_titulo <- function(titulo) {
  final <- paste0(
    "[.,]? *(al 31 de diciembre de )?((19|20)[0-9]{2}( *(y|o|a|-) *(19|20)[0-9]{2})?)( y primer a\u00f1o de existencia)?$"
  )
  tiene <- grepl(final, titulo)
  fecha <- grepl("al 31 de diciembre de [0-9]{4}$", titulo)
  anios <- ifelse(tiene, sub(paste0("^.*?", final), "\\2", titulo, perl = TRUE), "")
  data.frame(
    titulo = ifelse(tiene & !fecha, sub(final, "", titulo), titulo),
    anios = gsub(" *(y|o|a|-) *", "-", anios), stringsAsFactors = FALSE
  )
}

# Cuadros de un libro: el titulo, el tema y los años estan en la hoja "Índice", donde un renglon sin
# numero de hoja es el titulo de un tema ("III. CAPACITACIÓN"). El titulo va sin la clasificacion de los
# renglones ("por tamaño de empresa"), que es de cada base, y con la unidad de medida, que dice arriba la
# hoja del cuadro.
listar_cuadros <- function(archivo, year, grupo) {
  hojas <- readxl::excel_sheets(archivo)
  es_indice <- normalizar(hojas) == "indice"
  indice <- leer_hoja(archivo, hojas[es_indice][1])
  textos <- un_espacio(indice[, 1])
  numero <- un_espacio(indice[, 2])
  # Excel guarda 4.1 como 4.0999999999999996
  es_numero <- !is.na(suppressWarnings(as.numeric(numero)))
  numero[es_numero] <- formatC(as.numeric(numero[es_numero]), digits = 15, format = "g", width = 1)
  # Un tema con el numero de uno anterior esta fuera de lugar
  romano <- "^([IVX]+)[.] *(.*)$"
  orden <- rep(NA_integer_, length(textos))
  es_tema <- is.na(numero) & grepl(romano, textos)
  orden[es_tema] <- as.integer(utils::as.roman(sub(romano, "\\1", textos[es_tema])))
  es_tema <- es_tema & orden > c(0, cummax(ifelse(is.na(orden), 0L, orden))[-length(orden)])
  temas <- con_mayuscula(tolower(sub(romano, "\\2", textos[es_tema])))
  es_cuadro <- !is.na(numero) & !is.na(textos) & cumsum(es_tema) > 0

  titulos <- sub("^Indicadores de precisi\u00f3n *", "", textos[es_cuadro])
  titulos <- sub(
    " *por (tama\u00f1o de empresa|gran sector|sectores estrat\u00e9gicos)(?![[:alnum:]])", "", titulos, perl = TRUE
  )
  cuadros <- data.frame(
    year = as.character(year), grupo = grupo, tabla = numero[es_cuadro], partir_titulo(titulos),
    tema = temas[cumsum(es_tema)[es_cuadro]], stringsAsFactors = FALSE
  )
  if (!identical(cuadros$tabla, hojas[!es_indice])) {
    anotar_problema("El indice de ", basename(archivo), " no lista las mismas hojas que tiene el libro")
  }
  sin_anio <- !nzchar(cuadros$anios)
  if (any(sin_anio)) {
    anotar_revision("El titulo no dice los a\u00f1os de los cuadros de ", year, ": ", paste(cuadros$tabla[sin_anio], collapse = ", "))
  }
  unidades <- vapply(cuadros$tabla, function(tabla) {
    arriba <- un_espacio(leer_hoja(archivo, tabla)[1:8, 1])
    arriba <- arriba[grepl("^(personas y )?((miles|millones) de )?pesos( por persona)?$|^porcentaje$", normalizar(arriba))]
    if (length(arriba) > 0) paste0(" (", tolower(arriba[1]), ")") else ""
  }, character(1))
  cuadros$titulo <- paste0(cuadros$titulo, unidades)
  cuadros[c("year", "grupo", "tabla", "titulo", "tema", "anios")]
}

# Lectura de los dos libros --------------------------------------------------------------------

# Las cifras de un cuadro en el libro sin la precision, en el orden de las que da enaproce_leer(). Cada
# variable ocupa una columna, la que dice su clave: "D_17" es la D.
leer_sin_precision <- function(archivo, tabla, leido) {
  hoja <- leer_hoja(archivo, tabla)
  con_cifra <- hoja[, 3] %in% c("*", "NA") | !is.na(suppressWarnings(as.numeric(hoja[, 3])))
  renglones <- ifelse(con_cifra, normalizar(hoja[, 1]), NA)
  letras <- c(LETTERS, paste0("A", LETTERS))
  hoja[cbind(
    match(normalizar(leido$etiquetas), renglones), match(sub("_.*$", "", leido$datos$VARIABLE), letras)
  )]
}

# Lee un cuadro en los dos libros de una base y compara sus cifras. Devuelve las que son distintas, la
# descripcion y el año de cada variable, y si sus indicadores de precision son los suyos.
revisar_cuadro <- function(base, clave, con, sin, cuadro) {
  donde <- paste0(
    "La tabla ", cuadro$tabla, " de la base \"", base, "\" de ", cuadro$year, if (nzchar(clave)) paste0(" (", clave, ")")
  )
  tryCatch({
    leido <- interna("enaproce_leer")(leer_hoja(con, cuadro$tabla), cuadro)
    datos <- if (base == "entidad") interna("enaproce_poner_entidad")(leido, clave) else leido$datos
    otra <- leer_sin_precision(sin, cuadro$tabla, leido)
    correcto <- suppressWarnings(as.numeric(otra))
    igual <- (abs(datos$VALOR - correcto) <= 1e-4 * pmax(1, abs(correcto))) %in% TRUE |
      (is.na(datos$VALOR) & otra %in% c("*", "NA"))
    if (any(!igual & (is.na(datos$VALOR) | is.na(correcto)))) {
      anotar_problema(donde, " trae un dato reservado solo en uno de los dos libros")
    } else if (any(!igual) && base != "entidad") {
      anotar_problema(donde, " trae ", sum(!igual), " cifras que no son las del otro libro")
    }
    revisado <- interna("enaproce_revisar")(datos[igual, , drop = FALSE])
    distintas <- if (any(!igual) && base == "entidad") {
      # Por renglon y, en cada uno, por variable
      cuales <- which(!igual)
      cuales <- cuales[order(match(datos$ID_SECTOR[cuales], sectores$clave), datos$VARIABLE[cuales])]
      data.frame(
        year = cuadro$year, entidad = clave, tabla = cuadro$tabla, variable = datos$VARIABLE[cuales],
        sector = datos$ID_SECTOR[cuales], publicado = en_texto(datos$VALOR[cuales]),
        correcto = en_texto(correcto[cuales]), stringsAsFactors = FALSE
      )
    }
    list(
      distintas = distintas,
      descripcion = tapply(paste(datos$DESCRIPCION, datos$ANIO), datos$VARIABLE, `[`, 1),
      aparte = if (revisado$ajenos > 0 || length(revisado$escala) > 0) donde
    )
  }, error = function(e) {
    anotar_problema(donde, " no se puede leer: ", conditionMessage(e))
    NULL
  })
}

# Una edicion -------------------------------------------------------------------------------------

anteriores <- lapply(
  c(bases = "enaproce_bases", cuadros = "enaproce_cuadros", correcciones = "enaproce_correcciones"), leer
)
sectores <- leer("enaproce_sectores")
archivos <- leer("registro_inegi")

rehacer <- function(year) {
  lista <- listar_libros(year)
  if (nrow(lista) == 0) {
    stop("data-raw/registro_inegi.csv no tiene los archivos de la ENAPROCE de ", year, ".")
  }
  bases <- anteriores$bases[anteriores$bases$year == year, ]
  if (nrow(bases) == 0) {
    otra <- max(as.integer(anteriores$bases$year))
    bases <- anteriores$bases[anteriores$bases$year == otra, ]
    bases$year <- as.character(year)
    anotar_revision("La edicion de ", year, " toma `grupo`, `titulo` y `aviso` de las bases de ", otra)
  }
  bases <- bases[bases$base %in% lista$base, ]
  bases$archivo <- basename(lista$direccion[lista$precision][match(bases$base, lista$base[lista$precision])])

  # Los titulos de los cuadros salen del libro que no clasifica las empresas
  indices <- c(micro = "micro", mipymes = "grandes")
  cuadros <- do.call(rbind, lapply(intersect(names(indices), bases$grupo), function(grupo) {
    listar_cuadros(abrir_libros(lista, indices[[grupo]], TRUE), year, grupo)
  }))
  rownames(cuadros) <- NULL

  distintas <- descripciones <- aparte <- list()
  for (base in bases$base) {
    message("  Leyendo la base \"", base, "\" ...")
    con <- abrir_libros(lista, base, TRUE)
    sin <- abrir_libros(lista, base, FALSE)
    propios <- cuadros[cuadros$grupo == bases$grupo[bases$base == base], ]
    for (i in seq_along(con)) {
      for (j in seq_len(nrow(propios))) {
        clave <- names(con)[i]
        leido <- revisar_cuadro(base, clave, con[[i]], sin[[match(clave, names(sin))]], propios[j, ])
        distintas <- c(distintas, list(leido$distintas))
        aparte <- c(aparte, leido$aparte)
        descripciones <- c(descripciones, if (!is.null(leido)) {
          list(data.frame(
            grupo = propios$grupo[j], tabla = propios$tabla[j], variable = names(leido$descripcion),
            descripcion = normalizar(unname(leido$descripcion)), stringsAsFactors = FALSE
          ))
        })
      }
    }
  }

  # Lo que la funcion trata aparte
  descripciones <- unique(do.call(rbind, descripciones)[c("grupo", "tabla", "variable", "descripcion")])
  cambian <- descripciones[duplicated(descripciones[c("grupo", "variable")]), ]
  if (!is.null(cambian) && nrow(cambian) > 0) {
    anotar_revision(
      "En ", year, ", estas claves son otra variable en otra base: ", paste(unique(cambian$variable), collapse = ", "),
      " (tablas ", paste(unique(cambian$tabla), collapse = ", "), ")"
    )
  }
  for (cual in unlist(aparte)) {
    anotar_revision(cual, " trae indicadores de precision que no son los de su cifra")
  }

  correcciones <- do.call(rbind, distintas)
  if (is.null(correcciones)) {
    correcciones <- anteriores$correcciones[0, ]
  }
  escritas <- anteriores$correcciones
  cual <- match(
    paste(correcciones$year, correcciones$entidad, correcciones$tabla),
    paste(escritas$year, escritas$entidad, escritas$tabla)
  )
  correcciones$trae <- ifelse(is.na(cual), "", escritas$trae[cual])
  if (anyNA(cual)) {
    anotar_revision(
      "Falta decir en `trae`, en enaproce_correcciones.csv, de que son las cifras de: ",
      paste(unique(paste("tabla", correcciones$tabla, "de", correcciones$entidad)[is.na(cual)]), collapse = ", ")
    )
  }
  list(bases = bases, cuadros = cuadros, correcciones = correcciones)
}

nuevas <- lapply(years, function(year) {
  message("Encuesta Nacional sobre Productividad y Competitividad ", year)
  rehacer(year)
})
if (length(problemas) > 0) {
  message("\nNo se modificaron los datos de la ENAPROCE:")
  message(paste0("  ", utils::head(problemas, 30), collapse = "\n"))
  if (length(problemas) > 30) {
    message("  ... y ", length(problemas) - 30, " mas")
  }
  quit(status = 1)
}

# Escritura ---------------------------------------------------------------------------------------

for (i in seq_along(years)) {
  message("\nENAPROCE de ", years[i], ":")
  for (cual in names(anteriores)) {
    antes <- anteriores[[cual]]
    ahora <- as.data.frame(lapply(nuevas[[i]][[cual]][names(antes)], as.character), stringsAsFactors = FALSE)
    tabla <- rbind(antes[antes$year != years[i], ], ahora)
    # Una edicion no cambia el lugar de las demas
    tabla <- tabla[order(as.integer(tabla$year), method = "radix"), ]
    utils::write.csv(
      tabla, file.path("data-raw", paste0("enaproce_", cual, ".csv")), row.names = FALSE, fileEncoding = "UTF-8", na = ""
    )
    anteriores[[cual]] <- tabla
    como <- function(x) do.call(paste, c(unname(x), sep = "|"))
    viejas <- como(antes[antes$year == years[i], ])
    message(
      "  enaproce_", cual, ".csv: ", nrow(ahora), " filas (", length(setdiff(como(ahora), viejas)),
      " nuevas o distintas, ", length(setdiff(viejas, como(ahora))), " que ya no estan)"
    )
  }
}
if (length(por_revisar) > 0) {
  message("\nPor revisar:")
  message(paste0("  ", por_revisar, collapse = "\n"))
}
message("\nFalta armar el registro: Rscript data-raw/armar.R")

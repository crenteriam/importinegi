# Genera los datos de la Encuesta Nacional Agropecuaria (ENA) que usa ena(), con los archivos del
# INEGI.
#
# Uso, desde la carpeta raiz del paquete, en una sesion en UTF-8:
#
#   Rscript data-raw/ena.R 2025
#   Rscript data-raw/armar.R
#
# Admite varias ediciones: Rscript data-raw/ena.R 2012 2014 2017 2019 2025. Para una nueva hay que
# anotarla antes en data-raw/proyectos.csv y correr data-raw/registro.R, que agrega su zip a
# data-raw/registro_inegi.csv.
#
# Requiere el paquete readxl y conexion a internet con acceso a https://www.inegi.org.mx. Descarga
# el zip de datos abiertos y todos los tabulados de cada edicion (671 en las cinco, 27 MB): por eso
# no corre en registro-inegi.yaml. Rehace las filas de la edicion en cuatro archivos:
#
#   ena_tablas.csv        Las tablas. Cada columna se explica junto a ena_tablas(), en R/ena.R.
#   ena_correcciones.csv  Las celdas que estan mal en el CSV, con lo que dice el tabulado.
#   ena_solo_excel.csv    Los tabulados que no estan en el CSV.
#   ena_notas.csv         Las notas al pie de los tabulados.
#
# Que se rehace y que no:
#
#   - Lo que se decidio a mano se conserva: que filas son de cada tabla (`filtro`), donde esta cada
#     cifra en el tabulado (`celdas`) y los textos de los mensajes (`correccion`, `aviso` y
#     `aviso_en`). En 2012 y 2014, ademas, el titulo y el tema de las tablas y las notas, que salen
#     de los metadatos del zip: esas dos ediciones no traen la clave de sus tabulados.
#   - Las correcciones salen de comparar cada cifra del CSV con la de su tabulado. En 2012 y 2014 las
#     variables tienen claves que el tabulado no trae, y el script dice cuales estan mal y en que
#     celda esta la cifra correcta (errores_2012() y errores_2014()).
#   - Una edicion que no esta en ena_tablas.csv se lee con la forma de la de 2025. El script propone
#     el filtro de cada tabla, con las variables cuyas cifras estan en su tabulado, y dice que hay que
#     revisar. Lo que se corrija en ena_tablas.csv se conserva al correrlo otra vez. Los tabulados que
#     no estan en el CSV se anotan a mano si ena() debe leerlos, como "gan02b" de 2025.
#
# El script se detiene, sin escribir nada, si una tabla ya anotada no trae las cifras de su tabulado.

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/ena_tablas.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  stop("Esta sesion de R no trabaja en UTF-8 (", Sys.getlocale("LC_CTYPE"), "). Ejecuta el script con LC_ALL=C.UTF-8.")
}
years <- suppressWarnings(as.integer(commandArgs(trailingOnly = TRUE)))
if (length(years) == 0 || anyNA(years)) {
  stop("Indica la edicion o las ediciones: Rscript data-raw/ena.R 2025")
}
if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")

leer <- function(nombre) {
  utils::read.csv(
    file.path("data-raw", paste0(nombre, ".csv")), encoding = "UTF-8", colClasses = "character",
    na.strings = character(), stringsAsFactors = FALSE
  )
}
# Lo que detiene el script y, en las tablas que propone, lo que hay que revisar a mano
problemas <- por_revisar <- character()
es_nueva <- FALSE
anotar <- function(...) {
  if (es_nueva) por_revisar <<- c(por_revisar, paste0(...)) else problemas <<- c(problemas, paste0(...))
}
un_espacio <- function(x) trimws(gsub("[[:space:]\u00a0]+", " ", x))
numeros <- function(x) suppressWarnings(as.numeric(x))
# Un numero con las cifras necesarias para que sea el mismo al leerlo, sin notacion cientifica
en_texto <- function(x) {
  vapply(x, function(uno) {
    if (is.na(uno)) {
      return("")
    }
    for (cifras in 15:17) {
      texto <- format(uno, digits = cifras, scientific = FALSE, trim = TRUE)
      if (as.numeric(texto) == uno) break
    }
    texto
  }, character(1), USE.NAMES = FALSE)
}

carpeta <- tempfile("ena_")
dir.create(carpeta)
descargar <- function(url) {
  destino <- file.path(carpeta, basename(url))
  if (!file.exists(destino)) {
    interna("inegi_descargar")(url, destino = destino, silencioso = TRUE, cache = FALSE)
  }
  destino
}

# Lo que publica el INEGI ---------------------------------------------------------------

# Tabulados de una edicion, con su clave. Hasta 2019, los de precision van aparte y llevan "ip" en el
# nombre; desde 2025 son otra hoja del mismo archivo.
listar_tabulados <- function(id) {
  lista <- interna("inegi_api_archivos")(id, tipo = 5)
  lista <- lista[lista$formato == "xlsx", ]
  lista$clave <- interna("ena_clave_tabla")(basename(lista$ruta))
  lista$precision <- grepl("/precisiones/", lista$ruta) | grepl("_ip", basename(lista$ruta), ignore.case = TRUE)
  # "universo|tema|corte|titulo", "tema|corte|titulo" o "tema|titulo"
  partes <- strsplit(lista$titulo, "|", fixed = TRUE)
  titulo <- un_espacio(vapply(partes, function(x) x[length(x)], character(1)))
  lista$titulo <- paste0(toupper(substr(titulo, 1, 1)), substring(titulo, 2))
  lista$tema <- un_espacio(vapply(partes, function(x) x[if (length(x) > 3) 2 else 1], character(1)))
  lista$tabulado <- paste0("/contenidos", lista$ruta, lista$sufijo)
  lista
}

# Hoja de los resultados de un tabulado: la primera o, desde 2025, la que no es la ficha ni la de la
# precision.
hoja_resultados <- function(archivo) {
  hojas <- readxl::excel_sheets(archivo)
  c(hojas[!grepl("ficha|_ip", hojas, ignore.case = TRUE)], hojas[1])[1]
}

cifras_de <- function(archivo) {
  cifras <- numeros(interna("ena_hoja")(archivo, hoja_resultados(archivo)))
  cifras[!is.na(cifras)]
}

# Notas al pie de un tabulado: los textos que siguen a la ultima cifra, sin la fuente, la fecha ni la
# leyenda de los colores.
leer_notas <- function(archivo) {
  hoja <- as.matrix(suppressMessages(readxl::read_excel(
    archivo, sheet = hoja_resultados(archivo), range = readxl::cell_limits(c(1, 1), c(NA, NA)), col_names = FALSE,
    col_types = "text", .name_repair = "minimal"
  )))
  ultimo <- max(row(hoja)[!is.na(numeros(hoja))])
  pie <- t(hoja[seq_len(nrow(hoja)) > ultimo, , drop = FALSE])
  # Una celda puede traer varias notas
  notas <- un_espacio(unlist(strsplit(pie[!is.na(pie)], "\n\\s*(?=Nota ?\\d*:|\\d\\s{3,})", perl = TRUE)))
  fuera <- paste0(
    "^(http|fuente|fecha de publicaci|las estimaciones que aparecen|nivel de precisi|alta|moderada|baja|rango|",
    "caracter|\\[|>=|cifras corregidas|na$|[0-9][0-9]\\) |finos o|animales de|porcinos no|notas?:?$)"
  )
  notas <- notas[nzchar(notas) & !grepl(fuera, interna("ena_comparable")(notas))]
  sub("^Notas?: (?=El [0-9])", "Nota: ", notas, perl = TRUE)
}

# Comparacion ---------------------------------------------------------------------------------

# Cuanto se puede alejar una cifra del CSV de la del tabulado: lo que permiten los decimales con que
# esta escrita y, en las cifras largas, la precision de la hoja.
margen <- function(publicada) {
  decimales <- nchar(sub("^[^.]*[.]?", "", publicada))
  cifra <- abs(numeros(publicada))
  pmax(0.51 * 10^-decimales, ifelse(cifra > 1000, 1e-3, 1e-6), 1e-9 * cifra)
}

# TRUE donde una cifra del CSV no es la del tabulado.
distinta <- function(publicada, correcta) {
  publicada[is.na(publicada)] <- ""
  ifelse(nzchar(publicada), !(abs(numeros(publicada) - correcta) <= margen(publicada)) %in% TRUE, !is.na(correcta))
}

# Cifras de una tabla que no estan en su tabulado (`sobran`, como las escribe el CSV) y al reves
# (`faltan`). Cada una cuenta las veces que aparece.
comparar <- function(publicadas, tabulado) {
  publicadas <- publicadas[!is.na(numeros(publicadas))]
  publicadas <- publicadas[order(numeros(publicadas))]
  tabla <- numeros(publicadas)
  tabulado <- sort(tabulado)
  margenes <- margen(publicadas)
  sobran <- character()
  faltan <- numeric()
  i <- j <- 1
  while (i <= length(tabla) && j <= length(tabulado)) {
    distancia <- tabla[i] - tabulado[j]
    if (abs(distancia) <= margenes[i]) {
      i <- i + 1
      j <- j + 1
    } else if (distancia < 0) {
      sobran <- c(sobran, publicadas[i])
      i <- i + 1
    } else {
      faltan <- c(faltan, tabulado[j])
      j <- j + 1
    }
  }
  list(sobran = c(sobran, publicadas[seq_along(tabla) >= i]), faltan = c(faltan, tabulado[seq_along(tabulado) >= j]))
}

# TRUE donde una cifra del CSV es una de otras, con los decimales de cualquiera de las dos.
es_una <- function(publicada, otras) {
  vapply(publicada, function(una) {
    any(abs(numeros(una) - numeros(otras)) <= pmax(margen(una), margen(otras)))
  }, logical(1), USE.NAMES = FALSE) %in% TRUE
}

correccion <- function(year, tabla, fila, columna, publicado, correcto) {
  if (length(fila) == 0) {
    return(NULL)
  }
  data.frame(year = year, tabla = tabla, fila = fila, columna = columna, publicado = publicado, correcto = correcto)
}

# Errores de una tabla desde 2017. `datos` son sus filas en el CSV; `hoja`, la de la precision o NULL,
# y `cifras`, las del tabulado de resultados.
#
# La hoja de la precision dice que cifra va en cada fila, pero no siempre trae la publicada: en ocho
# tablas de 2017 hay una redondeada, otra o ninguna. Una celda del CSV esta mal cuando su cifra
# tampoco esta en el tabulado de resultados, o esta menos veces.
errores_largos <- function(fila, datos, hoja, cifras, nombres) {
  errores <- NULL
  if (nzchar(fila$entidad) && all(c("CVE_ENT", "NEM_VAR") %in% names(datos))) {
    # La entidad solo esta en el nombre de la variable: "EXIST_AVES_14"
    suya <- sub("^.*_", "", datos$NEM_VAR)
    mal <- which(datos$CVE_ENT == "00" & grepl("_[0-9]{2}$", datos$NEM_VAR) & suya %in% setdiff(names(nombres), "00"))
    correcto <- list(CVEGEO = suya, CVE_ENT = suya, NOM_ENT = nombres[suya])
    errores <- do.call(rbind, lapply(mal, function(i) {
      do.call(rbind, lapply(names(correcto), function(columna) {
        correccion(fila$year, fila$tabla, i, columna, datos[[columna]][i], correcto[[columna]][[i]])
      }))
    }))
  }
  if (is.null(hoja) || fila$celdas %in% c("municipios", "entidades")) {
    return(errores)
  }
  publicado <- datos$VALOR
  estimaciones <- interna("ena_estimaciones")(hoja)
  if (fila$celdas == "valor") {
    # Cada cifra esta en el tabulado. La que no esta es la que el tabulado tiene de mas
    todas <- estimaciones$leer(interna("ena_celdas")("filas", estimaciones))$ESTIMACION
    todas <- todas[!is.na(todas)]
    iguales <- outer(numeros(publicado), todas, function(a, b) abs(a - b) <= 1e-10 * pmax(1, abs(a)))
    mal <- which(rowSums(iguales) == 0)
    correcto <- todas[colSums(iguales) == 0]
    if (length(mal) != length(correcto) || length(mal) > 1) {
      anotar(
        "La tabla ", fila$tabla, " de ", fila$year, " trae ", length(mal), " cifras que no estan en su tabulado, y le ",
        "faltan ", length(correcto)
      )
      return(errores)
    }
  } else {
    celdas <- interna("ena_celdas")(fila$celdas, estimaciones)
    if (nrow(celdas) != nrow(datos)) {
      anotar(
        "La tabla ", fila$tabla, " de ", fila$year, " tiene ", nrow(datos), " cifras, y su tabulado, ", nrow(celdas)
      )
      return(errores)
    }
    correcto <- estimaciones$leer(celdas, sort(unique(c(estimaciones$columnas, celdas[, 2]))))$ESTIMACION
    diferencia <- comparar(publicado, cifras)
    mal <- which(distinta(publicado, correcto))
    mal <- mal[is.na(publicado[mal]) | es_una(publicado[mal], diferencia$sobran)]
    correcto <- correcto[mal]
  }
  publicado[is.na(publicado)] <- ""
  rbind(errores, correccion(fila$year, fila$tabla, mal, "VALOR", publicado[mal], en_texto(correcto)))
}

# Errores de 2012 y de 2014 -------------------------------------------------------------------

# Columnas de una tabla ancha en la forma de las correcciones
de_columna <- function(year, tabla, datos, columna, filas, correcto) {
  publicado <- datos[[columna]][filas]
  publicado[is.na(publicado)] <- ""
  correccion(year, tabla, filas, columna, publicado, correcto)
}

# El Estado de Mexico lleva el nombre "Ciudad de Mexico", y la capital, "Distrito Federal". En los
# tabulados, esas cifras son del renglon "Mexico".
estado_de_mexico <- function(year, tabla, datos) {
  if (!"Distrito Federal" %in% datos$ENTIDAD) {
    anotar("La tabla ", tabla, " de ", year, " ya no distingue a la capital del Estado de Mexico por su nombre")
  }
  filas <- which(datos$ENTIDAD == "Ciudad de M\u00e9xico")
  de_columna(year, tabla, datos, "ENTIDAD", filas, rep("M\u00e9xico", length(filas)))
}

# Variables con estimacion y sin indicadores, donde el CSV pone 0: en el tabulado estan vacios
sin_indicadores <- function(year, tabla, datos) {
  medidas <- setdiff(names(datos), interna("ena_textos")())
  cuales <- medidas[vapply(datos[medidas], function(x) {
    x <- numeros(x)
    isTRUE(x[1] != 0) && all(x[2:4] %in% 0)
  }, logical(1))]
  do.call(rbind, lapply(cuales, function(columna) de_columna(year, tabla, datos, columna, 2:4, rep("", 3))))
}

errores_2012 <- function(csv, hoja_de) {
  cultivos <- csv("agricola_ent_estimacion")
  ganado <- csv("pecuaria_ent_estimacion")
  porcentajes <- csv("agropecuaria_nac_porcentaje")
  # Los sementales porcinos repiten a los bovinos donde no hay datos de porcinos
  repetidos <- which(ganado$IV26_1_4 == ganado$IV22_2_4 & is.na(ganado$IV26))
  rbind(
    estado_de_mexico(2012, "agricola_ent_estimacion", cultivos),
    estado_de_mexico(2012, "pecuaria_ent_estimacion", ganado),
    de_columna(2012, "pecuaria_ent_estimacion", ganado, "IV26_1_4", repetidos, rep("", length(repetidos))),
    sin_indicadores(2012, "agropecuaria_nac_porcentaje", porcentajes)
  )
}

# Variables de 2014 que repiten las cifras de otra, y donde estan las suyas: el tabulado de precision,
# el renglon, un texto que lleva ese renglon y la columna de la estimacion, que sigue con los limites y
# el coeficiente. El tabulado escribe los porcentajes como proporcion.
otras_2014 <- data.frame(
  columna = c("SE113_4", "SD115_01_2_2_1", "SD115_01_2_TOT_1", "SD115_01_2_9_1", "SD118_7_TOT", "SD121_2_1_R5"),
  tabulado = c("segu01", "soci03", "soci03", "soci03", "soci02", "soci01"), renglon = c(17, 23, 14, 32, 21, 41),
  texto = c(
    "otra institucion", "hijo(a) no hablan lengua indigena", "eum no hablan lengua indigena",
    "no especificado no hablan lengua indigena", "eum no especificado", "hijo(a) de 61 a 75 a\u00f1os"
  ),
  lugar = c(2, 8, 8, 8, 4, 8)
)

errores_2014 <- function(csv, hoja_de) {
  personas <- csv("agropecuaria_nacional")
  cambiadas <- do.call(rbind, lapply(seq_len(nrow(otras_2014)), function(i) {
    otra <- otras_2014[i, ]
    renglon <- hoja_de(otra$tabulado)[otra$renglon, ]
    textos <- unique(renglon[!is.na(renglon) & is.na(numeros(renglon))])
    if (interna("ena_comparable")(paste(textos, collapse = " ")) != otra$texto) {
      anotar("El renglon ", otra$renglon, " del tabulado ", otra$tabulado, " de 2014 ya no es \"", otra$texto, "\"")
      return(NULL)
    }
    cifras <- numeros(renglon[otra$lugar + 0:3])
    correcto <- en_texto(c(round(100 * cifras[1:3], 1), round(cifras[4], 2)))
    filas <- which(numeros(personas[[otra$columna]][1:4]) != numeros(correcto))
    de_columna(2014, "agropecuaria_nacional", personas, otra$columna, filas, correcto[filas])
  }))
  rbind(
    estado_de_mexico(2014, "agricola_entidad", csv("agricola_entidad")),
    estado_de_mexico(2014, "pecuaria_entidad", csv("pecuaria_entidad")),
    cambiadas, sin_indicadores(2014, "agropecuaria_nacional", personas)
  )
}

# Tablas de una edicion nueva -----------------------------------------------------------------

# Propone las tablas de una edicion con la forma de la de 2025: un CSV donde cada fila es la cifra de
# una variable (`NEM_VAR`) en el pais o en una entidad. `cifras` son las de cada tabulado.
#
# Las variables de una tabla son las que tienen su cifra nacional en el tabulado. Una cifra que
# comparten varias variables (100, por ejemplo) no dice de cual es: de esas se toman, para las cifras
# que falten, las que estan mas cerca de las otras en el archivo y, a la misma distancia, la de antes. El
# tabulado del que no hay ninguna cifra queda entre los que solo estan en Excel.
proponer <- function(year, crudo, propios, cifras) {
  valores <- numeros(crudo$VALOR)
  grupo <- paste(crudo$TEMATICA, crudo$NEM_VAR, crudo$NOM_CULT, sep = "\r")
  pais <- crudo$CVE_ENT == "00"
  repetida <- pais & valores %in% unique(valores[pais][duplicated(paste(valores[pais]))])
  esta <- function(valor, lista) {
    any(abs(lista - valor) <= max(if (abs(valor) > 1000) 1e-3 else 1e-6, 1e-9 * abs(valor)))
  }
  prefijos <- unique(c("cgs", "agr", "gan", "mo", "gtos", "prob", "soc", sub("[0-9].*$", "", propios$clave)))
  numero <- as.integer(sub("^[a-z_]+([0-9]+).*$", "\\1", propios$clave))
  orden <- order(match(sub("[0-9].*$", "", propios$clave), prefijos), numero, propios$clave, method = "radix")
  do.call(rbind, lapply(orden, function(i) {
    suyas <- cifras[[propios$clave[i]]]
    dentro <- vapply(valores, esta, logical(1), lista = suyas)
    seguras <- unique(grupo[pais & dentro & !repetida])
    # Con las entidades, si el tabulado las trae
    de_entidad <- grupo %in% seguras & !pais
    con_entidades <- any(de_entidad) && mean(dentro[de_entidad]) > 0.5
    elegidas <- grupo %in% seguras & (pais | con_entidades) & dentro
    dudosas <- which(pais & dentro & repetida & !grupo %in% seguras)
    tomadas <- integer()
    faltan <- comparar(crudo$VALOR[elegidas], suyas)$faltan
    while (length(dudosas) > 0 && length(faltan) > 0) {
      lejos <- vapply(dudosas, function(una) min(abs(una - which(elegidas)), Inf), numeric(1))
      utiles <- vapply(dudosas, function(una) esta(valores[una], faltan), logical(1))
      if (!any(utiles)) break
      una <- dudosas[utiles][which.min(lejos[utiles])]
      elegidas[grupo == grupo[una] & (pais | con_entidades) & dentro] <- TRUE
      tomadas <- c(tomadas, una)
      dudosas <- setdiff(dudosas, una)
      faltan <- comparar(crudo$VALOR[elegidas], suyas)$faltan
    }
    if (!any(elegidas)) {
      return(NULL)
    }
    for (una in tomadas) {
      otras <- setdiff(crudo$NEM_VAR[dudosas[valores[dudosas] == valores[una]]], crudo$NEM_VAR[una])
      if (length(otras) > 0) {
        anotar(
          "La tabla ", propios$clave[i], " lleva `", crudo$NEM_VAR[una], "`. La misma cifra tienen: ",
          paste(otras, collapse = ", ")
        )
      }
    }
    condicion <- function(columna) paste0(columna, ": ", paste(unique(crudo[[columna]][elegidas]), collapse = " | "))
    por_cultivo <- any(!toupper(crudo$NOM_CULT[elegidas]) %in% c(NA, "NO APLICA"))
    mezclada <- any(grupo %in% grupo[elegidas] & !pais) && !con_entidades
    # Un cuadro por entidad del que el CSV solo trae el total del pais
    solo_pais <- length(faltan) >= 20 && sum(elegidas) == 1
    en_la_variable <- all(grepl("_[0-9]{2}$", crudo$NEM_VAR[elegidas][-1])) && sum(elegidas) > 20
    entidades <- con_entidades || solo_pais || en_la_variable
    data.frame(
      year = as.character(year), tabla = propios$clave[i], titulo = "", tema = "",
      niveles = if (entidades) "nacional entidad" else "nacional", archivo = attr(crudo, "archivo"),
      filtro = if (solo_pais) condicion("NEM_VAR") else paste(c(
        if (mezclada && !en_la_variable) "CVE_ENT: 00", condicion("TEMATICA"), condicion("NEM_VAR"),
        if (por_cultivo) condicion("NOM_CULT")
      ), collapse = "; "),
      entidad = if (entidades) "CVE_ENT" else "", tabulado = "", bytes = "",
      celdas = if (solo_pais) "entidades" else "valor", precision = "", correccion = "", aviso = "", aviso_en = ""
    )
  }))
}

# Todas las tablas de una edicion ---------------------------------------------------------------

anteriores <- lapply(
  c(tablas = "ena_tablas", correcciones = "ena_correcciones", solo_excel = "ena_solo_excel", notas = "ena_notas"), leer
)
archivos <- leer("registro_inegi")
archivos <- archivos[archivos$proyecto == "ena" & archivos$formato == "csv", ]

rehacer <- function(year) {
  zip <- archivos[archivos$edicion == year, ]
  if (nrow(zip) != 1) {
    stop("data-raw/registro_inegi.csv no tiene el archivo de datos abiertos de la ENA de ", year, ".")
  }
  message("Consultando los tabulados de la ENA de ", year, " ...")
  tabulados <- listar_tabulados(as.integer(zip$id_api))
  propios <- tabulados[!tabulados$precision, ]
  zip <- descargar(paste0("/contenidos", zip$ruta, zip$sufijo))
  suyas <- lapply(anteriores, function(tabla) tabla[tabla$year == year, ])
  tablas <- suyas$tablas
  crudos <- list()
  csv <- function(archivo) {
    if (is.null(crudos[[archivo]])) {
      crudos[[archivo]] <<- interna("ena_leer_csv")(zip, archivo)
      attr(crudos[[archivo]], "archivo") <<- archivo
    }
    crudos[[archivo]]
  }

  if (interna("ena_es_ancha")(year)) {
    ancha <- function(tabla) csv(tablas$archivo[tablas$tabla == tabla])
    de_precision <- tabulados[tabulados$precision, ]
    hoja_de <- function(clave) interna("ena_hoja")(descargar(de_precision$tabulado[de_precision$clave == clave]))
    suyas$correcciones <- (if (year == 2012) errores_2012 else errores_2014)(ancha, hoja_de)
    con_excel <- nzchar(tablas$tabulado)
    suyas$tablas$bytes[con_excel] <- tabulados$bytes[match(tablas$tabulado[con_excel], tabulados$tabulado)]
    return(suyas)
  }

  es_nueva <<- nrow(tablas) == 0
  if (es_nueva) {
    message("  La edicion es nueva: se proponen sus tablas")
    archivo <- utils::unzip(zip, list = TRUE)$Name
    archivo <- archivo[grepl("conjunto_de_datos/[^/]+[.]csv$", archivo)]
    if (length(archivo) != 1) {
      stop("El zip de ", year, " tiene ", length(archivo), " archivos de datos, y el de 2025, uno.")
    }
    cifras <- lapply(stats::setNames(propios$tabulado, propios$clave), function(ruta) cifras_de(descargar(ruta)))
    tablas <- proponer(year, csv(archivo), propios, cifras)
  }
  # Dos tablas de 2017 llevan en el CSV otra clave que en su tabulado: "ent_cria12" es "cria12"
  sin_tabulado <- setdiff(tablas$tabla, propios$clave)
  donde <- match(sub("^ent_", "", sin_tabulado), propios$clave)
  if (anyNA(donde)) {
    stop("Tablas de ", year, " sin tabulado: ", paste(sin_tabulado[is.na(donde)], collapse = ", "))
  }
  propios$clave[donde] <- sin_tabulado

  correcciones <- notas <- list()
  for (i in seq_len(nrow(tablas))) {
    fila <- tablas[i, ]
    suyo <- propios[propios$clave == fila$tabla, ]
    tablas[i, c("titulo", "tema")] <- suyo[c("titulo", "tema")]
    excel <- descargar(suyo$tabulado)
    # El Excel que lee la funcion: el de la precision o, en el cuadro municipal, el de resultados
    precision <- tabulados[tabulados$precision & tabulados$clave == fila$tabla, ]
    if (nrow(precision) == 0) {
      precision <- suyo
      if (fila$celdas == "valor" && !any(grepl("_ip", readxl::excel_sheets(excel), ignore.case = TRUE))) {
        fila$celdas <- ""
      }
    }
    usa <- nzchar(fila$celdas)
    tablas$celdas[i] <- fila$celdas
    tablas$tabulado[i] <- if (usa) precision$tabulado else ""
    tablas$bytes[i] <- if (usa) en_texto(precision$bytes) else ""
    tablas$precision[i] <- if (usa && fila$celdas != "municipios") "si" else "no"
    crudo <- csv(fila$archivo)
    datos <- interna("ena_filtrar")(crudo, fila$filtro)
    hoja <- if (usa) interna("ena_hoja")(descargar(precision$tabulado))
    cifras <- cifras_de(excel)
    entidades <- unique(crudo$CVE_ENT)
    nombres <- stats::setNames(crudo$NOM_ENT[match(entidades, crudo$CVE_ENT)], entidades)
    errores <- errores_largos(fila, datos, hoja, cifras, nombres)
    correcciones[[i]] <- errores
    pie <- leer_notas(excel)
    notas[[i]] <- if (length(pie) > 0) data.frame(year = year, TABLA = fila$tabla, NOTA = pie)

    # Con las correcciones, la tabla debe traer las cifras de su tabulado
    if (fila$celdas != "entidades") {
      errores <- errores[errores$columna == "VALOR", ]
      datos$VALOR[errores$fila] <- errores$correcto
      diferencia <- comparar(datos$VALOR, cifras)
      sobran <- length(diferencia$sobran)
      faltan <- length(diferencia$faltan)
      if (sobran > 0 || (faltan > 0 && year > 2019)) {
        anotar(
          "La tabla ", fila$tabla, " de ", year, " no trae las cifras de su tabulado: ", sobran, " no estan en el y ",
          "le faltan ", faltan
        )
      }
    }
  }
  solo_excel <- sort(setdiff(propios$clave, tablas$tabla), method = "radix")
  list(
    tablas = tablas, correcciones = do.call(rbind, correcciones),
    solo_excel = data.frame(year = rep(year, length(solo_excel)), tabla = solo_excel), notas = do.call(rbind, notas)
  )
}

nuevas <- lapply(years, rehacer)
if (length(problemas) > 0) {
  message("\nNo se modificaron los datos de la ENA:")
  message(paste0("  ", problemas, collapse = "\n"))
  quit(status = 1)
}

# Escritura ---------------------------------------------------------------------------------------

for (i in seq_along(years)) {
  message("\nEncuesta Nacional Agropecuaria ", years[i], ":")
  for (cual in names(anteriores)) {
    antes <- anteriores[[cual]]
    ahora <- as.data.frame(lapply(nuevas[[i]][[cual]][names(antes)], as.character), stringsAsFactors = FALSE)
    tabla <- rbind(antes[antes$year != years[i], ], ahora)
    # Una edicion no cambia el lugar de las demas
    tabla <- tabla[order(as.integer(tabla$year), method = "radix"), ]
    utils::write.csv(
      tabla, file.path("data-raw", paste0("ena_", cual, ".csv")), row.names = FALSE, fileEncoding = "UTF-8", na = ""
    )
    anteriores[[cual]] <- tabla
    como <- function(x) do.call(paste, c(unname(x), sep = "|"))
    viejas <- como(antes[antes$year == years[i], ])
    message(
      "  ena_", cual, ".csv: ", nrow(ahora), " filas (", length(setdiff(como(ahora), viejas)), " nuevas o distintas, ",
      length(setdiff(viejas, como(ahora))), " que ya no estan)"
    )
  }
  tablas <- nuevas[[i]]$tablas
  corregidas <- unique(nuevas[[i]]$correcciones$tabla)
  sin_texto <- intersect(corregidas, tablas$tabla[!nzchar(tablas$correccion)])
  if (length(sin_texto) > 0) {
    message("  Falta decir en `correccion` por que se corrigen: ", paste(sin_texto, collapse = ", "))
  }
}
if (length(por_revisar) > 0) {
  message("\nPor revisar en data-raw/ena_tablas.csv, y volver a correr el script:")
  message(paste0("  ", por_revisar, collapse = "\n"))
}
message("\nFalta armar el registro: Rscript data-raw/armar.R")

# Utilidades internas: catalogo de entidades federativas ----------------------

# Catalogo unico de entidades: clave del INEGI, nombre y abreviatura.
# La clave "00" corresponde al total nacional.
inegi_estados <- function() {
  data.frame(
    clave = sprintf("%02d", 0:32),
    nombre = c(
      "Nacional", "Aguascalientes", "Baja California", "Baja California Sur",
      "Campeche", "Coahuila", "Colima", "Chiapas", "Chihuahua",
      "Ciudad de M\u00e9xico", "Durango", "Guanajuato", "Guerrero", "Hidalgo",
      "Jalisco", "M\u00e9xico", "Michoac\u00e1n", "Morelos", "Nayarit", "Nuevo Le\u00f3n",
      "Oaxaca", "Puebla", "Quer\u00e9taro", "Quintana Roo", "San Luis Potos\u00ed",
      "Sinaloa", "Sonora", "Tabasco", "Tamaulipas", "Tlaxcala", "Veracruz",
      "Yucat\u00e1n", "Zacatecas"
    ),
    abreviatura = c(
      "nal", "ags", "bc", "bcs", "camp", "coah", "col", "chis", "chih",
      "cdmx", "dgo", "gto", "gro", "hgo", "jal", "mex", "mich", "mor", "nay",
      "nl", "oax", "pue", "qro", "qroo", "slp", "sin", "son", "tab", "tamps",
      "tlax", "ver", "yuc", "zac"
    ),
    stringsAsFactors = FALSE
  )
}

# Otras formas de escribir cada entidad (ya normalizadas), por clave.
estados_alias <- function() {
  list(
    "00" = c("estados unidos mexicanos", "eum", "pais", "republica mexicana", "total nacional"),
    "05" = c("coahuila de zaragoza"),
    "09" = c("ciudad de mexico", "distrito federal", "df", "d f"),
    "15" = c("estado de mexico", "edomex", "edo mex", "edo de mexico"),
    "16" = c("michoacan de ocampo"),
    "22" = c("queretaro de arteaga", "queretaro arteaga"),
    "23" = c("q roo"),
    "30" = c("veracruz de ignacio de la llave", "veracruz llave")
  )
}

# Minusculas, sin acentos ni puntuacion y con espacios simples.
normalizar_texto <- function(x) {
  x <- as.character(x)
  # El texto de un script guardado en UTF-8 llega sin marca de codificacion a
  # una sesion que no es UTF-8: si es UTF-8 valido, se trata como tal (lo mismo
  # que hace leer_dbf() con los datos)
  sin_marca <- !is.na(x) & Encoding(x) == "unknown" & validUTF8(x)
  Encoding(x[sin_marca]) <- "UTF-8"
  x <- enc2utf8(x)
  x <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1", "aeiouunAEIOUUN", x)
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", " ", x)
  trimws(gsub(" +", " ", x))
}

# Convierte el nombre, la abreviatura o la clave de una entidad en su clave de
# dos digitos. Acepta mayusculas, minusculas, acentos y nombres alternativos.
estado_clave <- function(estado, nacional = TRUE, argumento = "estado") {
  validar_escalar(estado, argumento)
  tabla <- inegi_estados()

  if (is.numeric(estado) || grepl("^[0-9]{1,2}$", estado)) {
    # Solo los enteros son claves: as.integer() recortaria 9.5 a la entidad 09
    numero <- as.numeric(estado)
    entero <- is.finite(numero) && numero == trunc(numero) && abs(numero) < 100
    clave <- if (entero) sprintf("%02d", as.integer(numero)) else NA_character_
    if (!clave %in% tabla$clave) {
      detener(
        "`", argumento, " = ", comillas(estado), "` no es una clave de entidad v\u00e1lida. ",
        "Las claves van de 1 a 32 (0 para el total nacional)."
      )
    }
  } else {
    alias <- estados_alias()
    nombres <- c(
      stats::setNames(tabla$clave, normalizar_texto(tabla$nombre)),
      stats::setNames(tabla$clave, tabla$abreviatura),
      stats::setNames(rep(names(alias), lengths(alias)), unlist(alias, use.names = FALSE))
    )
    buscado <- normalizar_texto(estado)
    if (buscado %in% c("todas", "todos", "todo")) {
      detener(
        "`", argumento, " = ", comillas(estado), "` no es una entidad. ",
        "Para todo el pa\u00eds usa `", argumento, " = \"nacional\"`."
      )
    }
    if (!buscado %in% names(nombres)) {
      # agrep() se detiene con un texto vacio ("", " " o "-" ya normalizados)
      parecidos <- if (nzchar(buscado)) {
        agrep(buscado, normalizar_texto(tabla$nombre), max.distance = 0.25)
      } else {
        integer()
      }
      sugerencia <- if (length(parecidos) > 0) {
        paste0(" \u00bfQuisiste decir ", enumerar(tabla$nombre[parecidos]), "?")
      } else {
        ""
      }
      detener(
        "No se reconoce la entidad `", argumento, " = ", comillas(estado), "`.", sugerencia,
        " Usa el nombre de la entidad, su clave (1 a 32) o \"nacional\"."
      )
    }
    clave <- nombres[[buscado]]
  }

  if (clave == "00" && !nacional) {
    detener(
      "Esta informaci\u00f3n solo se publica por entidad federativa. ",
      "Indica una entidad en `", argumento, "` en lugar del total nacional."
    )
  }
  clave
}

# Claves de las entidades pedidas en `estado`: un vector de claves de dos
# digitos, sin repetidos. "00" es todo el pais. Es la validacion comun de las
# funciones con `estado`: un solo texto cuando no se indica ninguna entidad y
# un error cuando "nacional" se combina con otras entidades, porque ya las
# incluye a todas (regla X-1). `resolver` convierte cada valor en su clave; las
# funciones que dan una pista cuando el valor es de otro argumento pasan la
# suya. `combinada` sustituye el texto de ese error donde el archivo nacional no
# trae a las entidades (ce()).
estados_claves <- function(estado, resolver = estado_clave, combinada = NULL) {
  if (is.null(estado) || length(estado) == 0 || anyNA(estado)) {
    detener("`estado` debe ser una o varias entidades (nombre, abreviatura o clave) o \"nacional\".")
  }
  claves <- unique(vapply(as.list(estado), resolver, character(1)))
  if ("00" %in% claves && length(claves) > 1) {
    detener(combinada %||% paste0(
      "`estado = \"nacional\"` ya incluye a todas las entidades y no se combina con otras. ",
      "Usa `estado = \"nacional\"` para todo el pa\u00eds, o indica solo las entidades que necesitas."
    ))
  }
  claves
}

# Aviso comun cuando el INEGI publica la informacion solo para todo el pais y
# la funcion descarga el archivo nacional para conservar las filas de las
# entidades pedidas (regla X-2). `descripcion` es lo que se descarga, con su
# articulo ("este tema", "la ENOE del primer trimestre de 2024"); `entidades`,
# las claves de dos digitos; `tamano`, el texto del tamano o NULL si no se
# conoce, y `archivos`, cuantos archivos nacionales se descargan.
avisar_archivo_nacional <- function(descripcion, entidades, tamano = NULL, archivos = 1L) {
  tabla <- inegi_estados()
  nombres <- paste(tabla$nombre[match(entidades, tabla$clave)], collapse = ", ")
  tamano <- if (is.null(tamano) || length(tamano) != 1 || is.na(tamano) || !nzchar(tamano)) "" else tamano
  if (archivos > 1) {
    message(
      "El INEGI publica ", descripcion, " solo en archivos nacionales: se descargan esos archivos",
      if (nzchar(tamano)) paste0(" (", tamano, " en total)"),
      " y se conservan las filas de ", nombres, "."
    )
  } else {
    message(
      "El INEGI publica ", descripcion, " en un solo archivo nacional: se descarga ese archivo",
      if (nzchar(tamano)) paste0(" (", tamano, ")"),
      " y se conservan las filas de ", nombres, "."
    )
  }
  invisible(NULL)
}

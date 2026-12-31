# Utilidades para generar los archivos de muestra de las pruebas
# (data-raw/muestras_censo.R y data-raw/muestras_conteo.R). Cada script define
# `destino`, la carpeta donde se escriben los zip, antes de usar escribir_zip().

tabla <- function(...) data.frame(..., stringsAsFactors = FALSE)

# Escribe un zip con las tablas indicadas. `tablas` es una lista con nombre:
# el nombre es la ruta del archivo dentro del zip (dbf o csv). `otros` agrega
# archivos de texto y `binarios`, copias de archivos que ya existen (por
# ejemplo, otro zip), con la ruta dentro del zip como nombre.
escribir_zip <- function(nombre, tablas, otros = list(), codificacion = "latin1", binarios = character()) {
  carpeta <- tempfile("muestra_")
  dir.create(carpeta)
  for (ruta in names(tablas)) {
    archivo <- file.path(carpeta, ruta)
    dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.dbf$", ruta, ignore.case = TRUE)) {
      # Los DBF guardan el texto en una pagina de codigos anterior a UTF-8
      datos <- tablas[[ruta]]
      for (columna in names(datos)) {
        if (is.character(datos[[columna]])) {
          datos[[columna]] <- iconv(datos[[columna]], from = "UTF-8", to = codificacion)
        }
      }
      temporal <- file.path(dirname(archivo), "temporal.dbf")
      foreign::write.dbf(datos, temporal)
      if (codificacion == "CP850") {
        # Byte 29 del encabezado: pagina de codigos 850
        conexion <- file(temporal, open = "r+b")
        seek(conexion, where = 29, rw = "write")
        writeBin(as.raw(0x02), conexion)
        close(conexion)
      }
      file.rename(temporal, archivo)
    } else {
      conexion <- file(archivo, open = "wb")
      writeBin(as.raw(c(0xef, 0xbb, 0xbf)), conexion)
      texto <- utils::capture.output(utils::write.csv(tablas[[ruta]], row.names = FALSE, na = ""))
      writeBin(charToRaw(enc2utf8(paste0(paste(texto, collapse = "\n"), "\n"))), conexion)
      close(conexion)
    }
  }
  for (ruta in names(otros)) {
    archivo <- file.path(carpeta, ruta)
    dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
    writeLines(otros[[ruta]], archivo)
  }
  for (ruta in names(binarios)) {
    archivo <- file.path(carpeta, ruta)
    dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
    file.copy(binarios[[ruta]], archivo)
  }
  anterior <- setwd(carpeta)
  on.exit(setwd(anterior))
  utils::zip(file.path(destino, nombre), list.files(".", recursive = TRUE), flags = "-r9Xq")
  invisible(nombre)
}

# Escribe un zip byte por byte, para decidir como queda guardado el nombre de
# cada entrada. utils::zip() no sirve para eso: no puede guardar nombres que no
# sean UTF-8 valido ni usar "\\" como separador de carpetas, y algunos zip del
# INEGI tienen las dos cosas.
#
# `entradas` es una lista; cada elemento es una lista con `nombre` (vector raw
# con los bytes del nombre, tal como deben quedar en el zip) y `contenido`
# (lineas de texto, que se guardan en UTF-8 con BOM, o un vector raw). Una
# entrada cuyo nombre termina en "/" o en "\\" es una carpeta. Las entradas no
# llevan la marca de UTF-8, como las de los zip que imitan.
escribir_zip_crudo <- function(nombre, entradas) {
  entero <- function(valor, bytes) writeBin(as.integer(valor), raw(), size = bytes, endian = "little")
  # R no tiene una funcion para calcular el CRC-32 ni para comprimir sin
  # encabezado, que es lo que guarda un zip. Un archivo gzip contiene las dos
  # cosas: 10 bytes de encabezado, los datos comprimidos y, al final, el CRC-32
  # y el tamano.
  comprimir <- function(bytes) {
    temporal <- tempfile()
    on.exit(unlink(temporal))
    conexion <- gzfile(temporal, open = "wb", compression = 9)
    writeBin(bytes, conexion)
    close(conexion)
    gz <- readBin(temporal, what = "raw", n = file.size(temporal))
    stopifnot(gz[4] == as.raw(0))
    list(datos = gz[11:(length(gz) - 8)], crc = gz[(length(gz) - 7):(length(gz) - 4)])
  }
  hora <- entero(0, 2)
  fecha <- entero(bitwOr(bitwOr(bitwShiftL(2025 - 1980, 9), bitwShiftL(1, 5)), 1), 2)
  cuerpo <- raw()
  directorio <- raw()
  for (entrada in entradas) {
    bytes_nombre <- entrada$nombre
    ultimo <- bytes_nombre[length(bytes_nombre)]
    carpeta <- ultimo == charToRaw("/") || ultimo == charToRaw("\\")
    contenido <- entrada$contenido
    if (is.character(contenido)) {
      contenido <- c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(enc2utf8(paste0(paste(contenido, collapse = "\n"), "\n"))))
    }
    if (carpeta) {
      comprimido <- list(datos = raw(), crc = entero(0, 4))
      contenido <- raw()
    } else {
      comprimido <- comprimir(contenido)
    }
    metodo <- entero(if (carpeta) 0 else 8, 2)
    comun <- c(
      entero(20, 2), entero(0, 2), metodo, hora, fecha, comprimido$crc,
      entero(length(comprimido$datos), 4), entero(length(contenido), 4), entero(length(bytes_nombre), 2)
    )
    desplazamiento <- length(cuerpo)
    cuerpo <- c(cuerpo, as.raw(c(0x50, 0x4b, 0x03, 0x04)), comun, entero(0, 2), bytes_nombre, comprimido$datos)
    directorio <- c(
      directorio, as.raw(c(0x50, 0x4b, 0x01, 0x02)), entero(20, 2), comun,
      entero(0, 2), entero(0, 2), entero(0, 2), entero(0, 2),
      entero(if (carpeta) 16 else 32, 4), entero(desplazamiento, 4), bytes_nombre
    )
  }
  final <- c(
    as.raw(c(0x50, 0x4b, 0x05, 0x06)), entero(0, 2), entero(0, 2),
    entero(length(entradas), 2), entero(length(entradas), 2),
    entero(length(directorio), 4), entero(length(cuerpo), 4), entero(0, 2)
  )
  writeBin(c(cuerpo, directorio, final), file.path(destino, nombre))
  invisible(nombre)
}

# Bytes de un texto en la pagina de codigos de DOS (CP437), la que usan los zip
# que no marcan sus nombres como UTF-8.
bytes_dos <- function(texto) {
  iconv(enc2utf8(texto), from = "UTF-8", to = "CP437", toRaw = TRUE)[[1]]
}


# Escribe un Excel. `hojas` es una lista con nombre de matrices de textos: las cifras se guardan
# como numeros y las NA quedan vacias.
libro_de <- function(nombre, hojas, carpeta = destino) {
  libro <- openxlsx::createWorkbook()
  for (hoja in names(hojas)) {
    openxlsx::addWorksheet(libro, hoja)
    celdas <- hojas[[hoja]]
    for (i in seq_len(nrow(celdas))) {
      for (j in which(!is.na(celdas[i, ]) & nzchar(celdas[i, ]))) {
        valor <- celdas[i, j]
        if (grepl("^-?[0-9]+([.][0-9]+)?$", valor)) valor <- as.numeric(valor)
        openxlsx::writeData(libro, hoja, valor, startCol = j, startRow = i, colNames = FALSE)
      }
    }
  }
  openxlsx::saveWorkbook(libro, file.path(carpeta, nombre), overwrite = TRUE)
}

# Escribe un Excel de los anteriores a 2007 (.xls), que ningun paquete de R escribe sin la
# ayuda de otro programa. `celdas` es una matriz de texto: las que son un numero se guardan
# como numero y las NA quedan vacias. El resultado es un contenedor OLE2 con un solo flujo, el
# libro en formato BIFF8, con lo minimo que necesita readxl para leerlo.
escribir_xls <- function(archivo, celdas) {
  numero <- function(valor, bytes) writeBin(as.integer(valor), raw(), size = bytes, endian = "little")
  utf16 <- function(texto) iconv(enc2utf8(texto), "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]]
  registro <- function(tipo, datos = raw()) c(numero(tipo, 2), numero(length(datos), 2), datos)
  inicio <- function(tipo) registro(0x0809, c(numero(c(0x0600, tipo, 0x0dbb, 0x07cc), 2), numero(c(0, 6), 4)))
  fin <- registro(0x000a)

  # Hoja: su tamaño y una celda por registro
  hoja <- c(inicio(0x0010), registro(0x0200, c(numero(c(0, nrow(celdas)), 4), numero(c(0, ncol(celdas), 0), 2))))
  for (i in seq_len(nrow(celdas))) {
    for (j in which(!is.na(celdas[i, ]))) {
      lugar <- numero(c(i - 1, j - 1, 15), 2)
      valor <- celdas[i, j]
      hoja <- c(hoja, if (grepl("^-?[0-9]+([.][0-9]+)?$", valor)) {
        registro(0x0203, c(lugar, writeBin(as.numeric(valor), raw(), endian = "little")))
      } else {
        registro(0x0204, c(lugar, numero(nchar(valor), 2), as.raw(1), utf16(valor)))
      })
    }
  }
  hoja <- c(hoja, fin)

  # Libro: pagina de codigos (UTF-16), una fuente, 16 formatos de celda y el indice de hojas,
  # con el lugar donde empieza la hoja
  fuente <- registro(0x0031, c(numero(c(200, 0, 0x7fff, 400, 0), 2), raw(4), as.raw(c(5, 1)), utf16("Arial")))
  formato <- registro(0x00e0, raw(20))
  libro <- c(inicio(0x0005), registro(0x0042, numero(1200, 2)), fuente, rep(formato, 16))
  indice <- function(lugar) registro(0x0085, c(numero(lugar, 4), raw(2), as.raw(c(5, 0)), charToRaw("Hoja1")))
  libro <- c(libro, indice(length(libro) + length(indice(0)) + length(fin)), fin, hoja)

  # Contenedor: encabezado, tabla de sectores, directorio y el libro, en sectores de 512 bytes.
  # Un flujo de menos de 4096 bytes se guardaria de otra manera
  largo <- max(4096, ceiling(length(libro) / 512) * 512)
  libro <- c(libro, raw(largo - length(libro)))
  sectores <- largo / 512
  stopifnot(sectores <= 126)
  tabla <- c(-3, -2, seq_len(sectores - 1) + 2, -2, rep(-1, 126 - sectores))
  entrada <- function(nombre, tipo, hijo, sector, tamano) {
    letras <- if (nzchar(nombre)) c(utf16(nombre), raw(2)) else raw()
    c(
      letras, raw(64 - length(letras)), numero(length(letras), 2), as.raw(c(tipo, 1)), numero(c(-1, -1, hijo), 4),
      raw(36), numero(c(sector, tamano, 0), 4)
    )
  }
  encabezado <- c(
    as.raw(c(0xd0, 0xcf, 0x11, 0xe0, 0xa1, 0xb1, 0x1a, 0xe1)), raw(16), numero(c(0x3e, 3, 0xfffe, 9, 6), 2), raw(6),
    numero(c(0, 1, 1, 0, 4096, -2, 0, -2, 0, 0, rep(-1, 108)), 4)
  )
  writeBin(c(
    encabezado, numero(tabla, 4), entrada("Root Entry", 5, 1, -2, 0), entrada("Workbook", 2, -1, 2, largo),
    entrada("", 0, -1, 0, 0), entrada("", 0, -1, 0, 0), libro
  ), archivo)
  invisible(archivo)
}

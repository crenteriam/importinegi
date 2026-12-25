# Genera los archivos de muestra con los que se prueba ce() sin conexion
# (tests/testthat/fixtures/ce).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_ce.R
#
# Los datos son inventados: ocho clases de actividad en tres municipios de
# Aguascalientes y de Colima. Lo que imitan es la forma de los datos abiertos de
# los Censos Economicos, que se reviso el 24 y el 25 de diciembre de 2026 en los
# archivos del INEGI: nombres y orden de las columnas, de los archivos del zip y
# de sus carpetas; finales de linea; forma de escribir las claves, las cifras y
# las celdas omitidas.
#
# Edicion de 2024 (SCIAN 2023), conjunto_de_datos_ce_<entidad>_<censo>_csv.zip:
#
#   nac_2024, ags_2024 y col_2024. El archivo nacional es la suma de los otros
#                       dos y no trae entidades ni municipios.
#   ags_2004            La rama 7225 no se desglosa: se repite como subrama y
#                       como clase. Una parte de las combinaciones trae solo la
#                       suma, sin estratos ni el 99.
#
#   CSV sin marca de orden de bytes; espacio al final de los sectores de dos
#   digitos ("46 "); totales con CODIGO "TOTAL DE SECTOR"; celda omitida vacia.
#   El encabezado del catalogo de actividades termina con una coma de mas y el
#   diccionario tiene una descripcion con un salto de linea.
#
# Edicion de 2019 (SCIAN 2018), ce<censo>_<entidad>_csv.zip:
#
#   ce2004_nac y ce2004_ags   Claves con un tabulador al principio; celda omitida
#                             con un espacio; 7225 solo como rama.
#   ce2019_col                Tabulador solo en la entidad; un espacio en el
#                             municipio y en la actividad de los totales; celda
#                             omitida vacia. Sin carpetas en el indice del zip.
#
#   CSV con marca de orden de bytes y una coma de mas al final de cada fila,
#   tambien en los catalogos y en el diccionario. Las filas con dos o mas
#   unidades traen los 84 indicadores aunque sus variables esten omitidas. La
#   carpeta de los datos trae ademas la bitacora de correcciones.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path("tests", "testthat", "fixtures", "ce")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
destino <- normalizePath(destino)
source("data-raw/muestras_comun.R")

separar <- function(texto) strsplit(gsub("[ \n]+", "", texto), ",", fixed = TRUE)[[1]]

# Variables, en el orden de la edicion de 2024. La de 2019 las trae en orden
# alfabetico, seguidas de los indicadores.
variables <- separar("H001A, H000A, H010A, H020A, I000A, J000A, K000A, M000A, A111A, A121A, A131A, A211A, A221A,
  P000C, Q000A, Q000B, A700A, A800A, Q000C, Q000D, P000A, P000B, O010A, O020A, M700A, P030C, A511A, M020A, M050A,
  M091A, H001B, H001C, H001D, H000B, H000C, H000D, H010B, H010C, H010D, H101A, H101B, H101C, H101D, H203A, H203B,
  H203C, H203D, H020B, H020C, H020D, I000B, I000C, I000D, I100A, I100B, I100C, I100D, I200A, I200B, I200C, I200D,
  J010A, J203A, J300A, J400A, J500A, J600A, K010A, K020A, K030A, K311A, K042A, K412A, K050A, K610A, K620A, K060A,
  K070A, K810A, K820A, K910A, K950A, K096A, K976A, K090A, M010A, M030A, M090A, P100A, P100B, P030A, P030B, Q010A,
  Q020A, Q030A, Q400A, Q900A")
indicadores <- separar("A112A, A113A, A114A, A115A, A116A, A117A, A118A, A119A, A141A, A143A, A144A, A145A, A146A,
  A147A, A148A, A149A, A151A, A152A, A153A, A154A, A155A, A156A, A157A, A158A, A159A, A171A, A173A, A174A, A175A,
  A176A, A177A, A179A, A181A, A182A, A192A, A193A, A194A, A195A, A197A, A201A, A202A, A204A, A206A, A208A, A209A,
  A212A, A213A, A214A, A215A, A216A, A217A, A218A, A219A, A222A, A223A, A224A, A225A, A226A, A227A, A228A, A229A,
  A231A, A235A, A236A, A237A, A238A, A242A, A243A, A244A, A245A, A247A, A248A, A252A, A253A, A256A, A433A, A434A,
  A436A, A529A, A534A, A747A, A748A, A752A, A764A")
stopifnot(length(variables) == 97, !anyDuplicated(variables), length(indicadores) == 84, !anyDuplicated(indicadores))

# Unidades economicas -----------------------------------------------------------

clases <- c("114111", "311830", "461110", "461121", "722411", "722412", "722513", "722514")
municipios <- c("001", "002", "003")

# Una fila por municipio, clase y estrato con unidades. Son pocas en el tercer
# municipio, para que haya filas omitidas: con una unidad y con dos.
hojas <- function(entidad) {
  tabla <- expand.grid(estrato = 1:4, clase = clases, municipio = municipios, stringsAsFactors = FALSE)
  base <- c(3, 40, 120, 30, 6, 12, 25, 18)[match(tabla$clase, clases)]
  peso <- c(1, 0.4, 0.05)[match(tabla$municipio, municipios)] * if (entidad == "01") 1 else 0.7
  reparto <- c(1, 0.12, 0.04, 0.03)[tabla$estrato]
  tabla$UE <- round(base * peso * reparto)
  solo <- tabla$estrato == 1 & tabla$UE == 0 & tabla$clase != "114111"
  tabla$UE[solo] <- 1
  tabla <- tabla[tabla$UE > 0, ]
  tabla$entidad <- entidad
  tabla
}

sector <- function(clase) ifelse(substr(clase, 1, 2) %in% c("31", "32", "33"), "31-33", substr(clase, 1, 2))
# Clave de la actividad en cada nivel, de 0 (total) a 5 (clase)
actividad <- function(clase, nivel, desglosa) {
  clave <- if (nivel == 0) rep("", length(clase)) else if (nivel == 1) sector(clase) else substr(clase, 1, nivel + 1)
  if (nivel > 3 && !desglosa) {
    clave[substr(clase, 1, 4) == "7225"] <- "7225"
  }
  clave
}

# Filas de un archivo: cada combinacion de area y actividad trae la suma y sus
# estratos o, si alguno tiene menos de tres unidades, el estrato 99.
# `desglosa` = FALSE deja la rama 7225 sin subramas ni clases; `solo_suma` =
# TRUE quita el estrato 99 de las combinaciones omitidas.
filas <- function(datos, nacional = FALSE, desglosa = TRUE, solo_suma = FALSE) {
  areas <- if (nacional) list("") else list("", municipios)
  salida <- list()
  for (area in areas) {
    for (uno in area) {
      propias <- if (nzchar(uno)) datos[datos$municipio == uno, ] else datos
      for (nivel in 0:5) {
        clave <- actividad(propias$clase, nivel, desglosa)
        for (una in unique(clave)) {
          ue <- tapply(propias$UE[clave == una], propias$estrato[clave == una], sum)
          suma <- data.frame(municipio = uno, nivel = nivel, clave = una, estrato = "", UE = sum(ue))
          detalle <- if (all(ue >= 3)) {
            data.frame(municipio = uno, nivel = nivel, clave = una, estrato = names(ue), UE = as.vector(ue))
          } else if (!(solo_suma && sum(ue) <= 2)) {
            data.frame(municipio = uno, nivel = nivel, clave = una, estrato = "99", UE = sum(ue))
          }
          salida[[length(salida) + 1]] <- rbind(suma, detalle)
        }
      }
    }
  }
  salida <- do.call(rbind, salida)
  salida$entidad <- if (nacional) "" else datos$entidad[1]
  salida
}

# Cifras: cada variable es un multiplo de las unidades, con pocos multiplos
# distintos para que el zip pese poco. La inversion (A211A) es negativa.
multiplos <- rep_len(c(4, 3.5, 2, 1.25, 0.125, 0.375, 6), length(variables))
multiplos[variables == "A211A"] <- -0.25
names(multiplos) <- variables
valores_indicadores <- rep_len(c(12.5, 100, 0, 33.333), length(indicadores))

# Escritura -----------------------------------------------------------------------

en_bytes <- function(lineas, bom = FALSE) {
  texto <- charToRaw(enc2utf8(paste0(paste(lineas, collapse = "\r\n"), "\r\n")))
  if (bom) c(as.raw(c(0xef, 0xbb, 0xbf)), texto) else texto
}
entrada <- function(nombre, contenido = raw()) list(nombre = charToRaw(nombre), contenido = contenido)

# Tabla de datos de la edicion de 2024
datos_2024 <- function(filas) {
  parte <- function(nivel) {
    clave <- ifelse(filas$nivel >= nivel, substr(filas$clave, 1, if (nivel == 1) 5 else nivel + 1), "")
    if (nivel == 1) {
      clave <- ifelse(filas$nivel > 1, sector(filas$clave), filas$clave)
      clave <- ifelse(nchar(clave) == 2, paste0(clave, " "), clave)
    }
    clave
  }
  omitida <- filas$UE <= 2
  cifras <- vapply(variables, function(v) {
    ifelse(omitida, "", format(filas$UE * multiplos[[v]], trim = TRUE, drop0trailing = TRUE, scientific = FALSE))
  }, character(nrow(filas)))
  codigo <- ifelse(filas$nivel == 0, "TOTAL DE SECTOR", ifelse(filas$nivel == 1, parte(1), filas$clave))
  c(
    paste(c("E03", "E04", "SECTOR", "SUBSECTOR", "RAMA", "SUBRAMA", "CLASE", "ID_ESTRATO", "CODIGO", "UE", variables),
          collapse = ","),
    paste(filas$entidad, filas$municipio, parte(1), parte(2), parte(3), parte(4), parte(5), filas$estrato, codigo,
          filas$UE, apply(cifras, 1, paste, collapse = ","), sep = ",")
  )
}

# Tabla de datos de la edicion de 2019. `forma` = "tabulador" es la de los censos
# de 2004 a 2014 y "espacio", la del censo de 2019.
datos_2019 <- function(filas, forma) {
  # La rama 7225 sin desglose aparece una sola vez, como rama
  filas <- filas[!(filas$clave == "7225" & filas$nivel > 3), ]
  orden <- sort(variables, method = "radix")
  omitida <- filas$UE <= 2
  hueco <- if (forma == "tabulador") " " else ""
  cifras <- vapply(orden, function(v) {
    ifelse(omitida, hueco, sprintf("%.3f", filas$UE * multiplos[[v]]))
  }, character(nrow(filas)))
  extra <- vapply(valores_indicadores, function(x) ifelse(filas$UE == 1, hueco, sprintf("%.3f", x)), character(nrow(filas)))
  if (forma == "tabulador") {
    claves <- paste(paste0("\t", filas$entidad), paste0("\t", filas$municipio), filas$clave, sep = ",")
  } else {
    vacia <- function(x) ifelse(nzchar(x), x, " ")
    claves <- paste(paste0("\t", filas$entidad), vacia(filas$municipio), vacia(filas$clave), sep = ",")
  }
  c(
    paste(c("ENTIDAD", "MUNICIPIO", "CODIGO", "ID_ESTRATO", "UE", orden, indicadores), collapse = ","),
    paste0(paste(claves, filas$estrato, filas$UE, apply(cbind(cifras, extra), 1, paste, collapse = ","), sep = ","), ",")
  )
}

nombres_actividad <- c(
  "11" = "Agricultura, cr\u00eda y explotaci\u00f3n de animales, aprovechamiento forestal, pesca y caza",
  "114" = "Pesca, caza y captura", "1141" = "Pesca", "11411" = "Pesca", "114111" = "Pesca de camar\u00f3n",
  "31-33" = "Industrias manufactureras", "311" = "Industria alimentaria",
  "3118" = "Elaboraci\u00f3n de productos de panader\u00eda y tortillas",
  "31183" = "Elaboraci\u00f3n de tortillas de ma\u00edz y molienda de nixtamal",
  "311830" = "Elaboraci\u00f3n de tortillas de ma\u00edz y molienda de nixtamal",
  "46" = "Comercio al por menor",
  "461" = "Comercio al por menor de abarrotes, alimentos, bebidas, hielo y tabaco",
  "4611" = "Comercio al por menor de abarrotes y alimentos",
  "46111" = "Comercio al por menor en tiendas de abarrotes, ultramarinos y miscel\u00e1neas",
  "461110" = "Comercio al por menor en tiendas de abarrotes, ultramarinos y miscel\u00e1neas",
  "46112" = "Comercio al por menor de carnes", "461121" = "Comercio al por menor de carnes rojas",
  "72" = "Servicios de alojamiento temporal y de preparaci\u00f3n de alimentos y bebidas",
  "722" = "Servicios de preparaci\u00f3n de alimentos y bebidas",
  "7224" = "Centros nocturnos, bares, cantinas y similares",
  "72241" = "Centros nocturnos, bares, cantinas y similares",
  "722411" = "Centros nocturnos, discotecas y similares", "722412" = "Bares, cantinas y similares",
  "7225" = "Servicios de preparaci\u00f3n de alimentos y bebidas alcoh\u00f3licas y no alcoh\u00f3licas",
  "72251" = "Servicios de preparaci\u00f3n de alimentos y bebidas alcoh\u00f3licas y no alcoh\u00f3licas",
  "722513" = "Restaurantes con servicio de preparaci\u00f3n de antojitos",
  "722514" = "Restaurantes con servicio de preparaci\u00f3n de tacos y tortas"
)
clase_actividad <- function(clave) {
  ifelse(grepl("-", clave), "Sector", c("Sector", "Subsector", "Rama", "Subrama", "Clase")[nchar(clave) - 1])
}
entrecomillar <- function(x) ifelse(grepl(",", x), paste0("\"", x, "\""), x)
lugares <- data.frame(
  ent = rep(c("01", "06"), each = 3), nom_ent = rep(c("Aguascalientes", "Colima"), each = 3),
  abr = rep(c("Ags.", "Col."), each = 3), mun = rep(municipios, 2),
  nom_mun = c("Aguascalientes", "Asientos", "Calvillo", "Armer\u00eda", "Colima", "Comala")
)

catalogos_2024 <- function() {
  claves <- names(nombres_actividad)
  list(
    actividad = c(
      "CODIGO,DESC_CODIGO,CLASIFICADOR_CODIGO,", ",Sector Privado y empresas paraestatales ,Gran Sector ,",
      paste0(claves, ",", entrecomillar(nombres_actividad), ",", clase_actividad(claves), ", ")
    ),
    municipio = c(
      "CVEGEO,E03,NOM_ENT,NOM_ABR,E04,NOM_MUN",
      with(lugares, paste(paste0(ent, mun), ent, nom_ent, abr, mun, nom_mun, sep = ","))
    ),
    estrato = c(
      "ID_ESTRATO,DESC_ESTRATO", ",Suma de Estratos", "1,0 A 10", "2,11 a 50", "3,51 a 250", "4,251 y m\u00e1s",
      "99,Agrupados por Confidencialidad"
    )
  )
}
catalogos_2019 <- function() {
  claves <- names(nombres_actividad)
  list(
    actividad = c(
      "CODIGO,DESC_CODIGO,CLASIFICADOR_CODIGO", ",Sector Privado y Paraestatal,Gran Sector,",
      paste0(claves, ",", entrecomillar(nombres_actividad), ",", clase_actividad(claves), ",")
    ),
    municipio = c(
      "ENTIDAD,NOMBRE_ENTIDAD,MUNICIPIO,NOMBRE_MUNICIPIO", "\t,Nacional,\t,Total Nacional,",
      unlist(lapply(split(lugares, lugares$ent), function(x) {
        c(
          paste0("\t", x$ent[1], ",", x$nom_ent[1], ",\t,Total ", x$nom_ent[1], ","),
          paste0("\t", x$ent, ",", x$nom_ent, ",\t", x$mun, ",", x$nom_mun, ",")
        )
      }), use.names = FALSE)
    ),
    estrato = c(
      "ID_ESTRATO,DESC_ESTRATO", ",Sin estrato,", "1,0 A 10,", "2,11 a 50,", "3,51 a 250,", "4,251 y m\u00e1s,",
      "99,Estratos Agrupados,"
    )
  )
}

diccionario_2024 <- function() {
  describir <- function(v) {
    ifelse(v == "J300A", "\"Contribuciones patronales (millones de pesos): No incluye las cuotas del personal\r\n, solo las del patr\u00f3n.\"",
           ifelse(v == "H001A", "Personal ocupado total", paste("Variable", v)))
  }
  c(
    "COLUMNA,DESCRIPCION,TIPO_DATO,LONGITUD,CODIGO_VALIDO",
    "E03,Clave de la entidad federativa ,VARCHAR2,2,\"Vac\u00edo, 01 a 32\"",
    "E04,Clave del municipio,VARCHAR2,3,\"Vac\u00edo, 001 a 570\"",
    "SECTOR,Sector,VARCHAR2,5,\"Vac\u00edo, 11 a 81\"",
    "SUBSECTOR,Subsector,VARCHAR2,3,\"Vac\u00edo, 112 a 813\"",
    "RAMA,Rama,VARCHAR2,4,\"Vac\u00edo, 1125 a 8132\"",
    "SUBRAMA,Subrama,VARCHAR2,5,\"Vac\u00edo, 11251 a 81323\"",
    "CLASE,Clase,NUMBER,,\"Vac\u00edo, 112513 a 813230\"",
    "ID_ESTRATO,Clave del estrato,NUMBER,2,\"Vac\u00edo, 1 a 4 y 99\"",
    "CODIGO,C\u00f3digo que identifica las diversas actividades econ\u00f3micas,VARCHAR2,15,\"Vac\u00edo, 11 a 813230\"",
    "UE,Clave de la unidad econ\u00f3mica,NUMBER,7,1 a 9999999",
    paste0(variables, ",", describir(variables), ",NUMBER ,\"16,4\",0-999999999999.9999")
  )
}
diccionario_2019 <- function() {
  c(
    "COLUMNA,DESCRIPCION,TIPO_DATO,LONGITUD,CODIGO_VALIDO",
    "ENTIDAD,Clave de la entidad federativa ,Varchar,2,\"Vac\u00edo, 01 a 32\",",
    "MUNICIPIO,Clave del municipio,Varchar,3,\"Vac\u00edo, 001 a 570\",",
    "CODIGO,\"C\u00f3digo que identifica las diversas actividades econ\u00f3micas bajo estudio (Gran sector, Sector...).\",Varchar,10,\"Vac\u00edo, 11 a 81323\",",
    "ID_ESTRATO,Clave del estrato,Varchar,2,\"Vac\u00edo, 1 a 4 y 99\",",
    "UE,Clave de la  unidad economica,Varchar,8,1 a 99999999,",
    paste0(c(sort(variables, method = "radix"), indicadores), ",Variable,Decimal,\"15,3\",0-999999999999999.999,")
  )
}

# Zip ---------------------------------------------------------------------------------

imagen <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))

zip_2024 <- function(clave, censo, tabla) {
  catalogos <- catalogos_2024()
  escribir_zip_crudo(sprintf("conjunto_de_datos_ce_%s_%d_csv.zip", clave, censo), list(
    entrada("catalogos/"), entrada("conjunto_de_datos/"), entrada("diccionario_de_datos/"), entrada("metadatos/"),
    entrada("modelo_entidad_relacion/"),
    entrada("catalogos/tc_codigo_actividad.csv", en_bytes(catalogos$actividad)),
    entrada("catalogos/tc_entidad_municipio.csv", en_bytes(catalogos$municipio)),
    entrada(sprintf("catalogos/tc_estrato_ce%d.csv", censo), en_bytes(catalogos$estrato)),
    entrada(sprintf("conjunto_de_datos/tr_ce_%s_%d.csv", clave, censo), en_bytes(datos_2024(tabla))),
    entrada(sprintf("diccionario_de_datos/diccionario_de_datos_ce%d.csv", censo), en_bytes(diccionario_2024())),
    entrada(sprintf("metadatos/metadatos_ce_%d.txt", censo), en_bytes("Metadatos")),
    entrada(sprintf("modelo_entidad_relacion/modelo_er_ce%d.png", censo), imagen)
  ))
}

zip_2019 <- function(clave, censo, tabla) {
  catalogos <- catalogos_2019()
  forma <- if (censo == 2019) "espacio" else "tabulador"
  # Bitacora de correcciones: texto que casi no se comprime
  relleno <- vapply(1:120, function(i) paste((i * (1:12) * 7919) %% 9973, collapse = ","), character(1))
  de_datos <- list(
    entrada(sprintf(if (censo == 2019) "conjunto_de_datos/bitacora_de_cambios_ce%d_%s.csv" else
      "conjunto_de_datos/bitacora_cambios_ce%d_%s.csv", censo, clave), en_bytes(c("ENTIDAD,A111A_DECIA,A111A_DEBE_DECIR", relleno), TRUE)),
    entrada(sprintf("conjunto_de_datos/ce%d_%s.csv", censo, clave), en_bytes(datos_2019(tabla, forma), TRUE))
  )
  de_catalogos <- list(
    entrada("catalogos/tc_codigo_actividad.csv", en_bytes(catalogos$actividad, TRUE)),
    entrada("catalogos/tc_entidad_municipio.csv", en_bytes(catalogos$municipio, TRUE)),
    entrada(sprintf("catalogos/tc_estrato_ce%d.csv", censo), en_bytes(catalogos$estrato, TRUE))
  )
  diccionario <- entrada(sprintf("diccionario_de_datos/diccionario_de_datos_ce%d.csv", censo), en_bytes(diccionario_2019(), TRUE))
  metadatos <- entrada(sprintf("metadatos/metadatos_ce%d.txt", censo), en_bytes("Metadatos"))
  modelo <- entrada(sprintf("modelo_entidad_relacion/modelo_er_ce%d.png", censo), imagen)
  entradas <- if (censo == 2019) {
    c(de_datos, list(diccionario, metadatos, modelo), de_catalogos)
  } else {
    c(
      de_catalogos, list(entrada("catalogos/")), de_datos, list(entrada("conjunto_de_datos/")),
      list(metadatos, entrada("metadatos/"), diccionario, entrada("diccionario_de_datos/"), modelo,
           entrada("modelo_entidad_relacion/"))
    )
  }
  escribir_zip_crudo(sprintf("ce%d_%s_csv.zip", censo, clave), entradas)
}

ags <- hojas("01")
col <- hojas("06")
pais <- rbind(ags, col)

zip_2024("nac", 2024, filas(pais, nacional = TRUE))
zip_2024("ags", 2024, filas(ags))
zip_2024("col", 2024, filas(col))
zip_2024("ags", 2004, filas(ags, desglosa = FALSE, solo_suma = TRUE))
zip_2019("nac", 2004, filas(pais, nacional = TRUE, desglosa = FALSE))
zip_2019("ags", 2004, filas(ags, desglosa = FALSE))
zip_2019("col", 2019, filas(col))

creados <- list.files(destino, full.names = TRUE)
print(data.frame(archivo = basename(creados), kb = round(file.size(creados) / 1024, 1)))

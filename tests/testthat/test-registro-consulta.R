# Consulta del registro: lectura, revision, orden de los respaldos y copia
# guardada (R/registro-consulta.R). Ninguna de estas pruebas usa la red.

fecha <- function(registro) attr(registro, "generado")

# Copia del paquete -----------------------------------------------------------------

test_that("la copia del paquete trae todas las tablas, con sus tipos", {
  registro <- registro_paquete()
  expect_setequal(names(registro), c(
    "archivos", "poblacion_bases", "poblacion_tablas", "enadid_bases", "enadid_tablas", "enasem_bases", "enasem_tablas", "enif_bases", "enif_tablas",
    "enigh_tablas", "enut_bases", "enut_tablas", "ce_ediciones", "ca_tablas", "ca_solo_excel", "denue_ediciones",
    "ena_tablas", "ena_correcciones", "ena_solo_excel", "enaproce_bases", "enaproce_cuadros", "enaproce_sectores",
    "enaproce_correcciones", "endutih_bases", "endutih_tablas",
    "cem_productos", "cem_archivos", "dcah_productos", "dcah_archivos", "geol_capas", "geol_cartas",
    "mg_ediciones", "mg_productos", "mg_capas", "rnc_productos", "rnc_capas", "suelos_ediciones", "suelos_capas",
    "topo_productos", "topo_capas", "topo_entidades", "topo_nombres", "usyv_productos", "usyv_capas",
    "gobierno_modulos", "patrones", "versiones"
  ))
  expect_match(fecha(registro), "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
  expect_true(all(startsWith(attr(registro, "direcciones"), "https://")))
  for (nombre in names(registro)) {
    tabla <- registro[[nombre]]
    expect_s3_class(tabla, "data.frame", exact = TRUE)
    clases <- vapply(tabla, function(columna) class(columna)[1], character(1))
    esperadas <- registro_clases()[names(tabla)]
    esperadas[is.na(esperadas)] <- "character"
    expect_identical(unname(clases), unname(esperadas), info = nombre)
    if (nombre != "versiones") expect_gt(nrow(tabla), 0)
  }
  expect_true(registro_es_del_inegi(registro))
})

test_that("las tablas del registro concuerdan entre si", {
  registro <- registro_paquete()
  mg <- registro$mg_ediciones
  expect_true(all(mg$clave %in% registro$mg_productos$clave))
  expect_true(all(mg$via %in% c("A", "B", "P")))
  por_capa <- mg$via == "B"
  expect_true(all(mg$year[por_capa] %in% registro$mg_capas$year))
  expect_identical(nzchar(mg$ruta_nacional), por_capa)
  expect_identical(nzchar(mg$ruta_entidad), por_capa)
  # Cada edicion se distingue de las otras de su año, y cuando mucho una se
  # descarga sin indicar `version`
  expect_true(all(nzchar(mg$version) | nzchar(mg$etiqueta)))
  expect_true(all(tapply(mg$omision == "si", mg$year, sum) <= 1))
  expect_true(all(mg$omision[!mg$year %in% mg$year[duplicated(mg$year)]] == "si"))
  expect_setequal(unique(registro$rnc_capas$year), registro$rnc_productos$edicion)
  expect_setequal(unique(registro$suelos_capas$year), registro$suelos_ediciones$year)
  expect_setequal(unique(registro$usyv_capas$year), registro$usyv_productos$year)
  expect_setequal(unique(registro$dcah_archivos$year), registro$dcah_productos$year)
  # Cada version y resolucion del Continuo de Elevaciones Mexicano tiene sus 32 entidades
  cem <- registro$cem_archivos[registro$cem_archivos$entidad != "00", ]
  expect_identical(
    unique(paste(cem$year, cem$resolucion)), paste(registro$cem_productos$year, registro$cem_productos$resolucion)
  )
  expect_true(all(table(paste(cem$year, cem$resolucion)) == 32))
  for (nombre in c(
    "cem_archivos", "dcah_archivos", "geol_cartas", "mg_productos", "rnc_productos", "suelos_capas", "topo_productos",
    "usyv_productos"
  )) {
    expect_true(all(startsWith(registro[[nombre]]$ruta, "/")), info = nombre)
  }
  # Cada edicion de Topografia tiene sus capas, y cada capa, su nombre. Los archivos por entidad estan en otro
  # servidor del INEGI
  topo <- function(tabla) unique(paste(registro[[tabla]]$year, registro[[tabla]]$escala))
  expect_setequal(topo("topo_capas"), topo("topo_productos"))
  expect_true(all(topo("topo_entidades") %in% topo("topo_productos")))
  expect_setequal(registro$topo_nombres$capa, registro$topo_capas$capa)
  expect_true(all(startsWith(registro$topo_entidades$ruta, "https://gaia.inegi.org.mx/")))
  # Las capas de la carta geologica no tienen un producto: su direccion es la de cada carta
  geol <- registro$geol_capas
  expect_identical(startsWith(geol$ruta, "/"), geol$cobertura == "nacional")
  # Cada censo economico tiene una sola edicion por omision
  censos <- unlist(strsplit(registro$ce_ediciones$omision, " ", fixed = TRUE))
  expect_setequal(censos, as.character(unique(ce_archivos()$year)))
  expect_identical(anyDuplicated(censos), 0L)
  # Cada edicion del DENUE tiene sus archivos. La unica de su año se descarga sin
  # indicar `mes`; en los años con dos, cuando mucho una
  denue <- registro$denue_ediciones
  expect_true(all(denue$clave %in% denue_archivos()$edicion))
  expect_identical(anyDuplicated(denue$clave), 0L)
  expect_identical(substr(denue$clave, 1, 4), as.character(denue$year))
  con_mes <- nchar(denue$clave) > 4
  expect_identical(substr(denue$clave, 6, 7)[con_mes], sprintf("%02d", denue$mes)[con_mes])
  expect_true(all(denue$omision %in% c("si", "")))
  expect_true(all(tapply(denue$omision == "si", denue$year, sum) <= 1))
  expect_true(all(denue$omision[!denue$year %in% denue$year[duplicated(denue$year)]] == "si"))
  # Las tablas de una base pertenecen a una base que existe
  clave <- function(tabla) paste(tabla$programa, tabla$year, tabla$base)
  expect_true(all(clave(registro$poblacion_tablas) %in% clave(registro$poblacion_bases)))
  expect_setequal(unique(registro$enigh_tablas$programa), names(enigh_programas()))
  # Cada base de estas encuestas tiene su zip y sus tablas, y todas se ofrecen
  viviendas <- list(
    enadid = character(), enasem = character(), endutih = c("2015 ENT", "2016 ENT"), enif = c("2024 ENT"), enut = c("2019 CVE_ENT")
  )
  for (encuesta in names(viviendas)) {
    bases <- registro[[paste0(encuesta, "_bases")]]
    tablas <- registro[[paste0(encuesta, "_tablas")]]
    expect_identical(unique(paste(tablas$year, tablas$base)), paste(bases$year, bases$base))
    expect_identical(encuesta_ediciones(encuesta)[c("year", "base", "formato")], bases[c("year", "base", "formato")])
    expect_true(all(bases$formato %in% c("dbf", "csv")))
    expect_true(all(nzchar(bases$titulo)))
    # Los nombres se comparan en minusculas; las columnas van en mayusculas
    for (columna in c("base", "tabla", "archivos", "lugar")) {
      expect_identical(tablas[[columna]], tolower(tablas[[columna]]), info = paste(encuesta, columna))
    }
    expect_identical(tablas$llave, toupper(tablas$llave))
    expect_true(all(nzchar(tablas$archivos) & nzchar(tablas$llave)))
    # Donde la entidad es la de la vivienda, la base tiene esa tabla, con su columna
    de_otra <- encuesta_de_otra(tablas$entidad) & nzchar(tablas$entidad)
    de_vivienda <- merge(
      unique(stats::setNames(tablas[de_otra, c("year", "base", "entidad")], c("year", "base", "tabla"))),
      tablas[c("year", "base", "tabla", "entidad")]
    )
    expect_identical(paste(de_vivienda$year, de_vivienda$entidad), viviendas[[encuesta]])
  }
  expect_setequal(unique(registro$gobierno_modulos$programa), gobierno_programas()$programa)
  # Las expresiones regulares se pueden usar
  patrones <- c(
    registro$poblacion_bases$reconoce, registro$poblacion_bases$ruta, registro$poblacion_tablas$patron,
    registro$enigh_tablas$archivo, registro$enigh_tablas$patron, registro$enut_bases$archivo,
    registro$endutih_bases$archivo, registro$enadid_bases$archivo, registro$enasem_bases$archivo, registro$enif_bases$archivo,
    registro$gobierno_modulos$patron
  )
  for (patron in unique(patrones[nzchar(patrones)])) expect_no_error(grepl(patron, "texto"))
  expect_named(registro_partes("ce2019_ags", registro$ce_ediciones$archivo[2]), c("year", "entidad"))
  con_partes <- registro$patrones$patron[!grepl("_direccion$", registro$patrones$clave)]
  for (patron in con_partes) expect_no_error(registro_partes("texto", patron))
  expect_true(all(registro$versiones$funcion %in% bases_proyectos()))
})

test_that("el registro que se publica y la copia del paquete son el mismo", {
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  archivo <- file.path(raiz, "registro", "v1", "registro.json")
  skip_if(!file.exists(archivo), "El registro publicado no se incluye en esta copia del paquete")
  expect_identical(registro_leer(archivo), registro_paquete())
  # Y salen de los CSV de data-raw: si uno cambia, hay que correr data-raw/armar.R
  tablas <- c(
    archivos = "registro_inegi", mg_ediciones = "marcogeo_ediciones", mg_productos = "marcogeo_productos",
    mg_capas = "marcogeo_capas"
  )
  for (nombre in names(registro_paquete())) {
    csv <- if (nombre %in% names(tablas)) tablas[[nombre]] else nombre
    leida <- utils::read.csv(
      file.path(raiz, "data-raw", paste0(csv, ".csv")), encoding = "UTF-8", colClasses = "character",
      na.strings = character(), stringsAsFactors = FALSE
    )
    expect_identical(registro_tipificar(leida), registro_paquete()[[nombre]], ignore_attr = "row.names", info = nombre)
  }
})

# Lectura y revision -----------------------------------------------------------------

test_that("registro_leer() lee un registro, comprimido o sin comprimir", {
  registro <- registro_chico("2027-02-01", "https://otra.org/registro.json")
  archivo <- escribir_registro(registro)
  leido <- registro_leer(archivo)
  expect_identical(leido, registro)
  comprimido <- withr::local_tempfile()
  conexion <- gzfile(comprimido, "wb")
  writeBin(readBin(archivo, "raw", file.size(archivo)), conexion)
  close(conexion)
  expect_identical(registro_leer(comprimido), leido)
})

test_that("registro_leer() ignora lo que esta version no conoce", {
  registro <- registro_chico("2027-02-01")
  mas <- registro
  mas$archivos$columna_nueva <- "algo"
  mas$tabla_nueva <- data.frame(a = "1", b = "2")
  expect_identical(registro_leer(escribir_registro(mas)), registro)
})

test_that("una rama que agrega tablas o columnas reconoce el registro ya publicado", {
  # Lo usa la prueba en vivo: lo nuevo se publica cuando la rama llega a master
  publicado <- escribir_registro(registro_chico("2027-02-01"))
  comun <- registro_en_comun(publicado)
  expect_identical(attr(comun, "faltan"), character())
  expect_identical(registro_leer(publicado, modelo = comun), registro_leer(publicado))

  rama <- registro_paquete()
  rama$ce_ediciones$columna_nueva <- "x"
  rama$tabla_nueva <- data.frame(year = 2027L, ruta = "/nueva")
  expect_null(registro_leer(publicado, modelo = rama))
  comun <- registro_en_comun(publicado, modelo = rama)
  expect_identical(attr(comun, "faltan"), c("ce_ediciones$columna_nueva", "tabla_nueva"))
  expect_identical(registro_leer(publicado, modelo = comun), registro_leer(publicado))
})

test_that("registro_leer() rechaza lo que no es un registro completo", {
  registro <- registro_chico("2027-02-01")
  expect_false(is.null(registro_leer(escribir_registro(registro))))
  # Un archivo que no existe, cortado o de otra cosa
  expect_null(registro_leer(file.path(tempdir(), "no_existe.json")))
  texto <- readLines(escribir_registro(registro), warn = FALSE)
  escribir <- function(lineas) {
    archivo <- withr::local_tempfile(.local_envir = parent.frame(2))
    writeLines(lineas, archivo, useBytes = TRUE)
    archivo
  }
  expect_null(registro_leer(escribir(substr(texto, 1, nchar(texto) %/% 2))))
  expect_null(registro_leer(escribir("<html><body>Acepta las condiciones de la red</body></html>")))
  expect_null(registro_leer(escribir("[1, 2, 3]")))
  expect_null(registro_leer(escribir(character())))
  # Otra forma o una fecha que no lo es
  expect_null(registro_leer(escribir_registro(registro, esquema = 2)))
  expect_null(registro_leer(escribir_registro(registro, fecha = "ayer")))
  # Falta una tabla o una columna, o una tabla vino vacia
  expect_null(registro_leer(escribir_registro(registro[names(registro) != "enigh_tablas"] |>
    structure(generado = "2027-02-01"))))
  sin_columna <- registro
  sin_columna$archivos$url <- NULL
  expect_null(registro_leer(escribir_registro(sin_columna)))
  vacia <- registro
  vacia$archivos <- vacia$archivos[0, ]
  expect_null(registro_leer(escribir_registro(vacia)))
})

test_that("registro_leer() solo acepta direcciones del INEGI", {
  registro <- registro_chico("2027-02-01")
  ajenas <- c(
    "https://ejemplo.com/datos.zip", "http://www.inegi.org.mx/datos.zip", "https://www.inegi.org.mx.ejemplo.com/a.zip",
    "https://ejemplo.com/www.inegi.org.mx/a.zip", "ftp://www.inegi.org.mx/a.zip"
  )
  for (ajena in ajenas) {
    con_ajena <- registro
    con_ajena$archivos$url[2] <- ajena
    expect_null(registro_leer(escribir_registro(con_ajena)), label = ajena)
  }
  con_ajena <- registro
  con_ajena$mg_ediciones$ruta_entidad[1] <- "https://ejemplo.com/{clave}.zip"
  expect_null(registro_leer(escribir_registro(con_ajena)))
  # Los lugares donde se publica pueden ser de cualquier sitio seguro
  registro_seguro <- registro_leer(escribir_registro(
    structure(registro, direcciones = c("https://otra.org/r.json", "http://insegura.org/r.json"))
  ))
  expect_identical(attr(registro_seguro, "direcciones"), "https://otra.org/r.json")
})

# Orden de los respaldos --------------------------------------------------------------

test_that("el registro se consulta una vez al dia y se guarda una sola copia", {
  simulada <- consulta_simulada()
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2027-02-01")))
  expect_silent(registro <- registro_vigente())
  expect_identical(fecha(registro), "2027-02-01")
  expect_identical(simulada$consultas, "https://uno")
  expect_identical(list.files(dirname(simulada$copia)), "registro.json.gz")
  # En la misma sesion no se vuelve a consultar
  expect_silent(registro_vigente())
  expect_identical(simulada$consultas, "https://uno")
  # En otra sesion del mismo dia se usa la copia
  otra_sesion(simulada)
  expect_silent(registro <- registro_vigente())
  expect_identical(fecha(registro), "2027-02-01")
  expect_identical(simulada$consultas, character())
  # Al dia siguiente se consulta, y la copia se sustituye
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2027-03-01")))
  otra_sesion(simulada, dias = 1.1)
  expect_silent(registro <- registro_vigente())
  expect_identical(fecha(registro), "2027-03-01")
  expect_identical(simulada$consultas, "https://uno")
  expect_identical(list.files(dirname(simulada$copia)), "registro.json.gz")
  expect_identical(fecha(registro_leer(simulada$copia)), "2027-03-01")
})

test_that("una sesion larga vuelve a consultar el registro al dia siguiente", {
  simulada <- consulta_simulada()
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2027-02-01")))
  registro <- registro_vigente()
  expect_equal(as.numeric(difftime(attr(registro, "vence"), Sys.time(), units = "hours")), 24, tolerance = 0.01)
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2027-03-01")))
  attr(registro, "vence") <- Sys.time() - 1
  memoria_guardar("registro_vigente", registro)
  Sys.setFileTime(simulada$copia, Sys.time() - 25 * 3600)
  expect_identical(fecha(registro_vigente()), "2027-03-01")
})

test_that("si la primera direccion falla o entrega algo que no sirve, se usa la segunda", {
  bueno <- escribir_registro(registro_chico("2027-02-01"))
  ajeno <- registro_chico("2027-02-01")
  ajeno$archivos$url[1] <- "https://ejemplo.com/datos.zip"
  pagina <- withr::local_tempfile(lines = "<html>Sitio bloqueado</html>")
  primeras <- list(
    "no responde" = NULL, "pagina" = pagina, "ajeno" = escribir_registro(ajeno),
    "otra forma" = escribir_registro(registro_chico("2027-02-01"), esquema = 2)
  )
  for (caso in names(primeras)) {
    simulada <- consulta_simulada()
    simulada$en_linea <- c(list("https://dos" = bueno), stats::setNames(primeras[caso], "https://uno"))
    expect_silent(registro <- registro_vigente())
    expect_identical(fecha(registro), "2027-02-01", info = caso)
    expect_identical(simulada$consultas, c("https://uno", "https://dos"), info = caso)
  }
})

test_that("sin respuesta en linea se usa la ultima copia y, si no hay, la del paquete, con un mensaje", {
  simulada <- consulta_simulada()
  expect_message(
    registro <- registro_vigente(),
    "No se pudo consultar en l\u00ednea el registro .* la copia que trae el paquete, del 2027-01-15"
  )
  expect_identical(fecha(registro), "2027-01-15")
  expect_identical(simulada$consultas, c("https://uno", "https://dos"))
  expect_false(file.exists(simulada$copia))
  # El mensaje no se repite en la sesion y se vuelve a intentar una hora despues
  expect_silent(registro_vigente())
  expect_equal(as.numeric(difftime(attr(registro, "vence"), Sys.time(), units = "hours")), 1, tolerance = 0.01)

  simulada$en_linea <- list("https://dos" = escribir_registro(registro_chico("2027-02-01")))
  otra_sesion(simulada)
  registro_vigente()
  simulada$en_linea <- list()
  otra_sesion(simulada, dias = 40)
  expect_message(registro <- registro_vigente(), "la \u00faltima copia consultada, del 2027-02-01")
  expect_identical(fecha(registro), "2027-02-01")
})

test_that("un registro atrasado no hace retroceder a uno mas reciente", {
  simulada <- consulta_simulada()
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2027-03-01")))
  registro_vigente()
  # GitHub no responde y el respaldo todavia entrega el anterior
  simulada$en_linea <- list("https://dos" = escribir_registro(registro_chico("2027-02-01")))
  otra_sesion(simulada, dias = 2)
  expect_silent(registro <- registro_vigente())
  expect_identical(fecha(registro), "2027-03-01")
  expect_identical(fecha(registro_leer(simulada$copia)), "2027-03-01")
  # Un paquete recien actualizado trae un registro posterior al publicado y a la
  # copia guardada
  simulada <- consulta_simulada()
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2026-12-01")))
  expect_silent(registro <- registro_vigente())
  expect_identical(fecha(registro), "2027-01-15")
  expect_identical(simulada$consultas, c("https://uno", "https://dos"))
})

test_that("un registro corregido sustituye al que tenia un error, aunque sean del mismo dia", {
  # Asi se deshace un registro ya publicado (publicar-registro.yaml)
  simulada <- consulta_simulada()
  con_error <- registro_chico("2027-03-01")
  con_error$archivos <- con_error$archivos[1, ]
  simulada$en_linea <- list("https://uno" = escribir_registro(con_error))
  expect_identical(nrow(registro_vigente()$archivos), 1L)
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2027-03-01")))
  otra_sesion(simulada, dias = 1.1)
  expect_identical(nrow(registro_vigente()$archivos), 3L)
  expect_identical(nrow(registro_leer(simulada$copia)$archivos), 3L)
})

test_that("un registro sin un proyecto que descarga el paquete es anterior, aunque sea del mismo dia o posterior", {
  simulada <- consulta_simulada()
  # El paquete descarga un proyecto que se acaba de agregar; el registro de antes no
  # lo trae
  de_antes <- registro_chico("2027-01-15")
  propio <- de_antes
  propio$archivos$proyecto[3] <- "proyecto_nuevo"
  local_mocked_bindings(registro_paquete = function() propio)
  for (dia in c("2027-01-15", "2027-01-20")) {
    # En linea sigue el registro de antes: no sustituye al del paquete ni se guarda,
    # y como el sitio respondio, no hay aviso
    otra_sesion(simulada)
    attr(de_antes, "generado") <- dia
    simulada$en_linea <- list("https://uno" = escribir_registro(de_antes))
    expect_silent(registro <- registro_vigente())
    expect_identical(registro$archivos$proyecto, propio$archivos$proyecto, info = dia)
    expect_identical(fecha(registro), "2027-01-15", info = dia)
    expect_false(file.exists(simulada$copia), info = dia)
  }
  # Tampoco una copia guardada el mismo dia, antes de instalar esta version
  dir.create(dirname(simulada$copia), recursive = TRUE, showWarnings = FALSE)
  registro_guardar_copia(escribir_registro(de_antes))
  otra_sesion(simulada)
  expect_silent(registro <- registro_vigente())
  expect_identical(registro$archivos$proyecto, propio$archivos$proyecto)
  # El siguiente registro, que ya lo trae, si se usa
  siguiente <- propio
  attr(siguiente, "generado") <- "2027-02-01"
  otra_sesion(simulada, dias = 2)
  simulada$en_linea <- list("https://uno" = escribir_registro(siguiente))
  expect_identical(fecha(registro_vigente()), "2027-02-01")
  expect_true(file.exists(simulada$copia))
})

test_that("una copia guardada que no se puede leer no se usa", {
  simulada <- consulta_simulada()
  dir.create(dirname(simulada$copia), recursive = TRUE)
  writeLines("{ esto no es un registro", simulada$copia)
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2027-02-01")))
  expect_silent(registro <- registro_vigente())
  expect_identical(fecha(registro), "2027-02-01")
  expect_identical(fecha(registro_leer(simulada$copia)), "2027-02-01")
})

test_that("si la carpeta de la copia no se puede escribir, el registro se usa igual", {
  simulada <- consulta_simulada()
  # La carpeta no se puede crear, porque su nombre es el de un archivo
  estorbo <- withr::local_tempfile(lines = "archivo")
  simulada$copia <- file.path(estorbo, "importinegi", "registro.json.gz")
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2027-02-01")))
  expect_silent(registro <- registro_vigente())
  expect_identical(fecha(registro), "2027-02-01")
  expect_silent(registro_vigente())
  expect_identical(simulada$consultas, "https://uno")
})

test_that("el registro puede anunciar otro lugar, que se usa cuando los primeros fallan", {
  simulada <- consulta_simulada()
  con_anuncio <- registro_chico("2027-02-01", c("https://uno", "https://tres"))
  simulada$en_linea <- list("https://uno" = escribir_registro(con_anuncio))
  registro_vigente()
  # Un año despues, los dos lugares que conoce el paquete ya no existen
  simulada$en_linea <- list("https://tres" = escribir_registro(registro_chico("2028-02-01")))
  otra_sesion(simulada, dias = 365)
  expect_silent(registro <- registro_vigente())
  expect_identical(fecha(registro), "2028-02-01")
  expect_identical(simulada$consultas, c("https://uno", "https://dos", "https://tres"))
})

test_that("la opcion importinegi.registro y R CMD check apagan la consulta", {
  simulada <- consulta_simulada()
  simulada$en_linea <- list("https://uno" = escribir_registro(registro_chico("2027-02-01")))
  withr::with_options(list(importinegi.registro = "paquete"), {
    expect_silent(registro <- registro_vigente())
  })
  expect_identical(fecha(registro), "2027-01-15")
  withr::with_envvar(c("_R_CHECK_PACKAGE_NAME_" = "importinegi"), {
    expect_silent(registro <- registro_vigente())
  })
  expect_identical(fecha(registro), "2027-01-15")
  expect_identical(simulada$consultas, character())
  expect_false(file.exists(simulada$copia))
  for (valor in list("internet", NA_character_, TRUE, c("github", "paquete"))) {
    withr::with_options(list(importinegi.registro = valor), {
      expect_error(registro_vigente(), "La opci\u00f3n `importinegi.registro` debe ser")
    })
  }
})

test_that("bases_importinegi() y las funciones de descarga usan el registro consultado", {
  simulada <- consulta_simulada()
  completo <- local({
    del_paquete <- registro_interno
    del_paquete$enigh_tablas <- agregar_filas(
      del_paquete$enigh_tablas, del_paquete$enigh_tablas$programa == "enigh_ns" & del_paquete$enigh_tablas$year == 2024,
      year = 2026L
    )
    nuevas <- del_paquete$archivos[del_paquete$archivos$proyecto == "enigh_ns" & del_paquete$archivos$edicion %in% 2024, ]
    nuevas$edicion <- 2026L
    for (columna in c("ruta", "url")) nuevas[[columna]] <- gsub("2024", "2026", nuevas[[columna]], fixed = TRUE)
    del_paquete$archivos <- rbind(del_paquete$archivos, nuevas)
    structure(del_paquete, generado = "2027-08-01")
  })
  local_mocked_bindings(registro_paquete = function() registro_interno)
  expect_error(suppressMessages(enigh_ns(2026)), "`year = 2026` no est\u00e1 disponible")
  simulada$en_linea <- list("https://uno" = escribir_registro(completo))
  otra_sesion(simulada)
  bases <- bases_importinegi("enigh_ns")
  expect_identical(attr(bases, "registro"), "2027-08-01")
  expect_true(2026L %in% bases$year)
  expect_match(primera_descarga(enigh_ns(2026))$url, "/enigh/nc/2026/.*enigh2026_ns_concentradohogar_dbf[.]zip$")
  expect_identical(simulada$consultas, "https://uno")
})

# Solicitud ----------------------------------------------------------------------------

test_that("registro_pedir() descarga el registro y no se detiene si falla", {
  skip_if_not_installed("webfakes")
  archivo <- escribir_registro(registro_chico("2027-02-01"))
  comprimido <- withr::local_tempfile()
  conexion <- gzfile(comprimido, "wb")
  writeBin(readBin(archivo, "raw", file.size(archivo)), conexion)
  close(conexion)
  app <- webfakes::new_app()
  app$locals$comprimido <- comprimido
  app$get("/registro.json", function(req, res) {
    # Como GitHub y jsDelivr: el archivo va comprimido y se dice en la cabecera
    res$set_header("Content-Encoding", "gzip")
    res$set_header("X-Agente", req$get_header("User-Agent"))
    ruta <- req$app$locals$comprimido
    res$send(readBin(ruta, "raw", file.size(ruta)))
  })
  app$get("/bloqueado", function(req, res) res$send_status(403))
  servidor <- webfakes::local_app_process(app)
  destino <- withr::local_tempfile()
  expect_true(registro_pedir(servidor$url("/registro.json"), destino))
  expect_identical(fecha(registro_leer(destino)), "2027-02-01")
  expect_false(registro_pedir(servidor$url("/bloqueado"), destino))
  expect_false(registro_pedir(servidor$url("/no_existe"), destino))
  # Un servidor que no contesta
  expect_silent(resultado <- registro_pedir("http://127.0.0.1:9/registro.json", destino))
  expect_false(resultado)
  # Un registro que todavia no se publica
  expect_true(registro_pedir(archivo, destino))
  expect_identical(fecha(registro_leer(destino)), "2027-02-01")
})

test_that("la copia se guarda en la carpeta que R reserva para el paquete", {
  withr::local_envvar(R_USER_CACHE_DIR = file.path(tempdir(), "cache"))
  expect_identical(
    normalizePath(registro_ruta_copia(), winslash = "/", mustWork = FALSE),
    normalizePath(file.path(tempdir(), "cache", "R", "importinegi", "registro.json.gz"), winslash = "/", mustWork = FALSE)
  )
})

# Utilidades ----------------------------------------------------------------------------

test_that("registro_partes() y registro_llenar() leen y escriben los nombres del INEGI", {
  partes <- registro_partes(c("ce2019_ags", "otro", NA), "^ce(?<year>[0-9]{4})_(?<entidad>[a-z]+)$")
  expect_identical(partes, data.frame(year = c("2019", NA, NA), entidad = c("ags", NA, NA)))
  expect_identical(nrow(registro_partes(character(), "(?<year>[0-9]{4})")), 0L)
  expect_identical(registro_llenar("a_{year}_{capa}.zip", year = 2027, capa = "MUN"), "a_2027_MUN.zip")
  expect_identical(marcogeo_url_capa(2027, "06", "MUN"), inegi_url(
    "/contenidos/descargadenue/MGdescarga/MGN2027/06/2027_1_06_MUN.zip"
  ))
})

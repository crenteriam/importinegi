test_that("inegi_url() completa las rutas y pasa a https las direcciones del INEGI", {
  expect_identical(
    inegi_url("/contenidos/programas/enoe/15ymas/microdatos/2019trim1_dbf.zip"),
    "https://www.inegi.org.mx/contenidos/programas/enoe/15ymas/microdatos/2019trim1_dbf.zip"
  )
  expect_identical(inegi_url("programas/enoe/15ymas/"), "https://www.inegi.org.mx/programas/enoe/15ymas/")
  expect_identical(
    inegi_url("http://www.inegi.org.mx/contenidos/x.zip"),
    "https://www.inegi.org.mx/contenidos/x.zip"
  )
  expect_identical(
    inegi_url("http://internet.contenidos.inegi.org.mx/contenidos/x.zip"),
    "https://internet.contenidos.inegi.org.mx/contenidos/x.zip"
  )
  expect_identical(inegi_url("https://www.inegi.org.mx/a"), "https://www.inegi.org.mx/a")
  expect_identical(inegi_url("http://127.0.0.1:8080/a.zip"), "http://127.0.0.1:8080/a.zip")
  expect_identical(inegi_url(c("/a", "http://www.inegi.org.mx/b")),
                   c("https://www.inegi.org.mx/a", "https://www.inegi.org.mx/b"))
})

test_that("es_zip() distingue un zip real de una pagina HTML", {
  expect_true(es_zip(muestra("muestra_dbf.zip")))
  expect_false(es_zip(muestra("no_encontrada.html")))
  expect_false(es_zip(file.path(tempdir(), "archivo_que_no_existe.zip")))
  vacio <- tempfile()
  file.create(vacio)
  expect_false(es_zip(vacio))
})

test_that("ruta_cache() arma una ruta segura dentro de la carpeta de copia local", {
  withr::local_options(importinegi.cache_dir = file.path(tempdir(), "copia"))
  ruta <- ruta_cache("https://www.inegi.org.mx/contenidos/programas/enoe/2019trim1_dbf.zip?a=1&b=2")
  expect_identical(
    ruta,
    file.path(tempdir(), "copia", "contenidos/programas/enoe/2019trim1_dbf.zip_a_1_b_2")
  )
})

test_that("inegi_descargar() descarga un zip valido y devuelve su ruta", {
  servidor <- servidor_prueba()
  expect_message(
    ruta <- inegi_descargar(servidor$url("/datos/muestra_dbf.zip"), tamano = "1 KB"),
    "Descargando muestra_dbf.zip \\(1 KB\\)"
  )
  expect_true(file.exists(ruta))
  expect_true(es_zip(ruta))
  expect_identical(unname(tools::md5sum(ruta)), unname(tools::md5sum(muestra("muestra_dbf.zip"))))
  expect_match(ruta, "\\.zip$")
  expect_false(file.exists(paste0(ruta, ".parcial")))
})

test_that("inegi_descargar() respeta el destino y el modo silencioso", {
  servidor <- servidor_prueba()
  destino <- file.path(tempfile("carpeta_nueva_"), "mi_archivo.zip")
  expect_silent(ruta <- inegi_descargar(servidor$url("/datos/muestra_dbf.zip"),
                                        destino = destino, silencioso = TRUE))
  expect_identical(ruta, destino)
  expect_true(es_zip(destino))
})

test_that("inegi_descargar() detecta la pagina 'no encontrada' que el INEGI envia con codigo 200", {
  servidor <- servidor_prueba()
  destino <- tempfile(fileext = ".zip")
  expect_error(
    inegi_descargar(servidor$url("/datos/no_existe.zip"), destino = destino, silencioso = TRUE),
    "El INEGI no tiene publicado el archivo .*no_existe.zip"
  )
  expect_false(file.exists(destino))
  expect_false(file.exists(paste0(destino, ".parcial")))
})

test_that("inegi_descargar() explica los codigos de error del servidor", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0)
  expect_error(
    inegi_descargar(servidor$url("/datos/404.zip"), silencioso = TRUE),
    "El INEGI no tiene publicado el archivo"
  )
  expect_error(
    inegi_descargar(servidor$url("/datos/403.zip"), silencioso = TRUE),
    "El INEGI respondi\u00f3 con el c\u00f3digo 403"
  )
  expect_error(
    inegi_descargar(servidor$url("/datos/500.zip"), silencioso = TRUE),
    "despu\u00e9s de 3 intentos: el servidor respondi\u00f3 con el c\u00f3digo 500"
  )
})

test_that("inegi_descargar() reintenta cuando el servidor falla temporalmente", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0)
  ruta <- inegi_descargar(servidor$url("/datos/inestable.zip"), silencioso = TRUE)
  expect_true(es_zip(ruta))
  expect_identical(inegi_texto(servidor$url("/solicitudes")), "3")
})

test_that("inegi_descargar() se detiene despues del numero de intentos configurado", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0, importinegi.intentos = 2)
  expect_error(
    inegi_descargar(servidor$url("/datos/inestable.zip"), silencioso = TRUE),
    "despu\u00e9s de 2 intentos"
  )
  expect_identical(inegi_texto(servidor$url("/solicitudes")), "2")
})

test_that("inegi_descargar() da un mensaje claro cuando no hay conexion", {
  testthat::skip_on_cran()
  withr::local_options(importinegi.espera = 0, importinegi.intentos = 2)
  expect_error(
    inegi_descargar("http://127.0.0.1:9/datos/archivo.zip", silencioso = TRUE),
    "No se pudo completar la solicitud a http://127.0.0.1:9/datos/archivo.zip despu\u00e9s de 2 intentos.*Revisa tu conexi\u00f3n"
  )
})

test_that("la copia local evita descargar dos veces el mismo archivo", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.cache_dir = tempfile("copia_"), importinegi.espera = 0)
  url <- servidor$url("/datos/muestra_dbf.zip")
  expect_message(primera <- inegi_descargar(url, cache = TRUE), "Descargando")
  expect_true(startsWith(primera, getOption("importinegi.cache_dir")))
  expect_message(segunda <- inegi_descargar(url, cache = TRUE), "Usando la copia local")
  expect_identical(primera, segunda)

  # Una copia local danada no se reutiliza: se descarga de nuevo
  writeLines("<html>", primera)
  expect_message(tercera <- inegi_descargar(url, cache = TRUE), "Descargando")
  expect_true(es_zip(tercera))
})

test_that("sin pedirlo, no se escribe nada en la carpeta de copia local", {
  servidor <- servidor_prueba()
  carpeta <- tempfile("copia_")
  withr::local_options(importinegi.cache_dir = carpeta)
  inegi_descargar(servidor$url("/datos/muestra_dbf.zip"), silencioso = TRUE)
  expect_false(dir.exists(carpeta))
})

test_that("inegi_texto() devuelve el contenido y se identifica como importinegi", {
  servidor <- servidor_prueba()
  expect_match(inegi_texto(servidor$url("/pagina")), "<menu-gen idm=\"1780\"", fixed = TRUE)
  expect_match(inegi_texto(servidor$url("/pagina")), "Nueva construcci\u00f3n", fixed = TRUE)
  expect_match(inegi_texto(servidor$url("/agente")), "^importinegi/[0-9.]+ ")
  expect_error(inegi_texto(servidor$url("/datos/403.zip")), "c\u00f3digo 403")
})

test_that("se acepta una respuesta con una cabecera Content-Encoding que no es valida", {
  # Asi responde el catalogo de la Red Nacional de Metadatos del INEGI
  # ("Content-Encoding: UTF-8"). Sin desactivar la decodificacion de curl, la
  # descarga falla con "Unrecognized content encoding type".
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0, importinegi.intentos = 1)
  url <- servidor$url("/datos/codificacion_invalida.csv")

  ruta <- inegi_descargar(url, destino = tempfile(fileext = ".csv"), silencioso = TRUE)
  expect_identical(unname(tools::md5sum(ruta)), unname(tools::md5sum(muestra("utf8_bom.csv"))))
  expect_identical(leer_tabla(ruta)$ENTIDAD, c("01", "09", "19"))

  texto <- inegi_texto(url)
  expect_match(texto, "ENTIDAD,NOM_ENT,POBTOT,PROM_OCUP", fixed = TRUE)
  expect_match(texto, "Ciudad de M\u00e9xico", fixed = TRUE)
})

test_that("las solicitudes piden el contenido sin comprimir", {
  servidor <- servidor_prueba()
  expect_identical(inegi_texto(servidor$url("/cabeceras")), "Accept-Encoding: identity")
})

# Zip incompletos (H-18) --------------------------------------------------------------

# Copia de un archivo de muestra con solo sus primeros bytes
recortar <- function(archivo, fraccion = NULL, quitar = NULL, entorno = parent.frame()) {
  bytes <- readBin(archivo, what = "raw", n = file.size(archivo))
  cuantos <- if (is.null(quitar)) floor(length(bytes) * fraccion) else length(bytes) - quitar
  destino <- withr::local_tempfile(fileext = ".zip", .local_envir = entorno)
  writeBin(bytes[seq_len(cuantos)], destino)
  destino
}

test_that("zip_completo() distingue un zip completo de una descarga cortada", {
  completos <- c("muestra_dbf.zip", "anidado.zip", "sig/producto_889463526636_s.zip", "sig/zip64.zip",
                 "sig/capa_deflate64.zip", "intercensal/resultados2025_00.xlsx")
  for (archivo in completos) {
    expect_true(zip_completo(muestra(archivo)), info = archivo)
    # El principio del archivo empieza como un zip, pero le falta el final
    expect_true(es_zip(recortar(muestra(archivo), 0.5)), info = archivo)
    expect_false(zip_completo(recortar(muestra(archivo), 0.5)), info = archivo)
    expect_false(zip_completo(recortar(muestra(archivo), 0.95)), info = archivo)
    expect_false(zip_completo(recortar(muestra(archivo), quitar = 1)), info = archivo)
  }
  # Lo que no es un zip
  pagina <- withr::local_tempfile(fileext = ".zip")
  writeLines("<html>", pagina)
  expect_false(zip_completo(pagina))
  expect_false(zip_completo(file.path(tempdir(), "no_existe.zip")))
})

test_that("zip_completo() no se confunde con un zip guardado dentro de otro que quedo cortado", {
  # El producto trae un zip por entidad, sin comprimir. Cortado justo donde
  # termina el primero, el archivo acaba con el final de ese zip interno
  producto <- muestra("sig/producto_889463526636_s.zip")
  indice <- zip_indice_local(producto)
  expect_identical(indice$metodo, c(0, 0))
  bytes <- readBin(producto, what = "raw", n = file.size(producto))
  cortado <- withr::local_tempfile(fileext = ".zip")
  writeBin(bytes[seq_len(indice$fin[1])], cortado)
  expect_true(es_zip(cortado))
  expect_false(zip_completo(cortado))
})

test_that("zip_completo() acepta bytes de mas despues del final del zip", {
  bytes <- readBin(muestra("muestra_dbf.zip"), what = "raw", n = file.size(muestra("muestra_dbf.zip")))
  con_cola <- withr::local_tempfile(fileext = ".zip")
  writeBin(c(bytes, as.raw(rep(0, 12))), con_cola)
  expect_true(zip_completo(con_cola))
})

test_that("una descarga que llega cortada se repite y, si sigue cortada, se dice", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0, importinegi.intentos = 2)
  destino <- withr::local_tempfile(fileext = ".zip")
  mensajes <- testthat::capture_messages(
    expect_error(
      inegi_descargar(servidor$url("/datos/cortado.zip"), destino = destino, silencioso = TRUE),
      "La descarga de cortado.zip qued\u00f3 incompleta: al archivo recibido le falta el final. Intenta de nuevo m\u00e1s tarde."
    )
  )
  expect_match(mensajes, "La descarga de cortado.zip qued\u00f3 incompleta. Intento 2 de 2 ...", fixed = TRUE)
  expect_identical(inegi_texto(servidor$url("/cortados")), "2")
  # No queda el archivo ni su parcial
  expect_false(file.exists(destino))
  expect_false(file.exists(paste0(destino, ".parcial")))
})

test_that("si el segundo intento llega completo, la descarga cortada no se nota en el resultado", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0)
  expect_message(
    ruta <- inegi_descargar(servidor$url("/datos/cortado_una_vez.zip"), silencioso = TRUE),
    "La descarga de cortado_una_vez.zip qued\u00f3 incompleta. Intento 2 de 3 ...", fixed = TRUE
  )
  expect_true(zip_completo(ruta))
  expect_identical(unname(tools::md5sum(ruta)), unname(tools::md5sum(muestra("muestra_dbf.zip"))))
  expect_identical(inegi_texto(servidor$url("/cortados")), "2")
})

test_that("una copia local cortada no se reutiliza ni se guarda", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.cache_dir = tempfile("copia_"), importinegi.espera = 0, importinegi.intentos = 2)
  url <- servidor$url("/datos/muestra_dbf.zip")
  primera <- suppressMessages(inegi_descargar(url, cache = TRUE))
  # Se recorta a mano la copia que estaba bien: se descarga de nuevo
  bytes <- readBin(primera, what = "raw", n = file.size(primera))
  writeBin(bytes[seq_len(length(bytes) - 30)], primera)
  expect_true(es_zip(primera))
  expect_message(segunda <- inegi_descargar(url, cache = TRUE), "Descargando muestra_dbf.zip")
  expect_true(zip_completo(segunda))
  # Una descarga cortada no entra a la copia local
  cortada <- servidor$url("/datos/cortado.zip")
  expect_error(suppressMessages(inegi_descargar(cortada, cache = TRUE)), "qued\u00f3 incompleta")
  expect_false(file.exists(ruta_cache(cortada)))
})

# Reintentos (H-21, H-22, H-26) ----------------------------------------------------------

test_that("cada reintento se anuncia con su motivo", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0)
  mensajes <- testthat::capture_messages(inegi_descargar(servidor$url("/datos/inestable.zip"), silencioso = TRUE))
  expect_identical(
    mensajes,
    c("No se complet\u00f3 la solicitud: el servidor respondi\u00f3 con el c\u00f3digo 503. Intento 2 de 3 ...\n",
      "No se complet\u00f3 la solicitud: el servidor respondi\u00f3 con el c\u00f3digo 503. Intento 3 de 3 ...\n")
  )
})

test_that("se respeta la espera que pide el servidor (Retry-After)", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0)
  inicio <- Sys.time()
  expect_message(
    ruta <- inegi_descargar(servidor$url("/datos/espera.zip"), silencioso = TRUE),
    "el servidor respondi\u00f3 con el c\u00f3digo 429. Intento 2 de 3 en 1 s ...", fixed = TRUE
  )
  expect_gte(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 1)
  expect_true(zip_completo(ruta))
})

test_that("inegi_retry_after() lee los segundos y les pone un tope", {
  respuesta <- function(valor) httr2::response(status_code = 429, headers = if (is.null(valor)) list() else list(`Retry-After` = valor))
  expect_identical(inegi_retry_after(respuesta(NULL)), 0)
  expect_identical(inegi_retry_after(respuesta("20")), 20)
  expect_identical(inegi_retry_after(respuesta("900")), 60)
  # Una fecha o un valor que no es un numero no se usa
  expect_identical(inegi_retry_after(respuesta("Wed, 21 Oct 2026 07:28:00 GMT")), 0)
  expect_identical(inegi_retry_after(respuesta("-5")), 0)
})

test_that("inegi_motivo() traduce los motivos frecuentes y conserva el texto de curl", {
  falla <- function(texto) {
    structure(class = c("error", "condition"),
              list(message = "Failed to perform HTTP request.", parent = simpleError(texto)))
  }
  casos <- list(
    c("Recv failure: Connection reset by peer", "red", "la conexi\u00f3n se interrumpi\u00f3"),
    c("Could not resolve host: www.inegi.org.mx", "red", "no se encontr\u00f3 el servidor: revisa tu conexi\u00f3n a internet"),
    c("Couldn't connect to server", "red", "no se pudo conectar con el servidor"),
    c("Failed to connect to 127.0.0.1 port 9 after 0 ms: Connection refused", "red", "no se pudo conectar con el servidor"),
    c("Timeout was reached: Connection timed out after 30001 milliseconds", "red", "el servidor no respondi\u00f3"),
    c("Operation too slow. Less than 1 bytes/sec transferred the last 60 seconds", "red", "el servidor dej\u00f3 de enviar datos"),
    c("Timeout was reached: Operation timed out after 1000 milliseconds with 100 out of 551 bytes received", "tiempo",
      "se agot\u00f3 el tiempo m\u00e1ximo de la descarga"),
    c("Failed to open file D:\\contenidos\\x.zip.parcial", "disco", "no se pudo escribir el archivo"),
    c("Maximum file size exceeded", "tamano", "la respuesta mide m\u00e1s que lo pedido")
  )
  for (caso in casos) {
    motivo <- inegi_motivo(falla(caso[1]))
    expect_identical(motivo$clase, caso[2], info = caso[1])
    expect_identical(motivo$texto, paste0(caso[3], " (", caso[1], ")"), info = caso[1])
  }
  # Un motivo que no esta en la lista se deja como viene
  expect_identical(inegi_motivo(falla("Otra cosa"))$texto, "Otra cosa")
  expect_identical(inegi_motivo(simpleError("sin causa"))$texto, "sin causa")
})

test_that("sin conexion, el motivo se dice en espa\u00f1ol y se anuncia el reintento", {
  testthat::skip_on_cran()
  withr::local_options(importinegi.espera = 0, importinegi.intentos = 2)
  mensajes <- testthat::capture_messages(
    expect_error(
      inegi_descargar("http://127.0.0.1:9/datos/archivo.zip", silencioso = TRUE),
      "despu\u00e9s de 2 intentos: no se pudo conectar con el servidor \\(.*\\)\\. Revisa tu conexi\u00f3n a internet o intenta m\u00e1s tarde\\."
    )
  )
  expect_match(mensajes, "No se complet\u00f3 la solicitud: no se pudo conectar con el servidor .* Intento 2 de 2 \\.\\.\\.")
})

test_that("si se agota el tiempo m\u00e1ximo no se reintenta y el error dice c\u00f3mo ampliarlo", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0, importinegi.timeout = 2)
  expect_error(
    inegi_descargar(servidor$url("/datos/lento.zip"), silencioso = TRUE),
    "no termin\u00f3 en el tiempo m\u00e1ximo de 2 segundos. Con una conexi\u00f3n lenta, ampl\u00eda ese tiempo y repite la llamada: options\\(importinegi.timeout = 4\\)\\."
  )
  # Una sola solicitud
  withr::local_options(importinegi.timeout = 60)
  expect_identical(inegi_texto(servidor$url("/lentos")), "1")
})

# Opciones (H-23, H-29) --------------------------------------------------------------------

test_that("las opciones de descarga se validan antes de hacer una solicitud", {
  servidor <- servidor_prueba()
  url <- servidor$url("/datos/inestable.zip")
  casos <- list(
    list(list(importinegi.intentos = 0), "La opci\u00f3n `importinegi.intentos` debe ser un n\u00famero entero de 1 o m\u00e1s. Su valor por omisi\u00f3n es 3: options\\(importinegi.intentos = 3\\)\\."),
    list(list(importinegi.intentos = 2.5), "`importinegi.intentos` debe ser un n\u00famero entero de 1 o m\u00e1s"),
    list(list(importinegi.intentos = "tres"), "`importinegi.intentos` debe ser un n\u00famero entero"),
    list(list(importinegi.espera = -1), "La opci\u00f3n `importinegi.espera` debe ser un n\u00famero de 0 o m\u00e1s. Su valor por omisi\u00f3n es 2"),
    list(list(importinegi.timeout = 0), "La opci\u00f3n `importinegi.timeout` debe ser un n\u00famero de 1 o m\u00e1s. Su valor por omisi\u00f3n es 7200"),
    list(list(importinegi.timeout = NA), "`importinegi.timeout` debe ser un n\u00famero"),
    list(list(importinegi.cache = "si"), "La opci\u00f3n `importinegi.cache` debe ser TRUE o FALSE\\."),
    list(list(importinegi.cache = TRUE, importinegi.cache_dir = c("a", "b")),
         "La opci\u00f3n `importinegi.cache_dir` debe ser la ruta de una carpeta \\(un solo texto\\)\\.")
  )
  for (caso in casos) {
    withr::with_options(caso[[1]], {
      expect_error(inegi_descargar(url, silencioso = TRUE), caso[[2]], info = names(caso[[1]])[1])
    })
  }
  expect_identical(inegi_texto(servidor$url("/solicitudes")), "0")
})

test_that("todas las funciones revisan importinegi.cache antes de descargar", {
  llamadas <- list(
    ca = quote(ca(2022, tabla = "04")),
    ce = quote(ce(2024)),
    cndhe = quote(cndhe(2025, "estructura", "recursos humanos")),
    cndhf = quote(cndhf(2025, "proteccion", "hechos violatorios")),
    cnge = quote(cnge(2025, "administracion", "recursos humanos")),
    cngf = quote(cngf(2025, "administracion", "recursos humanos")),
    cngmd = quote(cngmd(2021, "ayuntamiento", "alcaldias")),
    cngspspe = quote(cngspspe(2020, "catastro", "recursos_humanos")),
    cnije = quote(cnije(2025, "estructura", "recursos humanos")),
    cntaippdpe = quote(cntaippdpe(2023, "estructura", "estruc_orga_rec")),
    cntaippdpf = quote(cntaippdpf(2023, "registro")),
    cpv_censo = quote(cpv_censo(2020, estado = "Colima")),
    cpv_conteo = quote(cpv_conteo(2005, estado = "Colima")),
    cpv_intercensal = quote(cpv_intercensal(2015, estado = "Colima")),
    denue_mapas = quote(denue_mapas(2025, estado = "Colima")),
    denue_tablas = quote(denue_tablas(2025, estado = "Colima")),
    enadid = quote(enadid(2023)),
    ena = quote(ena(2025, tabla = "gan19")),
    enaproce = quote(enaproce(2018, "micro", tabla = "1")),
    endutih = quote(endutih(2025)),
    enasem = quote(enasem(2024)),
    enif = quote(enif(2024)),
    enigh_nc = quote(enigh_nc(2014)),
    enigh_ns = quote(enigh_ns(2024)),
    enigh_tradicional = quote(enigh_tradicional(1984)),
    enoe = quote(enoe(2024, 1)),
    enut = quote(enut(2024)),
    etoe = quote(etoe(2020, "abril")),
    sig_cem = quote(sig_cem(2025, "Colima")),
    sig_dcah = quote(sig_dcah(2026, "Colima")),
    sig_geol = quote(sig_geol("minas")),
    sig_mg = quote(sig_mg(2025, "municipios", estado = "Colima")),
    sig_rnc = quote(sig_rnc(2024, "puente")),
    sig_suelos = quote(sig_suelos(2013, "perfiles")),
    sig_topo = quote(sig_topo(2026, "presa_l")),
    sig_usyv = quote(sig_usyv(2023, "union"))
  )
  withr::local_options(
    # Ahi no hay ningun servidor: si una funcion intentara descargar, el error seria otro
    importinegi.base = "http://127.0.0.1:9", importinegi.intentos = 1, importinegi.espera = 0,
    importinegi.registro_archivos = NULL, importinegi.cache = "si"
  )
  # Una funcion nueva se agrega aqui
  expect_setequal(names(llamadas), unique(bases_importinegi()$proyecto))
  opcionales <- list(sf = "^sig_(?!cem)|^denue_mapas$", terra = "^sig_cem$", readxl = "^enaproce$")
  for (paquete in names(opcionales)) {
    if (!requireNamespace(paquete, quietly = TRUE)) {
      llamadas <- llamadas[!grepl(opcionales[[paquete]], names(llamadas), perl = TRUE)]
    }
  }
  for (funcion in names(llamadas)) {
    avisos <- character()
    error <- tryCatch(
      withCallingHandlers(eval(llamadas[[funcion]]), message = function(m) {
        avisos <<- c(avisos, conditionMessage(m))
        invokeRestart("muffleMessage")
      }),
      error = conditionMessage
    )
    expect_identical(error, "La opci\u00f3n `importinegi.cache` debe ser TRUE o FALSE.", info = funcion)
    expect_false(any(grepl("^Descargando", avisos)), info = funcion)
  }
})

test_that("con un solo intento el error lo dice en singular", {
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0, importinegi.intentos = 1)
  expect_error(
    suppressMessages(inegi_descargar(servidor$url("/datos/inestable.zip"), silencioso = TRUE)),
    "despu\u00e9s de 1 intento: el servidor respondi\u00f3 con el c\u00f3digo 503"
  )
})

test_that("la carpeta de la copia local se lee sin barras al final", {
  withr::local_options(importinegi.cache_dir = "D:/")
  expect_identical(inegi_cache_dir(), "D:")
  expect_identical(ruta_cache("https://www.inegi.org.mx/contenidos/a/b.zip"), "D:/contenidos/a/b.zip")
  withr::local_options(importinegi.cache_dir = "/tmp/copia//")
  expect_identical(inegi_cache_dir(), "/tmp/copia")
  withr::local_options(importinegi.cache_dir = "C:\\datos\\")
  expect_identical(inegi_cache_dir(), "C:\\datos")
  withr::local_options(importinegi.cache_dir = "/tmp/copia")
  expect_identical(inegi_cache_dir(), "/tmp/copia")
})

test_that("si la carpeta de destino no se puede crear, el error lo dice y no se descarga", {
  servidor <- servidor_prueba()
  # Un archivo ocupa el lugar de la carpeta de la copia local
  ocupado <- withr::local_tempfile()
  writeLines("x", ocupado)
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = ocupado, importinegi.espera = 0)
  expect_error(
    suppressMessages(inegi_descargar(servidor$url("/datos/inestable.zip"))),
    "No se pudo crear la carpeta .*, donde se guardar\u00eda la descarga. Revisa la opci\u00f3n `importinegi.cache_dir`\\."
  )
  expect_identical(inegi_texto(servidor$url("/solicitudes")), "0")
})

test_that("nombre_inegi() recuerda el nombre del archivo que se descarg\u00f3", {
  servidor <- servidor_prueba()
  ruta <- inegi_descargar(servidor$url("/datos/muestra_dbf.zip"), silencioso = TRUE)
  expect_match(basename(ruta), "^importinegi_")
  expect_identical(nombre_inegi(ruta), "muestra_dbf.zip")
  expect_identical(nombre_inegi("/tmp/otro.zip"), "otro.zip")
})

test_that("cada descarga se recibe en un archivo parcial propio, que no queda en la carpeta", {
  carpeta <- withr::local_tempdir()
  destino <- file.path(carpeta, "archivo.zip")
  parciales <- c(ruta_parcial(destino), ruta_parcial(destino))
  expect_false(identical(parciales[1], parciales[2]))
  # dirname() escribe la ruta con "/" tambien en Windows: se comparan dos rutas que pasaron por ella
  expect_identical(dirname(parciales), rep(dirname(destino), 2))
  expect_match(basename(parciales), "^archivo[.]zip[.].*[.]parcial$")
  servidor <- servidor_prueba()
  withr::local_options(importinegi.espera = 0, importinegi.intentos = 1)
  expect_error(inegi_descargar(servidor$url("/datos/cortado.zip"), destino = destino, silencioso = TRUE), "incompleta")
  expect_error(inegi_descargar(servidor$url("/datos/500.zip"), destino = destino, silencioso = TRUE), "500")
  inegi_descargar(servidor$url("/datos/muestra_dbf.zip"), destino = destino, silencioso = TRUE)
  expect_identical(list.files(carpeta), "archivo.zip")
})

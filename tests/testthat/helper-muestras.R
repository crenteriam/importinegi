# Archivos de muestra para las pruebas (tests/testthat/fixtures).
muestra <- function(nombre) {
  testthat::test_path("fixtures", nombre)
}

leer_muestra <- function(nombre) {
  paste(readLines(muestra(nombre), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

# Servidor HTTP local que imita las respuestas del sitio del INEGI.
servidor_prueba <- function(entorno = parent.frame()) {
  testthat::skip_if_not_installed("webfakes")
  testthat::skip_on_cran()
  app <- webfakes::new_app()
  # Para leer el cuerpo de las consultas en JSON (servicio de productos)
  app$use(webfakes::mw_json())
  app$locals$carpeta <- normalizePath(testthat::test_path("fixtures"))
  app$locals$solicitudes <- 0

  # Archivo que si existe
  app$get("/datos/muestra_dbf.zip", function(req, res) {
    res$send_file("muestra_dbf.zip", root = req$app$locals$carpeta)
  })
  # Archivo inexistente: el INEGI responde 200 con una pagina HTML
  app$get("/datos/no_existe.zip", function(req, res) {
    res$set_status(200L)
    res$set_type("text/html")
    res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
  })
  app$get("/datos/404.zip", function(req, res) res$send_status(404L))
  app$get("/datos/403.zip", function(req, res) res$send_status(403L))
  app$get("/datos/500.zip", function(req, res) res$send_status(500L))
  # Falla dos veces con 503 y funciona a la tercera
  app$get("/datos/inestable.zip", function(req, res) {
    locales <- req$app$locals
    locales$solicitudes <- locales$solicitudes + 1
    if (locales$solicitudes < 3) {
      res$send_status(503L)
    } else {
      res$send_file("muestra_dbf.zip", root = locales$carpeta)
    }
  })
  app$get("/solicitudes", function(req, res) {
    res$send(as.character(req$app$locals$solicitudes))
  })
  # Descargas cortadas: el servidor envia solo el principio del zip, con codigo
  # 200 y el tamaño de lo que envia, como cuando una transferencia llega corta
  # sin que curl lo note. "/datos/cortado.zip", siempre la mitad;
  # "/datos/cortado_una_vez.zip", el 95 % la primera vez y completo despues.
  app$locals$cortados <- 0
  app$get("/datos/cortado.zip", function(req, res) {
    locales <- req$app$locals
    locales$cortados <- locales$cortados + 1
    archivo <- file.path(locales$carpeta, "muestra_dbf.zip")
    bytes <- readBin(archivo, what = "raw", n = file.size(archivo))
    res$set_type("application/zip")
    res$send(bytes[seq_len(floor(length(bytes) / 2))])
  })
  app$get("/datos/cortado_una_vez.zip", function(req, res) {
    locales <- req$app$locals
    locales$cortados <- locales$cortados + 1
    if (locales$cortados == 1) {
      archivo <- file.path(locales$carpeta, "muestra_dbf.zip")
      bytes <- readBin(archivo, what = "raw", n = file.size(archivo))
      res$set_type("application/zip")
      res$send(bytes[seq_len(floor(length(bytes) * 0.95))])
    } else {
      res$send_file("muestra_dbf.zip", root = locales$carpeta)
    }
  })
  app$get("/cortados", function(req, res) {
    res$send(as.character(req$app$locals$cortados))
  })
  # El servidor pide esperar (429 con Retry-After) la primera vez
  app$locals$esperas <- 0
  app$get("/datos/espera.zip", function(req, res) {
    locales <- req$app$locals
    locales$esperas <- locales$esperas + 1
    if (locales$esperas == 1) {
      res$set_header("Retry-After", "1")
      res$send_status(429L)
    } else {
      res$send_file("muestra_dbf.zip", root = locales$carpeta)
    }
  })
  # Respuesta que tarda mas que el tiempo maximo que fija la prueba
  app$locals$lentos <- 0
  app$get("/datos/lento.zip", function(req, res) {
    if (is.null(res$locals$visto)) {
      res$locals$visto <- TRUE
      req$app$locals$lentos <- req$app$locals$lentos + 1
      return(res$delay(5))
    }
    res$send_file("muestra_dbf.zip", root = req$app$locals$carpeta)
  })
  app$get("/lentos", function(req, res) {
    res$send(as.character(req$app$locals$lentos))
  })
  app$get("/agente", function(req, res) {
    res$send(req$get_header("User-Agent"))
  })
  app$get("/pagina", function(req, res) {
    res$send_file("pagina_programa.html", root = req$app$locals$carpeta)
  })
  # Exportacion del catalogo de la Red Nacional de Metadatos
  app$locals$consultas_catalogo <- 0
  app$locals$ultimo_ps <- ""
  app$get("/rnm/index.php/catalog/export/csv", function(req, res) {
    locales <- req$app$locals
    locales$consultas_catalogo <- locales$consultas_catalogo + 1
    locales$ultimo_ps <- req$query$ps
    # El servidor real envia esta cabecera, que no es valida (Content-Encoding
    # es para compresion): los navegadores la ignoran, pero curl la rechaza si
    # no se le indica que no decodifique el contenido.
    res$set_header("Content-Encoding", "UTF-8")
    res$set_header("Content-Disposition", "attachment;filename=search.csv")
    res$send_file("catalogo_rnm.csv", root = locales$carpeta)
  })
  # Servicio JSON del catalogo: declara cuantos proyectos tiene (los 8 de la
  # muestra). catalogo_inegi() lo usa para comprobar que el catalogo llego completo.
  app$get("/rnm/index.php/api/catalog/search", function(req, res) {
    res$send_json(text = "{\"result\":{\"found\":8,\"total\":8,\"limit\":1,\"offset\":0,\"rows\":[]}}")
  })
  app$get("/datos/codificacion_invalida.csv", function(req, res) {
    res$set_header("Content-Encoding", "UTF-8")
    res$send_file("utf8_bom.csv", root = req$app$locals$carpeta)
  })
  app$get("/cabeceras", function(req, res) {
    res$send(paste0("Accept-Encoding: ", req$get_header("Accept-Encoding")))
  })
  app$get("/rnm/consultas", function(req, res) {
    res$send(paste(req$app$locals$consultas_catalogo, req$app$locals$ultimo_ps))
  })
  # Paginas de programa y servicio de descargas, como en el sitio del INEGI.
  # La pagina de la ETOE esta en la seccion de investigacion.
  app$get(webfakes::new_regexp("^/(programas|investigacion)/.+/$"), function(req, res) {
    res$send_file("pagina_programa.html", root = req$app$locals$carpeta)
  })
  app$get(
    "/app/api/descarga/componente/descargamasiva/lista/archivoscompaginacion",
    function(req, res) {
      if (identical(req$query$idBiinegi, "1780") && identical(req$query$tipodocto, "4")) {
        res$send_file("api_1780.json", root = req$app$locals$carpeta)
      } else if (identical(req$query$idBiinegi, "0") && identical(req$query$tipodocto, "6")) {
        # Directorio de establecimientos: el area 0 son los archivos por
        # actividad y las demas, los de cada entidad
        area <- as.integer(req$query$areaGeografica)
        archivo <- if (area == 0) "api_directorio_0.json" else "api_directorio_EE.json"
        texto <- readLines(file.path(req$app$locals$carpeta, "denue", archivo), warn = FALSE, encoding = "UTF-8")
        res$set_type("application/json")
        res$send(gsub("EE", sprintf("%02d", area), paste(texto, collapse = ""), fixed = TRUE))
      } else {
        res$set_type("application/json")
        res$send("[]")
      }
    }
  )
  # Archivos de las Encuestas Intercensales (2015 y 2025), en las rutas del
  # registro del paquete. Responde con las muestras de fixtures/intercensal para
  # Aguascalientes (01), Colima (06), el archivo nacional de la muestra de 2025 y
  # el XLSX de los resultados de 2025; para el resto, como el INEGI cuando un
  # archivo no existe.
  app$get(webfakes::new_regexp("^/contenidos/programas/(intercensal/2015|eic/2025)/microdatos/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      muestra2015 = "/intercensal/2015/microdatos/eic2015_([0-9]{2})_csv[.]zip$",
      muestra2025 = "/eic/2025/microdatos/eic2025_micro_([0-9]{2})_csv[.]zip$",
      resultados2025 = "/eic/2025/microdatos/eic2025_micro_(105)[.]xlsx$"
    )
    archivo <- NA_character_
    for (nombre in names(reglas)) {
      hallado <- regmatches(req$path, regexec(reglas[[nombre]], req$path))[[1]]
      if (length(hallado) == 2) {
        archivo <- if (nombre == "resultados2025") "resultados2025_00.xlsx" else paste0(nombre, "_", hallado[2], ".zip")
        break
      }
    }
    carpeta <- file.path(locales$carpeta, "intercensal")
    if (!is.na(archivo) && file.exists(file.path(carpeta, archivo))) {
      res$send_file(archivo, root = carpeta)
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos de los Conteos de Poblacion y Vivienda (1995 y 2005), en las rutas
  # del registro del paquete. Responde con las muestras de fixtures/conteo para
  # Aguascalientes (01), Colima (06) y el archivo nacional; para el resto, como
  # el INEGI cuando un archivo no existe. Va antes que la ruta del censo, que
  # atiende las demas direcciones de ccpv.
  app$get(webfakes::new_regexp("^/contenidos/programas/ccpv/(1995|2005)/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    year <- sub("^/contenidos/programas/ccpv/([0-9]{4})/.*$", "\\1", req$path)
    reglas <- c(
      iter = "/microdatos/iter/([0-9]{2})_",
      muestra = "/microdatos/cpv95_([0-9]{2})_|/microdatos/muestra/cpv2005_([0-9]{2})_",
      viviendas = "/microdatos/viviendas/vivloc2005_([0-9]{2}|nal)_"
    )
    archivo <- NA_character_
    for (nombre in names(reglas)) {
      hallado <- regmatches(req$path, regexec(reglas[[nombre]], req$path))[[1]]
      clave <- hallado[-1][nzchar(hallado[-1])]
      if (length(clave) == 1) {
        archivo <- paste0(nombre, year, "_", sub("^nal$", "00", clave), ".zip")
        break
      }
    }
    carpeta <- file.path(locales$carpeta, "conteo")
    if (!is.na(archivo) && file.exists(file.path(carpeta, archivo))) {
      res$send_file(archivo, root = carpeta)
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo de Poblacion y Vivienda, en las rutas del registro del
  # paquete. Responde con las muestras de fixtures/censo para Colima (06),
  # Nayarit (18) y el archivo nacional; para el resto, como el INEGI cuando un
  # archivo no existe: codigo 200 y una pagina HTML.
  app$locals$descargas_censo <- 0
  app$get(webfakes::new_regexp("^/contenidos/programas/ccpv/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      ageb = "/iter/+ageb_manzana/+([0-9]{2})_",
      iter = "/microdatos/iter/([0-9]{2})_",
      muestra2010 = "/mpv/MC2010_([0-9]{2})_",
      muestra2000 = "/muestra/cgpv2000_([0-9]{2})_",
      muestra1990 = "/cgpv90p_([0-9]{2})_",
      localidades = "/cinco_mil_menos/resloc_([0-9]{2}|nal)_",
      entorno = "/urbano/MANZANA_EU_([0-9]{2})_",
      iter2020 = "/datosabiertos/iter/iter_([0-9]{2})_cpv2020_|/microdatos/iter/ITER_([0-9]{2}|NAL)_2020_",
      entorno2020 = "/microdatos/ceu/Censo2020_CEU_([a-z]+)_",
      ageb2020 = "/microdatos/ageb_manzana/RESAGEBURB_([0-9]{2})_2020_",
      muestra2020 = "/microdatos/Censo2020_CA_([a-z]+)_",
      localidades2020 = "/microdatos/cl/Censo2020_CL_([a-z]+)_"
    )
    # En 2020 algunos archivos se nombran con la abreviatura de la entidad
    abreviaturas <- c(col = "06", nay = "18", eum = "00")
    archivo <- NA_character_
    for (nombre in names(reglas)) {
      hallado <- regmatches(req$path, regexec(reglas[[nombre]], req$path))[[1]]
      clave <- hallado[-1][nzchar(hallado[-1])]
      if (length(clave) == 1) {
        clave <- sub("^nal$", "00", tolower(clave))
        if (clave %in% names(abreviaturas)) {
          clave <- abreviaturas[[clave]]
        }
        archivo <- paste0(nombre, "_", clave, ".zip")
        break
      }
    }
    carpeta <- file.path(locales$carpeta, "censo")
    if (!is.na(archivo) && file.exists(file.path(carpeta, archivo))) {
      res$send_file(archivo, root = carpeta)
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo Nacional de Gobiernos Municipales, en las rutas del
  # registro del paquete. Responde con las muestras de fixtures/gobierno (dos temas
  # de 2011, uno en CSV y otro en DBF; dos de 2015 y de 2019, tres de 2021, y uno de
  # 2013, 2023 y 2025); para el resto, como el INEGI cuando un archivo no existe.
  app$get(webfakes::new_regexp("^/contenidos/programas/cngmd/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      cngmd2025_ayuntamientos = "/2025/datosabiertos/conjunto_de_datos_ayuntamientos_cngmd2025_csv[.]zip$",
      cngmd2021_alcaldias = "/2021/datosabiertos/m1/alcaldias_cdmx_cngmd2021_csv[.]zip$",
      cngmd2019_actividad = "/2019/datosabiertos/m1/actividad_ayuntami_cngmd2019_csv[.]zip$",
      cngmd2015_estructura = "/2015/datosabiertos/m1/conjunto_de_datos_estruct_aytto_cngmd2015_csv[.]zip$",
      cngmd2013_recursos = "/2013/datosabiertos/recursos_cngmd2013_csv[.]zip$",
      cngmd2011_comisiones = "/2011/datosabiertos/ayu_comisiones_cngmd2011_csv[.]zip$",
      cngmd2011_agua = "/2011/microdatos/agua_cngmd2011_dbf[.]zip$",
      cngmd2021_agua = "/2021/datosabiertos/m5/administracion_cngmd2021_csv[.]zip$",
      cngmd2023_agua = "/2023/datosabiertos/m6/administracion_cngmd2023_csv[.]zip$",
      cngmd2019_residuos = "/2019/datosabiertos/m6/disp_final_rsu_cngmd2019_csv[.]zip$",
      cngmd2015_estadistica = "/2015/datosabiertos/m2/Act_estadis_geograficas_cngmd2015_csv[.]zip$",
      cngmd2021_disposicion = "/2021/datosabiertos/m3/puest_disposi_cngmd2021_csv[.]zip$"
    )
    archivo <- names(reglas)[vapply(reglas, function(regla) grepl(regla, req$path), logical(1))]
    if (length(archivo) == 1) {
      res$send_file(paste0(archivo, ".zip"), root = file.path(locales$carpeta, "gobierno"))
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo Nacional de Gobiernos Estatales, en las rutas del registro del
  # paquete. Responde con las muestras de fixtures/cnge (tres temas de 2025, cuatro de
  # 2021 y dos de cada una de las demas ediciones); para el resto, como el INEGI cuando
  # un archivo no existe. En 2025, otro modulo tiene un tema cuyo archivo se llama igual que el de la
  # estructura organizacional, en otra carpeta.
  app$get(webfakes::new_regexp("^/contenidos/programas/cnge/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      cnge2025_recursos = "/2025/datosabiertos/m1/conjunto_de_datos_rec_huma_cnge2025_csv[.]zip$",
      cnge2025_estructura = "/2025/datosabiertos/m1/conjunto_de_datos_estruc_orga_infra_cnge2025_csv[.]zip$",
      cnge2025_predial = "/2025/datosabiertos/m7/conjunto_de_datos_impuesto_predial_cnge2025_csv[.]zip$",
      cnge2024_alojamientos = "/2024/datosabiertos/m1/aloja_asist_social_cnge2024_csv[.]zip$",
      cnge2024_clima = "/2024/datosabiertos/m5/cambio_climatico_cnge2024_csv[.]zip$",
      cnge2023_otros = "/2023/datosabiertos/m6/otros_temas_cnge2023_csv[.]zip$",
      cnge2023_productivo = "/2023/datosabiertos/m6/gobierno_medio_ambiente_cnge2023_csv[.]zip$",
      cnge2022_resguardo = "/2022/datosabiertos/m1/tecnologia_resguardo_cnge2022_csv[.]zip$",
      cnge2022_certificacion = "/2022/datosabiertos/m2/certificacion_ambiental_cnge2022_csv[.]zip$",
      cnge2021_justicia = "/2021/datosabiertos/m3/recursos_humanos_cnge2021_csv[.]zip$",
      cnge2021_atmosfera = "/2021/datosabiertos/m2/atmosfera_cnge2021_csv[.]zip$",
      cnge2021_faltas = "/2021/datosabiertos/m3/proced_admin_iniciados_cnge2021_csv[.]zip$",
      cnge2021_tramites = "/2021/datosabiertos/m1/tram_serv_inscri_cnge2021_csv[.]zip$"
    )
    archivo <- names(reglas)[vapply(reglas, function(regla) grepl(regla, req$path), logical(1))]
    if (length(archivo) == 1) {
      res$send_file(paste0(archivo, ".zip"), root = file.path(locales$carpeta, "cnge"))
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo Nacional de Gobierno, Seguridad Publica y Sistema
  # Penitenciario Estatales, en las rutas del registro del paquete. Responde con las
  # muestras de fixtures/cngspspe (tres temas de 2020; dos de 2017, de 2018 y de 2019,
  # y uno de cada una de las demas ediciones, menos la de 2013); los que terminan en
  # _dbf son los microdatos del mismo tema. Para el resto, responde como el INEGI cuando
  # un archivo no existe.
  app$get(webfakes::new_regexp("^/contenidos/programas/cngspspe/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      cngspspe2020_recursos = "/2020/datosabiertos/m1/recursos_humanos_cngspspe2020_csv[.]zip$",
      cngspspe2020_delitos = "/2020/datosabiertos/m2/presunto_delito_interpolic_cngspspe2020_csv[.]zip$",
      cngspspe2020_mando = "/2020/datosabiertos/m2/asociacion_interinstitu_segpublic_cngspspe2020_csv[.]zip$",
      cngspspe2019_ambiente = "/2019/datosabiertos/m4/medio_ambiente_cngspspe2019_csv[.]zip$",
      cngspspe2019_adolescentes = "/2019/datosabiertos/m3/adolesce_trata_ext_cngspspe2019_csv[.]zip$",
      cngspspe2019_adolescentes_dbf = "/2019/microdatos/m3/Adolesce_trata_ext_cngspspe2019_dbf[.]zip$",
      cngspspe2018_movilidad = "/2018/datosabiertos/m1/movilidad_cngspspe2018_csv[.]zip$",
      cngspspe2018_estructura = "/2018/datosabiertos/m1/estructura_rechuma_cngspspe2018_csv[.]zip$",
      cngspspe2018_estructura_dbf = "/2018/microdatos/m1/Estructura_rechuma_cngspspe2018_dbf[.]zip$",
      cngspspe2017_ambiente = "/2017/microdatos/m4/Medio_amb_cngspspe2017_dbf[.]zip$",
      cngspspe2017_delitos = "/2017/datosabiertos/m2/InterPrInfraDelVic_cngspspe2017_csv[.]zip$",
      cngspspe2016_ambiente = "/2016/datosabiertos/m4/Medio_ambiente_cngspspe2016_csv[.]zip$",
      cngspspe2015_transparencia = "/2015/datosabiertos/m1/transparencia_cngspspe2015_csv[.]zip$",
      cngspspe2015_transparencia_dbf = "/2015/microdatos/m1/transparencia_cngspspe2015_dbf[.]zip$",
      cngspspe2014_infraestructura = "/2014/datosabiertos/SP_Infraestructura_cngspspe2014_csv[.]zip$",
      cngspspe2012_ejercicio = "/2012/datosabiertos/sp_ejercicio_cngspspe2012_csv[.]zip$",
      cngspspe2011_recursos = "/2011/datosabiertos/Modulo_1_Administracion_publica/ape_recursos_cngspspe2011_csv[.]zip$"
    )
    archivo <- names(reglas)[vapply(reglas, function(regla) grepl(regla, req$path), logical(1))]
    if (length(archivo) == 1) {
      res$send_file(paste0(archivo, ".zip"), root = file.path(locales$carpeta, "cngspspe"))
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo Nacional de Gobierno Federal, en las rutas del registro del paquete.
  # Responde con las muestras de fixtures/cngf (tres temas de 2025, dos de 2024, de 2023 y de
  # 2019, y uno de 2017); para el resto, como el INEGI cuando un archivo no existe.
  app$get(webfakes::new_regexp("^/contenidos/programas/cngf/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      cngf2025_personal = "/2025/datosabiertos/m1/conjunto_de_datos_rec_huma_cngf2025_csv[.]zip$",
      cngf2025_pemex = "/2025/datosabiertos/conjunto_de_datos_rec_huma_petromex_cngf2025_csv[.]zip$",
      cngf2025_inmuebles = "/2025/datosabiertos/m1/conjunto_de_datos_bien_inmueble_cngf2025_csv[.]zip$",
      cngf2024_programas = "/2024/datosabiertos/rdeps/reg_datos_est_prog_sociales_rdeps_cngf2024_csv[.]zip$",
      cngf2024_contratos = "/2024/datosabiertos/rdecp/reg_datos_est_contratacion_pub_rdecp_cngf2024_csv[.]zip$",
      cngf2023_contratos = "/2023/datosabiertos/rdecp/reg_datos_est_contratacion_pub_rdecp_cngf2023_csv[.]zip$",
      cngf2023_inmuebles = "/2023/datosabiertos/m2/recur_material_cngf2023_csv[.]zip$",
      cngf2019_personal = "/2019/datosabiertos/m1/recursos_humanos_cngf2019_csv[.]zip$",
      cngf2019_estructura = "/2019/datosabiertos/m1/estruc_organizacional_cngf2019_csv[.]zip$",
      cngf2017_personal = "/2017/datosabiertos/m1/Recursos_humanos_cngf2017_csv[.]zip$"
    )
    archivo <- names(reglas)[vapply(reglas, function(regla) grepl(regla, req$path), logical(1))]
    if (length(archivo) == 1) {
      res$send_file(paste0(archivo, ".zip"), root = file.path(locales$carpeta, "cngf"))
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo Nacional de Imparticion de Justicia Estatal, en las rutas del registro
  # del paquete, que en 2011 estan en otra carpeta y en 2012 empiezan con mayuscula. Responde
  # con las muestras de fixtures/cnije (uno o mas temas de casi todas las ediciones); los que
  # terminan en _dbf son los microdatos del mismo tema. Para el resto, responde como el INEGI
  # cuando un archivo no existe.
  app$get(webfakes::new_regexp("^/contenidos/programas/([Cc]nije|cng/2011)/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      cnije2025_personal = "/2025/datosabiertos/conjunto_de_datos_rec_huma_cnije2025_csv[.]zip$",
      cnije2024_delitos = "/2024/datosabiertos/m2/caract_geogra_delit_cnije2024_csv[.]zip$",
      cnije2021_delitos = "/2021/datosabiertos/m2/caracteris_geografica_delito_cnije2021_csv[.]zip$",
      cnije2020_materiales = "/2020/datosabiertos/m1/recursos_materiales_cnije2020_csv[.]zip$",
      cnije2019_delitos = "/2019/datosabiertos/m2/caracte_geogra_delito_cnije2019_csv[.]zip$",
      cnije2019_actos = "/2019/datosabiertos/m2/actos_procesales_jcc_cnije2019_csv[.]zip$",
      cnije2019_sentenciados = "/2019/datosabiertos/m2/sentenc_durant_anio_cnije2019_csv[.]zip$",
      cnije2018_tocas = "/2018/datosabiertos/m4/tocas_excepto_penal_cnije2018_csv[.]zip$",
      cnije2017_presupuesto = "/2017/datosabiertos/m1/Rec_pres_TSJ_cnije2017_csv[.]zip$",
      cnije2016_causas = "/2016/datosabiertos/m2/Cau_penales_existencia_cnije2016_csv[.]zip$",
      cnije2015_alternativa = "/2015/datosabiertos/m5/estructura_org_rec_hum_ije2015_csv[.]zip$",
      cnije2015_alternativa_dbf = "/2015/microdatos/m5/estructura_org_rec_hum_ije2015_dbf[.]zip$",
      cnije2014_alternativa = "/2014/datosabiertos/Estructura_org_rec_hum_alternativa_cnije2014_csv[.]zip$",
      cnije2014_presupuesto = "/2014/microdatos/Estructura_org_rec_hum_alternativa_cnije2014_dbf[.]zip$",
      cnije2012_jurisdiccionales = "/2012/datosabiertos/organos_jurisdiccionales_cnije2012_csv[.]zip$",
      cnije2012_jurisdiccionales_dbf = "/2012/microdatos/organos_jurisdiccionales_cnije2012_dbf[.]zip$",
      cnije2012_consejo = "/2012/datosabiertos/consejo_de_la_judicatura_cnije2012_csv[.]zip$",
      cnije2012_ingresos = "/2012/datosabiertos/expedientes_y_asuntos_ingresados_en_materia_penal_cnije2012_csv[.]zip$",
      cnije2011_funciones = "/cng/2011/datosabiertos/ejercicio_de_funciones_especificas_cnije2011_csv[.]zip$"
    )
    archivo <- names(reglas)[vapply(reglas, function(regla) grepl(regla, req$path), logical(1))]
    if (length(archivo) == 1) {
      res$send_file(paste0(archivo, ".zip"), root = file.path(locales$carpeta, "cnije"))
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo Nacional de Derechos Humanos Estatal, en las rutas del
  # registro del paquete. Responde con las muestras de fixtures/cndhe (un tema de
  # cada edicion de 2018 a 2021 y de 2023, dos de 2025 y uno de 2017, en CSV y en
  # DBF); para el resto, como el INEGI cuando un archivo no existe.
  app$get(webfakes::new_regexp("^/contenidos/programas/cndhe/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      cndhe2025_quejas = "/2025/datosabiertos/m2/conjunto_de_datos_solicitud_queja_cndhe2025_csv[.]zip$",
      cndhe2025_archivos = "/2025/datosabiertos/conjunto_de_datos_admon_archivo_gestion_docu_cndhe2025_csv[.]zip$",
      cndhe2023_hechos = "/2023/datosabiertos/m2/explo_espec_hecho_viola_dh_selec_cndhe2023_csv[.]zip$",
      cndhe2021_hechos = "/2021/datosabiertos/m2/exploespec_hechoviola_dh_selec_cndhe2021_csv[.]zip$",
      cndhe2020_capacitacion = "/2020/datosabiertos/m2/capacitacion_difusion_forta_cultu_dh_cndhe2020_csv[.]zip$",
      cndhe2019_funciones = "/2019/datosabiertos/m1/funciones_especificas_cndhe2019_csv[.]zip$",
      cndhe2018_estructura = "/2018/datosabiertos/m1/estruc_organizacional_cndhe2018_csv[.]zip$",
      cndhe2017_estructura = "/2017/datosabiertos/m1/Estruc_organizacional_cndhe2017_csv[.]zip$",
      cndhe2017_estructura_dbf = "/2017/microdatos/m1/Estruc_organizacional_cndhe2017_dbf[.]zip$"
    )
    archivo <- names(reglas)[vapply(reglas, function(regla) grepl(regla, req$path), logical(1))]
    if (length(archivo) == 1) {
      res$send_file(paste0(archivo, ".zip"), root = file.path(locales$carpeta, "cndhe"))
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo Nacional de Derechos Humanos Federal, en las rutas del
  # registro del paquete. Responde con las muestras de
  # fixtures/cndhf (dos temas de 2025, dos de 2021, uno de 2020 y dos de 2017);
  # para el resto, como el INEGI cuando un archivo no existe.
  app$get(webfakes::new_regexp("^/contenidos/programas/cndhf/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      cndhf2025_consejo = "/2025/datosabiertos/conjunto_de_datos_consejo_consultivo_cndhf2025_csv[.]zip$",
      cndhf2025_hechos = "/2025/datosabiertos/m2/conjunto_de_datos_exploespec_hechoviola_dh_selec_cndhf2025_csv[.]zip$",
      cndhf2021_seguimiento = "/2021/datosabiertos/m2/seguimiento_cndhf2021_csv[.]zip$",
      cndhf2021_hechos = "/2021/datosabiertos/m2/exploespec_hechoviola_dh_selec_cndhf2021_csv[.]zip$",
      cndhf2020_capacitacion = "/2020/datosabiertos/m2/capa_difu_forta_cult_dh_cndhf2020_csv[.]zip$",
      cndhf2017_participacion = "/2017/datosabiertos/m1/Participacion_ciudada_cndhf2017_csv[.]zip$",
      cndhf2017_capacitacion = "/2017/datosabiertos/m1/Capacitac_difusion_DH_cndhf2017_csv[.]zip$"
    )
    archivo <- names(reglas)[vapply(reglas, function(regla) grepl(regla, req$path), logical(1))]
    if (length(archivo) == 1) {
      res$send_file(paste0(archivo, ".zip"), root = file.path(locales$carpeta, "cndhf"))
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo Nacional de Transparencia, Acceso a la Informacion
  # Publica y Proteccion de Datos Personales Estatal, en las rutas del registro del
  # paquete. Responde con las muestras de fixtures/cntaippdpe (cuatro temas de 2023
  # y uno de 2016, 2017, 2019 y 2020); para el resto, como el INEGI cuando un
  # archivo no existe.
  app$get(webfakes::new_regexp("^/contenidos/programas/cntaippdpe/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      cntaippdpe2023_medios = "/2023/datosabiertos/m2/medio_impugna_cntaippdpe2023_csv[.]zip$",
      cntaippdpe2023_recursos = "/2023/datosabiertos/m1/estruc_orga_rec_cntaippdpe2023_csv[.]zip$",
      cntaippdpe2023_sujetos = "/2023/datosabiertos/m3/sujeto_oblig_cntaippdpe2023_csv[.]zip$",
      cntaippdpe2023_unidades = "/2023/datosabiertos/m3/unidad_transp_cntaippdpe2023_csv[.]zip$",
      cntaippdpe2020_archivos = "/2020/datosabiertos/m1/admin_archivos_gestion_docu_cntaippdpe2020_csv[.]zip$",
      cntaippdpe2019_recursos = "/2019/datosabiertos/m1/recursos_humanos_cntaippdpe2019_csv[.]zip$",
      cntaippdpe2017_sujetos = "/2017/datosabiertos/m3/Sujetos_obligado_cntaippdpe2017_csv[.]zip$",
      cntaippdpe2016_recursos = "/2016/datosabiertos/m1/Recursos_humanos_cntaippdpe2016_csv[.]zip$"
    )
    archivo <- names(reglas)[vapply(reglas, function(regla) grepl(regla, req$path), logical(1))]
    if (length(archivo) == 1) {
      res$send_file(paste0(archivo, ".zip"), root = file.path(locales$carpeta, "cntaippdpe"))
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos del Censo Nacional de Transparencia, Acceso a la Informacion
  # Publica y Proteccion de Datos Personales Federal. Responde con las muestras
  # de fixtures/cntaippdpf (un tema y el registro de datos estadisticos de
  # 2023, un tema de 2017 y dos de 2016) en las rutas que las pruebas agregan
  # al registro (test-cntaippdpf.R); para el resto, como el INEGI cuando un
  # archivo no existe.
  app$get(webfakes::new_regexp("^/contenidos/programas/cntaippdpf/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_censo <- locales$descargas_censo + 1
    reglas <- c(
      cntaippdpf2023_archivos = "/2023/datosabiertos/m1/conjunto_de_datos_admon_archivos_cntaippdpf2023_csv[.]zip$",
      cntaippdpf2023_registro = "/2023/datosabiertos/conjunto_de_datos_rdesotaf_cntaippdpf2023_csv[.]zip$",
      cntaippdpf2017_denuncias = "/2017/datosabiertos/m2/Denuncias_cntaippdpf2017_csv[.]zip$",
      cntaippdpf2016_sujetos = "/2016/datosabiertos/m3/Sujetos_obligados_cntaippdpf2016_csv[.]zip$",
      cntaippdpf2016_recursos = "/2016/datosabiertos/m1/Recursos_humanos_cntaippdpf2016_csv[.]zip$"
    )
    archivo <- names(reglas)[vapply(reglas, function(regla) grepl(regla, req$path), logical(1))]
    if (length(archivo) == 1) {
      res$send_file(paste0(archivo, ".zip"), root = file.path(locales$carpeta, "cntaippdpf"))
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos de la serie tradicional de la ENIGH, en las rutas del registro del
  # paquete. Responde con las muestras de fixtures/enigh (algunas tablas de las
  # ediciones 1984, 1994, 1998, 2000, 2006, 2008, 2010 y 2014); para el resto, como el INEGI
  # cuando un archivo no existe. La muestra se elige por la edicion y por el
  # nombre corto del archivo: la de
  # ".../2006/microdatos/Tra_Gastos_2006_concil_2010_dbf.zip" es
  # "trad2006_gastos.zip".
  app$locals$descargas_enigh <- 0
  app$get(webfakes::new_regexp("^/contenidos/programas/enigh/tradicional/[0-9]{4}/microdatos/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_enigh <- locales$descargas_enigh + 1
    year <- sub("^/contenidos/programas/enigh/tradicional/([0-9]{4})/.*$", "\\1", req$path)
    nombre <- tolower(sub("_dbf[.]zip$", "", basename(req$path), ignore.case = TRUE))
    nombre <- sub("_[0-9]{4}_concil_[0-9]{4}$", "", sub("^tra_", "", nombre))
    archivo <- paste0("trad", year, "_", nombre, ".zip")
    carpeta <- file.path(locales$carpeta, "enigh")
    if (file.exists(file.path(carpeta, archivo))) {
      res$send_file(archivo, root = carpeta)
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos de la Nueva construccion de la ENIGH, con la misma regla: la
  # muestra de ".../2010/microdatos/NCV_Agropecuario_2010_concil_2010_dbf.zip"
  # es "nc2010_agropecuario.zip" y la del mismo archivo en CSV,
  # "nc2010_agropecuario_csv.zip". El INEGI publica la Nueva serie en la misma
  # carpeta: la muestra de ".../2024/microdatos/enigh2024_ns_viviendas_dbf.zip"
  # es "ns2024_viviendas.zip".
  app$get(webfakes::new_regexp("^/contenidos/programas/enigh/nc/[0-9]{4}/microdatos/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_enigh <- locales$descargas_enigh + 1
    year <- sub("^/contenidos/programas/enigh/nc/([0-9]{4})/.*$", "\\1", req$path)
    formato <- tolower(sub("^.*_(dbf|csv)[.]zip$", "\\1", basename(req$path), ignore.case = TRUE))
    nombre <- tolower(sub("_(dbf|csv)[.]zip$", "", basename(req$path), ignore.case = TRUE))
    serie <- if (grepl("^enigh[0-9]{4}_ns_", nombre)) "ns" else "nc"
    nombre <- sub("_[0-9]{4}_concil_[0-9]{4}$", "", sub("^(ncv|enigh[0-9]{4}_ns)_", "", nombre))
    archivo <- paste0(serie, year, "_", nombre, if (identical(formato, "csv")) "_csv" else "", ".zip")
    carpeta <- file.path(locales$carpeta, "enigh")
    if (file.exists(file.path(carpeta, archivo))) {
      res$send_file(archivo, root = carpeta)
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos de la Encuesta Nacional de Ocupacion y Empleo, en las rutas del
  # registro del paquete. Responde con las muestras de fixtures/enoe (2005-T1,
  # 2012-T2, 2013-T1, 2020-T3, 2024-T1 y 2026-T2); para el resto, como el INEGI
  # cuando un archivo no existe. La muestra se elige por el año y el trimestre
  # de la ruta: la de ".../microdatos/enoe_n_2020_trim3_dbf.zip" es
  # "enoe_2020_3.zip".
  app$locals$descargas_enoe <- 0
  app$get(webfakes::new_regexp("^/contenidos/programas/enoe/15ymas/microdatos/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_enoe <- locales$descargas_enoe + 1
    hallado <- regmatches(req$path, regexec("/microdatos/[a-z_]*([0-9]{4})_?trim([1-4])_dbf[.]zip$", req$path))[[1]]
    archivo <- if (length(hallado) == 3) paste0("enoe_", hallado[2], "_", hallado[3], ".zip") else NA_character_
    carpeta <- file.path(locales$carpeta, "enoe")
    if (!is.na(archivo) && file.exists(file.path(carpeta, archivo))) {
      res$send_file(archivo, root = carpeta)
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  # Archivos de la Encuesta Telefonica de Ocupacion y Empleo, en las rutas del
  # registro del paquete. Responde con las muestras de fixtures/etoe (abril en
  # las dos versiones de los ponderadores, y mayo y junio en la version del
  # Censo 2020); para el resto, como el INEGI cuando un archivo no existe. La
  # muestra de ".../microdatos/etoe_2020_abril_cpv2020_dbf.zip" es
  # "etoe_2020_abril_cpv2020.zip".
  app$locals$descargas_etoe <- 0
  app$get(webfakes::new_regexp("^/contenidos/investigacion/etoe/microdatos/"), function(req, res) {
    locales <- req$app$locals
    locales$descargas_etoe <- locales$descargas_etoe + 1
    archivo <- sub("_dbf[.]zip$", ".zip", basename(req$path))
    carpeta <- file.path(locales$carpeta, "etoe")
    if (grepl("^etoe_[0-9]{4}_[a-z0-9_]+[.]zip$", archivo) && file.exists(file.path(carpeta, archivo))) {
      res$send_file(archivo, root = carpeta)
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  app$get("/etoe/descargas", function(req, res) {
    res$send(as.character(req$app$locals$descargas_etoe))
  })
  # Archivos de la ENADID, de la ENASEM, de la ENDUTIH, de la ENIF y de la ENUT, en las
  # rutas del registro del paquete (las de la ENDUTIH empiezan con "dutih" hasta 2022).
  # Responde con las muestras de fixtures/enadid, fixtures/enasem, fixtures/endutih,
  # fixtures/enif y fixtures/enut, que se llaman como los archivos del INEGI
  # (base_datos_enadid92_dbf.zip, dutih2015_bd_dbf.zip, bases_enif2012_dbf.zip,
  # enut_2002_dbf.zip); para el resto, como el INEGI cuando un archivo no existe.
  app$locals$descargas_encuestas <- c(enadid = 0, enasem = 0, endutih = 0, enif = 0, enut = 0)
  app$get(webfakes::new_regexp("^/contenidos/programas/(enadid|enasem|dutih|endutih|enif|enut)/[0-9]{4}/microdatos/"), function(req, res) {
    locales <- req$app$locals
    encuesta <- sub("^/contenidos/programas/([a-z]+)/.*$", "\\1", req$path)
    encuesta <- if (encuesta == "dutih") "endutih" else encuesta
    locales$descargas_encuestas[[encuesta]] <- locales$descargas_encuestas[[encuesta]] + 1
    archivo <- basename(req$path)
    carpeta <- file.path(locales$carpeta, encuesta)
    if (file.exists(file.path(carpeta, archivo))) {
      res$send_file(archivo, root = carpeta)
    } else {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
    }
  })
  app$get("/encuestas/descargas", function(req, res) {
    res$send(as.character(req$app$locals$descargas_encuestas[[req$query$de]]))
  })
  # Archivos del Marco Geoestadistico, con las muestras de fixtures/sig: los
  # productos completos ("producto_" mas el nombre del archivo) y la descarga
  # por capa ("capa_" mas el nombre del archivo). Los productos de la Red
  # Nacional de Caminos (carpeta "caminos" del sitio) salen de fixtures/rnc, y
  # los de Uso del Suelo y Vegetacion ("tematicas/uso_suelo"), de fixtures/usyv; los
  # de Suelos ("tematicas/Edafologia_hist", "perfil" y "erosion"), de fixtures/suelos, y
  # los de Geologia y Fisiografia ("tematicas/FISIOGRAFIA", "tematicas/GEOLOGIA",
  # "tematicas/Geologia_hist", "Fenomeno" y, para las rocas de todo el pais,
  # "TOPO_1_MILLON"), de fixtures/geol, y los de Topografia ("imagen_cartografica"), de
  # fixtures/topo.
  # Los de la Delimitacion de Colonias ("delimitaciones") salen de fixtures/dcah,
  # con las mismas carpetas del sitio: los de cada entidad se llaman igual en
  # todas las ediciones.
  # Como el servidor del INEGI, atiende las solicitudes parciales (cabecera
  # Range) con el codigo 206 y la cabecera Content-Range, y responde con una
  # pagina HTML y el codigo 200 cuando el archivo no existe. Lleva la cuenta
  # de las solicitudes atendidas y de los bytes enviados.
  #
  # Con "/sig/rango?atender=no" deja de atender la cabecera Range y envia
  # siempre el archivo completo, como un servidor que no acepta descargas
  # parciales; con "/sig/rango?atender=si" vuelve a atenderla.
  app$locals$descargas_sig <- 0
  app$locals$bytes_sig <- 0
  app$locals$atender_rango <- TRUE
  app$get("/sig/rango", function(req, res) {
    req$app$locals$atender_rango <- !identical(req$query$atender, "no")
    res$send("ok")
  })
  app$locals$enviar_sig <- function(req, res, archivo, carpeta = "sig") {
    locales <- req$app$locals
    ruta <- file.path(locales$carpeta, carpeta, archivo)
    if (!file.exists(ruta)) {
      res$set_status(200L)
      res$set_type("text/html")
      res$send("<!DOCTYPE html><html><head><title>Pagina no encontrada</title></head></html>")
      return(invisible())
    }
    tamano <- file.size(ruta)
    bytes <- readBin(ruta, what = "raw", n = tamano)
    rango <- if (locales$atender_rango) req$get_header("Range")
    res$set_header("Accept-Ranges", "bytes")
    res$set_type("application/x-zip-compressed")
    if (!is.null(rango) && grepl("^bytes=[0-9]*-[0-9]*$", rango) && rango != "bytes=-") {
      limites <- strsplit(sub("^bytes=", "", rango), "-", fixed = TRUE)[[1]]
      if (!nzchar(limites[1])) {
        # "-n": los ultimos n bytes
        desde <- max(0, tamano - as.numeric(limites[2]))
        hasta <- tamano - 1
      } else {
        desde <- as.numeric(limites[1])
        hasta <- if (length(limites) < 2) tamano - 1 else min(as.numeric(limites[2]), tamano - 1)
      }
      res$set_status(206L)
      res$set_header("Content-Range", sprintf("bytes %.0f-%.0f/%.0f", desde, hasta, tamano))
      bytes <- bytes[(desde + 1):(hasta + 1)]
    }
    locales$descargas_sig <- locales$descargas_sig + 1
    locales$bytes_sig <- locales$bytes_sig + length(bytes)
    res$send(bytes)
  }
  app$get(
    webfakes::new_regexp("^/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/"),
    function(req, res) {
      if (grepl("/geografia/delimitaciones/", req$path, fixed = TRUE)) {
        return(req$app$locals$enviar_sig(req, res, sub("^.*/delimitaciones/", "", req$path), "dcah"))
      }
      carpeta <- if (grepl("/geografia/caminos/", req$path, fixed = TRUE)) {
        "rnc"
      } else if (grepl("/geografia/tematicas/uso_suelo/", req$path, fixed = TRUE)) {
        "usyv"
      } else if (grepl("/geografia/(tematicas/Edafologia_hist|perfil|erosion)/", req$path)) {
        "suelos"
      } else if (grepl("/geografia/(tematicas/(FISIOGRAFIA|GEOLOGIA|Geologia_hist)|Fenomeno|TOPO_1_MILLON)/", req$path)) {
        "geol"
      } else if (grepl("/geografia/imagen_cartografica/", req$path, fixed = TRUE)) {
        "topo"
      } else {
        "sig"
      }
      req$app$locals$enviar_sig(req, res, paste0("producto_", basename(req$path)), carpeta)
    }
  )
  app$get(webfakes::new_regexp("^/contenidos/descargadenue/MGdescarga/MGN[0-9]{4}/"), function(req, res) {
    req$app$locals$enviar_sig(req, res, paste0("capa_", basename(req$path)))
  })
  # Aplicacion con que el INEGI entrega el Continuo de Elevaciones Mexicano, con las
  # muestras de fixtures/cem. Las solicitudes se atienden y se cuentan como las de los
  # mapas. A diferencia del resto del sitio, responde 404 si el archivo no existe.
  app$get("/app/geo2/elevacionesmex/DownloadFile.do", function(req, res) {
    archivo <- basename(req$query$file)
    if (file.exists(file.path(req$app$locals$carpeta, "cem", archivo))) {
      req$app$locals$enviar_sig(req, res, archivo, "cem")
    } else {
      res$send_status(404L)
    }
  })
  # Herramienta con que el INEGI entrega los archivos por entidad de Topografia, con las
  # muestras de fixtures/topo. Esta en otro servidor: topo_local() pone la direccion de este en
  # el registro
  app$get("/app/geo2/cnit50k/rest/resources/archivo", function(req, res) {
    archivo <- basename(req$query$nombre)
    if (file.exists(file.path(req$app$locals$carpeta, "topo", archivo))) {
      req$app$locals$enviar_sig(req, res, archivo, "topo")
    } else {
      res$send_status(404L)
    }
  })
  # Sus servicios. Cuando no hay nada de lo que se pide responden con una lista vacia y, si
  # la version no es un numero, con nada
  app$get(webfakes::new_regexp("^/app/geo2/elevacionesmex/api/[a-z]+$"), function(req, res) {
    consulta <- c(basename(req$path), req$query$version, req$query$opcion, req$query$clave)
    respuestas <- jsonlite::fromJSON(file.path(req$app$locals$carpeta, "cem", "api.json"), simplifyVector = FALSE)
    respuesta <- respuestas[[paste(consulta, collapse = "_")]]
    res$set_type("text/html")
    if (length(consulta) > 1 && !grepl("^[0-9]+$", consulta[2])) {
      res$send("")
    } else if (is.null(respuesta)) {
      res$send("[]")
    } else {
      res$send(as.character(jsonlite::toJSON(respuesta, auto_unbox = TRUE)))
    }
  })
  # Datos abiertos de los Censos Economicos, con las muestras de fixtures/ce, que
  # se llaman como los archivos del INEGI. ce() descarga solo una parte de cada
  # zip: las solicitudes se atienden y se cuentan como las de los mapas.
  app$get(webfakes::new_regexp("^/contenidos/programas/ce/(2019|2024)/[Dd]atosabiertos/"), function(req, res) {
    req$app$locals$enviar_sig(req, res, basename(req$path), "ce")
  })
  # Datos abiertos y tabulados del Censo Agropecuario, con las muestras de
  # fixtures/ca, que se llaman como los archivos del INEGI
  app$get(webfakes::new_regexp("^/contenidos/programas/(ca/2022|cagf/2007)/"), function(req, res) {
    req$app$locals$enviar_sig(req, res, basename(req$path), "ca")
  })
  # Datos abiertos y tabulados de la Encuesta Nacional Agropecuaria, con las muestras
  # de fixtures/ena, que se llaman como los archivos del INEGI
  app$get(webfakes::new_regexp("^/contenidos/programas/ena/[0-9]{4}/"), function(req, res) {
    req$app$locals$enviar_sig(req, res, basename(req$path), "ena")
  })
  # Libros de Excel de la ENAPROCE, con las muestras de fixtures/enaproce, que se llaman como los
  # archivos del INEGI
  app$get(webfakes::new_regexp("^/contenidos/programas/enaproce/[0-9]{4}/"), function(req, res) {
    req$app$locals$enviar_sig(req, res, basename(req$path), "enaproce")
  })
  # Archivos del DENUE, con las muestras de fixtures/denue, que se llaman como los
  # del INEGI. La edicion mas reciente (noviembre de 2026) esta en una direccion
  # sin fecha. "/denue/publicar?otra=" imita lo que pasa cuando el INEGI publica la
  # siguiente:
  #   no       Todavia no la publica: la direccion con fecha no existe.
  #   si       La publico: la direccion sin fecha trae la siguiente, y la de
  #            noviembre de 2026 esta en su direccion con fecha.
  #   a_medias La direccion sin fecha ya trae la siguiente y la otra no existe.
  app$locals$denue_otra <- "no"
  app$get("/denue/publicar", function(req, res) {
    req$app$locals$denue_otra <- req$query$otra
    res$send("ok")
  })
  app$get(webfakes::new_regexp("^/contenidos/masiva/denue/"), function(req, res) {
    locales <- req$app$locals
    archivo <- basename(req$path)
    if (grepl("/2026_11/", req$path, fixed = TRUE)) {
      archivo <- if (locales$denue_otra == "si") sub("_1126_", "_", archivo, fixed = TRUE) else "no_existe.zip"
    } else if (locales$denue_otra != "no" && dirname(req$path) == "/contenidos/masiva/denue") {
      archivo <- sub("^denue_", "siguiente_", archivo)
    }
    locales$enviar_sig(req, res, archivo, "denue")
  })
  # Servicio de productos del INEGI: responde con la muestra a la consulta de
  # la coleccion del Marco Geoestadistico y a las de los programas de la Red
  # Nacional de Caminos, de la Delimitacion de Colonias, de Uso del Suelo y
  # Vegetacion, de Geologia y Fisiografia y de Suelos y, a cualquier otra, como el
  # servicio real cuando faltan parametros. El servicio distingue los
  # campos nulos de los vacios: las consultas por programa llevan `tema` nulo.
  # Los productos de los tres ultimos se entregan por paginas, como los pide la
  # consulta (`pag`, desde 0, y `tam`).
  app$post("/app/api/productos/interna_v2/componente/mapas/lista/resultados/", function(req, res) {
    consulta <- req$json
    if (identical(consulta$tema, "213") && identical(consulta$titg, "4328")) {
      res$send_file(file.path("sig", "api_productos.json"), root = req$app$locals$carpeta)
    } else if (identical(consulta$prog, "3221") && "tema" %in% names(consulta) && is.null(consulta$tema)) {
      res$send_file(file.path("rnc", "api_productos.json"), root = req$app$locals$carpeta)
    } else if (identical(consulta$prog, "3374") && "tema" %in% names(consulta) && is.null(consulta$tema)) {
      res$send_file(file.path("dcah", "api_productos.json"), root = req$app$locals$carpeta)
    } else if (identical(consulta$prog, "3496") && identical(consulta$enti, "00") && is.null(consulta$tema)) {
      # De Topografia se piden solo los productos de todo el pais, que caben en una pagina
      res$send_file(file.path("topo", "api_productos.json"), root = req$app$locals$carpeta)
    } else if (
      isTRUE(consulta$prog %in% c("3220", "3459", "3460")) && "tema" %in% names(consulta) && is.null(consulta$tema)
    ) {
      carpeta <- c("3220" = "usyv", "3459" = "geol", "3460" = "suelos")[[consulta$prog]]
      respuesta <- jsonlite::fromJSON(
        file.path(req$app$locals$carpeta, carpeta, "api_productos.json"), simplifyVector = FALSE
      )
      tam <- as.integer(consulta$tam)
      desde <- as.integer(consulta$pag) * tam
      total <- length(respuesta$list$mapas)
      respuesta$list$mapas <- if (desde < total) respuesta$list$mapas[(desde + 1):min(desde + tam, total)] else list()
      res$set_type("application/json")
      res$send(as.character(jsonlite::toJSON(respuesta, auto_unbox = TRUE)))
    } else {
      res$set_type("application/json")
      res$send("{\"success\":false,\"error\":true,\"message\":\"Par\u00e1metros de consulta nulos.\"}")
    }
  })
  # Ficha de un producto: hay muestras de las ediciones de la Delimitacion de
  # Colonias
  app$get("/app/api/productos/interna_v2/ficha/datos", function(req, res) {
    ficha <- file.path("dcah", paste0("api_ficha_", req$query$upc, ".json"))
    if (file.exists(file.path(req$app$locals$carpeta, ficha))) {
      res$send_file(ficha, root = req$app$locals$carpeta)
    } else {
      res$set_type("application/json")
      res$send("{\"success\":false,\"info\":null}")
    }
  })
  app$get("/sig/descargas", function(req, res) {
    res$send(paste(req$app$locals$descargas_sig, req$app$locals$bytes_sig))
  })
  app$get("/enoe/descargas", function(req, res) {
    res$send(as.character(req$app$locals$descargas_enoe))
  })
  app$get("/enigh/descargas", function(req, res) {
    res$send(as.character(req$app$locals$descargas_enigh))
  })
  app$get("/censo/descargas", function(req, res) {
    res$send(as.character(req$app$locals$descargas_censo))
  })
  webfakes::local_app_process(app, .local_envir = entorno)
}

# Mensajes de una llamada, sin los de las descargas
avisos <- function(expr) {
  mensajes <- character()
  withCallingHandlers(expr, message = function(m) {
    mensajes <<- c(mensajes, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  mensajes[!grepl("^Descargando ", mensajes)]
}

# Servidor local con las muestras del censo, del conteo y de la Encuesta
# Intercensal, sin esperas entre reintentos. Empieza sin las descargas que una
# llamada fallida haya dejado en la carpeta temporal de la sesion (ver
# poblacion_leer_entidades()).
censo_local <- function(entorno = parent.frame()) {
  pendientes <- file.path(tempdir(), "importinegi", "descargas")
  unlink(pendientes, recursive = TRUE)
  withr::defer(unlink(pendientes, recursive = TRUE), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    importinegi.registro_archivos = NULL,
    .local_envir = entorno
  )
  servidor
}

# Registro del paquete sin las entidades de una base que no esten en `claves`:
# sirve para probar estado = "nacional" con las entidades del servidor local.
registro_reducido <- function(programa, year, base, claves) {
  registro <- registro_paquete()$archivos
  archivos <- poblacion_archivos(programa, year, base)
  quitar <- archivos$url[!archivos$clave %in% claves]
  registro <- registro[!registro_url(registro) %in% quitar, ]
  attr(registro, "generado") <- registro_generado()
  registro
}

# Numero de archivos del censo, del conteo y de la Encuesta Intercensal que se
# han pedido al servidor local.
descargas_censo <- function(servidor) {
  as.integer(httr2::resp_body_string(httr2::req_perform(httr2::request(servidor$url("/censo/descargas")))))
}

# Numero de archivos de la ENIGH que se han pedido al servidor local.
descargas_enigh <- function(servidor) {
  as.integer(httr2::resp_body_string(httr2::req_perform(httr2::request(servidor$url("/enigh/descargas")))))
}

# Numero de archivos de la ENOE que se han pedido al servidor local.
descargas_enoe <- function(servidor) {
  as.integer(httr2::resp_body_string(httr2::req_perform(httr2::request(servidor$url("/enoe/descargas")))))
}

# Numero de archivos de la ETOE que se han pedido al servidor local.
descargas_etoe <- function(servidor) {
  as.integer(httr2::resp_body_string(httr2::req_perform(httr2::request(servidor$url("/etoe/descargas")))))
}

# Numero de archivos de la ENADID ("enadid"), de la ENASEM ("enasem"), de la ENDUTIH
# ("endutih"), de la ENIF ("enif") o de la ENUT ("enut") que se han pedido al servidor
# local.
descargas_encuesta <- function(servidor, encuesta) {
  ruta <- servidor$url(paste0("/encuestas/descargas?de=", encuesta))
  as.integer(httr2::resp_body_string(httr2::req_perform(httr2::request(ruta))))
}

# Las pruebas en vivo consultan el sitio real del INEGI. Solo corren cuando la
# variable de entorno IMPORTINEGI_EN_VIVO vale "true" (ver
# .github/workflows/pruebas-en-vivo.yaml).
omitir_si_no_en_vivo <- function() {
  testthat::skip_if_not(
    identical(Sys.getenv("IMPORTINEGI_EN_VIVO"), "true"),
    "Las pruebas en vivo solo corren con IMPORTINEGI_EN_VIVO=true"
  )
}

# Servidor local con las muestras del Marco Geoestadistico. Empieza y termina
# sin las descargas que sig_mg() conserva durante la sesion y
# sin los indices de zip remotos que guarda en la memoria.
marcogeo_local <- function(entorno = parent.frame()) {
  testthat::skip_if_not_installed("sf")
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "marcogeo"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  servidor
}

# Servidor local con las muestras de la Red Nacional de Caminos. Empieza y
# termina sin las descargas que sig_rnc() conserva durante la sesion y sin lo
# que guarda en la memoria.
rnc_local <- function(entorno = parent.frame()) {
  testthat::skip_if_not_installed("sf")
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "rnc"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  servidor
}

# Servidor local con las muestras de Uso del Suelo y Vegetacion. Empieza y
# termina sin las descargas que sig_usyv() conserva durante la sesion y sin lo
# que guarda en la memoria.
usyv_local <- function(entorno = parent.frame()) {
  testthat::skip_if_not_installed("sf")
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "usyv"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  servidor
}

# Servidor local con las muestras de Suelos. Empieza y termina sin las descargas que
# sig_suelos() conserva durante la sesion y sin lo que guarda en la memoria. `cola`,
# como en ce_local().
suelos_local <- function(entorno = parent.frame(), cola = 1500) {
  testthat::skip_if_not_installed("sf")
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "suelos"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  testthat::local_mocked_bindings(zip_tamano_cola = function() cola, .package = "importinegi", .env = entorno)
  servidor
}

# Servidor local con las muestras de Geologia y Fisiografia. Empieza y termina sin las
# descargas que sig_geol() conserva durante la sesion y sin lo que guarda en la memoria.
# `cola`, como en ce_local().
geol_local <- function(entorno = parent.frame(), cola = 1500) {
  testthat::skip_if_not_installed("sf")
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "geol"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  testthat::local_mocked_bindings(zip_tamano_cola = function() cola, .package = "importinegi", .env = entorno)
  servidor
}

# Servidor local con las muestras de Topografia. Empieza y termina sin las descargas que sig_topo()
# conserva durante la sesion y sin lo que guarda en la memoria. En el registro, la direccion de los
# archivos por entidad es la de este servidor. `cola`, como en ce_local().
topo_local <- function(entorno = parent.frame(), cola = 1500) {
  testthat::skip_if_not_installed("sf")
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "topo"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  base <- sub("/$", "", servidor$url("/"))
  withr::local_options(
    importinegi.base = base, importinegi.espera = 0, importinegi.cache = FALSE, .local_envir = entorno
  )
  archivos <- registro_paquete()$topo_entidades
  archivos$ruta <- sub("https://gaia.inegi.org.mx", base, archivos$ruta, fixed = TRUE)
  local_registro(topo_entidades = archivos, entorno = entorno)
  testthat::local_mocked_bindings(zip_tamano_cola = function() cola, .package = "importinegi", .env = entorno)
  servidor
}

# Servidor local con las muestras de la Delimitacion de Colonias. Empieza y termina
# sin las descargas que sig_dcah() conserva durante la sesion y sin lo que guarda en
# la memoria. `cola`, como en ce_local().
dcah_local <- function(entorno = parent.frame(), cola = 1500) {
  testthat::skip_if_not_installed("sf")
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "dcah"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  testthat::local_mocked_bindings(zip_tamano_cola = function() cola, .package = "importinegi", .env = entorno)
  servidor
}

# Servidor local con las muestras del Continuo de Elevaciones Mexicano. Empieza y termina
# sin las descargas que sig_cem() conserva durante la sesion y sin lo que guarda en la
# memoria. `cola`, como en ce_local().
cem_local <- function(entorno = parent.frame(), cola = 1000) {
  testthat::skip_if_not_installed("terra")
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "cem"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  testthat::local_mocked_bindings(zip_tamano_cola = function() cola, .package = "importinegi", .env = entorno)
  servidor
}

# Servidor local con las muestras de los Censos Economicos. Empieza y termina sin
# las descargas que ce() conserva durante la sesion y sin lo que guarda en la
# memoria. `cola` son los bytes del final de cada zip que se piden para leer su
# indice: con los 66 000 de siempre se recibirian enteras las muestras, que son
# mas pequeñas.
ce_local <- function(entorno = parent.frame(), cola = 1500) {
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "ce"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  testthat::local_mocked_bindings(zip_tamano_cola = function() cola, .package = "importinegi", .env = entorno)
  servidor
}

# Servidor local con las muestras del Censo Agropecuario. Empieza y termina sin las
# descargas que ca() conserva durante la sesion y sin lo que guarda en la memoria.
# `cola` es la de ce_local().
ca_local <- function(entorno = parent.frame(), cola = 1500) {
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "ca"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  testthat::local_mocked_bindings(zip_tamano_cola = function() cola, .package = "importinegi", .env = entorno)
  servidor
}

# Servidor local con las muestras de la Encuesta Nacional Agropecuaria. Empieza y termina sin
# las descargas que ena() conserva durante la sesion y sin lo que guarda en la memoria.
ena_local <- function(entorno = parent.frame()) {
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "ena"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  servidor
}

# Servidor local con las muestras de la ENAPROCE. Empieza y termina sin las descargas que
# enaproce() conserva durante la sesion y sin lo que guarda en la memoria. `cola` es la de
# ce_local().
enaproce_local <- function(entorno = parent.frame(), cola = 1500) {
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "enaproce"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  testthat::local_mocked_bindings(zip_tamano_cola = function() cola, .package = "importinegi", .env = entorno)
  servidor
}

# Servidor local con las muestras del DENUE. Empieza y termina sin las descargas
# que se conservan durante la sesion para reintentar una llamada ni lo que se
# guarda en la memoria.
denue_local <- function(entorno = parent.frame()) {
  limpiar <- function() {
    unlink(file.path(tempdir(), "importinegi", "descargas"), recursive = TRUE)
    memoria_borrar()
  }
  limpiar()
  withr::defer(limpiar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")),
    importinegi.espera = 0,
    importinegi.cache = FALSE,
    .local_envir = entorno
  )
  servidor
}

# Indica al servidor local si el INEGI ya publico la edicion siguiente del DENUE
# ("no", "si" o "a_medias").
denue_publicar <- function(servidor, otra) {
  httr2::req_perform(httr2::request(servidor$url(paste0("/denue/publicar?otra=", otra))))
  memoria_borrar()
  invisible(servidor)
}

# Direcciones de los archivos de un censo en una edicion de los Censos
# Economicos, segun el registro del paquete.
ce_archivos_url <- function(year, scian, claves) {
  archivos <- ce_archivos()
  archivos <- archivos[archivos$year == year & archivos$scian == scian, ]
  archivos$url[match(claves, archivos$clave)]
}

# Indica al servidor local si debe atender las solicitudes parciales (cabecera
# Range) o enviar siempre el archivo completo.
atender_rango <- function(servidor, atender = TRUE) {
  httr2::req_perform(httr2::request(servidor$url(paste0("/sig/rango?atender=", if (atender) "si" else "no"))))
  invisible(servidor)
}

# Solicitudes atendidas y bytes enviados por el servidor local en los archivos
# del Marco Geoestadistico, de la Red Nacional de Caminos, de Uso del Suelo y
# Vegetacion, del Continuo de Elevaciones Mexicano, de los Censos Economicos, del Censo
# Agropecuario, de la ENAPROCE y del DENUE.
descargas_sig <- function(servidor) {
  texto <- httr2::resp_body_string(httr2::req_perform(httr2::request(servidor$url("/sig/descargas"))))
  valores <- as.numeric(strsplit(texto, " ", fixed = TRUE)[[1]])
  list(solicitudes = valores[1], bytes = valores[2])
}

# Comprueba que el resultado sea un solo mapa: un objeto de clase sf (no una
# lista de mapas), con una sola columna de geometria.
esperar_un_mapa <- function(mapa) {
  testthat::expect_s3_class(mapa, "sf")
  testthat::expect_s3_class(mapa, "data.frame")
  testthat::expect_identical(sum(vapply(mapa, inherits, logical(1), what = "sfc")), 1L)
  testthat::expect_length(attr(mapa, "sf_column"), 1L)
  invisible(mapa)
}

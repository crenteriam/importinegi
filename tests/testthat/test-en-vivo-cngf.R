# Pruebas en vivo de cngf(): descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# El 29 y el 30 de diciembre de 2026 se leyeron los 148 zip de datos abiertos y sus 1,393
# tablas, desde un navegador, con otro programa y con el paquete. Estas pruebas leen el
# tema mas pequeno de los dos modulos del cuestionario en cada edicion (15 descargas), el
# personal de las nueve ediciones, los dos registros, las listas de inmuebles, las tablas
# con claves consolidadas y los ejemplos de la ayuda y de la vineta. Comparan el resultado
# con las cifras que se obtuvieron esos dias; las del personal, las de los contratos y la
# del presupuesto de los programas, tambien con las que publica el INEGI.
#
# La lectura de los 148 temas se hace con data-raw/fidelidad.R (opcion "revision" de la
# misma tarea, con el valor gobierno:cngf).
#
# Algunas tablas traen nombres de proveedores, domicilios y telefonos de oficinas: aqui no se
# escribe ningun valor de texto en el registro.

pedir_cngf <- function(...) suppressMessages(cngf(...))

# Suma de una columna de cantidades: las siglas no cuentan
sumar_cngf <- function(tabla, columna) sum(suppressWarnings(as.numeric(tabla[[columna]])), na.rm = TRUE)

test_that("EN VIVO: cngf() lee el tema mas pequeno de cada modulo y edicion", {
  en_vivo()
  # Tablas de cada tema y sus filas
  temas <- list(
    list(2017, "administracion", "act_estadis_geografica", c(act_geog = 1L, areagein = 5L, inf_gral = 2L)),
    list(2018, "administracion", "act_estadis_geografica", c(areagein = 1L, inf_gral = 5L)),
    # La bitacora de cambios del INEGI (dt_titul_bitcambios) no es una tabla
    list(2019, "administracion", "recursos_humanos", c(
      dt_titul = 319L, edadrang = 11L, gradoest = 9L, ingrrang = 25L, issregis = 5L, persinst = 320L, pers_apc = 7L,
      pers_apf = 5L, pers_app = 8L, recu_hum = 1L, regimen = 6L
    )),
    list(2020, "administracion", "marco_regulatorio", c(m1p35 = 8L, m1prin2 = 1L)),
    list(2020, "empresas", "estructura_organizacional_cfe", c(m4s2p1 = 12L, m4s2p2 = 12L)),
    list(2021, "administracion", "recpres_admon_arch_gestdoc", c(m5s2p1 = 310L)),
    list(2021, "empresas", "estruc_orga_comifedelec", c(m4s2p1 = 12L, m4s2p2 = 12L)),
    list(2022, "administracion", "recur_material", c(m2s2p1 = 286L)),
    list(2022, "empresas", "recur_mate_cfe", c(m4s2p20 = 12L)),
    list(2023, "administracion", "recur_presupues", c(m2as1p1 = 289L, m2as1p2 = 289L, m2as1p3 = 289L)),
    list(2023, "empresas", "recu_presup_cfe", c(m4s2p17 = 13L, m4s2p18 = 13L, m4s2p19 = 13L)),
    list(2024, "administracion", "equipo_informatico", c(m2s2p1 = 289L)),
    list(2024, "empresas", "eval_progpresup_polipub_petromex", c(m4s1p21 = 1L, m4s1p22 = 1L, m4s1p23 = 1L)),
    list(2025, "administracion", "rec_presu", c(m1s5p1 = 277L, m1s5p2 = 277L, m1s5p3 = 277L)),
    list(2025, "empresas", "eval_progpresup_polipub_cfe", c(m2s2p26 = 1L, m2s2p27 = 1L, m2s2p28 = 1L))
  )
  for (caso in temas) {
    year <- caso[[1]]
    modulo <- caso[[2]]
    filas <- caso[[4]]
    etiqueta <- paste(year, modulo, caso[[3]])
    tablas <- tryCatch(pedir_cngf(year, modulo, caso[[3]]), error = function(e) e)
    expect_false(inherits(tablas, "error"), info = paste(etiqueta, if (inherits(tablas, "error")) conditionMessage(tablas)))
    if (inherits(tablas, "error")) {
      cat("[en vivo] ", etiqueta, ": ERROR ", conditionMessage(tablas), "\n", sep = "")
      next
    }
    tema <- gobierno_elegir_tema("cngf", year, modulo, caso[[3]])
    contenido <- gobierno_contenido(ruta_cache(tema$url), tema$formato, "cngf")
    cat("[en vivo] ", etiqueta, " (", tema$tamano, "): ",
        paste0(names(tablas), "=", vapply(tablas, nrow, integer(1)), "x", vapply(tablas, ncol, integer(1)), collapse = ", "),
        "; columnas de texto: ", sum(vapply(tablas, function(x) sum(vapply(x, is.character, logical(1))), numeric(1))),
        " de ", sum(vapply(tablas, ncol, integer(1))),
        "; archivos: ", paste(names(table(contenido$tipo)), table(contenido$tipo), sep = "=", collapse = ", "),
        if (any(grepl("\\", contenido$original, fixed = TRUE, useBytes = TRUE))) "; rutas con \\", "\n", sep = "")

    expect_setequal(names(tablas), names(filas))
    expect_identical(vapply(tablas, nrow, integer(1))[names(filas)], filas, info = etiqueta)
    for (nombre in names(tablas)) {
      expect_identical(names(tablas[[nombre]]), toupper(names(tablas[[nombre]])), info = paste(etiqueta, nombre))
    }
    texto <- revisar_texto(etiqueta, tablas, mostrar = FALSE)
    expect_false(any(toupper(trimws(texto)) %in% c("", "NA", "N/A", "NO APLICA", "NO APLICABLE", "NULL")),
                 info = paste(etiqueta, "queda una marca"))

    # La descripcion de cada tabla, los catalogos y, desde 2020, el diccionario
    indice <- attr(tablas, "indice")
    expect_identical(indice$TABLA, names(tablas), info = etiqueta)
    expect_false(anyNA(indice$CONTENIDO), info = paste(etiqueta, "tabla sin descripcion"))
    revisar_texto(paste(etiqueta, "indice"), indice, mostrar = FALSE)
    catalogos <- pedir_cngf(year, modulo, caso[[3]], tabla = "catalogos")
    expect_gt(length(catalogos), 0)
    expect_false(any(grepl("^diccionario", names(catalogos))), info = etiqueta)
    revisar_texto(paste(etiqueta, "catalogos"), catalogos, mostrar = FALSE)
    if (year >= 2020) {
      diccionario <- pedir_cngf(year, modulo, caso[[3]], tabla = "diccionario")
      expect_setequal(unique(diccionario$TABLA), names(tablas))
      revisar_texto(paste(etiqueta, "diccionario"), diccionario, mostrar = FALSE)
      for (nombre in names(tablas)) {
        expect_setequal(diccionario$COLUMNA[diccionario$TABLA == nombre], names(tablas[[nombre]]))
      }
    } else {
      expect_error(pedir_cngf(year, modulo, caso[[3]], tabla = "diccionario"), "no es una tabla")
    }
  }
  # En 2024, todas las cantidades del equipo informatico son "ND"
  equipo <- pedir_cngf(2024, "administracion", "equipo_informatico", tabla = "m2s2p1")
  cantidades <- grep("^EQINFO", names(equipo), value = TRUE)
  expect_length(cantidades, 9)
  expect_identical(unique(unlist(equipo[cantidades], use.names = FALSE)), "ND")
})

test_that("EN VIVO: sin las claves consolidadas, el personal de cada edicion es el que publica el INEGI", {
  en_vivo()
  # Edicion, tablas del personal segun su sexo (tema, tabla, columna de la institucion y claves
  # consolidadas) y la cifra del INEGI. En 2021, el INEGI publica 20 personas menos, y en 2025
  # suma a las 268 titulares
  esperado <- list(
    list(2017, list(list("administracion", "recursos_humanos", "persinst", "INST_APF", c(7000, 23700))), 1567381),
    list(2018, list(list("administracion", "recursos_humanos", "persinst", "INST_APF", c(7100, 23800))), 1697345),
    list(2019, list(list("administracion", "recursos_humanos", "persinst", "AFP_INST", c(5700, 17400))), 1476478),
    list(2020, list(list("administracion", "recursos_humanos", "m1p10", "INSTITUC_C", NULL),
                    list("empresas", "recursos_humanos_pemex", "m4s1p4", "INSTITUC_G", 297),
                    list("empresas", "recursos_humanos_cfe", "m4s2p4", "INSTITUC_I", 303)), 1606800),
    list(2021, list(list("administracion", "recur_human", "m1s2p2", "INSTITUC_W", NULL),
                    list("empresas", "rec_huma_petromex", "m4s1p4", "INSPEMEX_A", 295),
                    list("empresas", "rec_huma_comifedelec", "m4s2p4", "INSTICFE_A", 301)), 1583355),
    list(2022, list(list("administracion", "recursos_huma", "m1s2p2", NULL, NULL),
                    list("empresas", "recur_huma_petromex", "m4s1p3", "INSPEMEX_B", 287),
                    list("empresas", "recur_huma_cfe", "m4s2p3", "INSTICFE_B", 292)), 1569047),
    list(2023, list(list("administracion", "recursos_huma", "m1s2p2", NULL, NULL),
                    list("empresas", "recu_huma_petromex", "m4s1p3", "INSPEMEX_C", 290),
                    list("empresas", "recu_huma_cfe", "m4s2p3", "INSTICFE_C", 295)), 1574971),
    list(2024, list(list("administracion", "rec_huma", "m1s2p3", "INSTADMI_H", NULL),
                    list("empresas", "rec_huma_petromex", "m4s1p5", "INSPEMEX_C", 290),
                    list("empresas", "rec_huma_cfe", "m4s2p5", "INSTICFE_C", 295)), 1620828),
    list(2025, list(list("administracion", "rec_huma", "m1s2p3", "INSTADMI_J", NULL),
                    list("empresas", "rec_huma_petromex", "m2s1p7", "INSPEMEX_D", 278),
                    list("empresas", "rec_huma_cfe", "m2s2p7", "INSTICFE_D", 283)), 1691406 - 268)
  )
  for (caso in esperado) {
    total <- 0
    for (parte in caso[[2]]) {
      etiqueta <- paste(caso[[1]], parte[[3]])
      mensajes <- avisos_en_vivo(tabla <- cngf(caso[[1]], parte[[1]], parte[[2]], tabla = parte[[3]]))
      columna <- parte[[4]]
      claves <- parte[[5]]
      if (length(claves) == 0) {
        expect_length(mensajes, 0)
      } else {
        # El aviso dice la columna y las claves que hay que quitar, y sin ellas queda la mitad
        # de lo que suman las empresas
        expect_length(mensajes, 1)
        expect_match(mensajes, paste0("En \"", parte[[3]], "\", las? claves? ", paste(claves, collapse = " y "), " de ", columna, " "))
        completa <- sumar_cngf(tabla, "SEXOSTT")
        tabla <- tabla[!tabla[[columna]] %in% claves, ]
        cat("[en vivo] ", etiqueta, ": la columna completa suma ", completa, " y, sin el consolidado, ", sumar_cngf(tabla, "SEXOSTT"), "\n", sep = "")
        expect_gt(completa, sumar_cngf(tabla, "SEXOSTT"))
        if (caso[[1]] >= 2020) {
          expect_equal(completa, 2 * sumar_cngf(tabla, "SEXOSTT"), info = etiqueta)
        }
      }
      total <- total + sumar_cngf(tabla, "SEXOSTT")
    }
    cat("[en vivo] ", caso[[1]], ": personal ", total, "; se espera ", caso[[3]], "\n", sep = "")
    expect_equal(total, caso[[3]], info = paste(caso[[1]], "personal"))
  }
  # Las personas titulares de 2025, en tres tablas que no tienen nada que sumar dos veces
  titulares <- 0
  for (parte in list(c("administracion", "rec_huma", "m1s2p1"), c("empresas", "rec_huma_petromex", "m2s1p5"),
                     c("empresas", "rec_huma_cfe", "m2s2p5"))) {
    expect_length(avisos_en_vivo(tabla <- cngf(2025, parte[1], parte[2], tabla = parte[3])), 0)
    titulares <- titulares + sum(tabla$SEXO_I %in% c(1, 2, 9))
  }
  expect_equal(titulares, 268)
})

test_that("EN VIVO: los avisos de las claves consolidadas nombran las tablas y las claves", {
  en_vivo()
  # 2019: unas tablas tienen los dos consolidados y otras, solo el de Petroleos Mexicanos
  mensajes <- avisos_en_vivo(control <- cngf(2019, "administracion", "ctrl_interno_anticorru"))
  expect_length(mensajes, 2)
  expect_match(mensajes[1], "^En \"auditori\", \"servcapa\" y \"servdenu\", la clave 17400 de AFP_INST es el consolidado de Petr\u00f3leos Mexicanos")
  expect_match(mensajes[2], "las claves 5700 y 17400 de AFP_INST son los consolidados de la Comisi\u00f3n Federal de Electricidad y de Petr\u00f3leos Mexicanos")
  # 2020: cuatro tablas del modulo de la administracion, con las dos empresas
  mensajes <- avisos_en_vivo(materiales <- cngf(2020, "administracion", "recursos_materiales"))
  expect_length(mensajes, 1)
  expect_match(mensajes, "^En \"m2p4\", \"m2p5\", \"m2p6\" y \"m2p7\", las claves 297 y 303 de INSTITUC_C ")
  # 2025: 16 de las 40 tablas del control interno de la CFE
  mensajes <- avisos_en_vivo(control <- cngf(2025, "empresas", "ctrl_inter_anticorrup_cfe"))
  expect_length(mensajes, 1)
  nombradas <- gsub("\"", "", regmatches(mensajes, gregexpr("\"[^\"]+\"", mensajes))[[1]])
  cat("[en vivo] 2025 control interno de la CFE: avisa en ", length(nombradas), " de ", length(control), " tablas\n", sep = "")
  expect_identical(c(length(nombradas), length(control)), c(16L, 40L))
  expect_true(all(nombradas %in% names(control)))
  # Las filas consolidadas siguen en la tabla
  expect_true(283 %in% control$m2s2p41$INSTICFE_D)
  # Si no se piden tablas con ese problema, no hay aviso; tampoco al pedir los catalogos
  otras <- setdiff(names(control), nombradas)
  expect_length(avisos_en_vivo(cngf(2025, "empresas", "ctrl_inter_anticorrup_cfe", tabla = otras)), 0)
  expect_length(avisos_en_vivo(cngf(2025, "empresas", "ctrl_inter_anticorrup_cfe", tabla = "catalogos")), 0)
  # La clave solo sirve para su columna: el mismo numero es otra cosa en otro catalogo
  petroleos <- pedir_cngf(2023, "empresas", "recu_huma_petromex", tabla = "catalogos")$inspemex_c
  instituciones <- pedir_cngf(2023, "administracion", "recursos_huma", tabla = "catalogos")$instadmi_d
  expect_match(petroleos$DESCRIP[petroleos[[1]] == 290], "consolidado", ignore.case = TRUE)
  expect_match(instituciones$DESCRIP[instituciones[[1]] == 290], "no identificad", ignore.case = TRUE)
})

test_that("EN VIVO: el registro de programas sociales se lee completo y sus tablas se unen", {
  en_vivo()
  # Filas, presupuesto que publica el INEGI y programas con poblacion en algun municipio
  esperado <- list(list(2023, c(121L, 303468L), 1390745156512, 31L), list(2024, c(123L, 308484L), 1530257600000, 21L))
  for (caso in esperado) {
    mensajes <- avisos_en_vivo(registro <- cngf(caso[[1]], "programas_sociales"))
    expect_setequal(names(registro), c("prog_sociales", "poblacion_atend_mpio"))
    programas <- registro$prog_sociales
    poblacion <- registro$poblacion_atend_mpio
    expect_identical(c(nrow(programas), nrow(poblacion)), caso[[2]])
    presupuesto <- sumar_cngf(programas, "PRESUPUESTO_EJERCIDO")
    # El INEGI publica el de 2024 en millones, con un decimal
    expect_lte(abs(presupuesto - caso[[3]]), if (caso[[1]] == 2024) 5e4 else 1)
    expect_setequal(unique(poblacion$ID_PROGRAMA_SOCIAL), programas$ID_PROGRAMA_SOCIAL)
    expect_identical(anyDuplicated(poblacion[, c("ID_PROGRAMA_SOCIAL", "ID_MUNICIPIO")]), 0L)
    expect_match(unique(poblacion$ID_MUNICIPIO), "^[0-9]{5}$")
    municipal <- !grepl("999$", poblacion$ID_MUNICIPIO)
    personas <- suppressWarnings(as.numeric(poblacion$TOTAL_POBLACION))
    con_dato <- unique(poblacion$ID_PROGRAMA_SOCIAL[municipal & !is.na(personas) & personas > 0])
    cat("[en vivo] ", caso[[1]], " programas sociales: presupuesto ", format(presupuesto, digits = 15), "; con poblacion por municipio, ",
        length(con_dato), " de ", nrow(programas), "; ceros por municipio: ", sum(municipal & personas %in% 0), "\n", sep = "")
    expect_length(con_dato, caso[[4]])
    if (caso[[1]] == 2023) {
      # Los municipios sin dato vienen vacios: no hay nada que avisar
      expect_length(mensajes, 0)
    } else {
      expect_length(mensajes, 1)
      expect_match(mensajes, "^En \"poblacion_atend_mpio\", el 0 .* en 102 de los 123 programas, el INEGI no tiene la poblaci\u00f3n por municipio")
      expect_type(poblacion$TOTAL_POBLACION, "integer")
      # El ejemplo de la vineta
      municipios <- poblacion[municipal & poblacion$TOTAL_POBLACION > 0, ]
      municipios <- merge(municipios, programas[, c("ID_PROGRAMA_SOCIAL", "NOMBRE_PROGRAMA_SOCIAL")], by = "ID_PROGRAMA_SOCIAL")
      expect_identical(nrow(municipios), 21328L)
      expect_false(anyNA(municipios$NOMBRE_PROGRAMA_SOCIAL))
    }
  }
})

test_that("EN VIVO: los contratos se leen con su monto como numero, y en pesos suman lo que publica el INEGI", {
  en_vivo()
  # Filas, contratos en pesos y en dolares, y monto en pesos. El INEGI publica el de 2023
  esperado <- list(
    list(2023, 183941L, 182792L, 1077L, 510549690728.86), list(2024, 179592L, 178551L, 970L, 703081819740.81),
    list(2025, 131252L, 130430L, 760L, 288751278448.32)
  )
  for (caso in esperado) {
    antes <- Sys.time()
    expect_length(avisos_en_vivo(contratos <- cngf(caso[[1]], "contrataciones", tabla = "contrataciones_publicas")), 0)
    cat("[en vivo] ", caso[[1]], " contratos: ", nrow(contratos), " filas, ", round(as.numeric(utils::object.size(contratos)) / 1e6, 1), " MB, ",
        round(as.numeric(difftime(Sys.time(), antes, units = "secs"))), " s\n", sep = "")
    expect_identical(nrow(contratos), caso[[2]])
    expect_identical(c(sum(contratos$MONEDA_CONTRATO == 1), sum(contratos$MONEDA_CONTRATO == 3)), c(caso[[3]], caso[[4]]))
    # En 2023, el monto es texto: en 166 contratos dice "No identificado"
    if (caso[[1]] == 2023) {
      expect_identical(sum(contratos$MONTO_CONTRATO == "No identificado"), 166L)
      expect_identical(sum(is.na(suppressWarnings(as.numeric(contratos$MONTO_CONTRATO)))), 166L)
    } else {
      expect_true(is.numeric(contratos$MONTO_CONTRATO))
      expect_false(anyNA(contratos$MONTO_CONTRATO))
    }
    expect_equal(sumar_cngf(contratos[contratos$MONEDA_CONTRATO == 1, ], "MONTO_CONTRATO"), caso[[5]], tolerance = 1e-12)
    for (columna in c("ID_CONTRATO", "CODIGO_EXPEDIENTE", "NUMERO_PROCEDIMIENTO", "ENTIDAD_FEDERATIVA", "FECHA_FIRMA_CONTRATO")) {
      expect_type(contratos[[columna]], "character")
    }
    expect_match(unique(stats::na.omit(contratos$ENTIDAD_FEDERATIVA)), "^[0-9]{2}$")
    # Las fechas, o lo que dice el INEGI cuando no la tiene
    for (columna in grep("^FECHA_", names(contratos), value = TRUE)) {
      fechas <- unique(contratos[[columna]])
      expect_true(all(is.na(fechas) | grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", fechas) | fechas %in% c("NO IDENTIFICADA", "NSS/NSS/NSS")),
                  info = paste(caso[[1]], columna))
    }
    catalogos <- pedir_cngf(caso[[1]], "contrataciones", tabla = "catalogos")
    expect_identical(catalogos$moneda_contrato[[2]][match(c(1, 3), catalogos$moneda_contrato[[1]])], c("Peso mexicano", "D\u00f3lar estadounidense"))
    expect_identical(catalogos$procedimiento_contratacion[[2]][match(c(1, 3, 4), catalogos$procedimiento_contratacion[[1]])],
                     c("Adjudicaci\u00f3n directa", "Licitaci\u00f3n p\u00fablica", "Otro procedimiento"))
    rm(contratos)
    invisible(gc())
  }
})

test_that("EN VIVO: las listas de inmuebles traen la enie de las colonias y sus claves y coordenadas como texto", {
  en_vivo()
  # Tema, tabla, filas, colonias que perdieron una letra que no se puede reponer
  esperado <- list(
    list(2020, "recursos_materiales", "m2p4a", 36882L, 2L), list(2021, "recur_material", "m2s2p1a", 42046L, 1L),
    list(2023, "recur_material", "m2bs2p4cp", 39006L, 0L), list(2025, "bien_inmueble", "m1s9p1cp", 36636L, 0L)
  )
  for (caso in esperado) {
    inmuebles <- pedir_cngf(caso[[1]], "administracion", caso[[2]], tabla = caso[[3]])
    cat("[en vivo] ", caso[[1]], " ", caso[[3]], ": ", nrow(inmuebles), " inmuebles; colonias con enie: ",
        sum(grepl("\u00d1", inmuebles$COLONIA1)), "; con el signo: ", sum(grepl("?", inmuebles$COLONIA1, fixed = TRUE)), "\n", sep = "")
    expect_identical(nrow(inmuebles), caso[[4]])
    expect_identical(sum(grepl("?", inmuebles$COLONIA1, fixed = TRUE)), caso[[5]], info = caso[[1]])
    expect_true("PUERTO PE\u00d1ASCO" %in% inmuebles$COLONIA1 || any(grepl("PE\u00d1A", inmuebles$COLONIA1)), info = caso[[1]])
    expect_type(inmuebles$LATITUD1, "character")
    expect_type(inmuebles$LONGITU1, "character")
    # En 2020 y 2021, la entidad y el municipio vienen con su nombre
    expect_identical("ENTICVE1" %in% names(inmuebles), caso[[1]] >= 2023)
    if (caso[[1]] >= 2023) {
      # En algunas filas, una frase en lugar de la clave
      claves <- function(x) unique(x[!is.na(x) & !grepl("^(NO CUENTA CON|INFORMACI)", x)])
      expect_match(claves(inmuebles$ENTICVE1), "^[0-9]{2}$")
      expect_match(claves(inmuebles$MUNICVE1), "^[0-9]{3}$")
    }
  }
  # Los 117 inmuebles en el extranjero de 2025: municipio "999", que el INEGI escribe 34999
  expect_identical(sum(inmuebles$ENTICVE1 %in% "34"), 117L)
  expect_identical(unique(inmuebles$MUNICVE1[inmuebles$ENTICVE1 %in% "34"]), "999")
  # En dos tablas de 2025, la clave de la entidad y su nombre estan al reves
  alreves <- pedir_cngf(2025, "empresas", "ctrl_inter_anticorrup_petromex", tabla = "m2s1p31cp4")
  expect_identical(suppressWarnings(as.integer(alreves$ENTIFED1)), 9L)
  expect_true(is.na(suppressWarnings(as.integer(alreves$ENTICVE1))))
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vineta dan lo que se documenta", {
  en_vivo()
  recursos <- pedir_cngf(year = 2025, modulo = "administracion", tema = "recursos humanos")
  expect_match(attr(recursos, "fuente"), "/programas/cngf/2025/")
  personal <- recursos$m1s2p3
  expect_equal(sumar_cngf(personal, "SEXOSTT"), 1461850)
  expect_true(is.numeric(personal$SEXOSTT))
  dos <- pedir_cngf(2025, "administracion", "recursos humanos", tabla = c("m1s2p2", "m1s2p3"))
  expect_named(dos, c("m1s2p2", "m1s2p3"))
  indice <- pedir_cngf(2025, modulo = "administracion", tema = "recursos humanos", tabla = "indice")
  expect_match(indice$CONTENIDO[indice$TABLA == "m1s2p2"], "ingres\u00f3")
  expect_match(indice$CONTENIDO[indice$TABLA == "m1s2p3"], "sexo")
  pemex <- pedir_cngf(2025, "empresas", "recursos humanos de petr\u00f3leos", tabla = "m2s1p7")
  cfe <- pedir_cngf(2025, "empresas", "recursos humanos de la comisi\u00f3n", tabla = "m2s2p7")
  expect_equal(sum(pemex$SEXOSTT[pemex$INSPEMEX_D != 278], na.rm = TRUE), 137004)
  expect_equal(sum(cfe$SEXOSTT[cfe$INSTICFE_D != 283], na.rm = TRUE), 92284)
  tomas <- pedir_cngf(2025, modulo = "empresas", tema = "incidentes en petr\u00f3leos", tabla = "m2s1p66")
  expect_match(unique(stats::na.omit(tomas$MUNICVE1)), "^[0-9]{3}$")
  expect_equal(sumar_cngf(tomas, "TCDECI1"), 11773)

  # La misma pregunta en dos ediciones, unida por el nombre de la institucion
  catalogos <- pedir_cngf(2025, "administracion", "recursos humanos", tabla = "catalogos")
  personal <- merge(personal, catalogos$instadmi_j, by = "INSTADMI_J")
  expect_identical(nrow(personal), 277L)
  anterior <- pedir_cngf(2024, "administracion", "recursos humanos", tabla = "m1s2p3")
  catalogos <- pedir_cngf(2024, "administracion", "recursos humanos", tabla = "catalogos")
  anterior <- merge(anterior, catalogos$instadmi_h, by = "INSTADMI_H")
  unidas <- merge(anterior, personal, by = "DESCRIP", suffixes = c(".2023", ".2024"))
  cat("[en vivo] instituciones con el mismo nombre en 2024 y 2025: ", nrow(unidas), " de ", nrow(anterior), " y ", nrow(personal), "\n", sep = "")
  expect_identical(nrow(unidas), 270L)

  # Las filas con el total de las categorias, de 2017 a 2019
  for (year in 2017:2019) {
    categorias <- pedir_cngf(year, "administracion", "recursos humanos", tabla = "pers_apf")
    cantidad <- setdiff(names(categorias), "INST_EMP")
    cantidad <- cantidad[vapply(cantidad, function(x) sumar_cngf(categorias, x) > 1000, logical(1))][1]
    por_clase <- vapply(split(suppressWarnings(as.numeric(categorias[[cantidad]])), categorias$INST_EMP), sum, numeric(1), na.rm = TRUE)
    expect_equal(por_clase[["4"]], sum(por_clase[names(por_clase) != "4"]), info = year)
  }
  # El personal de la CFE baja en 2019: sus subsidiarias no dieron el dato
  y2018 <- pedir_cngf(2018, "administracion", "recursos humanos", tabla = "persinst")
  y2019 <- pedir_cngf(2019, "administracion", "recursos humanos", tabla = "persinst")
  expect_equal(suppressWarnings(as.numeric(y2018$SEXOSTT[y2018$INST_APF == 7100])), 90308)
  expect_equal(suppressWarnings(as.numeric(y2019$SEXOSTT[y2019$AFP_INST == 5700])), 8477)
  # Los tramites de 2025 traen su nombre en dos columnas de codigos
  tramites <- pedir_cngf(2025, "administracion", "tr\u00e1mites y servicios", tabla = c("m1s7p1", "m1s7p2"))
  expect_true(all(is.na(suppressWarnings(as.numeric(stats::na.omit(tramites$m1s7p1$TRAMITSE_Q))))))
  expect_true(all(is.na(suppressWarnings(as.numeric(stats::na.omit(tramites$m1s7p2$TRAMITSE_N))))))
  # Las empresas no tienen modulo propio antes de 2020
  expect_error(cngf(2019, "empresas"), "administracion")
})

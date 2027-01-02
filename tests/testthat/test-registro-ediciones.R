# Lo que el registro puede cambiar sin una version nueva del paquete (reglas
# D-11 a D-14). Las pruebas agregan ediciones ficticias a la copia del registro y
# no tocan el codigo: si una funcion no las ofrece, es que tiene escrito en R/
# algo que debe estar en el registro.

# Archivos de una edicion ficticia: los de otra, con el año nuevo en su titulo,
# su ruta y su direccion.
archivos_nuevos <- function(proyecto, viejo, nuevo) {
  archivos <- registro_paquete()$archivos
  archivos <- archivos[archivos$proyecto == proyecto & archivos$edicion %in% viejo, ]
  for (columna in c("titulo", "descripcion", "ruta", "url")) {
    archivos[[columna]] <- gsub(viejo, nuevo, archivos[[columna]], fixed = TRUE)
  }
  archivos$edicion <- as.integer(nuevo)
  archivos$anio <- as.integer(nuevo)
  archivos
}

# Tablas del registro con la edicion siguiente de cada proyecto que sigue
# publicando, con la forma de la ultima.
tablas_siguientes <- function() {
  actual <- registro_paquete()
  trimestre <- actual$archivos[actual$archivos$proyecto == "enoe" & grepl("2026_trim3", actual$archivos$ruta), ]
  for (columna in c("titulo", "ruta", "url")) {
    trimestre[[columna]] <- gsub("trim3", "trim4", trimestre[[columna]], fixed = TRUE)
  }
  bases <- actual$poblacion_bases
  tablas <- actual$poblacion_tablas
  del_censo <- function(tabla) tabla$programa == "censo" & tabla$year == 2020
  de_la_encuesta <- function(tabla) tabla$programa == "intercensal" & tabla$year == 2025
  bases <- agregar_filas(bases, del_censo(bases), year = 2030L)
  bases$ilegible[bases$year == 2030] <- gsub("2020", "2030", bases$ilegible[bases$year == 2030], fixed = TRUE)
  tablas <- agregar_filas(tablas, del_censo(tablas), year = 2030L)
  cem <- actual$cem_archivos
  dcah <- actual$dcah_archivos
  geol <- actual$geol_capas
  cartas <- actual$geol_cartas
  mg <- actual$mg_productos
  rnc <- actual$rnc_productos
  # La edicion siguiente del Censo Agropecuario, con todas sus tablas en los datos abiertos
  ca <- actual$ca_tablas[actual$ca_tablas$year == 2022, ]
  ca$year <- 2027L
  sin_csv <- !nzchar(ca$archivo)
  ca$zip[sin_csv] <- "ca_2022_upagro_csv.zip"
  ca$archivo[sin_csv] <- paste0("conjunto_datos/ca2022_", ca$tabla[sin_csv], ".csv")
  ca[c("tabulado", "motivo", "identificacion", "columnas")] <- ""
  ca$bytes <- NA_real_
  for (columna in c("zip", "archivo")) {
    ca[[columna]] <- gsub("2022", "2027", ca[[columna]], fixed = TRUE)
  }
  # La de la Encuesta Nacional Agropecuaria, sin nada que corregir
  ena <- actual$ena_tablas[actual$ena_tablas$year == 2025, ]
  ena$year <- 2027L
  ena$correccion <- ""
  for (columna in c("archivo", "tabulado")) {
    ena[[columna]] <- gsub("2025", "2027", ena[[columna]], fixed = TRUE)
  }
  # Los nombres de los libros de la ENAPROCE llevan el año o sus dos ultimas cifras
  enaproce <- actual$enaproce_bases[actual$enaproce_bases$year == 2018, ]
  suelos <- actual$suelos_capas
  topo <- actual$topo_productos
  list(
    archivos = rbind(
      archivos_denue_siguiente("2027/05"), trimestre, archivos_nuevos("ccpv", 2020, 2030), archivos_nuevos("eic", 2025, 2035),
      archivos_nuevos("enadid", 2023, 2028), archivos_nuevos("enasem", 2024, 2027), archivos_nuevos("enif", 2024, 2027), archivos_nuevos("enigh_ns", 2024, 2026),
      archivos_nuevos("enut", 2024, 2029), archivos_nuevos("ce", 2024, 2029),
      archivos_nuevos("endutih", 2025, 2026), archivos_nuevos("cngmd", 2025, 2027), archivos_nuevos("cndhe", 2025, 2026),
      archivos_nuevos("cndhf", 2025, 2026), archivos_nuevos("cntaippdpe", 2023, 2025), archivos_nuevos("cnge", 2025, 2026),
      archivos_nuevos("cngf", 2025, 2026), archivos_nuevos("cnije", 2025, 2026),
      archivos_nuevos("ca", 2022, 2027), archivos_nuevos("ena", 2025, 2027), archivos_nuevos("enaproce", 2018, 2027)
    ),
    ca_tablas = rbind(actual$ca_tablas, ca),
    ena_tablas = rbind(actual$ena_tablas, ena),
    enaproce_bases = agregar_filas(
      actual$enaproce_bases, actual$enaproce_bases$year == 2018, year = 2027L,
      archivo = sub("2018", "2027", enaproce$archivo, fixed = TRUE)
    ),
    enaproce_cuadros = agregar_filas(actual$enaproce_cuadros, actual$enaproce_cuadros$year == 2018, year = 2027L),
    ca_solo_excel = agregar_filas(actual$ca_solo_excel, actual$ca_solo_excel$year == 2022, year = 2027L),
    poblacion_bases = agregar_filas(bases, de_la_encuesta(bases), year = 2035L),
    poblacion_tablas = agregar_filas(tablas, de_la_encuesta(tablas), year = 2035L),
    enigh_tablas = agregar_filas(
      actual$enigh_tablas, actual$enigh_tablas$programa == "enigh_ns" & actual$enigh_tablas$year == 2024, year = 2026L
    ),
    enadid_bases = agregar_filas(actual$enadid_bases, actual$enadid_bases$year == 2023, year = 2028L),
    enadid_tablas = agregar_filas(actual$enadid_tablas, actual$enadid_tablas$year == 2023, year = 2028L),
    enasem_bases = agregar_filas(actual$enasem_bases, actual$enasem_bases$year == 2024, year = 2027L),
    enasem_tablas = agregar_filas(actual$enasem_tablas, actual$enasem_tablas$year == 2024, year = 2027L),
    enif_bases = agregar_filas(actual$enif_bases, actual$enif_bases$year == 2024, year = 2027L),
    enif_tablas = agregar_filas(actual$enif_tablas, actual$enif_tablas$year == 2024, year = 2027L),
    enut_bases = agregar_filas(actual$enut_bases, actual$enut_bases$year == 2024, year = 2029L),
    enut_tablas = agregar_filas(actual$enut_tablas, actual$enut_tablas$year == 2024, year = 2029L),
    endutih_bases = agregar_filas(actual$endutih_bases, actual$endutih_bases$year == 2025, year = 2026L),
    endutih_tablas = agregar_filas(actual$endutih_tablas, actual$endutih_tablas$year == 2025, year = 2026L),
    ce_ediciones = agregar_filas(
      actual$ce_ediciones, actual$ce_ediciones$edicion == 2024, edicion = 2029L, scian = 2028L, omision = "2029"
    ),
    denue_ediciones = agregar_filas(
      actual$denue_ediciones, actual$denue_ediciones$clave == "2026/11", clave = "2027/05", year = 2027L, mes = 5L,
      omision = "si"
    ),
    cem_productos = agregar_filas(
      actual$cem_productos, actual$cem_productos$year == 2025, year = 2030L, version = "5.0", titulo = "CEM 5.0"
    ),
    cem_archivos = agregar_filas(
      cem, cem$year == 2025, year = 2030L, ruta = sub("_v4_", "_v5_", cem$ruta[cem$year == 2025], fixed = TRUE)
    ),
    dcah_productos = agregar_filas(
      actual$dcah_productos, actual$dcah_productos$year == 2026, year = 2027L, clave = "dcah2027", titulo = "DCAH 2027"
    ),
    dcah_archivos = agregar_filas(
      dcah, dcah$year == 2026, year = 2027L,
      ruta = sub("794551207598", "dcah2027", dcah$ruta[dcah$year == 2026], fixed = TRUE)
    ),
    # Una edicion de la erosion costera, con una capa nueva, y una carta mas
    geol_capas = agregar_filas(
      geol, geol$base == "costa", capa = c(geol$capa[geol$base == "costa"][-1], "dunas"), edicion = 2030L,
      clave = "geol2030", ruta = "/contenidos/geol2030_s.zip"
    ),
    geol_cartas = agregar_filas(
      cartas, cartas$carta == "F16-11", carta = "F16-12", clave = "geol1612", ruta = "/contenidos/geol1612_s.zip"
    ),
    mg_ediciones = agregar_filas(
      actual$mg_ediciones, actual$mg_ediciones$year == 2025, year = 2027L, etiqueta = "2027", clave = "mg2027"
    ),
    mg_productos = agregar_filas(mg, mg$edicion == 2025, edicion = 2027L, clave = "mg2027", titulo = "MG 2027"),
    mg_capas = agregar_filas(actual$mg_capas, actual$mg_capas$year == 2025, year = 2027L),
    rnc_productos = agregar_filas(
      rnc, rnc$edicion == 2024, edicion = 2027L, clave = "rnc2027", ruta = "/contenidos/rnc2027_s.zip"
    ),
    rnc_capas = agregar_filas(actual$rnc_capas, actual$rnc_capas$year == 2024, year = 2027L),
    suelos_ediciones = agregar_filas(
      actual$suelos_ediciones, actual$suelos_ediciones$year == 2013, year = 2021L, hasta = 2027L, base = "serie IV",
      titulo = "Suelos, serie IV"
    ),
    suelos_capas = agregar_filas(
      suelos, suelos$year == 2013, year = 2021L, edicion = 2030L, clave = "suelos2021", ruta = "/contenidos/suelos2021_s.zip"
    ),
    # Los archivos por entidad no cambian: siguen siendo los de 2025
    topo_productos = agregar_filas(
      topo, topo$year == 2026, year = 2027L, clave = "topo2027", titulo = "Topograf\u00eda 2027",
      ruta = "/contenidos/topo2027_s.zip"
    ),
    topo_capas = agregar_filas(actual$topo_capas, actual$topo_capas$year == 2026, year = 2027L),
    usyv_productos = agregar_filas(
      actual$usyv_productos, actual$usyv_productos$year == 2023, year = 2028L, serie = "IX", clave = "usyv2028",
      ruta = "/contenidos/usyv2028_s.zip"
    ),
    usyv_capas = agregar_filas(actual$usyv_capas, actual$usyv_capas$year == 2023, year = 2028L)
  )
}

# Series que el INEGI ya no publica: no tienen edicion siguiente.
series_cerradas <- c("cpv_conteo", "enigh_nc", "enigh_tradicional", "etoe", "cngspspe", "cntaippdpf")

# D-12: la edicion siguiente -----------------------------------------------------------

test_that("cada funcion ofrece la edicion siguiente con solo agregarla al registro", {
  antes <- bases_importinegi()
  do.call(local_registro, tablas_siguientes())
  ahora <- bases_importinegi()
  nuevas <- ahora[!paste(ahora$proyecto, ahora$year, ahora$base) %in% paste(antes$proyecto, antes$year, antes$base), ]
  # Una funcion nueva del paquete debe agregar aqui su edicion siguiente
  expect_setequal(unique(nuevas$proyecto), setdiff(bases_proyectos(), series_cerradas))
  # Con todo lo que ofrecia la ultima
  ultima <- function(proyecto, year) antes[antes$proyecto == proyecto & antes$year == year, ]
  for (caso in list(
    list("cpv_censo", 2020, 2030), list("cpv_intercensal", 2025, 2035), list("enigh_ns", 2024, 2026),
    list("enut", 2024, 2029), list("cngmd", 2025, 2027), list("cndhe", 2025, 2026), list("cndhf", 2025, 2026),
    list("cngf", 2025, 2026), list("cnije", 2025, 2026),
    list("cntaippdpe", 2023, 2025), list("cnge", 2025, 2026), list("endutih", 2025, 2026), list("enadid", 2023, 2028),
    list("enasem", 2024, 2027), list("enif", 2024, 2027), list("ca", 2022, 2027), list("ena", 2025, 2027),
    list("enaproce", 2018, 2027),
    list("sig_cem", 2025, 2030), list("sig_dcah", 2026, 2027), list("sig_mg", 2025, 2027),
    list("sig_rnc", 2024, 2027), list("sig_suelos", 2013, 2021), list("sig_topo", 2026, 2027),
    list("sig_usyv", 2023, 2028)
  )) {
    vieja <- ultima(caso[[1]], caso[[2]])
    nueva <- nuevas[nuevas$proyecto == caso[[1]] & nuevas$year == caso[[3]], ]
    expect_identical(nrow(nueva), nrow(vieja), info = caso[[1]])
    expect_identical(nueva$tablas, vieja$tablas, info = caso[[1]])
    expect_identical(nueva$tamano_mb, vieja$tamano_mb, info = caso[[1]])
  }
  # La del DENUE es como la segunda de 2026
  denue <- antes[startsWith(antes$proyecto, "denue") & antes$year == 2026 & antes$base == "noviembre", ]
  siguiente <- nuevas[startsWith(nuevas$proyecto, "denue"), ]
  expect_identical(siguiente$base, c("mayo", "mayo"))
  expect_identical(siguiente$tamano_mb, denue$tamano_mb)

  expect_match(primera_descarga(cpv_censo(2030, estado = "Colima"))$url, "/programas/ccpv/2030/.*[.]zip$")
  expect_match(primera_descarga(cpv_censo(2030, "muestra", "Colima", "migrantes"))$url, "/programas/ccpv/2030/")
  expect_match(primera_descarga(cpv_intercensal(2035, estado = "Colima"))$url, "/programas/eic/2035/")
  expect_match(primera_descarga(enigh_ns(2026, tabla = "agrogasto"))$url, "/enigh2026_ns_agrogasto_dbf[.]zip$")
  expect_match(primera_descarga(enut(2029, tabla = "var_crea"))$url, "/programas/enut/2029/.*enut_2029_bd_csv[.]zip$")
  expect_match(primera_descarga(endutih(2026))$url, "/programas/endutih/2026/microdatos/endutih2026_bd_dbf[.]zip$")
  expect_match(primera_descarga(enadid(2028))$url, "/programas/enadid/2028/microdatos/base_datos_enadid23_csv[.]zip$")
  expect_match(primera_descarga(enasem(2027))$url, "/programas/enasem/2027/microdatos/enasem_2027_bd_csv[.]zip$")
  expect_match(primera_descarga(enif(2027))$url, "/programas/enif/2027/microdatos/enif_2027_bd_csv[.]zip$")
  trimestre <- primera_descarga(enoe(2026, "trim4"))
  expect_match(trimestre$url, "/enoe_2026_trim4_dbf[.]zip$")
  expect_no_match(paste(trimestre$mensajes, collapse = " "), "posterior al registro")
  expect_match(primera_descarga(ce(2029, estado = "Colima"))$url, "/ce/2029/.*_ce_col_2029_csv[.]zip$")
  expect_match(primera_descarga(ca(2027, tabla = "mo01"))$url, "/ca/2027/datosabiertos/ca_2027_upagro_csv[.]zip$")
  expect_identical(nrow(ca(2027, tabla = "indice")), 118L)
  expect_match(primera_descarga(ena(2027, tabla = "gan19"))$url, "/ena/2027/.*conjunto_de_datos_ena_2027_csv[.]zip$")
  expect_identical(ena(2027, tabla = "indice"), ena(2025, tabla = "indice"))
  if (requireNamespace("readxl", quietly = TRUE)) {
    expect_match(primera_descarga(enaproce(2027, "micro", tabla = "1"))$url, "/enaproce/2027/tabulados/micro_sema_[^/]+[.]xlsx$")
    expect_match(primera_descarga(enaproce(2027, "entidad", "Colima", "1"))$url, "/2027/tabulados/ENAPROCE_2027_[^/]+[.]zip$")
  }
  expect_identical(enaproce(2027, "micro", tabla = "indice"), enaproce(2018, "micro", tabla = "indice"))
  expect_match(primera_descarga(denue_tablas(2027))$url, "/denue/2027_05/denue_01_0527_csv[.]zip$")
  expect_match(primera_descarga(denue_mapas(2027, "mayo", "Colima"))$url, "/denue/2027_05/denue_06_0527_shp[.]zip$")
  expect_match(primera_descarga(sig_cem(2030, "Colima"))$url, "/DownloadFile[.]do[?]res=15&file=e06_cem_r15_v5_tif[.]zip$")
  expect_match(primera_descarga(sig_dcah(2027))$url, "/delimitaciones/dcah2027/00_integrado[.]zip$")
  expect_match(primera_descarga(sig_dcah(2027, "Colima"))$url, "/delimitaciones/dcah2027/06_colima[.]zip$")
  expect_match(primera_descarga(sig_geol("dunas"))$url, "/contenidos/geol2030_s[.]zip$")
  expect_match(primera_descarga(sig_geol("rocas", "F16-12"))$url, "/contenidos/geol1612_s[.]zip$")
  expect_identical(nuevas$tablas[nuevas$proyecto == "sig_geol"], "dunas")
  expect_match(primera_descarga(sig_mg(2027, "municipios"))$url, "/MGN2027/2027_1_00_MUN[.]zip$")
  expect_match(primera_descarga(sig_rnc(2027, "puente"))$url, "/contenidos/rnc2027_s[.]zip$")
  expect_match(primera_descarga(sig_suelos(2021, "perfiles"))$url, "/contenidos/suelos2021_s[.]zip$")
  expect_match(primera_descarga(sig_suelos(2025, "suelos"))$error, "El periodo de la serie IV va de 2021 a 2027", fixed = TRUE)
  expect_match(primera_descarga(sig_suelos("serie 4"))$error, "`year = 2021`", fixed = TRUE)
  expect_match(primera_descarga(sig_topo(2027, "presa_l"))$url, "/contenidos/topo2027_s[.]zip$")
  expect_match(primera_descarga(sig_topo(2027, "presa_l", "Colima"))$error, "Por entidad est\u00e1 la de 2025", fixed = TRUE)
  expect_match(primera_descarga(sig_usyv(2028, "union"))$url, "/contenidos/usyv2028_s[.]zip$")
  expect_match(primera_descarga(sig_usyv(2030, "union"))$error, "series I a IX. Registro consultado", fixed = TRUE)
  tema <- nuevas[nuevas$proyecto == "cndhe", ][1, ]
  expect_match(primera_descarga(cndhe(2026, tema$modulo, tema$base, "Colima"))$url, "/programas/cndhe/2026/")
  tema <- nuevas[nuevas$proyecto == "cndhf", ][1, ]
  expect_match(primera_descarga(cndhf(2026, tema$modulo, tema$base))$url, "/programas/cndhf/2026/")
  tema <- nuevas[nuevas$proyecto == "cntaippdpe", ][1, ]
  expect_match(primera_descarga(cntaippdpe(2025, tema$modulo, tema$base, "Colima"))$url, "/programas/cntaippdpe/2025/")
  tema <- nuevas[nuevas$proyecto == "cnge", ][1, ]
  expect_match(primera_descarga(cnge(2026, tema$modulo, tema$base, "Colima"))$url, "/programas/cnge/2026/")
  tema <- nuevas[nuevas$proyecto == "cngf", ][1, ]
  expect_match(primera_descarga(cngf(2026, tema$modulo, tema$base))$url, "/programas/cngf/2026/")
  expect_match(primera_descarga(cngf(2026, "contrataciones"))$url, "/programas/cngf/2026/.*_rdecp_cngf2026_csv[.]zip$")
  tema <- nuevas[nuevas$proyecto == "cnije", ][1, ]
  expect_match(primera_descarga(cnije(2026, tema$modulo, tema$base, "Colima"))$url, "/programas/cnije/2026/")
  tema <- nuevas[nuevas$proyecto == "cngmd", ][1, ]
  expect_match(primera_descarga(cngmd(2027, tema$modulo, tema$base))$url, "/programas/cngmd/2027/")
})

test_that("un cambio de nombres del INEGI se corrige en el registro", {
  # El titulo de un modulo, como paso en el CNDHF en 2020 y en 2021
  archivos <- archivos_nuevos("cndhf", 2025, 2026)
  archivos$titulo <- sub("^[^|]*Capacitaci\u00f3n[^|]*", "2. Defensa y promoci\u00f3n", archivos$titulo)
  modulos <- registro_paquete()$gobierno_modulos
  esta <- modulos$programa == "cndhf" & modulos$modulo == "proteccion"
  modulos$patron[esta] <- sub(")$", "|defensa y promocion)", modulos$patron[esta])
  local_registro(archivos = rbind(registro_paquete()$archivos, archivos), gobierno_modulos = modulos)
  temas <- bases_importinegi("cndhf")
  expect_identical(table(temas$modulo[temas$year == 2026]), table(temas$modulo[temas$year == 2025]))

  # El nombre de los archivos de la ENOE, como paso en 2020 y en 2023
  patrones <- registro_paquete()$patrones
  patrones$patron[patrones$clave == "enoe_archivo"] <-
    "^/programas/enoe/15ymas/microdatos/([a-z0-9_]*_)?(?<year>[0-9]{4})(_?trim|_t)(?<trimestre>[1-4])$"
  patrones$patron[patrones$clave == "enoe_direccion"] <-
    "/contenidos/programas/enoe/15ymas/microdatos/enoe15_{year}_t{trimestre}_dbf.zip"
  archivos <- registro_paquete()$archivos
  ultimo <- archivos[archivos$proyecto == "enoe" & grepl("2026_trim3", archivos$ruta), ]
  ultimo$ruta <- sub("enoe_2026_trim3", "enoe15_2026_t4", ultimo$ruta)
  local_registro(archivos = rbind(archivos, ultimo), patrones = patrones)
  expect_match(primera_descarga(enoe(2026, "trim4"))$url, "/enoe15_2026_t4_dbf[.]zip$")
  expect_match(primera_descarga(enoe(2026, "trim3"))$url, "/enoe_2026_trim3_dbf[.]zip$")
  expect_identical(nrow(enoe_trimestres()), 87L)
})

test_that("un archivo que el INEGI mueve se corrige en el registro", {
  archivos <- registro_paquete()$archivos
  archivos$ruta <- sub("/programas/enigh/nc/2024/", "/programas/enigh/2024/", archivos$ruta, fixed = TRUE)
  local_registro(archivos = archivos)
  expect_match(primera_descarga(enigh_ns(2024))$url, "/contenidos/programas/enigh/2024/.*concentradohogar_dbf[.]zip$")
})

# D-13: el registro agrega, no altera ------------------------------------------------------

test_that("agregar ediciones no cambia lo que ya se podia descargar", {
  antes <- bases_importinegi()
  llamadas <- expression(
    cpv_censo(2020), cpv_intercensal(2025), enigh_ns(2024), enoe(2026, "trim3"), enut(2024),
    enut(2019, "indigena", tabla = "sdem"), ce(2024), ce(2019, "Colima"), ce(2014, scian = 2018),
    denue_tablas(2025), denue_tablas(2026, "mayo"), denue_mapas(2024, "mayo", "Jalisco"),
    endutih(2025), endutih(2019, "Colima"), enadid(2023), enadid(1992, "Colima"), enif(2024, "Colima"), enif(2012), enasem(2024), enasem(2018, "personas"),
    ca(2022, tabla = "04"), ca(2022, tabla = "mo01"), ca(2022, tabla = "12", nivel = "municipio"),
    ca(2007, tabla = "8"), ca(2007, "Colima", "84"),
    ena(2025, tabla = "gan19"), ena(2019, tabla = "nac_cria12"), ena(2014, "Colima", "pecuaria_entidad"),
    enaproce(2018, "micro", tabla = "1"), enaproce(2015, "entidad", "Colima", "12"),
    sig_cem(2025), sig_cem(2013, "nacional", 120), sig_dcah(2024), sig_dcah(2026, "Colima"),
    # De una capa con otra edicion se sigue descargando la primera
    sig_geol("transectos"), sig_geol("sismos"), sig_geol("rocas", "F16-11"),
    sig_mg(2025, "municipios"), sig_mg(2024, "manzanas"),
    sig_rnc(2024, "puente"), sig_suelos(2013, "perfiles"), sig_suelos(2008, "erosion"),
    sig_topo(2026, "presa_l"), sig_topo(2023, "curva_nivel_l", escala = 250000),
    sig_topo(2025, "curva_nivel_l", "Colima"), sig_usyv(2014, "vegetacion"), cndhf(2025, "estructura", "indice")
  )
  probar <- function() lapply(llamadas, function(llamada) eval(bquote(primera_descarga(.(llamada)))))
  esperado <- probar()
  denue <- expression(denue_tablas(2026, "noviembre"), denue_mapas(2026, "noviembre", actividad = "46"))
  ultima <- function() vapply(denue, function(llamada) eval(bquote(primera_descarga(.(llamada))))$url, character(1))
  antes_denue <- ultima()
  do.call(local_registro, tablas_siguientes())
  ahora <- bases_importinegi()
  comunes <- ahora[paste(ahora$proyecto, ahora$year) %in% paste(antes$proyecto, antes$year), ]
  # La edicion nueva de los Censos Economicos vuelve a publicar los anteriores, y
  # la ENOE suma un trimestre a un año que ya estaba
  agregadas <- (comunes$proyecto == "ce" & comunes$base == "2028") | (comunes$year == 2026 & comunes$base == "trim4")
  comunes <- comunes[!agregadas, ]
  expect_identical(comunes, antes, ignore_attr = TRUE)
  expect_identical(probar(), esperado)
  # El INEGI mueve la edicion mas reciente del DENUE a su direccion con fecha cuando
  # publica otra: la funcion ya la buscaba ahi antes que en ninguna otra
  expect_match(antes_denue, "/denue/2026_11/denue_.*_1126_(csv|shp)[.]zip$")
  expect_identical(ultima(), antes_denue)
})

test_that("ce() conserva la edicion por omision de cada censo cuando el INEGI publica otra", {
  do.call(local_registro, tablas_siguientes())
  expect_identical(ce_scian_omision(c(2004, 2019, 2024, 2029)), c(2023L, 2023L, 2023L, 2028L))
  expect_match(primera_descarga(ce(2019))$url, "/ce/2024/")
  expect_match(primera_descarga(ce(2019, scian = 2028))$url, "/ce/2029/")
  # La que se descarga por omision va primero en bases_importinegi()
  censos <- bases_importinegi("ce")
  expect_identical(censos$base[censos$year == 2019], c("2023", "2028", "2018"))
  expect_identical(censos$base[censos$year == 2029], "2028")
})

test_that("sig_mg() sigue devolviendo la primera edicion cuando aparece otra en el mismo `year`", {
  actual <- registro_paquete()
  antes <- primera_descarga(sig_mg(2025, "municipios"))
  productos <- actual$mg_productos
  otra <- agregar_filas(productos, productos$edicion == 2025, clave = "otra", ruta = "/contenidos/mg2025b_s.zip")
  ediciones <- actual$mg_ediciones
  ediciones <- agregar_filas(
    ediciones, ediciones$year == 2025, version = "octubre", etiqueta = "", clave = "otra", via = "P", omision = "",
    ruta_nacional = "", ruta_entidad = ""
  )
  local_registro(mg_ediciones = ediciones, mg_productos = otra)
  ahora <- primera_descarga(sig_mg(2025, "municipios"))
  expect_identical(ahora$url, antes$url)
  expect_match(
    ahora$mensajes[1],
    "No indicaste `version`: se descarga \"2025\", la primera edici\u00f3n de 2025. Otras ediciones de ese a\u00f1o: \"octubre\".",
    fixed = TRUE
  )
  # Las dos se pueden pedir por su nombre, sin mensaje
  pedida <- primera_descarga(sig_mg(2025, "municipios", version = "2025"))
  expect_identical(pedida, antes)
  expect_match(primera_descarga(sig_mg(2025, "municipios", version = "octubre"))$url, "/contenidos/mg2025b_s[.]zip$")
  # Aunque el INEGI le de un nombre a la primera
  ediciones$version[ediciones$year == 2025 & ediciones$omision == "si"] <- "marzo"
  local_registro(mg_ediciones = ediciones, mg_productos = otra)
  expect_identical(primera_descarga(sig_mg(2025, "municipios"))$url, antes$url)
  expect_identical(primera_descarga(sig_mg(2025, "municipios", version = "2025")), antes)
  # Una version escrita en el lugar de la entidad sigue siendo un error
  expect_match(primera_descarga(sig_mg(2025, "municipios", "octubre"))$error, "escr\u00edbela con `version = \"octubre\"`")
  # En los años que tuvieron varias desde el principio, `version` es obligatorio
  for (year in c(2010, 2017, 2018, 2023, 2026)) {
    expect_match(primera_descarga(sig_mg(year, "municipios"))$error, "Indica una en `version`", info = year)
  }
})

test_that("las funciones del DENUE siguen devolviendo la primera edicion cuando aparece otra en el mismo `year`", {
  # Sin el aviso de la descarga, que solo sale si no hay que buscar antes el archivo
  pedir <- function(llamada) {
    hecha <- eval(bquote(primera_descarga(.(substitute(llamada)))))
    hecha$mensajes <- hecha$mensajes[!startsWith(hecha$mensajes, "Descargando")]
    hecha
  }
  do.call(local_registro, tablas_siguientes())
  antes <- pedir(denue_tablas(2027, estado = "Colima"))
  expect_false(any(grepl("`mes`", antes$mensajes)))
  # La de noviembre de 2027, con otro clasificador
  ediciones <- registro_paquete()$denue_ediciones
  ediciones <- agregar_filas(
    ediciones, ediciones$clave == "2027/05", clave = "2027/11", mes = 11L, scian = 2028L, omision = ""
  )
  local_registro(
    archivos = archivos_denue_siguiente("2027/11", "2027/05", registro_paquete()$archivos), denue_ediciones = ediciones
  )
  ahora <- pedir(denue_tablas(2027, estado = "Colima"))
  expect_match(ahora$url, "/denue/2027_05/denue_06_0527_csv[.]zip$")
  expect_identical(ahora$url, antes$url)
  aviso <- paste0(
    "No indicaste `mes`: se descarga \"mayo\", la primera edici\u00f3n de 2027. Otras ediciones de ese a\u00f1o: ",
    "\"noviembre\".\n"
  )
  expect_identical(ahora$mensajes, c(aviso, antes$mensajes))
  expect_identical(pedir(denue_mapas(2027, estado = "Colima"))$mensajes[1], aviso)
  # Las dos se pueden pedir por su mes, o por su clasificador, sin ese mensaje
  expect_identical(pedir(denue_tablas(2027, "mayo", "Colima")), antes)
  segunda <- pedir(denue_tablas(2027, "noviembre", "Colima"))
  expect_match(segunda$url, "/denue/2027_11/denue_06_1127_csv[.]zip$")
  expect_identical(pedir(denue_tablas(2027, estado = "Colima", scian = 2028)), segunda)
  expect_false(any(grepl("`mes`", segunda$mensajes)))
  # En los años que tuvieron dos desde el principio, `mes` es obligatorio
  for (year in c(2016:2022, 2024, 2026)) {
    expect_match(primera_descarga(denue_tablas(year))$error, "Indica `mes = ", info = year)
  }
})

# D-14: ediciones que esta version no lee ----------------------------------------------------

versiones_de_prueba <- function(version) {
  data.frame(
    funcion = c(
      "cpv_censo", "enigh_ns", "enoe", "enut", "ce", "endutih", "sig_cem", "sig_dcah", "sig_mg", "sig_rnc", "sig_suelos",
      "sig_usyv", "cndhf", "cndhe", "denue_tablas", "denue_mapas", "enadid", "ca", "enif", "ena", "sig_geol", "enasem",
      "enaproce", "sig_topo"
    ),
    year = c(
      2030L, 2026L, 2026L, 2029L, 2029L, 2026L, 2030L, 2027L, 2027L, 2027L, 2021L, 2028L, 2026L, 2026L, 2027L, 2027L,
      2028L, 2027L, 2027L, 2027L, 2030L, 2027L, 2027L, 2027L
    ),
    detalle = c(
      "", "", "trim4", "", "", "", "", "", "2027", "", "", "", "", "", "", "mayo", "", "", "", "", "dunas", "", "", "1:50 000"
    ),
    version = version,
    stringsAsFactors = FALSE
  )
}

test_that("una edicion que pide una version posterior del paquete lo dice", {
  tablas <- tablas_siguientes()
  tablas$versiones <- versiones_de_prueba("99.1.0")
  do.call(local_registro, tablas)
  instalada <- as.character(utils::packageVersion("importinegi"))
  esperado <- function(edicion, funcion) {
    paste0(
      "La edici\u00f3n ", edicion, " de ", funcion, "() necesita la versi\u00f3n 99.1.0 de importinegi o una posterior, y tienes la ",
      instalada, ". Actualiza el paquete con install.packages(\"importinegi\")."
    )
  }
  expect_identical(primera_descarga(cpv_censo(2030))$error, esperado("2030", "cpv_censo"))
  expect_identical(primera_descarga(enigh_ns(2026))$error, esperado("2026", "enigh_ns"))
  expect_identical(primera_descarga(enoe(2026, "trim4"))$error, esperado("2026 (trim4)", "enoe"))
  expect_identical(primera_descarga(enut(2029))$error, esperado("2029", "enut"))
  expect_identical(primera_descarga(ce(2029))$error, esperado("2029", "ce"))
  expect_identical(primera_descarga(ca(2027, tabla = "04"))$error, esperado("2027", "ca"))
  expect_identical(primera_descarga(ena(2027, tabla = "gan19"))$error, esperado("2027", "ena"))
  expect_identical(primera_descarga(enaproce(2027, "micro", tabla = "1"))$error, esperado("2027", "enaproce"))
  expect_identical(primera_descarga(denue_tablas(2027))$error, esperado("2027", "denue_tablas"))
  expect_identical(primera_descarga(denue_mapas(2027, "mayo"))$error, esperado("2027", "denue_mapas"))
  expect_identical(primera_descarga(endutih(2026))$error, esperado("2026", "endutih"))
  expect_identical(primera_descarga(enadid(2028))$error, esperado("2028", "enadid"))
  expect_identical(primera_descarga(enasem(2027))$error, esperado("2027", "enasem"))
  expect_identical(primera_descarga(enif(2027))$error, esperado("2027", "enif"))
  expect_identical(primera_descarga(sig_cem(2030))$error, esperado("2030", "sig_cem"))
  expect_identical(primera_descarga(sig_dcah(2027))$error, esperado("2027", "sig_dcah"))
  expect_identical(primera_descarga(sig_geol("dunas"))$error, esperado("2030 (dunas)", "sig_geol"))
  expect_identical(primera_descarga(sig_mg(2027, "municipios"))$error, esperado("2027", "sig_mg"))
  expect_identical(primera_descarga(sig_rnc(2027, "puente"))$error, esperado("2027", "sig_rnc"))
  expect_identical(primera_descarga(sig_suelos(2021, "suelos"))$error, esperado("2021", "sig_suelos"))
  expect_identical(primera_descarga(sig_topo(2027, "presa_l"))$error, esperado("2027", "sig_topo"))
  expect_identical(primera_descarga(sig_usyv(2028, "union"))$error, esperado("2028", "sig_usyv"))
  expect_identical(primera_descarga(cndhf(2026, "estructura"))$error, esperado("2026", "cndhf"))
  expect_identical(primera_descarga(cndhe(2026, "estructura"))$error, esperado("2026", "cndhe"))
  # Lo demas no cambia: ni los otros trimestres del año ni las otras ediciones
  expect_match(primera_descarga(enoe(2026, "trim3"))$url, "enoe_2026_trim3")
  expect_match(primera_descarga(enigh_ns(2024))$url, "enigh2024")
  expect_match(primera_descarga(cpv_intercensal(2035, estado = "Colima"))$url, "/eic/2035/")

  # bases_importinegi() no las lista, porque no se pueden descargar, y avisa
  avisos <- testthat::capture_messages(bases <- bases_importinegi())
  expect_length(avisos, 1)
  expect_match(avisos, "enigh_ns() 2026 (desde la versi\u00f3n 99.1.0), enoe() 2026 trim4 (desde", fixed = TRUE)
  expect_false(any(bases$proyecto == "enigh_ns" & bases$year == 2026))
  expect_false(any(bases$proyecto == "enoe" & bases$year == 2026 & bases$base == "trim4"))
  expect_true(any(bases$proyecto == "cpv_intercensal" & bases$year == 2035))
  # Solo de los proyectos y los años que se consultan
  expect_silent(bases_importinegi("cngmd"))
  expect_silent(bases_importinegi("enigh_ns", 2024))
  expect_message(bases_importinegi("enigh"), "enigh_ns() 2026", fixed = TRUE)
})

test_that("con la version que pide una edicion, se ofrece como las demas", {
  tablas <- tablas_siguientes()
  tablas$versiones <- versiones_de_prueba("1.0.0")
  do.call(local_registro, tablas)
  expect_silent(bases <- bases_importinegi())
  expect_true(any(bases$proyecto == "enigh_ns" & bases$year == 2026))
  expect_match(primera_descarga(enigh_ns(2026))$url, "enigh2026")
  expect_match(primera_descarga(sig_mg(2027, "municipios"))$url, "MGN2027")
})

test_that("sig_mg() y cpv_*() distinguen la edicion y la base que piden otra version", {
  actual <- registro_paquete()
  ediciones <- agregar_filas(
    actual$mg_ediciones, actual$mg_ediciones$year == 2025, version = "octubre", etiqueta = "", omision = ""
  )
  versiones <- data.frame(
    funcion = c("sig_mg", "cpv_censo"), year = c(2025L, 2020L), detalle = c("octubre", "entorno"), version = "99.1.0"
  )
  antes <- primera_descarga(sig_mg(2025, "municipios"))
  local_registro(mg_ediciones = ediciones, versiones = versiones)
  # La que esta version no lee no cuenta: el año tiene una sola edicion
  expect_identical(primera_descarga(sig_mg(2025, "municipios")), antes)
  expect_match(
    primera_descarga(sig_mg(2025, "municipios", version = "octubre"))$error,
    "La edici\u00f3n 2025 (octubre) de sig_mg() necesita la versi\u00f3n 99.1.0", fixed = TRUE
  )
  expect_match(
    primera_descarga(cpv_censo(2020, "entorno"))$error,
    "La edici\u00f3n 2020 (entorno) de cpv_censo() necesita la versi\u00f3n 99.1.0", fixed = TRUE
  )
  expect_match(primera_descarga(cpv_censo(2020))$url, "/ccpv/2020/")
})

test_that("una edicion del DENUE puede pedir otra version en una de sus dos funciones", {
  do.call(local_registro, tablas_siguientes())
  ediciones <- registro_paquete()$denue_ediciones
  # Otra en noviembre de 2027, cuya capa esta version no lee
  ediciones <- agregar_filas(ediciones, ediciones$clave == "2027/05", clave = "2027/11", mes = 11L, omision = "")
  local_registro(
    archivos = archivos_denue_siguiente("2027/11", "2027/05", registro_paquete()$archivos), denue_ediciones = ediciones,
    versiones = data.frame(funcion = "denue_mapas", year = 2027L, detalle = "noviembre", version = "99.1.0")
  )
  expect_match(primera_descarga(denue_tablas(2027, "noviembre"))$url, "/denue/2027_11/denue_01_1127_csv[.]zip$")
  expect_match(
    primera_descarga(denue_mapas(2027, "noviembre"))$error,
    "La edici\u00f3n 2027 (noviembre) de denue_mapas() necesita la versi\u00f3n 99.1.0", fixed = TRUE
  )
  # La que esta version no lee no cuenta: el año tiene una sola edicion
  capa <- primera_descarga(denue_mapas(2027))
  expect_match(capa$url, "/denue/2027_05/denue_01_0527_shp[.]zip$")
  expect_false(any(grepl("`mes`", capa$mensajes)))
  bases <- suppressMessages(bases_importinegi("denue", 2027))
  expect_identical(paste(bases$proyecto, bases$base), c("denue_mapas mayo", "denue_tablas mayo", "denue_tablas noviembre"))
})

# Versiones ya instaladas -----------------------------------------------------------------

test_that("lo que el registro agrega para un proyecto que esta version no conoce se ignora", {
  antes <- bases_importinegi()
  actual <- registro_paquete()
  ajena <- function(tabla, columna) {
    nueva <- actual[[tabla]][1, ]
    nueva[[columna]] <- "proyecto_nuevo"
    rbind(actual[[tabla]], nueva)
  }
  # Una capa que esta version no conoce, en una edicion que si tiene
  capa_nueva <- function(tabla, year) {
    agregar_filas(actual[[tabla]], match(year, actual[[tabla]]$year), capa = "capa_nueva")
  }
  local_registro(
    archivos = ajena("archivos", "proyecto"), poblacion_bases = ajena("poblacion_bases", "programa"),
    poblacion_tablas = ajena("poblacion_tablas", "programa"), enigh_tablas = ajena("enigh_tablas", "programa"),
    gobierno_modulos = ajena("gobierno_modulos", "programa"), patrones = ajena("patrones", "clave"),
    cem_archivos = agregar_filas(actual$cem_archivos, 1, entidad = "99"),
    dcah_archivos = agregar_filas(actual$dcah_archivos, 1, entidad = "99"),
    # Una edicion anotada que todavia no tiene archivos
    denue_ediciones = agregar_filas(actual$denue_ediciones, 1, clave = "2030/05", year = 2030L),
    mg_capas = capa_nueva("mg_capas", 2025), rnc_capas = capa_nueva("rnc_capas", 2024),
    suelos_capas = capa_nueva("suelos_capas", 2013), usyv_capas = capa_nueva("usyv_capas", 2014),
    versiones = data.frame(funcion = "proyecto_nuevo", year = 2027L, detalle = "", version = "99.1.0")
  )
  expect_silent(ahora <- bases_importinegi())
  expect_identical(ahora, antes)
  expect_match(primera_descarga(cpv_censo(2020))$url, "/ccpv/2020/")
})

test_that("un registro sin un censo que esta version descarga no detiene a los demas proyectos", {
  # Asi compara data-raw/armar.R el registro anterior con el que agrega un censo.
  # Las funciones no llegan a usar uno asi: registro_es_anterior() lo descarta
  antes <- bases_importinegi()
  actual <- registro_paquete()
  local_registro(
    archivos = actual$archivos[actual$archivos$proyecto != "cndhe", ],
    gobierno_modulos = actual$gobierno_modulos[actual$gobierno_modulos$programa != "cndhe", ]
  )
  expect_identical(nrow(gobierno_modulos("cndhe")), 0L)
  ahora <- bases_importinegi()
  expect_identical(ahora, antes[antes$proyecto != "cndhe", ], ignore_attr = TRUE)
  expect_error(gobierno_modulos("cnxyz"), "No se reconoce el censo de gobierno")
})

test_that("una base que el registro agrega a un proyecto conocido se puede descargar", {
  actual <- registro_paquete()
  bases <- agregar_filas(
    actual$poblacion_bases,
    actual$poblacion_bases$programa == "censo" & actual$poblacion_bases$year == 2020 &
      actual$poblacion_bases$base == "localidades",
    base = "discapacidad", titulo = "Poblaci\u00f3n con discapacidad", reconoce = "\\bdiscapacidad\\b"
  )
  archivos <- actual$archivos[grepl("/ccpv/2020/microdatos/cl/", actual$archivos$ruta, fixed = TRUE), ]
  archivos$titulo <- sub("^[^|]*", "Poblaci\u00f3n con discapacidad", archivos$titulo)
  archivos$ruta <- gsub("CL_", "PD_", sub("/cl/", "/pd/", archivos$ruta, fixed = TRUE), fixed = TRUE)
  local_registro(poblacion_bases = bases, archivos = rbind(actual$archivos, archivos))
  fila <- bases_importinegi("cpv_censo", 2020)
  fila <- fila[fila$base == "discapacidad", ]
  expect_identical(nrow(fila), 1L)
  expect_identical(fila$descripcion, "Poblaci\u00f3n con discapacidad")
  expect_match(primera_descarga(cpv_censo(2020, "discapacidad", "Colima"))$url, "/pd/Censo2020_PD_col_csv[.]zip$")
})

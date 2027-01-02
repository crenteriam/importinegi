# Genera los archivos de muestra con los que se prueba enasem() sin conexion
# (tests/testthat/fixtures/enasem).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_enasem.R
#
# Los datos son inventados. Imitan la forma de los tres zip de la ENASEM (2018, 2021 y
# 2024): los nombres de los archivos y de las columnas son los del INEGI, y cada tabla lleva
# solo unas cuantas. Lo que cambia entre ediciones:
#
#   Archivos    Las personas fallecidas vienen en dos hasta 2021, ese año en distinto orden.
#               Los hogares de la muestra nueva tienen sus tablas en 2018 y 2024.
#   Llaves      Las variables creadas y el archivo maestro de 2021 no tienen los ceros a la
#               izquierda.
#   Vacias      En el maestro de 2021, un espacio.
#   Registro    Desde 2021, un hogar sin otros residentes o sin hijos ocupa una fila sin
#               numero de registro. En los hijos fallecidos de 2024, tambien.
#   Factores    El del hogar es cero en las personas fallecidas de 2024.
#   Diseño      EST_DIS y UPM_DIS no llevan sufijo en 2018 y faltan en los hogares despues.
#
# En todas hay tres hogares (en 2018 y 2024, el tercero es de la muestra nueva), cuatro
# personas vivas y dos fallecidas. Una de las vivas tiene 45 años, y otra no sabe su edad.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "enasem")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

# Los CSV llevan comillas en todo, tambien en las celdas vacias, y CRLF. No tienen BOM.
escribir_csv <- function(datos, vacia = "") {
  datos[] <- lapply(datos, function(valores) ifelse(is.na(valores), vacia, as.character(valores)))
  archivo <- tempfile(fileext = ".csv")
  texto <- utils::capture.output(utils::write.csv(datos, row.names = FALSE))
  writeBin(charToRaw(enc2utf8(paste0(paste(texto, collapse = "\r\n"), "\r\n"))), archivo)
  archivo
}

sin_ceros <- function(valores) sub("^0+(?=[0-9])", "", valores, perl = TRUE)

for (year in c(2018, 2021, 2024)) {
  aa <- substr(year, 3, 4)
  # Pone el sufijo de la edicion, salvo en las columnas que no lo llevan
  con_sufijo <- function(datos) {
    fijas <- c("CUNICAH", "NP", "GENERO", if (year == 2018) c("EST_DIS", "UPM_DIS"))
    cambian <- !names(datos) %in% fijas & !grepl("_[0-9]{2}$", names(datos))
    names(datos)[cambian] <- paste0(names(datos)[cambian], "_", aa)
    datos
  }
  diseno <- function(n) tabla(TAM_LOC = rep_len(c("1", "4"), n), EAM = "0", EST_DIS = "2", UPM_DIS = "00101")

  personas <- tabla(
    CUNICAH = c("01255", "01255", "01256", "20220"), NP = c("010", "020", "010", "010"), SUBHOG = c("01", "01", "00", "00"),
    FACTORI = c("1200", "900", "2500", "3100"), FACTORH = c("1000", "1000", "2500", "3100")
  )
  edad <- c("067", "045", "999", "058")
  hogares <- unique(personas[c("CUNICAH", "SUBHOG", "FACTORH")])
  nuevo <- hogares$CUNICAH == "20220"
  # En 2021 no se agrego muestra: los tres hogares son de seguimiento
  if (year == 2021) nuevo[] <- FALSE
  registros <- function(cuales, columna, valores) {
    filas <- hogares[rep(which(cuales), length.out = length(valores)), ]
    filas[[columna]] <- valores
    filas
  }

  fallecidas <- tabla(
    CUNICAH = c("01257", "01301"), NP = c("010", "020"), SUBHOG = c("31", "32"), FACTORI = c("800", "1500"),
    FACTORH = if (year == 2024) "0" else c("800", "1500")
  )
  primera <- cbind(fallecidas, diseno(2), SA1 = c("1", "2"), SD16A = c(NA, if (year == 2024) "NEUMON\u00cdA" else "OTRA"))
  segunda <- cbind(fallecidas, diseno(2), SG1 = c("1", "2"), SJ1 = c("3", "4"))

  creadas <- cbind(personas, GENERO = c("1", "2", "2", "1"), EDAD = c("67", "45", NA, "58"), DIABETES = c("1", "0", "0", NA))
  # Una persona que se perdio en una ronda anterior
  todas <- rbind(personas, fallecidas, tabla(CUNICAH = "00999", NP = "010", SUBHOG = "77", FACTORI = NA, FACTORH = NA))
  maestro <- cbind(todas, SUBHOG_01 = "00", FACTORI_01 = "500", AGE = c(edad, "088", "071", NA), TIPENT = c("1", "1", "3", "2", "5", "5", NA))
  if (year == 2021) {
    for (columna in c("CUNICAH", "NP", "SUBHOG", "SUBHOG_01")) maestro[[columna]] <- sin_ceros(maestro[[columna]])
    for (columna in c("CUNICAH", "NP", "SUBHOG")) creadas[[columna]] <- sin_ceros(creadas[[columna]])
    segunda <- segunda[2:1, ]
    creadas <- creadas[c(3, 1, 4, 2), ]
  }
  del_hogar <- cbind(hogares, TAM_LOC = "1", EAM = "0", J1 = c("1", "2", "1"))
  if (year == 2018) del_hogar <- cbind(del_hogar, EST_DIS = "2", UPM_DIS = "00101")

  # Un hogar sin otros residentes o sin hijos: ninguna fila en 2018 y una vacia despues
  vacio <- if (year == 2018) NULL else NA
  tablas <- list(
    personas = cbind(personas, diseno(4), AGE = edad, C1 = c("3", "2", "5", "4"), AA8B_A = c(if (year == 2024) "PEQUE\u00d1O COMERCIO" else "COMERCIO", NA, NA, NA)),
    hogares = del_hogar,
    residentes = registros(!nuevo, "TRH3", c("103", vacio)),
    hijos = registros(!nuevo, "B3", c("201", vacio, "202")),
    fallecidas = primera, fallecidas2 = segunda, variables_creadas = creadas, maestro = maestro
  )
  if (year != 2021) {
    tablas$residentes_nueva_muestra <- registros(nuevo, "NTRH3", "103")
    tablas$hijos_nueva_muestra <- registros(nuevo, "NB3", c("201", "202"))
    nb25 <- c("251", "252", if (year == 2024) c(NA, NA, NA))
    tablas$hijos_fallecidos <- cbind(registros(nuevo, "NB25", nb25), NB24 = ifelse(is.na(nb25), "2", "1"))
  }
  archivos <- switch(as.character(year),
    "2018" = c(
      personas = "SECT_A_C_D_F_E_PC_H_I_2018", hogares = "SECT_G_J_K_SA_2018", residentes = "SECT_TRH_SEGUIMIENTO_2018",
      residentes_nueva_muestra = "SECT_TRH_NUEVA_MUESTRA_2018", hijos = "SECT_B_NO_RESIDENTES_SEGUIMIENTO_2018",
      hijos_nueva_muestra = "SECT_B_NO_RESIDENTES_NUEVA_MUESTRA_2018", hijos_fallecidos = "SECT_B_FALLECIDOS_NUEVA_MUESTRA_2018",
      fallecidas = "SECT_SA_SB_SC_SD_SE_SH_SI_2018", fallecidas2 = "SECT_SG_SJ_2018",
      variables_creadas = "MHAS_ENASEM_2018_VARIABLES_CREADAS", maestro = "ARCHIVO_MAESTRO_SEGUIMIENTO_2018"
    ),
    "2021" = c(
      personas = "SECT_A_C_D_E_PC_F_H_I_2021", hogares = "SECT_G_J_K_SA_2021", residentes = "SECT_TRH_FOLLOW_UP_2021",
      hijos = "SECT_B_NON_RESIDENT_FOLLOW_UP_2021", fallecidas = "SECT_SA_SB_SC_SD_SE_SH_SI_2021", fallecidas2 = "SECT_SG_SJ_2021",
      variables_creadas = "MHAS_ENASEM_2021_CONSTRUCTED_VA", maestro = "MASTER_FOLLOW_UP_FILE_2021"
    ),
    "2024" = stats::setNames(paste0("tr_enasem24_", c(
      "sect_a_c_d_e_pc_f_h_i", "sect_g_j_k", "sect_trh_follow_up", "sect_trh_new_sample", "sect_b_non_resident_follow_up",
      "sect_b_non_resident_new_sample", "sect_b_deceased_new_sample", "sect_sa_sb_sc_sd_se_sh_si",
      "mhas_enasem_2024_constructed_variables_creadas", "master_follow_up_file"
    )), c(
      "personas", "hogares", "residentes", "residentes_nueva_muestra", "hijos", "hijos_nueva_muestra", "hijos_fallecidos",
      "fallecidas", "variables_creadas", "maestro"
    ))
  )
  if (year == 2024) tablas$fallecidas <- cbind(tablas$fallecidas, tablas$fallecidas2[c("SG1", "SJ1")])
  binarios <- vapply(names(archivos), function(nombre) {
    escribir_csv(con_sufijo(tablas[[nombre]]), vacia = if (year == 2021 && nombre == "maestro") " " else "")
  }, character(1))
  names(binarios) <- paste0(archivos, ".csv")
  escribir_zip(paste0("enasem_", year, "_bd_csv.zip"), tablas = list(), binarios = binarios)
}
message("Escritos ", length(list.files(destino)), " archivos en ", destino)

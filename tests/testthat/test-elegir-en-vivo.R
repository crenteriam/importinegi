# Que pruebas en vivo corren en un pull request (data-raw/elegir_en_vivo.R). El script
# solo esta en el repositorio: en R CMD check, estas pruebas se omiten.

# Carga las funciones del script y agrega `paquete`, la copia del repositorio ya leida;
# `menciona`, quien menciona cada nombre en su codigo, y al_cambiar(), que dice que
# pruebas corren si cambia lo que se le nombra, sin contar las que siempre corren.
eleccion_en_vivo <- function() {
  raiz <- raiz_fuente()
  script <- file.path(if (is.null(raiz)) "" else raiz, "data-raw", "elegir_en_vivo.R")
  skip_if(!file.exists(script), "data-raw no esta disponible")
  guion <- memoria_obtener("eleccion_en_vivo")
  if (is.null(guion)) {
    guion <- new.env()
    source(script, local = guion, encoding = "UTF-8")
    guion$raiz <- raiz
    guion$paquete <- guion$leer_paquete(raiz)
    guion$menciona <- guion$quien_menciona(guion$paquete$codigo)
    guion$al_cambiar <- function(parte, ...) {
      ahora <- guion$paquete
      for (nombre in c(...)) {
        ahora[[parte]][[nombre]] <- c(ahora[[parte]][[nombre]], list(1))
      }
      setdiff(names(guion$elegir_pruebas(guion$paquete, ahora, guion$menciona)), guion$siempre)
    }
    memoria_guardar("eleccion_en_vivo", guion)
  }
  guion
}

test_that("solo corren las pruebas de la funcion que cambia", {
  guion <- eleccion_en_vivo()
  expect_named(guion$elegir_pruebas(guion$paquete, guion$paquete, guion$menciona), c("catalogo", "registro"))
  expect_identical(guion$al_cambiar("codigo", "enif"), "enif")
  expect_identical(guion$al_cambiar("codigo", "enoe_trimestres", "test-en-vivo-etoe.R"), c("enoe", "etoe"))
  # Lo que comparte una familia corre las pruebas de la familia
  censos <- c("cndhe", "cndhf", "cnge", "cngf", "cngmd", "cngspspe", "cnije", "cntaippdpe", "cntaippdpf")
  expect_identical(guion$al_cambiar("codigo", "gobierno_obtener"), c(censos, "texto"))
})

test_that("corren todas las pruebas si cambia lo que usan todas las funciones", {
  guion <- eleccion_en_vivo()
  todas <- sub("^test-en-vivo-(.*)[.]R$", "\\1", grep("^test-en-vivo-", names(guion$paquete$codigo), value = TRUE))
  todas <- setdiff(sort(todas), guion$siempre)
  # La ultima prepara la sesion de todas
  for (funcion in c("inegi_descargar", "texto_ordenar", "setup.R")) {
    expect_identical(guion$al_cambiar("codigo", funcion), todas, info = funcion)
  }
})

test_that("la lista de bases y la consulta en linea del registro no corren pruebas de descarga", {
  guion <- eleccion_en_vivo()
  expect_identical(guion$al_cambiar("codigo", "bases_importinegi", "bases_proyectos", "registro_leer"), character())
})

test_that("una funcion nueva corre sus pruebas", {
  guion <- eleccion_en_vivo()
  ahora <- guion$paquete
  ahora$codigo$encuesta_nueva <- list(quote(encuesta_nueva <- function(year) inegi_descargar(inegi_url(year))))
  ahora$codigo[["test-en-vivo-encuesta_nueva.R"]] <- list(quote(encuesta_nueva(2030)))
  expect_named(guion$elegir_pruebas(guion$paquete, ahora), c("catalogo", "encuesta_nueva", "registro"))
})

test_that("lo que cambia en el registro corre las pruebas de su proyecto", {
  guion <- eleccion_en_vivo()
  expect_identical(guion$al_cambiar("registro", "enoe"), "enoe")
  expect_identical(guion$al_cambiar("registro", "geol_capas geol", "enif_tablas enif"), c("enif", "sig_geol"))
  expect_identical(guion$al_cambiar("datos", "geol_interno"), "sig_geol")
  # Todo lo que esta en el registro y en los datos internos lo usa alguna prueba
  for (nombre in c(names(guion$paquete$registro), names(guion$paquete$datos))) {
    alcanzado <- names(guion$quien_usa(strsplit(nombre, " ", fixed = TRUE)[[1]], guion$menciona))
    expect_true(any(startsWith(alcanzado, "test-en-vivo-")), info = nombre)
  }
})

test_that("cada funcion de descarga tiene pruebas en vivo", {
  guion <- eleccion_en_vivo()
  for (funcion in setdiff(getNamespaceExports("importinegi"), "bases_importinegi")) {
    prueba <- switch(funcion, catalogo_inegi = "catalogo", denue_mapas = , denue_tablas = "denue", funcion)
    expect_true(paste0("test-en-vivo-", prueba, ".R") %in% names(guion$quien_usa(funcion, guion$menciona)), info = funcion)
  }
})

test_that("si no se puede comparar, corren todas", {
  guion <- eleccion_en_vivo()
  # Unas pruebas que no llegan a ninguna descarga: el analisis no ve que funcion usan
  ahora <- guion$paquete
  ahora$codigo[["test-en-vivo-enif.R"]] <- list(quote(otra_funcion(2024)))
  expect_error(guion$elegir_pruebas(guion$paquete, ahora), "no se encontro que funciones usan las pruebas enif", fixed = TRUE)
  # Una tabla del registro que nadie pide
  ahora <- guion$paquete
  ahora$registro[["inventado_tablas inventado"]] <- list("columna", "valor")
  expect_error(guion$elegir_pruebas(guion$paquete, ahora), "lo que cambio en el registro: inventado_tablas", fixed = TRUE)

  salida <- withr::local_tempfile()
  withr::local_envvar(GITHUB_OUTPUT = salida, GITHUB_STEP_SUMMARY = NA)
  withr::local_dir(guion$raiz)
  guion$archivos_de <- function(commit) stop("no se pudieron leer los archivos de ", commit)
  expect_output(guion$principal("abc123"), "No se pudo comparar: no se pudieron leer los archivos de abc123.", fixed = TRUE)
  expect_identical(readLines(salida), "filtro=en-vivo")
  guion$archivos_de <- function(commit) "."
  expect_output(guion$principal("abc123"), "Pruebas en vivo: 2 de ", fixed = TRUE)
  expect_identical(readLines(salida)[2], "filtro=^en-vivo-(catalogo|registro)$")
})

# La eleccion sigue los nombres que aparecen en el codigo: no veria una funcion que se
# llame por un nombre armado con paste0().
test_that("el codigo no llama a sus funciones por un nombre armado", {
  guion <- eleccion_en_vivo()
  indirectas <- c("get", "get0", "mget", "match.fun", "getFromNamespace", "eval", "str2lang")
  usan <- unlist(guion$menciona[indirectas], use.names = FALSE)
  # memoria_obtener() da datos, no funciones
  expect_identical(intersect(usan, ls(asNamespace("importinegi"))), "memoria_obtener")
})

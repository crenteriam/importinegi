# La documentacion y el codigo dicen lo mismo.
#
# Estas pruebas leen la ayuda, la vineta, el README y NEWS del codigo fuente y
# revisan cada llamada a una funcion del paquete: sus argumentos deben existir
# y sus valores (año, base, tabla, entidad...) deben ser validos. No descargan
# nada: la red se sustituye (ver revisar_llamada() en helper-documentacion.R).
#
# Limite: no se revisan los valores que solo se conocen al abrir el archivo
# descargado, como `tabla` en cngmd() y cndhf(), cuyas tablas vienen dentro del
# zip de cada tema. Esos valores los cubren las pruebas en vivo.

revisar_fuente <- function(codigo, minimo) {
  exportadas <- getNamespaceExports("importinegi")
  revisadas <- 0
  for (i in seq_along(codigo)) {
    origen <- names(codigo)[i]
    expresiones <- tryCatch(parse(text = codigo[[i]], keep.source = FALSE, encoding = "UTF-8"), error = function(e) e)
    if (inherits(expresiones, "error")) {
      fail(paste0("El codigo de ", origen, " no se puede analizar: ", conditionMessage(expresiones)))
      next
    }
    for (llamada in llamadas_exportadas(expresiones, exportadas)) {
      revisadas <- revisadas + 1
      problema <- revisar_llamada(llamada)
      if (is.null(problema)) {
        succeed()
      } else {
        fail(paste0(origen, ": ", paste(deparse(llamada), collapse = " "), "\n  ", problema))
      }
    }
  }
  # Si la extraccion deja de encontrar llamadas, la prueba no debe pasar en
  # silencio.
  expect_gte(revisadas, minimo)
  invisible(revisadas)
}

test_that("las llamadas de los ejemplos de la ayuda son validas", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  codigo <- codigo_ayuda(raiz)
  # Todas las funciones exportadas tienen ejemplos
  paginas <- sub("^ayuda de ", "", names(codigo))
  expect_identical(setdiff(getNamespaceExports("importinegi"), paginas), character())
  revisar_fuente(codigo, minimo = 60)
})

test_that("las llamadas de la vineta son validas", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  revisar_fuente(codigo_vineta(raiz), minimo = 60)
})

test_that("las llamadas del README son validas", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  codigo <- codigo_readme(raiz)
  skip_if(length(codigo) == 0, "El README no se incluye en esta copia del paquete")
  # El README de la 2.0.0 solo tiene las instrucciones de instalacion
  revisar_fuente(codigo, minimo = 0)
})

test_that("las llamadas equivalentes de NEWS son validas", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  revisar_fuente(codigo_news(raiz), minimo = 10)
})

test_that("la extraccion de llamadas reconoce las anidadas y descarta las menciones", {
  exportadas <- c("enoe", "cpv_censo")
  expresiones <- parse(text = paste(
    "x <- enoe(2024, 'trim1')",
    "lapply(1:2, function(i) importinegi::cpv_censo(2020, estado = i))",
    "enoe()",
    "otra(enoe)",
    sep = "\n"
  ))
  halladas <- llamadas_exportadas(expresiones, exportadas)
  expect_length(halladas, 2)
  expect_identical(vapply(halladas, function(l) as.character(l[[1]]), character(1)), c("enoe", "cpv_censo"))
})

test_that("revisar_llamada() distingue las llamadas validas de las que no lo son", {
  # Valida: llega a pedir el archivo
  expect_null(revisar_llamada(quote(cpv_censo(2020, estado = "Colima"))))
  # Valida: no necesita la red
  expect_null(revisar_llamada(quote(bases_importinegi("cpv_censo", 2020))))
  # Con variables: solo se revisan los nombres de los argumentos
  expect_null(revisar_llamada(quote(cpv_censo(2020, estado = entidad))))
  # Un argumento que no existe
  expect_match(revisar_llamada(quote(cpv_censo(2020, entidad = "Colima"))), "argumentos que no existen")
  # Un valor que la funcion rechaza antes de descargar
  expect_match(revisar_llamada(quote(cpv_censo(2021))), "2021")
  expect_match(revisar_llamada(quote(cpv_censo(2020, base = "inexistente"))), "inexistente")
  expect_match(revisar_llamada(quote(enoe(2024, "trim9"))), "trim9")
})

# --- Las vinetas, el README, el sitio y la cita dicen lo mismo ---------------
#
# Desde la 2.0.0 hay una guia general (importinegi.Rmd) y una vineta por
# familia de proyectos. Estas pruebas cuidan que cada vineta tenga su titulo y
# su descripcion, que la guia general, el README y el indice del sitio las
# enlacen todas, que la ayuda remita a vinetas que existen y que CITATION.cff
# no se quede atras de DESCRIPTION.

vinetas_fuente <- function(raiz) {
  archivos <- list.files(file.path(raiz, "vignettes"), pattern = "[.]Rmd$", full.names = TRUE)
  stats::setNames(lapply(archivos, leer_utf8), sub("[.]Rmd$", "", basename(archivos)))
}

test_that("cada vineta tiene titulo, entrada de indice y descripcion", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  vinetas <- vinetas_fuente(raiz)
  expect_true("importinegi" %in% names(vinetas))
  expect_gte(length(vinetas), 6)
  titulos <- character()
  for (nombre in names(vinetas)) {
    lineas <- vinetas[[nombre]]
    titulo <- sub('^title: "(.*)"$', "\\1", grep("^title: ", lineas, value = TRUE))
    entrada <- sub("^ *%\\\\VignetteIndexEntry\\{(.*)\\}$", "\\1", grep("VignetteIndexEntry", lineas, value = TRUE))
    expect_length(titulo, 1)
    # R advierte al construir la vineta si el titulo y la entrada difieren
    expect_identical(entrada, titulo, info = nombre)
    expect_true(any(grepl("VignetteEngine\\{knitr::rmarkdown\\}", lineas)), info = nombre)
    inicio <- grep("^description: ", lineas)
    expect_length(inicio, 1)
    resto <- lineas[-seq_len(inicio)]
    descripcion <- paste(trimws(resto[seq_len(which(!grepl("^  ", resto))[1] - 1)]), collapse = " ")
    # Los buscadores muestran unos 160 caracteres de la descripcion
    expect_gt(nchar(descripcion), 50)
    expect_lte(nchar(descripcion), 160)
    titulos <- c(titulos, titulo)
  }
  expect_identical(anyDuplicated(titulos), 0L)
})

test_that("la guia general, el README y el sitio enlazan a todas las vinetas", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  vinetas <- vapply(vinetas_fuente(raiz), paste, character(1), collapse = "\n")
  familias <- setdiff(names(vinetas), "importinegi")
  # Cada vineta de familia remite a la guia general
  for (nombre in familias) {
    expect_match(vinetas[[nombre]], "](importinegi.html)", fixed = TRUE, info = nombre)
  }
  # La guia general y el README no nombran lo que esta en desarrollo hasta que
  # se publica la version (decision del autor, 24-dic-2026). El enlace a una
  # vineta nueva se exige en cuanto DESCRIPTION lleva el numero de su version.
  version <- package_version(read.dcf(file.path(raiz, "DESCRIPTION"), fields = "Version")[1, 1])
  desde <- c(
    "censo-agropecuario" = "2.1.0", "censos-economicos" = "2.1.0", denue = "2.1.0", enadid = "2.1.0",
    enaproce = "2.1.0", "encuesta-agropecuaria" = "2.1.0", endutih = "2.1.0", enasem = "2.1.0", enif = "2.1.0", enut = "2.1.0"
  )
  familias <- setdiff(familias, names(desde)[package_version(desde) > version])
  for (nombre in familias) {
    expect_match(vinetas[["importinegi"]], paste0("](", nombre, ".html)"), fixed = TRUE, info = nombre)
    expect_match(vinetas[["importinegi"]], paste0('vignette("', nombre, '")'), fixed = TRUE, info = nombre)
  }
  readme <- file.path(raiz, "README.md")
  if (file.exists(readme)) {
    texto <- paste(leer_utf8(readme), collapse = "\n")
    for (nombre in familias) {
      expect_match(texto, paste0("/articles/", nombre, ".html"), fixed = TRUE, info = nombre)
    }
  }
  # _pkgdown.yml no va en el paquete construido
  sitio <- file.path(raiz, "_pkgdown.yml")
  if (file.exists(sitio)) {
    listadas <- trimws(sub("^ *- ", "", grep("^  - ", leer_utf8(sitio), value = TRUE)))
    expect_identical(setdiff(names(vinetas), listadas), character())
  }
})

test_that("la ayuda remite a vinetas que existen", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  vinetas <- names(vinetas_fuente(raiz))
  paginas <- list.files(file.path(raiz, "man"), pattern = "[.]Rd$", full.names = TRUE)
  expect_gte(length(paginas), 15)
  for (pagina in paginas) {
    texto <- paste(leer_utf8(pagina), collapse = "\n")
    citadas <- regmatches(texto, gregexpr('vignette\\("[^"]+"\\)', texto))[[1]]
    # Todas las paginas remiten al menos a una vineta
    expect_gte(length(citadas), 1, label = basename(pagina))
    nombres <- sub('^vignette\\("([^"]+)"\\)$', "\\1", citadas)
    expect_identical(setdiff(nombres, vinetas), character(), info = basename(pagina))
  }
})

# roxygen2 agrega la barra que protege cada signo de porcentaje. Si el codigo fuente ya
# la trae, la pagina queda con dos, R toma como comentario lo que sigue y el texto se corta
# sin ningun aviso.
test_that("ninguna p\u00e1gina de ayuda se corta en un signo de porcentaje", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  sin_proteger <- "(^|[^\\\\])(\\\\\\\\)*%"
  expect_identical(
    grepl(sin_proteger, c("y 18 \\\\% de ellos", "y 18 % de ellos", "y 18 \\% de ellos"), perl = TRUE),
    c(TRUE, TRUE, FALSE)
  )
  for (pagina in list.files(file.path(raiz, "man"), pattern = "[.]Rd$", full.names = TRUE)) {
    lineas <- leer_utf8(pagina)
    lineas <- lineas[!startsWith(lineas, "%")]
    expect_identical(grep(sin_proteger, lineas, value = TRUE, perl = TRUE), character(), info = basename(pagina))
  }
})

# Regla T-25: las bases de datos disponibles cambian sin que cambie la version del
# paquete, asi que la documentacion no da la lista de las series que siguen
# abiertas; dice desde que año hay datos y remite a bases_importinegi(). sig_geol() no
# lleva año: lo que puede cambiar es la lista de sus capas, y lo dice `capa`.
test_that("la ayuda de cada funcion dice donde se consultan los a\u00f1os disponibles", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  cerradas <- c("cpv_conteo", "enigh_nc", "enigh_tradicional", "etoe", "cngspspe", "cntaippdpf")
  bases <- bases_importinegi()
  for (funcion in bases_proyectos()) {
    sin_year <- funcion == "sig_geol"
    texto <- argumento_ayuda(raiz, funcion, if (sin_year) "capa" else "year")
    years <- sort(unique(bases$year[bases$proyecto == funcion]))
    if (funcion %in% cerradas) {
      # Una serie que el INEGI ya no publica da la lista completa
      listados <- as.integer(regmatches(texto, gregexpr("[0-9]{4}", texto))[[1]])
      expect_identical(listados, years, info = funcion)
    } else {
      expect_match(texto, paste0("bases_importinegi(\"", funcion, "\")"), fixed = TRUE)
      expect_match(texto, "la lista se actualiza sin instalar otra versi\u00f3n del paquete", fixed = TRUE, info = funcion)
      if (!sin_year) {
        expect_match(texto, as.character(years[1]), fixed = TRUE, info = funcion)
      }
    }
  }
})

test_that("ningun texto dice que la lista de bases de datos depende de la version del paquete", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  archivos <- c(
    list.files(file.path(raiz, "man"), pattern = "[.]Rd$", full.names = TRUE),
    list.files(file.path(raiz, "vignettes"), pattern = "[.]Rmd$", full.names = TRUE),
    file.path(raiz, "README.md")
  )
  for (archivo in archivos[file.exists(archivos)]) {
    texto <- gsub("\\s+", " ", paste(leer_utf8(archivo), collapse = " "))
    for (frase in c(
      "se distribuye con el paquete", "se distribuyen con el paquete", "al actualizar el paquete",
      "ni requiere conexi\u00f3n", "No requiere conexi\u00f3n", "sin conexi\u00f3n a internet, las bases"
    )) {
      expect_false(grepl(frase, texto, fixed = TRUE), label = paste0("\"", frase, "\" en ", basename(archivo)))
    }
  }
  # Todas las vinetas de familia remiten a bases_importinegi()
  vinetas <- archivos[grepl("[.]Rmd$", archivos)]
  expect_gte(length(vinetas), 7)
  for (vineta in vinetas) {
    expect_match(paste(leer_utf8(vineta), collapse = " "), "bases_importinegi(", fixed = TRUE, info = basename(vineta))
  }
})

# La vineta capas-geograficas lleva dos tablas de sig_geol() que salen del registro: el peso de cada
# capa, y el nombre y las entidades de cada carta. Si el INEGI agrega o corrige una, hay que
# cambiarlas tambien ahi.
test_that("las tablas de sig_geol() en la vineta son las del registro", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  lineas <- vinetas_fuente(raiz)[["capas-geograficas"]]
  capas <- registro_paquete()$geol_capas
  for (i in seq_len(nrow(capas))) {
    peso <- regmatches(lineas, regexec(paste0("`", capas$capa[i], "` [(]([0-9.]+) (KB|MB)[)]"), lineas))
    peso <- unique(Filter(length, peso))
    expect_length(peso, 1)
    bytes <- as.numeric(peso[[1]][2]) * 1024^match(peso[[1]][3], c("KB", "MB"))
    expect_equal(bytes, capas$bytes_capa[i], tolerance = 0.1, info = capas$capa[i])
  }

  cartas <- registro_paquete()$geol_cartas
  estados <- inegi_estados()
  entidades <- vapply(strsplit(cartas$entidades, ",", fixed = TRUE), function(claves) {
    paste(estados$nombre[match(claves, estados$clave)], collapse = ", ")
  }, character(1))
  expect_identical(
    grep("^[|] [A-Z][0-9]{2}-[0-9]+ [|]", lineas, value = TRUE),
    paste("|", cartas$carta, "|", cartas$nombre, "|", entidades, "|")
  )
})

# Y una tabla con las capas de sig_topo(), sus descripciones y las escalas en las que esta cada una.
test_that("la tabla de capas de sig_topo() en la vineta es la del registro", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  lineas <- vinetas_fuente(raiz)[["capas-geograficas"]]
  nombres <- registro_paquete()$topo_nombres
  capas <- topo_tabla("topo_capas")
  escalas <- vapply(nombres$capa, function(capa) {
    suyas <- unique(capas$escala[capas$capa == capa])
    if (length(suyas) == 1) topo_nombrar_escala(suyas) else "Las dos"
  }, character(1), USE.NAMES = FALSE)
  # El tema solo se escribe en su primera capa
  temas <- ifelse(duplicated(nombres$tema), " ", nombres$tema)
  expect_identical(
    grep("^[|] .* [|] `[a-z_]+_[alp]` [|] .* [|] (Las dos|1:50 000|1:250 000) [|]$", lineas, value = TRUE),
    paste0("| ", temas, " | `", nombres$capa, "` | ", nombres$descripcion, " | ", escalas, " |")
  )
  # Las cifras del texto
  texto <- paste(lineas, collapse = " ")
  expect_match(texto, paste("describe las", nrow(nombres), "capas de las dos escalas"), fixed = TRUE)
  de <- function(year, escala) capas[capas$year == year & capas$escala == escala, ]
  expect_match(texto, paste0("escala 1:50 000, con ", nrow(de(2026, 50000)), " capas"), fixed = TRUE)
  expect_match(texto, paste0("de 2023, con ", nrow(de(2023, 250000)), " capas"), fixed = TRUE)
  presas <- tamano_texto(de(2026, 50000)$bytes_capa[de(2026, 50000)$capa == "presa_l"])
  expect_match(texto, paste("la capa `presa_l` de 2026 pesa", presas), fixed = TRUE)
})

test_that("CITATION.cff lleva la version, el titulo, el DOI y las palabras clave del paquete", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  archivo <- file.path(raiz, "CITATION.cff")
  # CITATION.cff no va en el paquete construido
  skip_if(!file.exists(archivo), "CITATION.cff no se incluye en esta copia del paquete")
  campo <- function(lineas, nombre) {
    valor <- sub(paste0("^", nombre, ": *"), "", grep(paste0("^", nombre, ": "), lineas, value = TRUE))
    gsub('^"|"$', "", valor)
  }
  cff <- leer_utf8(archivo)
  descripcion <- leer_utf8(file.path(raiz, "DESCRIPTION"))
  expect_identical(campo(cff, "version"), campo(descripcion, "Version"))
  expect_identical(campo(cff, "title"), paste0(campo(descripcion, "Package"), ": ", campo(descripcion, "Title")))
  cita <- paste(leer_utf8(file.path(raiz, "inst", "CITATION")), collapse = "\n")
  expect_match(cita, campo(cff, "doi"), fixed = TRUE)
  claves_cff <- sub("^  - ", "", grep("^  - [a-z-]+$", cff, value = TRUE))
  claves <- read.dcf(file.path(raiz, "DESCRIPTION"), fields = "X-schema.org-keywords")[1, 1]
  expect_identical(claves_cff, trimws(strsplit(gsub("\n", " ", claves), ",")[[1]]))
})

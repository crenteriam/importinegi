# Utilidades internas: precision de las cifras ------------------------------------
#
# Los resultados de algunas encuestas economicas son estimaciones, y el INEGI publica la
# precision de cada una (los limites de confianza de 95 % y el coeficiente de variacion) en
# tabulados de Excel. Aqui esta lo que comparten las funciones que la agregan a sus tablas,
# ena() y enaproce().

# Columnas con la precision de una cifra, con el nombre que les da el INEGI en la ENA.
precision_columnas <- function() {
  c("LIMITE_DE_CONFIANZA_INFERIOR", "LIMITE_DE_CONFIANZA_SUPERIOR", "COEFICIENTE_DE_VARIACION")
}

# TRUE si una cifra es la del tabulado, salvo el redondeo de los datos abiertos.
precision_es_la_misma <- function(valor, estimacion) {
  (abs(valor - estimacion) <= pmax(0.5, 1e-3 * abs(estimacion))) %in% TRUE
}

# Que indicadores son de la cifra a la que acompañan: `limites` y `coeficiente`. `parejas` trae
# la estimacion del tabulado (`ESTIMACION`) y sus indicadores. La estimacion tiene que ser la
# misma cifra, salvo el redondeo, y los indicadores, concordar con ella: el intervalo de 95 %
# esta centrado en la estimacion y su ancho es el que da el coeficiente de variacion. Los limites
# vienen redondeados hasta a un decimal, y el inferior se corta en 0.
#
# Hay un caso intermedio: el intervalo es correcto y el coeficiente, una copia de la cifra.
# Entonces solo `coeficiente` es FALSE.
#
# No concuerdan en 301 cifras de la ENA de 2017 (en 150, por el coeficiente) ni en 60 de la
# ENAPROCE de 2015; en las demas ediciones, en ninguna.
precision_concuerda <- function(valor, parejas) {
  estimacion <- parejas$ESTIMACION
  inferior <- parejas[[precision_columnas()[1]]]
  superior <- parejas[[precision_columnas()[2]]]
  coeficiente <- parejas[[precision_columnas()[3]]]
  misma <- precision_es_la_misma(valor, estimacion)
  ancho <- 1.96 * coeficiente * abs(estimacion) / 100
  margen <- ifelse(abs(estimacion) <= 1000, 0.06, 1) + 0.03 * ancho + 2e-4 * abs(estimacion)
  abajo <- abs(estimacion - inferior - ancho) <= margen | (inferior <= margen & estimacion - ancho <= margen)
  todos <- misma & abajo & abs(superior - estimacion - ancho) <= margen
  centrado <- abs(inferior + superior - 2 * estimacion) <= 0.01 * abs(estimacion) |
    (inferior == 0 & superior >= 2 * estimacion)
  copia <- misma & centrado & abs(coeficiente - estimacion) <= 1e-3 * abs(estimacion)
  data.frame(limites = (todos | copia) %in% TRUE, coeficiente = todos %in% TRUE)
}

# Principio de los avisos que dicen a cuantas filas afectan.
precision_en_filas <- function(tabla, cuantas) {
  paste0("En ", cuantas, if (cuantas == 1) " fila" else " filas", " de la tabla ", comillas(tabla), ", ")
}

# Aviso de las cifras cuyos indicadores son de otra.
precision_avisar_ajenos <- function(tabla, cuantas) {
  if (cuantas > 0) {
    message(
      precision_en_filas(tabla, cuantas), "los indicadores de precisi\u00f3n que publica el INEGI no corresponden a ",
      "la cifra: quedan en NA."
    )
  }
  invisible(NULL)
}

# Aviso de las cifras con un coeficiente de variacion de 30 % o mas (regla A-9).
precision_avisar_bajas <- function(tabla, coeficientes) {
  total <- sum(!is.na(coeficientes))
  bajas <- sum(coeficientes >= 30, na.rm = TRUE)
  if (bajas > 0) {
    cuantas <- format(c(bajas, total), big.mark = ",", trim = TRUE)
    message(
      "Precisi\u00f3n baja en ", cuantas[1], " de ", cuantas[2], if (total == 1) " cifra" else " cifras",
      " de la tabla ", comillas(tabla), " (coeficiente de variaci\u00f3n de 30 % o m\u00e1s): el INEGI pide ",
      if (bajas == 1) "usarla" else "usarlas", " con cautela."
    )
  }
  invisible(NULL)
}

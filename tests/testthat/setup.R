# Las pruebas usan la copia del registro que trae el paquete: no consultan el que
# esta en linea ni guardan nada en la computadora. Las que prueban esa consulta
# (test-registro-consulta.R) cambian la opcion.
withr::local_options(importinegi.registro = "paquete", .local_envir = teardown_env())

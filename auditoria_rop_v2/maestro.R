# Desde la raíz del proyecto, ejecutar source("auditoria_rop_v2/maestro.R").
auditar_rop <- function() {
  directorio <- "auditoria_rop_v2"
  destino <- file.path(directorio, "salidas")
  fase <- "maestro"
  fallar <- function(tipo, columnas = character()) {
    stop(errorCondition("", class = "error_auditoria", tipo = tipo,
                        columnas = columnas))
  }
  requerir <- function(datos, columnas) {
    faltan <- setdiff(columnas, names(datos))
    if (length(faltan)) fallar("columnas_faltantes", faltan)
    if (anyDuplicated(names(datos))) fallar("columnas_duplicadas")
  }
  tryCatch(withCallingHandlers({
    fase <- "cargar_paquetes"
    library(tidyverse)
    library(readxl)
    library(lubridate)
    library(stringdist)
    library(officer)

    # Directorio privado desde su creación, también durante la escritura.
    fase <- "crear_directorio"
    temporal <- tempfile(".auditoria-", tmpdir = directorio)
    if (!dir.create(temporal, mode = "0700")) fallar("error_directorio")
    on.exit(unlink(temporal, recursive = TRUE), add = TRUE)
    for (script in c("01_lectura_auditoria.R", "02_limpieza_consultas.R",
                     "03_neonatos.R", "04_control_calidad.R")) {
      fase <- script
      sys.source(file.path(directorio, script), envir = environment())
    }
    if (!all(Sys.chmod(list.files(temporal, full.names = TRUE), "0600"))) fallar("permisos_salidas")
    fase <- "respaldar_salidas"
    if (file.exists(destino)) {
      sello <- format(Sys.time(), "%Y%m%d_%H%M", tz = "America/Guayaquil")
      base_respaldo <- paste0(destino, "_", sello)
      respaldo <- base_respaldo
      sufijo <- 1L
      while (file.exists(respaldo)) {
        respaldo <- paste0(base_respaldo, "_", sufijo)
        sufijo <- sufijo + 1L
      }
      if (!file.rename(destino, respaldo)) fallar("error_respaldo")
    }
    fase <- "publicar_salidas"
    if (file.exists(destino) || !file.rename(temporal, destino)) {
      if (!file.exists(destino) && exists("respaldo", inherits = FALSE)) file.rename(respaldo, destino)
      fallar("error_publicacion")
    }
  }, warning = function(w) invokeRestart("muffleWarning"),
     message = function(m) invokeRestart("muffleMessage")),
  error = function(e) {
    tipo <- if (inherits(e, "error_auditoria")) e$tipo else class(e)[1L]
    columnas <- if (inherits(e, "error_auditoria") && length(e$columnas)) paste0(" [", paste(e$columnas, collapse = ", "), "]")
    stop(paste0(fase, " / ", tipo, columnas), call. = FALSE)
  })
  invisible(destino)
}
auditar_rop()

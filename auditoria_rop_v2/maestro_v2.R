# Rscript auditoria_rop_v2/maestro_v2.R o source("maestro_v2.R") desde el subproyecto.
maestro_v2 <- function() {
  root <- here::here("auditoria_rop_v2")
  old <- options(OutDec=".")
  on.exit(options(old))
  for (f in c("04_analisis_final.R",
              "05_analisis_neonatal.R","06_sensibilidad_tratados.R",
              "08_respuesta_revisor.R","09_verificacion_final.R")) {
    message(f)
    sys.source(file.path(root,f),envir=new.env(parent=globalenv()))
  }
}
maestro_v2()

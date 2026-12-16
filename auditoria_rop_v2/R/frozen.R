root <- here::here("auditoria_rop_v2")
frozen <- function(...) file.path(root,"data_frozen",...)
dest <- function(...) file.path(root,"salidas_v2",...)
# Los RDS mantienen los campos de origen. Actualizar los derivados al analizar.
leer_v2 <- function(nombre) {
  d <- readRDS(frozen(paste0(nombre,"_v20261215.rds")))
  if("peso_100g" %in% names(d)){
    d$peso_100g <- d$peso/100
    d$grupo_peso <- cut(d$peso,c(-Inf,1000,1250,1500,1750,2000,Inf),
                        labels=levels(d$grupo_peso),right=FALSE)
  }
  d
}
# peso_nacimiento remains the original source transcription. Use peso for analysis.

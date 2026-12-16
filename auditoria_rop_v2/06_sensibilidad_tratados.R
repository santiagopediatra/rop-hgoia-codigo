source(here::here("auditoria_rop_v2","R","frozen.R"),local=TRUE)
# Ejecutar desde la raíz del proyecto o desde auditoria_rop_v2.
salidas <- dest("intermedias")
dir.create(salidas,showWarnings=FALSE,recursive=TRUE)
base <- leer_v2("ROP_neonatos_analitica")
base <- base[base$pob_criterios %in% TRUE, ]
tratado <- base$tratamiento_registrado
rop_grave <- base$rop_tipo1
rop_documentada <- base$rop_cualquier_ojo %in% 1L

stopifnot(!anyNA(tratado), !anyNA(rop_grave), all(is.finite(base$eg)),
          all(is.finite(base$peso)), !anyNA(base$id_rn), !anyDuplicated(base$id_rn))
eg_completa <- floor(base$eg)
componentes <- list(
  HGOIA = eg_completa < 32,
  Colombia = eg_completa < 33,
  Argentina = eg_completa <= 32 | base$peso < 1500
)

contar <- function(grupo) {
  vapply(componentes, function(cumple) sum(cumple & grupo), integer(1))
}

cobertura <- paste0(contar(rop_grave), "/", sum(rop_grave))
control_grave <- data.frame(
  componente = names(componentes),
  observado = cobertura,
  esperado = c("13/16", "15/16", "16/16")
)
if (any(control_grave$observado != control_grave$esperado)) {
  print(control_grave, row.names = FALSE)
  stop("El control de cobertura de ROP grave no coincide.", call. = FALSE)
}
stopifnot(nrow(base) == 463L, sum(tratado) == 31L, sum(rop_grave) == 16L)

ic_exacto <- function(x, n) {
  stats::binom.test(x, n, conf.level = 0.95)$conf.int
}
x <- unname(contar(tratado))
n <- sum(tratado)
ic <- t(vapply(x, ic_exacto, numeric(2), n = n))
sensibilidad <- data.frame(
  componente = names(componentes), cumple = x, tratados = n,
  cobertura_pct = 100 * x / n,
  ic95_inferior_pct = 100 * ic[, 1],
  ic95_superior_pct = 100 * ic[, 2]
)
sensibilidad$resultado <- with(sensibilidad, sprintf(
  "%d/%d = %.1f%% (IC95%% %.1f–%.1f)", cumple, tratados, cobertura_pct,
  ic95_inferior_pct, ic95_superior_pct
))

# Regla del examen final de 04_analisis_final.R.
consultas <- leer_v2("ROP_consultas_maestra")
stopifnot(all(base$id_rn %in% consultas$id_rn))
ojo_verificado <- function(texto) {
  !is.na(texto) & grepl("NORMAL|MADUR", texto, ignore.case = TRUE) &
    !grepl("INMADUR|IMMADUR", texto, ignore.case = TRUE)
}
seguimiento <- consultas[consultas$id_rn %in% base$id_rn[!rop_documentada] &
                          !is.na(consultas$egc_num), ]
ultimos <- seguimiento |>
  dplyr::group_by(id_rn) |>
  dplyr::slice_max(egc_num, with_ties = TRUE) |>
  dplyr::summarise(
    examen_final_verificado = all(ojo_verificado(rop_od_texto) &
                                   ojo_verificado(rop_oi_texto)),
    .groups = "drop"
  )
examen_final_verificado <- base$id_rn %in% ultimos$id_rn[ultimos$examen_final_verificado]
verificado <- examen_final_verificado | rop_documentada

conteos <- t(vapply(componentes, function(cumple) {
  fuera <- !cumple
  c(fuera = sum(fuera), no_verificados = sum(fuera & !verificado),
    verificados = sum(fuera & verificado), graves = sum(fuera & verificado & rop_grave))
}, integer(4)))
esperado <- c("213/35/178/3", "134/19/115/1", "94/11/83/0")
control_cota <- data.frame(
  componente = names(componentes),
  observado = apply(conteos, 1, paste, collapse = "/"),
  esperado = esperado,
  row.names = NULL
)
control_cota$coincide <- control_cota$observado == control_cota$esperado
stopifnot(all(control_cota$coincide))

cota <- data.frame(componente = names(componentes), conteos, row.names = NULL)
proporcion <- cota$graves / cota$verificados
superior <- mapply(function(k, n) ic_exacto(k, n)[2], cota$graves, cota$verificados)
cota$proporcion_pct <- 100 * proporcion
cota$ic95_superior_pct <- 100 * superior
cota$casos_esperados <- proporcion * cota$no_verificados
cota$casos_maximos <- superior * cota$no_verificados

utils::write.csv(sensibilidad, file.path(salidas, "tabla_sensibilidad_tratados.csv"),
                 row.names = FALSE, fileEncoding = "UTF-8")
utils::write.csv(cota, file.path(salidas, "tabla_cota_no_verificados.csv"),
                 row.names = FALSE, fileEncoding = "UTF-8")


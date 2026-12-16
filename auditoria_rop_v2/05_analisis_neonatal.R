source(here::here("auditoria_rop_v2","R","frozen.R"),local=TRUE)
base <- leer_v2("ROP_neonatos_analitica")
p <- subset(base, pob_criterios == TRUE)
stopifnot(nrow(p) == 463, sum(p$rop_cualquier_ojo == 1) == 48,
          sum(p$rop_tipo1 %in% TRUE) == 16)

rop <- p$rop_cualquier_ojo == 1
grave <- p$rop_tipo1 %in% TRUE
eg_mayor <- p$eg >= 32
grupos <- list("Sin ROP" = !rop, "ROP no grave" = rop & !grave, "ROP grave" = grave)

variables <- c(
  eg = "Edad gestacional (semanas)",
  peso = "Peso al nacer (g)",
  apgar_5 = "Apgar a los 5 minutos",
  edad_materna = "Edad materna (años)",
  cesarea_limpia = "Cesárea",
  preeclampsia_limpia = "Preeclampsia",
  rpm_6h_limpia = "Rotura prematura de membranas (6 h)",
  resp_limpia = "Patología respiratoria",
  apnea_limpia = "Apnea",
  sepsis_limpia = "Sepsis",
  ecn_limpia = "Enterocolitis necrosante",
  pca_limpia = "Persistencia del conducto arterioso",
  hiv_limpia = "Hemorragia intraventricular",
  transfusion_limpia = "Transfusión",
  dias_oxigeno_max = "Días de oxígeno hasta el diagnóstico o el primer examen (descriptiva)",
  dias_hospitalizacion_max = "Días de hospitalización"
)
continuas <- c("eg", "peso", "apgar_5", "edad_materna", "dias_oxigeno_max",
               "dias_hospitalizacion_max")
columnas_casos <- c("id_rn", "eg", "peso", "rop_tipo1", "tratamiento_registrado",
                    "pma_dx_rop", "dias_oxigeno_max", "apnea_limpia", "sepsis_limpia",
                    "hiv_limpia", "transfusion_limpia")
stopifnot(all(c(names(variables), columnas_casos, "pma_primer_exam") %in% names(p)))

mediana_ric <- function(x) {
  if (all(is.na(x))) return(NA_character_)
  q <- quantile(x, c(0.25, 0.5, 0.75), na.rm = TRUE, names = FALSE)
  sprintf("%.1f (%.1f–%.1f)", q[2], q[1], q[3])
}

n_pct <- function(n, N) {
  if (N == 0L) return("0/0")
  sprintf("%d/%d (%.1f%%)", n, N, 100 * n / N)
}

# DME con signo (con ROP menos sin ROP). Para proporciones se usa la
# varianza de Bernoulli y para continuas la varianza muestral.
dme <- function(x, con, sin, continua) {
  a <- x[con & !is.na(x)]
  b <- x[sin & !is.na(x)]
  minimo <- if (continua) 2L else 1L
  if (length(a) < minimo || length(b) < minimo) return(NA_real_)
  medias <- c(mean(a), mean(b))
  varianzas <- if (continua) c(var(a), var(b)) else medias * (1 - medias)
  diferencia <- medias[1] - medias[2]
  escala <- sqrt(mean(varianzas))
  if (escala == 0) return(if (diferencia == 0) 0 else NA_real_)
  round(diferencia / escala, 3)
}

tabla_caracteristicas <- function(grupos, con, sin) {
  filas <- lapply(names(variables), function(variable) {
    continua <- variable %in% continuas
    x <- p[[variable]]
    if (!continua) {
      stopifnot(all(x[!is.na(x)] %in% c("SI", "NO")))
      x <- x == "SI"
    }
    resumen <- vapply(grupos, function(grupo) {
      valores <- x[grupo]
      if (continua) return(mediana_ric(valores))
      n_pct(sum(valores, na.rm = TRUE), sum(!is.na(valores)))
    }, character(1))
    data.frame(variable = variables[[variable]], as.list(resumen),
               DME = dme(x, con, sin, continua), check.names = FALSE)
  })
  do.call(rbind, filas)
}

tabla1 <- tabla_caracteristicas(grupos, rop, !rop)

eg_estrato <- cut(p$eg, c(-Inf, 28, 32, 34, 37), right = FALSE,
                  labels = c("<28", "28–31", "32–33", "34–36"))
peso_estrato <- cut(p$peso, c(-Inf, 1000, 1500, 2000, Inf), right = FALSE,
                    labels = c("<1000", "1000–1499", "1500–1999", "≥2000"))
stopifnot(!anyNA(eg_estrato), !anyNA(peso_estrato))
peso_mayor <- p$peso >= 1500
cruce <- list(
  "EG <32 × peso <1500" = !eg_mayor & !peso_mayor,
  "EG <32 × peso ≥1500" = !eg_mayor & peso_mayor,
  "EG ≥32 × peso <1500" = eg_mayor & !peso_mayor,
  "EG ≥32 × peso ≥1500" = eg_mayor & peso_mayor
)
grupos_estrato <- function(estrato) {
  niveles <- levels(estrato)
  setNames(lapply(niveles, function(nivel) estrato == nivel), niveles)
}

desenlaces <- list("ROP de cualquier grado" = p$rop_cualquier_ojo == 1,
                   "ROP grave" = p$rop_tipo1,
                   "Tratamiento registrado" = p$tratamiento_registrado)
incidencia <- function(estratificacion, estratos) {
  filas <- lapply(names(estratos), function(estrato) {
    grupo <- estratos[[estrato]]
    do.call(rbind, lapply(names(desenlaces), function(desenlace) {
      x <- desenlaces[[desenlace]][grupo]
      n <- sum(x, na.rm = TRUE)
      N <- sum(!is.na(x))
      ic <- if (N > 0L) binom.test(n, N, conf.level = 0.95)$conf.int else c(NA, NA)
      data.frame(estratificacion, estrato, desenlace, n, N,
                 porcentaje = if (N > 0L) round(100 * n / N, 2) else NA_real_,
                 IC95_CP_inferior_pct = round(100 * ic[1], 2),
                 IC95_CP_superior_pct = round(100 * ic[2], 2))
    }))
  })
  do.call(rbind, filas)
}

tabla2 <- rbind(incidencia("EG", grupos_estrato(eg_estrato)),
                incidencia("Peso", grupos_estrato(peso_estrato)),
                incidencia("EG × peso", cruce))

tabla4 <- as.data.frame(p[eg_mayor & rop, columnas_casos])
tabla4 <- tabla4[order(tabla4$eg), ]
stopifnot(nrow(tabla4) == 12, !anyNA(tabla4$id_rn), !anyDuplicated(tabla4$id_rn))

tabla5 <- tabla_caracteristicas(list("Con ROP" = eg_mayor & rop,
                                    "Sin ROP" = eg_mayor & !rop),
                               eg_mayor & rop, eg_mayor & !rop)

recomendada <- pmax(30, floor(p$eg) + 4)
retraso <- p$pma_primer_exam - recomendada
grave_primer_exam <- p$pma_dx_rop == p$pma_primer_exam
tabla6 <- do.call(rbind, lapply(levels(eg_estrato), function(estrato) {
  grupo <- eg_estrato == estrato
  demoras <- retraso[grupo]
  N <- sum(!is.na(demoras))
  casos_graves <- grave_primer_exam[grupo & grave]
  data.frame(EG = estrato,
             retraso_mediana_RIC_semanas = mediana_ric(demoras),
             retraso_hasta_1_semana = n_pct(sum(demoras <= 1, na.rm = TRUE), N),
             retraso_mayor_2_semanas = n_pct(sum(demoras > 2, na.rm = TRUE), N),
             ROP_grave = length(casos_graves),
             ROP_grave_con_tiempos = sum(!is.na(casos_graves)),
             ROP_grave_en_primer_examen = sum(casos_graves, na.rm = TRUE))
}))

salida <- dest("intermedias")
dir.create(salida, recursive = TRUE, showWarnings = FALSE)
tablas <- list(
  T1_caracteristicas = tabla1,
  T2_incidencia = tabla2,
  T4_casos_rop_eg_ge32 = tabla4,
  T5_caracteristicas_eg_ge32 = tabla5,
  T6_oportunidad_primer_examen = tabla6
)
for (nombre in names(tablas)) {
  ruta <- file.path(salida, paste0(nombre, ".csv"))
  utils::write.csv(tablas[[nombre]], ruta, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  if (nombre == "T4_casos_rop_eg_ge32") Sys.chmod(ruta, mode = "0600")
}

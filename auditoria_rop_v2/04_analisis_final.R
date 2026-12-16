source(here::here("auditoria_rop_v2","R","frozen.R"),local=TRUE)
# Desde la raíz del proyecto: source("auditoria_rop_v2/04_analisis_final.R")
analizar_criterios_latam <- function(
    salida = dest("intermedias")) {
  verificar_columnas <- function(datos, columnas) {
    faltan <- setdiff(columnas, names(datos))
    if (length(faltan)) stop("Faltan columnas: ", paste(faltan, collapse = ", "), call. = FALSE)
  }

  base <- leer_v2("ROP_neonatos_analitica")
  verificar_columnas(base, c("id_rn", "pob_criterios", "eg", "peso", "rop_cualquier_ojo",
                           "rop_tipo1"))
  cohorte <- base[base$pob_criterios %in% TRUE, ]
  grave <- cohorte$rop_tipo1 %in% TRUE
  rop <- cohorte$rop_cualquier_ojo %in% 1L
  stopifnot(nrow(cohorte) == 463L, sum(grave) == 16L, sum(rop) == 48L,
            !anyNA(cohorte$id_rn), !anyDuplicated(cohorte$id_rn), all(!grave | rop),
            all(is.finite(cohorte$eg)), all(is.finite(cohorte$peso)))

  consultas <- leer_v2("ROP_consultas_maestra")
  verificar_columnas(consultas, c("id_rn", "egc_num", "rop_od_texto", "rop_oi_texto"))
  stopifnot(all(cohorte$id_rn %in% consultas$id_rn))

  # Las salidas anteriores al nuevo pipeline conservan los componentes por ojo.
  if ("tipo1_etrop" %in% names(cohorte)) {
    etrop <- cohorte$tipo1_etrop %in% TRUE
  } else {
    ojos <- c("od", "oi")
    verificar_columnas(consultas, c("id_rn", unlist(lapply(ojos, function(ojo) {
      paste0(c("rop_presente_", "zona_", "estadio_", "plus_"), ojo)
    }))))
    etrop_ojo <- function(ojo) {
      zona <- consultas[[paste0("zona_", ojo)]]
      estadio <- consultas[[paste0("estadio_", ojo)]]
      plus <- consultas[[paste0("plus_", ojo)]] %in% TRUE
      positiva <- consultas[[paste0("rop_presente_", ojo)]] %in% 1L
      positiva & ((zona %in% 1L & (plus | estadio %in% 3L)) |
                    (zona %in% 2L & estadio %in% 2:3 & plus))
    }
    etrop <- cohorte$id_rn %in% consultas$id_rn[etrop_ojo("od") | etrop_ojo("oi")]
  }
  stopifnot(sum(etrop) == 11L, all(!etrop | grave))

  criterios <- with(cohorte, list(
    "HGOIA (<32 s)" = eg < 32,
    "Colombia 2013 (<33 s)" = eg < 33,
    "Argentina 2016 (≤32 s o <1500 g)" = eg < 33 | peso < 1500,
    "OPS 2018 (≤36 s o <2000 g)" = eg < 37 | peso < 2000
  ))
  # Un resultado indeterminado no acredita que el neonato cumpla el criterio.
  incluidos <- lapply(criterios, function(cumple) cumple %in% TRUE)
  contar <- function(grupo) {
    vapply(incluidos, function(dentro) sum(dentro & grupo), integer(1))
  }
  elegibles <- lengths(lapply(incluidos, which))
  captados <- contar(grave)
  ic <- t(vapply(captados, function(x) binom.test(x, sum(grave))$conf.int, numeric(2)))
  tabla3 <- data.frame(
    criterio = names(criterios),
    elegibles = unname(elegibles),
    ROP_grave = paste0(captados, "/", sum(grave)),
    IC95_CP_inferior_pct = round(100 * ic[, 1L], 2),
    IC95_CP_superior_pct = round(100 * ic[, 2L], 2),
    ETROP_estricto = paste0(contar(etrop), "/", sum(etrop)),
    ROP_cualquier_grado = paste0(contar(rop), "/", sum(rop)),
    elegibles_por_caso_grave = ifelse(captados > 0L, round(elegibles / captados, 2), NA_real_),
    id_rn_graves_no_incluidos = vapply(incluidos, function(dentro) {
      paste(sort(cohorte$id_rn[grave & !dentro]), collapse = ", ")
    }, character(1)),
    row.names = NULL
  )

  posterior <- function(nombre, a, b) {
    forma1 <- a + captados
    forma2 <- b + sum(grave) - captados
    data.frame(
      criterio = names(criterios), prior = nombre,
      ROP_grave = paste0(captados, "/", sum(grave)),
      media_posterior_pct = round(100 * forma1 / (forma1 + forma2), 2),
      ICr95_inferior_pct = round(100 * qbeta(0.025, forma1, forma2), 2),
      ICr95_superior_pct = round(100 * qbeta(0.975, forma1, forma2), 2),
      P_sensibilidad_ge_90_pct = round(100 * pbeta(0.90, forma1, forma2, lower.tail = FALSE), 2)
    )
  }
  tabla_s1 <- rbind(posterior("Beta(1,1)", 1, 1), posterior("Jeffreys Beta(0.5,0.5)", 0.5, 0.5))

  ojo_verificado <- function(texto) {
    !is.na(texto) & grepl("NORMAL|MADUR", texto, ignore.case = TRUE) &
      !grepl("INMADUR|IMMADUR", texto, ignore.case = TRUE)
  }
  sin_rop <- cohorte$rop_cualquier_ojo %in% 0L
  seguimiento <- consultas[consultas$id_rn %in% cohorte$id_rn[sin_rop] &
                            !is.na(consultas$egc_num), ]
  # Con EGC empatada, exigir concordancia de todos los últimos exámenes.
  ultimos <- seguimiento |>
    dplyr::group_by(id_rn) |>
    dplyr::slice_max(egc_num, with_ties = TRUE) |>
    dplyr::summarise(verificado = all(ojo_verificado(rop_od_texto) &
                                      ojo_verificado(rop_oi_texto)), .groups = "drop")
  verificado <- cohorte$id_rn %in% ultimos$id_rn[ultimos$verificado]
  pendiente <- sin_rop & !verificado
  no_verificados <- cohorte[pendiente, ]
  stopifnot(nrow(no_verificados) == 137L)
  dentro <- contar(pendiente)
  tabla_s2 <- data.frame(
    criterio = names(criterios),
    no_verificados_dentro = unname(dentro),
    no_verificados_fuera = unname(nrow(no_verificados) - dentro),
    no_verificados_indeterminados_en_fuera = vapply(criterios, function(cumple) {
      sum(is.na(cumple) & pendiente)
    }, integer(1)),
    row.names = NULL
  )

  n_verificados <- sum(sin_rop & verificado)
  n_restringido <- sum(rop) + n_verificados
  stopifnot(n_restringido == 326L)
  ic_restringido <- binom.test(sum(rop), n_restringido)$conf.int
  restringido <- data.frame(
    ROP_cualquier_grado = paste0(sum(rop), "/", n_restringido),
    sin_ROP_verificados = n_verificados,
    ROP_pct = round(100 * sum(rop) / n_restringido, 2),
    IC95_CP_inferior_pct = round(100 * ic_restringido[1L], 2),
    IC95_CP_superior_pct = round(100 * ic_restringido[2L], 2)
  )

  dir.create(salida, recursive = TRUE, showWarnings = FALSE)
  ruta_tabla3 <- file.path(salida, "Tabla3_criterios_LATAM.csv")
  utils::write.csv(tabla3, ruta_tabla3, row.names = FALSE, na = "")
  Sys.chmod(ruta_tabla3, mode = "0600")
  utils::write.csv(tabla_s1, file.path(salida, "TablaS1_criterios_LATAM.csv"), row.names = FALSE)
  utils::write.csv(tabla_s2, file.path(salida, "TablaS2_criterios_LATAM.csv"), row.names = FALSE)

  utils::write.csv(restringido, file.path(salida, "Analisis_restringido_ROP.csv"), row.names = FALSE)

  invisible(tabla3)
}
analizar_criterios_latam()

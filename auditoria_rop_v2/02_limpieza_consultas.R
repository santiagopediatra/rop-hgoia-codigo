num <- function(x) suppressWarnings(as.numeric(str_replace(vacio_na(x), fixed(","), ".")))
fecha <- function(x, excel = FALSE, corta = FALSE, iso = FALSE) {
  x <- vacio_na(x)
  resultado <- rep(as.Date(NA), length(x))
  if (corta) {
    partes <- str_match(x, "^(\\d{1,2}/\\d{1,2}/)(\\d{2})$")
    filas <- which(!is.na(partes[, 1]))
    x[filas] <- paste0(partes[filas, 2], "20", partes[filas, 3])
  }
  local <- which(str_detect(x, "^\\d{1,2}/\\d{1,2}/\\d{4}$"))
  resultado[local] <- lubridate::dmy(x[local], quiet = TRUE)
  if (excel) {
    serial <- which(str_detect(x, "^\\d+([.,]\\d+)?$"))
    resultado[serial] <- as.Date(floor(num(x[serial])), origin = "1899-12-30")
  }
  if (iso) {
    filas <- which(str_detect(x, "^\\d{4}-\\d{2}-\\d{2}$"))
    resultado[filas] <- as.Date(x[filas], "%Y-%m-%d")
  }
  resultado
}
eg_decimal <- function(x) {
  x <- num(x)
  dias <- (x - floor(x)) * 10
  validos <- abs(dias - round(dias)) < 1e-8 & round(dias) %in% 0:6
  if_else(validos, floor(x) + round(dias) / 7, NA_real_)
}
eg_fuente <- function(x) {
  x <- num(x)
  x[x %in% 44283] <- 27
  x[x %in% 44222] <- 34
  eg_decimal(x)
}
iguales <- function(x, y) {
  if (is.numeric(x) && is.numeric(y)) {
    return(!is.na(x) & !is.na(y) & abs(x - y) < 1e-8)
  }
  !is.na(x) & !is.na(y) & x == y
}
mismo_original <- function(x, y) (is.na(x) & is.na(y)) | iguales(x, y)
binarias <- c("parto_vaginal", "cesarea", "rpm_6h", "sfa", "preeclampsia",
              "apnea", "ecn", "emh", "sdr", "pca", "sepsis", "hto_menor_30",
              "hto_menor_20", "hiv", "transfusion")
nombres_binarias <- paste0(binarias, "_limpia")
limpiar_binaria <- function(x) {
  x <- str_to_upper(vacio_na(x))
  case_when(x == "SI" ~ "SI", x %in% c("NO", "N") ~ "NO")
}
texto_ojo <- function(x) {
  x <- str_replace_all(str_squish(str_to_upper(x)), "IMNADURA", "INMADURA")
  str_replace(x, "^(NORMA|NORML)$", "NORMAL")
}
no_evaluable <- function(x) coalesce(str_detect(x, "COLOBOMA|CATARATA|NO DILATAD"), FALSE)
clasificar_ojo <- function(x) {
  case_when(no_evaluable(x) ~ NA_integer_,
            str_detect(x, "ROP|ESTADIO") ~ 1L,
            str_detect(x, "\\b(NORMAL|INMADURA|MADURA)\\b") ~ 0L)
}
min_fn <- as.Date("2019-01-01")
no_estandar <- tibble(variable = binarias,
                      n = map_int(consultas[binarias], ~
                        sum(is.na(limpiar_binaria(.x)) & !is.na(vacio_na(.x)))),
                      vacios = map_int(consultas[binarias], ~sum(is.na(vacio_na(.x)))))
consultas <- consultas |>
  mutate(
    eg_semanas_dias = eg_nacimiento, eg = eg_fuente(eg_semanas_dias),
    fn_original = fecha(fecha_nacimiento, excel = TRUE, corta = TRUE, iso = TRUE),
    fn = if_else(fn_original >= min_fn, fn_original, as.Date(NA)),
    egc_num = num(egc), peso = num(peso_nacimiento),
    across(all_of(c("edad_materna", "gestas", "dias_oxigeno", "dias_hospitalizacion",
                    "apgar_1", "apgar_5")), num),
    across(all_of(binarias), limpiar_binaria, .names = "{.col}_limpia"),
    across(c(rop_od, rop_oi), texto_ojo, .names = "{.col}_texto"),
    avastin_si = str_squish(str_to_upper(avastin)) %in% c("AVASTIN", "SI"),
    laser_si = str_squish(str_to_upper(laser)) %in% c("LASER", "SI"),
    vitrectomia_si = str_squish(str_to_upper(laser)) %in% "VITRECTOMIA"
  )
lectura_fechas_eg <- c(fecha_anterior_2019 = sum(consultas$fn_original < min_fn, na.rm = TRUE),
                      fecha_ilegible = sum(!is.na(vacio_na(consultas$fecha_nacimiento)) &
                                            is.na(consultas$fn_original)),
                      eg_44283_a_27 = sum(num(consultas$eg_semanas_dias) %in% 44283 &
                                          consultas$eg %in% 27),
                      eg_44222_a_34 = sum(num(consultas$eg_semanas_dias) %in% 44222 &
                                          consultas$eg %in% 34),
                      eg_no_convertida = sum(!is.na(vacio_na(consultas$eg_semanas_dias)) &
                                               is.na(consultas$eg)))

if (!nrow(consultas)) fallar("fuente_sin_consultas")

anterior <- readRDS("ROP_691_neonatos_base_analitica.rds")
requerir(anterior, c("id_neonato", "hcl", "paciente", "fecha_nacimiento",
                     "peso_nacimiento", "eg_nacimiento_original", "egc", "rop_od", "rop_oi"))
documental <- read_delim(
  "depuracion/ubicacion_errores_ROP_corregido.csv", delim = ";",
  col_types = cols(.default = col_character()), name_repair = "minimal",
  show_col_types = FALSE, progress = FALSE
)
requerir(documental, c("id_neonato", "problema", "anotar_en_excel"))
if (nrow(problems(documental))) fallar("estructura_csv")
tipos <- c("FECHA_NAC", "EG_DIAS", "EGC_MENOR_EG", "EGC_DX_TARDIO", "TERMINO_BAJO_PESO")
if (any(!documental$problema %in% tipos)) fallar("tipo_correccion_desconocido")
reglas <- readRDS("depuracion/reglas_privadas.rds")
stopifnot(nrow(reglas$adicionales)==2L, length(reglas$reclasificados)==5L)
documental <- documental |> mutate(id_neonato = trimws(id_neonato)) |> bind_rows(reglas$adicionales)
peso_manual <- nrow(documental)
stopifnot(nrow(documental) == 21L)

puente <- anterior |>
  transmute(id_anterior = as.character(id_neonato),
            hcl_n = normalizar_hcl(as.character(hcl)),
            nombre_n = normalizar_nombre(as.character(paciente)),
            fn_texto = vacio_na(fecha_nacimiento),
            fn = fecha(fecha_nacimiento, excel = TRUE, corta = TRUE, iso = TRUE),
            peso = num(peso_nacimiento), eg_raw = num(eg_nacimiento_original),
            eg = eg_fuente(eg_nacimiento_original), egc_num = num(egc),
            od = clasificar_ojo(texto_ojo(rop_od)), oi = clasificar_ojo(texto_ojo(rop_oi)))

id_documental <- str_extract(documental$id_neonato, "^ROP[0-9]+$")
fecha_doc <- fecha(documental$anotar_en_excel, corta = TRUE, iso = TRUE)
fecha_doc[which(fecha_doc < min_fn)] <- as.Date(NA)

mapear <- function(id) {
  filas <- which(puente$id_anterior == id)
  if (length(filas) != 1L) return(NA_integer_)
  a <- puente[filas, ]
  if (is.na(a$nombre_n)) return(NA_integer_)
  identidad <- mismo_original(consultas$hcl_n, a$hcl_n) &
    iguales(consultas$nombre_n, a$nombre_n)
  misma_fecha <- iguales(consultas$fn_original, a$fn)
  if (is.na(a$fn)) misma_fecha <- iguales(vacio_na(consultas$fecha_nacimiento), a$fn_texto)
  docs <- which(id_documental == id)
  fn_corregida <- fecha_doc[docs[documental$problema[docs] == "FECHA_NAC"]]
  for (f in seq_along(fn_corregida)) {
    misma_fecha <- misma_fecha | iguales(consultas$fn_original, fn_corregida[f])
  }
  misma_egc <- iguales(consultas$egc_num, a$egc_num)
  examenes <- fecha_doc[docs[documental$problema[docs] %in% c("EGC_MENOR_EG", "EGC_DX_TARDIO")]]
  for (f in seq_along(examenes)) {
    egc_destino <- consultas$eg + as.numeric(examenes[f] - consultas$fn_original) / 7
    misma_egc <- misma_egc | iguales(consultas$egc_num, egc_destino)
  }
  candidatas <- which(identidad & misma_fecha & misma_egc)
  if (length(candidatas) == 1L) candidatas else NA_integer_
}
ids_reclasificados <- reglas$reclasificados
ids_mapeados <- union(id_documental, ids_reclasificados)
mapeo <- setNames(map_int(ids_mapeados, mapear), ids_mapeados)
mapeo[!is.na(mapeo) & (duplicated(mapeo) | duplicated(mapeo, fromLast = TRUE))] <- NA_integer_
filas_ant <- match(id_documental, puente$id_anterior)
filas_nuevas <- unname(mapeo[id_documental])
fuente <- consultas
bitacora <- tibble(id_anterior = id_documental, id_consulta = consultas$id_consulta[filas_nuevas],
                   problema = documental$problema, estado = "no_mapeable",
                   motivo = if_else(is.na(filas_nuevas), "sin_consulta_unica", NA_character_),
                   consultas_modificadas = 0L, valor_fuente = NA_real_)

filas_reclasificadas <- unname(mapeo[ids_reclasificados])
reclasificados <- tibble(
  id_anterior = ids_reclasificados,
  id_consulta = consultas$id_consulta[filas_reclasificadas],
  ojo = "OI",
  estado = if_else(puente$oi[match(ids_reclasificados, puente$id_anterior)] %in% 1L &
                     clasificar_ojo(consultas$rop_oi_texto[filas_reclasificadas]) %in% 0L,
                   "ya_presente_en_fuente", "CONFLICTO")
)

# Estado por consulta, antes de tocar ninguna fila de una corrección.
estado_cambio <- function(actual, original, corregido) {
  if (is.na(corregido)) return(rep("CONFLICTO", length(actual)))
  case_when(iguales(actual, corregido) ~ "ya_presente_en_fuente",
            mismo_original(actual, original) ~ "aplicada", TRUE ~ "CONFLICTO")
}
familia_consulta <- function(j, fn_corregida = as.Date(NA)) {
  if (is.na(fuente$nombre_n[j])) return(j)
  identidad <- mismo_original(fuente$hcl_n, fuente$hcl_n[j]) &
    iguales(fuente$nombre_n, fuente$nombre_n[j])
  misma_fecha <- mismo_original(fuente$fn_original, fuente$fn_original[j])
  fecha_destino <- iguales(fuente$fn_original, fn_corregida)
  candidatas <- which(identidad & (misma_fecha | fecha_destino))
  union(j, candidatas)
}

# Guardar las fechas candidatas antes de aplicar cambios, para que fila y orden
# de la bitácora no alteren el alcance de las correcciones fijas.
fn_destino <- rep(as.Date(NA), nrow(consultas))
for (i in which(documental$problema == "FECHA_NAC" & !is.na(filas_nuevas))) {
  j <- filas_nuevas[i]
  estado <- estado_cambio(fuente$fn_original[j], puente$fn[filas_ant[i]], fecha_doc[i])
  if (estado != "CONFLICTO") fn_destino[j] <- fecha_doc[i]
}
for (i in which(!is.na(fn_destino))) {
  grupo <- familia_consulta(i, fn_destino[i])
  libres <- grupo[is.na(fn_destino[grupo])]
  fn_destino[libres] <- fn_destino[i]
}

propuesta <- function(campo, filas, actual, original, corregido, destino = corregido, prevalece_documental = rep(FALSE, length(filas))) {
  estados <- estado_cambio(actual, original, corregido)
  if (!is.na(destino)) estados[prevalece_documental] <- "aplicada_prevalece_documental"
  cambio_previo <- !mismo_original(consultas[[campo]][filas], fuente[[campo]][filas])
  estados[cambio_previo & !iguales(consultas[[campo]][filas], destino)] <- "CONFLICTO"
  list(campo = campo, filas = filas, corregido = destino, estados = estados)
}

for (i in order(match(documental$problema, tipos[c(1, 2, 5, 3, 4)]))) {
  j <- filas_nuevas[i]
  if (is.na(j)) next
  a <- puente[filas_ant[i], ]
  problema <- documental$problema[i]
  grupo <- familia_consulta(j, fn_destino[j])
  cambios <- if (problema == "FECHA_NAC") {
    list(propuesta("fn", grupo, fuente$fn_original[grupo], a$fn, fecha_doc[i]))
  } else if (problema == "EG_DIAS") {
    objetivo <- num(documental$anotar_en_excel[i])
    if (id_documental[i] == reglas$id_eg) objetivo <- reglas$eg_destino
    prevalece <- id_documental[i] == reglas$id_eg &&
      iguales(fuente$eg[j], reglas$eg_inicial) && iguales(objetivo, reglas$eg_destino)
    if (prevalece) bitacora$valor_fuente[i] <- fuente$eg[j]
    actual <- num(fuente$eg_semanas_dias[grupo])
    if (id_documental[i] == reglas$id_peso && !iguales(fuente$peso[j], reglas$peso_comprobacion)) objetivo <- NA_real_
    cambio <- propuesta("eg", grupo, actual, a$eg_raw, objetivo,
                        eg_decimal(objetivo), prevalece_documental = prevalece & grupo == j)
    if (is.na(cambio$corregido)) cambio$estados[] <- "CONFLICTO"
    list(cambio)
  } else if (problema == "TERMINO_BAJO_PESO") {
    objetivo <- num(documental$anotar_en_excel[i])
    if (i == peso_manual) {
      bitacora$valor_fuente[i] <- fuente$peso[j]
      peso_fuente <- fuente$peso[grupo]
      original <- if_else(is.na(peso_fuente), NA_real_, reglas$peso_inicial)
      cambio <- propuesta("peso", grupo, peso_fuente, original, objetivo)
      if (!fuente$peso[j] %in% c(reglas$peso_inicial, objetivo)) cambio$estados[] <- "CONFLICTO"
      list(cambio)
    } else {
      list(propuesta("peso", grupo, fuente$peso[grupo], a$peso, objetivo))
    }
  } else {
    if (is.na(fecha_doc[i]) || is.na(consultas$fn[j]) || is.na(consultas$eg[j]) ||
        fecha_doc[i] < consultas$fn[j]) {
      bitacora$motivo[i] <- "fecha_examen_fn_o_eg_insuficiente"
      next
    }
    objetivo <- consultas$eg[j] + as.numeric(fecha_doc[i] - consultas$fn[j]) / 7
    list(propuesta("egc_num", j, fuente$egc_num[j], a$egc_num, objetivo))
  }
  estados <- unlist(map(cambios, "estados"))
  if ("CONFLICTO" %in% estados) {
    bitacora$estado[i] <- "CONFLICTO"
    bitacora$motivo[i] <- "discordancia_documental_o_correccion_invalida"
    next
  }
  modificadas <- integer()
  for (cambio in cambios) {
    filas <- cambio$filas
    aplicar <- filas[!iguales(consultas[[cambio$campo]][filas], cambio$corregido)]
    consultas[[cambio$campo]][aplicar] <- cambio$corregido
    modificadas <- union(modificadas, aplicar)
  }
  bitacora$consultas_modificadas[i] <- length(modificadas)
  bitacora$estado[i] <- if (length(modificadas)) "aplicada" else "ya_presente_en_fuente"
  if (i == peso_manual) bitacora$motivo[i] <- "peso_verificado_en_historia_clinica"
}
conteo_estados <- function(x) table(factor(x, levels = c(
  "aplicada", "ya_presente_en_fuente", "no_mapeable", "CONFLICTO"
)))
print(conteo_estados(bitacora$estado))
print(conteo_estados(reclasificados$estado))
if (any(bitacora$estado %in% c("no_mapeable", "CONFLICTO")) ||
    any(reclasificados$estado == "CONFLICTO")) stop("Correcciones documentales pendientes.", call. = FALSE)

# Mantener los campos por ojo juntos para evaluar gravedad y criterios.
evaluar_ojo <- function(texto) {
  estadio <- str_match(texto, "\\bESTADIO (IV|V|III|II|I|[1-5])\\b")[, 2]
  estadio <- coalesce(match(estadio, c("I", "II", "III", "IV", "V")), num(estadio))
  zona <- num(str_match(texto, "\\bZONA (\\d)\\b")[, 2])
  rop <- clasificar_ojo(texto)
  plus <- coalesce(str_detect(texto, "\\b(CON|MAS)\\s*PLUS\\b"), FALSE)
  positiva <- rop %in% 1L
  agresiva <- positiva & coalesce(str_detect(texto, "AGRES"), FALSE)
  estadio_4_5 <- positiva & estadio %in% 4:5
  etrop <- positiva & coalesce((zona == 1 & (plus | estadio == 3)) |
                                (zona == 2 & estadio %in% 2:3 & plus), FALSE)
  tibble(rop, estadio, zona, plus, agresiva, etrop, estadio_4_5,
         tipo1 = etrop | agresiva | estadio_4_5,
         z3plus = rop %in% 1L & zona %in% 3 & plus,
         z3e3plus = rop %in% 1L & zona %in% 3 & estadio %in% 3 & plus)
}
ojos <- map(c("od", "oi"), function(ojo) {
  resultado <- evaluar_ojo(consultas[[paste0("rop_", ojo, "_texto")]])
  rename(resultado, rop_presente = rop) |> rename_with(~paste0(.x, "_", ojo))
})
consultas <- bind_cols(consultas, ojos[[1]], ojos[[2]])
# Las columnas rop_od/rop_oi originales se conservan con su nombre.
sensibilidad <- function(texto) {
  evaluar_ojo(str_replace_all(texto, "\\bZONA 3(\\s+(CON|MAS)\\s*PLUS\\b)", "ZONA 2\\1"))
}
sens_od <- sensibilidad(consultas$rop_od_texto)
sens_oi <- sensibilidad(consultas$rop_oi_texto)
consultas <- consultas |>
  mutate(
    rop_consulta = case_when(
      rop_presente_od %in% 1L | rop_presente_oi %in% 1L ~ 1L,
      no_evaluable(rop_od_texto) | no_evaluable(rop_oi_texto) ~ NA_integer_,
      rop_presente_od %in% 0L | rop_presente_oi %in% 0L ~ 0L
    ),
    bilateral = rop_presente_od %in% 1L & rop_presente_oi %in% 1L,
    tipo1 = tipo1_od | tipo1_oi,
    z3plus = z3plus_od | z3plus_oi,
    z3e3plus = z3e3plus_od | z3e3plus_oi,
    indic_tto_sens = sens_od$tipo1 | sens_oi$tipo1 | sens_od$z3e3plus | sens_oi$z3e3plus
  )

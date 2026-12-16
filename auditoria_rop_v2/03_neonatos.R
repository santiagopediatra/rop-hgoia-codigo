VENTANA_INI <- as.Date("2019-12-01")
VENTANA_FIN <- as.Date("2024-06-30")

# Con HCL ausente, la clave es fecha y nombre. Las claves incompletas quedan separadas.
claves <- consultas |>
  mutate(identidad_incompleta = if_else(is.na(nombre_n) | is.na(fn), id_consulta, NA_character_)) |>
  group_by(fn, hcl_n, nombre_n, identidad_incompleta) |>
  mutate(grupo = cur_group_id()) |>
  ungroup()
consultas$id_rn <- sprintf("RN%04d", claves$grupo)

pares_gemelos <- consultas |>
  filter(!is.na(hcl_n), !is.na(fn), !is.na(nombre_n)) |>
  distinct(hcl_n, fn, nombre_n) |>
  count(hcl_n, fn) |>
  summarise(pares = sum(n * (n - 1L) / 2L)) |>
  pull(pares)

discordancia <- function(x) n_distinct(x, na.rm = TRUE) > 1L
revision_eg_peso <- consultas |>
  filter(!is.na(fn) & !is.na(nombre_n)) |>
  group_by(hcl_n, fn, nombre_n) |>
  filter(discordancia(peso) | discordancia(eg)) |>
  mutate(eg_en_conflicto = discordancia(eg), peso_en_conflicto = discordancia(peso)) |>
  ungroup() |>
  pivot_longer(c(eg_en_conflicto, peso_en_conflicto), names_to = "variable",
               names_pattern = "(.*)_en_conflicto", values_to = "conflicto") |>
  filter(conflicto) |>
  transmute(id_consulta, id_rn, tipo = "a", variable,
            observado = if_else(variable == "eg", as.character(eg), as.character(peso)))
revision_fn <- consultas |>
  filter(!is.na(hcl_n) & !is.na(nombre_n) & !is.na(peso)) |>
  group_by(hcl_n, nombre_n, peso) |>
  filter(discordancia(fn)) |>
  ungroup() |>
  transmute(id_consulta, id_rn, tipo = "a", variable = "fn", observado = as.character(fn))
revision_b <- consultas |>
  filter(!is.na(hcl_n) & !is.na(fn) & !is.na(nombre_n)) |>
  group_by(hcl_n, fn) |>
  filter({
    nombres <- unique(nombre_n)
    distancias <- stringdistmatrix(nombres, nombres, method = "lv")
    nombre_n %in% nombres[rowSums(distancias == 1L) > 0L]
  }) |>
  ungroup() |>
  transmute(id_consulta, id_rn, tipo = "b", variable = "identidad",
            observado = "Nombres a distancia de edición 1")
revision_c <- consultas |>
  filter(is.na(hcl_n) & !is.na(fn) & !is.na(nombre_n)) |>
  group_by(fn) |>
  filter({
    nombres <- unique(nombre_n)
    similitud <- 1 - stringdistmatrix(nombres, nombres, method = "jw", p = 0.1)
    diag(similitud) <- 0
    nombre_n %in% nombres[rowSums(similitud >= 0.9) > 0]
  }) |>
  ungroup() |>
  transmute(id_consulta, id_rn, tipo = "c", variable = "identidad",
            observado = paste0("c (fecha ", fn, ")"))

fijas <- c("eg", "peso", "fn", "apgar_1", "apgar_5", "gestas", "edad_materna",
           names(consultas)[str_ends(names(consultas), "_limpia")])
moda <- function(x) {
  observados <- x[!is.na(x)]
  if (!length(observados)) return(x[NA_integer_])
  valores <- unique(observados)
  frecuencias <- tabulate(match(observados, valores), nbins = length(valores))
  valores[which.max(frecuencias)]
}
extremo <- function(x, fun) if (all(is.na(x))) NA_real_ else fun(x, na.rm = TRUE)
peor_ojo <- function(d, ojo) {
  d |>
    transmute(id_consulta, texto = .data[[paste0("rop_", ojo, "_texto")]],
              rop = .data[[paste0("rop_presente_", ojo)]],
              estadio = .data[[paste0("estadio_", ojo)]],
              zona = .data[[paste0("zona_", ojo)]],
              plus = .data[[paste0("plus_", ojo)]],
              agresiva = .data[[paste0("agresiva_", ojo)]]) |>
    arrange(desc(rop), desc(estadio), zona, desc(plus), id_consulta) |>
    slice_head(n = 1)
}
resumir_neonato <- function(d) {
  primera <- order(d$id_consulta)[1L]
  od <- peor_ojo(d, "od")
  oi <- peor_ojo(d, "oi")
  peor <- bind_rows(od, oi) |>
    filter(rop %in% 1L) |>
    arrange(desc(estadio), zona, desc(plus), id_consulta)
  anti <- any(d$avastin_si)
  laser <- any(d$laser_si)
  vitre <- any(d$vitrectomia_si)
  tratado <- anti || laser || vitre
  tipo1 <- any(d$tipo1)
  z3e3plus <- any(d$z3e3plus)
  indic <- tipo1 || z3e3plus
  sens <- any(d$indic_tto_sens)
  tibble(
    hcl = d$hcl[primera], paciente = d$paciente[primera], n_consultas = nrow(d),
    rop_cualquier_ojo = if (any(d$rop_consulta %in% 1L)) 1L else
      if (all(d$rop_consulta %in% 0L)) 0L else NA_integer_,
    estadio_max = peor$estadio[1L], zona_min = peor$zona[1L],
    plus = peor$plus[1L], agresiva = peor$agresiva[1L],
    peor_od_texto = od$texto, peor_oi_texto = oi$texto,
    rop_tipo1 = tipo1, z3plus = any(d$z3plus), z3e3plus = z3e3plus,
    bilateral = any(d$bilateral), tratamiento_registrado = tratado,
    modalidad = case_when(anti & vitre ~ "Anti-VEGF + vitrectomía",
                          anti & laser ~ "Anti-VEGF + láser", anti ~ "Anti-VEGF",
                          laser ~ "Láser", !tratado ~ "Sin tratamiento"),
    dias_oxigeno_max = extremo(d$dias_oxigeno, max),
    dias_hospitalizacion_max = extremo(d$dias_hospitalizacion, max),
    pma_primer_exam = extremo(d$egc_num, min),
    pma_dx_rop = extremo(d$egc_num[d$rop_consulta %in% 1L], min),
    tipo1_etrop = any(d$etrop_od | d$etrop_oi),
    tipo1_agresiva = any(d$agresiva_od | d$agresiva_oi),
    tipo1_estadio_4_5 = any(d$estadio_4_5_od | d$estadio_4_5_oi),
    indic_tto_hgoia = indic, tto_fuera_protocolo = tratado & !indic,
    indic_tto_sens = sens, tto_fuera_sens = tratado & !sens
  )
}
neonatos <- consultas |>
  arrange(id_consulta) |>
  group_by(id_rn) |>
  group_modify(~bind_cols(resumir_neonato(.x), summarise(.x,
    across(all_of(fijas), discordancia, .names = "flag_conflicto_{.col}"),
    across(all_of(fijas), moda),
    across(any_of("sexo"), ~if (anyNA(.x) || discordancia(.x)) .x[NA_integer_] else .x[1L])))) |>
  ungroup() |>
  mutate(
    peso_100g = peso / 100,
    grupo_eg = cut(eg, c(-Inf, 28, 32, 37, Inf), right = FALSE,
                   labels = c("<28", "28-<32", "32-<37", ">=37")),
    # Cortes del análisis histórico del proyecto.
    grupo_peso = cut(peso, c(-Inf, 1000, 1250, 1500, 1750, 2000, Inf), right = FALSE,
                     labels = c("<1000", "1000–1249", "1250–1499", "1500–1749",
                                "1750–1999", ">=2000")),
    inicio_tamizaje = fn + 28,
    en_estudio = coalesce(between(inicio_tamizaje, VENTANA_INI, VENTANA_FIN), FALSE),
    pob_criterios = en_estudio & !is.na(eg) & eg < 37 & !is.na(rop_cualquier_ojo),
    resp_limpia = case_when(emh_limpia %in% "SI" | sdr_limpia %in% "SI" ~ "SI",
                            emh_limpia %in% "NO" & sdr_limpia %in% "NO" ~ "NO")
  )
neonatos <- neonatos |>
  mutate(n_conflictos_fijos = rowSums(pick(starts_with("flag_conflicto_"))),
         flag_verificar_eg_peso = flag_conflicto_eg | flag_conflicto_peso)
for (variable in c("dias_oxigeno_max", "dias_hospitalizacion_max")) {
  attr(neonatos[[variable]], "label") <- "NO USAR COMO EXPOSICIÓN"
}

revision_fijas <- consultas |>
  select(id_rn, id_consulta, eg, peso, fn) |>
  mutate(across(c(eg, peso, fn), as.character)) |>
  pivot_longer(c(eg, peso, fn), names_to = "variable", values_to = "observado") |>
  group_by(id_rn, variable) |>
  filter(discordancia(observado)) |>
  ungroup() |>
  mutate(tipo = "a")

unir_valores <- function(x) paste(unique(x[!is.na(x) & nzchar(x)]), collapse = "; ")
detalle_revision <- bind_rows(revision_eg_peso, revision_fn, revision_fijas, revision_b, revision_c) |>
  distinct() |>
  arrange(id_rn, tipo, variable, id_consulta)
revision_por_tipo <- detalle_revision |>
  distinct(tipo, id_rn) |>
  count(tipo, name = "neonatos") |>
  complete(tipo = c("a", "b", "c"), fill = list(neonatos = 0L))

asignados <- neonatos |>
  select(id_rn, eg, peso, fn) |>
  mutate(across(c(eg, peso, fn), as.character)) |>
  pivot_longer(-id_rn, names_to = "variable", values_to = "asignado")
revision <- detalle_revision |>
  left_join(asignados, by = c("id_rn", "variable")) |>
  group_by(id_rn) |>
  summarise(
    id_consultas = unir_valores(sort(id_consulta)),
    valores_en_conflicto = unir_valores(case_when(
      tipo != "a" ~ observado,
      !is.na(observado) ~ paste0(variable, " [", id_consulta, "] = ", observado)
    )),
    valor_asignado = unir_valores(if_else(tipo == "a" & !is.na(asignado),
                                         paste0(variable, " = ", asignado), NA_character_)),
    .groups = "drop"
  ) |>
  mutate(valor_verificado = "", fuente = basename(ruta_fuente),
         verificado_por = "")
identificadores_revision <- detalle_revision |>
  distinct(id_rn, id_consulta) |>
  left_join(select(consultas, id_consulta, hcl, nombre = paciente), by = "id_consulta") |>
  summarise(across(c(hcl, nombre), unir_valores), .by = id_rn)
revision_restringida <- left_join(revision, identificadores_revision, by = "id_rn")
reclasificados <- left_join(reclasificados, select(consultas, id_consulta, id_rn),
                            by = "id_consulta")
bitacora <- left_join(bitacora, select(consultas, id_consulta, id_rn), by = "id_consulta")
patron_id <- "hcl|historia|paciente|nombre|apellido|c[eé]dula"
clave_id <- transmute(neonatos, id_rn, hcl, paciente, fecha_nacimiento = fn)
hcl_madre <- normalizar_hcl(neonatos$hcl)
madres <- sort(unique(hcl_madre[!is.na(hcl_madre)]))
id_madre <- sprintf("M%04d", match(hcl_madre, madres))
id_madre[is.na(hcl_madre)] <- NA_character_
analitica <- neonatos |>
  mutate(anio_nacimiento = as.integer(format(fn, "%Y")),
         inicio_tamizaje = as.Date(format(inicio_tamizaje, "%Y-%m-01")),
         id_madre = id_madre,
         madre_compartida = !is.na(id_madre) &
           (duplicated(id_madre) | duplicated(id_madre, fromLast = TRUE))) |>
  select(-hcl, -paciente, -fn, -peor_od_texto, -peor_oi_texto)
encontradas <- names(analitica)[str_detect(names(analitica), regex(patron_id, ignore_case = TRUE))]
if (length(encontradas)) fallar("identificadores_en_analitica", encontradas)

guardar_csv <- function(d, archivo) write_csv(d, file.path(temporal, archivo), na = "")
guardar_csv(revision_restringida, "lista_verificacion_RESTRINGIDO.csv")
guardar_csv(clave_id, "clave_id_RESTRINGIDO.csv")
guardar_csv(reclasificados, "auditoria_reclasificados.csv")
guardar_csv(bitacora, "bitacora_correcciones.csv")

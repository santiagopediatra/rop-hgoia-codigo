columnas <- c(
  "hcl", "paciente", "fecha_nacimiento", "eg_nacimiento", "edad_materna",
  "parto_vaginal", "cesarea", "gestas", "egc", "peso_nacimiento",
  "dias_oxigeno", "dias_hospitalizacion", "apgar_1", "apgar_5", "rpm_6h",
  "sfa", "preeclampsia", "apnea", "ecn", "emh", "sdr", "pca", "sepsis",
  "hto_menor_30", "hto_menor_20", "hiv", "transfusion", "rop_od", "rop_oi",
  "requiere_tratamiento", "avastin", "laser"
)
vacio_na <- function(x) na_if(str_trim(as.character(x)), "")
normalizar_hcl <- function(x) vacio_na(str_remove_all(str_to_upper(x), "[\\s.\\p{Pd}]"))
normalizar_nombre <- function(x) {
  x <- stringi::stri_trans_general(str_to_upper(x), "NFD; [:Nonspacing Mark:] Remove; NFC")
  na_if(str_squish(str_replace_all(x, "[^\\p{L}\\p{N}]", " ")), "")
}

ruta_fuente <- "data_raw/ROP 2020 A 2024 FINAL 1.xlsx"
ruta_anterior <- "data_raw/ROP_2020_A_2024_FINAL_1_v2026-12-03.xlsx"
leer_version <- function(ruta) {
  datos <- read_excel(ruta, sheet = "Hoja1", skip = 3, col_names = FALSE,
                      col_types = c(rep("text", 32L), rep("skip", 20L)),
                      range = cell_limits(c(4L, 1L), c(NA_integer_, 52L)),
                      .name_repair = "minimal")
  stopifnot(ncol(datos) == length(columnas))
  names(datos) <- columnas
  datos |>
    mutate(fila_excel = row_number() + 3L) |>
    filter(if_any(all_of(columnas), ~ !is.na(vacio_na(.x))))
}

consultas <- leer_version(ruta_fuente)
stopifnot(nrow(consultas) == 694L)
columnas_adicionales <- vapply(33:52, function(columna) {
  celdas <- read_excel(ruta_fuente, sheet = "Hoja1", col_names = FALSE, col_types = "text",
                       range = cell_limits(c(4L, columna), c(NA_integer_, columna)),
                       .name_repair = "minimal")
  sum(!is.na(vacio_na(unlist(celdas, use.names = FALSE))))
}, integer(1))
names(columnas_adicionales) <- paste0("columna_", 33:52)
print(columnas_adicionales)

# La clave se usa en memoria. Para duplicados se cancelan primero las filas idénticas.
# Las filas restantes se cuentan por clave, sin inferir correspondencias ambiguas.
firma <- function(datos) {
  partes <- lapply(datos, function(x) {
    x <- enc2utf8(vacio_na(x))
    if_else(is.na(x), "-", paste0(nchar(x, type = "bytes"), ":", x))
  })
  do.call(paste0, partes)
}
preparar_comparacion <- function(datos) {
  datos |>
    mutate(clave = firma(tibble(normalizar_hcl(hcl), normalizar_nombre(paciente),
                                fecha_nacimiento, egc)),
           contenido = firma(pick(all_of(columnas)))) |>
    group_by(clave, contenido) |>
    mutate(ocurrencia = row_number()) |>
    ungroup() |>
    select(clave, contenido, ocurrencia, fila_excel)
}
previa <- preparar_comparacion(leer_version(ruta_anterior))
actual <- preparar_comparacion(consultas)
por_firma <- c("clave", "contenido", "ocurrencia")
diferencias <- bind_rows(
  anti_join(previa, actual, by = por_firma) |> mutate(version = "anterior"),
  anti_join(actual, previa, by = por_firma) |> mutate(version = "actual")
) |>
  summarise(filas_anteriores = paste(fila_excel[version == "anterior"], collapse = ","),
            filas_actuales = paste(fila_excel[version == "actual"], collapse = ","),
            anterior = sum(version == "anterior"), actual = sum(version == "actual"),
            .by = clave) |>
  mutate(cambiaron = pmin(anterior, actual), nuevas = actual - cambiaron,
         desaparecieron = anterior - cambiaron) |>
  select(-clave, -anterior, -actual)
write_csv(diferencias, file.path(temporal, "cambios_version_RESTRINGIDO.csv"))
print(colSums(select(diferencias, nuevas, desaparecieron, cambiaron)))

consultas <- consultas |>
  select(-fila_excel) |>
  mutate(id_consulta = sprintf("C%04d", row_number()),
         hcl_n = normalizar_hcl(hcl), nombre_n = normalizar_nombre(paciente))

dist_hcl <- consultas |>
  filter(!is.na(hcl_n)) |>
  count(hcl_n) |>
  count(n, name = "historias") |>
  rename(consultas_por_hcl = n)
resumen_lectura <- c(consultas = nrow(consultas), esperadas = 694L,
                     hcl_na = sum(is.na(consultas$hcl_n)),
                     hcl_distintas = sum(dist_hcl$historias))

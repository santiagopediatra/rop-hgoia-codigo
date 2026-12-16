# Diccionario de la base analítica. Las marcas de conflicto son lógicas.
definiciones <- c(
  id_rn = "Identificador consecutivo del neonato en esta auditoría",
  n_consultas = "Consultas asignadas al neonato",
  rop_cualquier_ojo = "1 si alguna consulta tiene ROP, 0 si todas son clasificables sin ROP",
  estadio_max = "Estadio del ojo más grave entre las consultas con ROP",
  zona_min = "Zona del ojo más grave, con desempate por zona menor",
  plus = "Plus del ojo más grave, con desempate por presencia de plus",
  agresiva = "ROP agresiva en el ojo más grave",
  rop_tipo1 = "Algún ojo cumple la definición especificada de tipo 1 en alguna consulta",
  z3plus = "Algún ojo con ROP en zona 3 con plus",
  z3e3plus = "Algún ojo con ROP en zona 3 estadio 3 con plus",
  bilateral = "Ambos ojos con ROP en una misma consulta",
  tratamiento_registrado = "Avastin, láser o vitrectomía en alguna consulta",
  modalidad = "Modalidad registrada en el conjunto de consultas",
  pma_primer_exam = "Menor edad posmenstrual registrada, en semanas",
  pma_dx_rop = "Menor edad posmenstrual de las consultas con ROP, en semanas",
  indic_tto_hgoia = "Tipo 1 o zona 3 estadio 3 con plus",
  tto_fuera_protocolo = "Tratamiento registrado sin indicación HGOIA según los datos",
  indic_tto_sens = "Indicación HGOIA tras cambiar zona 3 con plus a zona 2",
  tto_fuera_sens = "Tratamiento sin indicación en el escenario de sensibilidad",
  anio_nacimiento = "Año de nacimiento",
  id_madre = "Seudónimo de HCL materna en esta ejecución",
  madre_compartida = "Más de un neonato con el mismo seudónimo materno",
  tipo1_etrop = "ETROP estricto en algún ojo y consulta",
  tipo1_agresiva = "ROP agresiva registrada en algún ojo y consulta",
  tipo1_estadio_4_5 = "Estadio 4 o 5 en algún ojo y consulta",
  eg = "Edad gestacional al nacer en semanas decimales",
  peso = "Peso al nacer en gramos",
  edad_materna = "Edad materna registrada",
  gestas = "Número de gestas registrado",
  sexo = "Sexo registrado",
  apgar_1 = "Apgar al minuto",
  apgar_5 = "Apgar a los cinco minutos",
  dias_oxigeno_max = "Máximo de días de oxígeno. Descriptiva. NO USAR COMO EXPOSICIÓN",
  dias_hospitalizacion_max = "Máximo de días de hospitalización. Descriptiva. NO USAR COMO EXPOSICIÓN",
  n_conflictos_fijos = "Número de variables fijas con valores observados distintos",
  flag_verificar_eg_peso = "EG o peso con valores observados distintos entre consultas del neonato",
  peso_100g = "Peso al nacer por cada 100 gramos",
  grupo_eg = "Edad gestacional agrupada por los cortes 28, 32 y 37 semanas",
  grupo_peso = "Peso agrupado por los cortes históricos 1000, 1250, 1500, 1750 y 2000 g",
  inicio_tamizaje = "Mes del inicio del tamizaje, representado por su primer día",
  en_estudio = "Inicio de tamizaje dentro de los límites inclusivos configurados",
  pob_criterios = "En ventana, EG menor de 37 semanas y desenlace ROP clasificable",
  resp_limpia = "SI si EMH o SDR es SI, NO si ambas son NO"
)
variables <- names(analitica)
diccionario <- tibble(
  variable = variables,
  tipo = map_chr(analitica, ~class(.x)[1L]),
  definicion = case_when(
    str_starts(variables, "flag_conflicto_") ~ paste("Valores observados discordantes para",
                                                    str_remove(variables, "^flag_conflicto_")),
    variables %in% nombres_binarias ~ paste(str_remove(variables, "_limpia$"),
                                           "normalizada por moda de las consultas"),
    TRUE ~ unname(definiciones[variables])
  )
)
guardar_csv(diccionario, "diccionario_variables.csv")

n_cuenta <- function(x) sum(x, na.rm = TRUE)
conteos <- function(x) enframe(x, name = "indicador", value = "n")
dist_rn <- count(neonatos, n_consultas, name = "neonatos")
resumen_rn <- with(neonatos, c(
  neonatos = nrow(neonatos),
  pares_gemelos = pares_gemelos,
  con_rop = n_cuenta(rop_cualquier_ojo == 1),
  sin_rop = n_cuenta(rop_cualquier_ojo == 0),
  no_clasificables = n_cuenta(is.na(rop_cualquier_ojo)),
  tratados = n_cuenta(tratamiento_registrado),
  tipo1 = n_cuenta(rop_tipo1),
  tipo1_etrop = n_cuenta(tipo1_etrop),
  tipo1_agresiva = n_cuenta(tipo1_agresiva),
  tipo1_estadio_4_5 = n_cuenta(tipo1_estadio_4_5),
  tipo1_etrop_y_agresiva = n_cuenta(tipo1_etrop & tipo1_agresiva),
  tipo1_etrop_y_estadio_4_5 = n_cuenta(tipo1_etrop & tipo1_estadio_4_5),
  tipo1_agresiva_y_estadio_4_5 = n_cuenta(tipo1_agresiva & tipo1_estadio_4_5),
  tipo1_tres_componentes = n_cuenta(tipo1_etrop & tipo1_agresiva & tipo1_estadio_4_5),
  tratados_sin_rop = n_cuenta(tratamiento_registrado & !rop_cualquier_ojo %in% 1L),
  pob_criterios = n_cuenta(pob_criterios),
  neonatos_flag_verificar_eg_peso = n_cuenta(flag_verificar_eg_peso)
))
flujo <- with(neonatos, {
  clasificable <- !is.na(rop_cualquier_ojo)
  en_ventana <- clasificable & en_estudio
  c(consultas = nrow(consultas), neonatos = nrow(neonatos),
    excluidos_no_clasificables = n_cuenta(!clasificable),
    excluidos_antes_ventana = n_cuenta(clasificable & inicio_tamizaje < VENTANA_INI),
    excluidos_despues_ventana = n_cuenta(clasificable & inicio_tamizaje > VENTANA_FIN),
    excluidos_sin_fecha_tamizaje = n_cuenta(clasificable & is.na(inicio_tamizaje)),
    excluidos_eg_37_o_mas = n_cuenta(en_ventana & eg >= 37),
    excluidos_sin_eg = n_cuenta(en_ventana & is.na(eg)),
    pob_criterios = n_cuenta(pob_criterios))
})
faltantes <- function(d) tibble(variable = names(d), n = map_int(d, ~sum(is.na(.x))))
rangos <- function(d, nivel) {
  limites <- list(eg = c(22, 42), peso = c(400, 4500), egc_num = c(25, 60),
                   apgar_1 = c(0, 10), apgar_5 = c(0, 10))
  columnas <- intersect(names(limites), names(d))
  tibble(nivel, variable = columnas,
         n_fuera_rango = map_int(columnas, function(x) {
           n_cuenta(!between(d[[x]], limites[[x]][1], limites[[x]][2]))
         }))
}
doc <- read_docx()
parrafo <- function(texto) doc <<- body_add_par(doc, texto)
seccion <- function(titulo, datos) {
  doc <<- body_add_par(doc, titulo, style = "heading 2")
  if (nrow(datos)) doc <<- body_add_table(doc, datos) else parrafo("Sin registros.")
}
doc <- body_add_par(doc, "Auditoría ROP v2", style = "heading 1")
seccion("Lectura de consultas", conteos(resumen_lectura))
seccion("Consultas por historia clínica", dist_hcl)
seccion("Fechas y conversiones de edad gestacional", conteos(lectura_fechas_eg))
seccion("Consultas por neonato", dist_rn)
seccion("Columnas adicionales sin importar", conteos(columnas_adicionales))
seccion("Comparación de versiones", conteos(colSums(select(diferencias, nuevas, desaparecieron, cambiaron))))
seccion("Correcciones documentales", conteos(c(revisadas = nrow(bitacora), esperadas = 21L)))
seccion("Estados de corrección", conteos(conteo_estados(bitacora$estado)))
seccion("Reclasificaciones verificadas", conteos(conteo_estados(reclasificados$estado)))
seccion("Verificación de identidad y variables fijas", revision_por_tipo)
seccion("Desenlaces y tratamientos", conteos(resumen_rn))
seccion("Flujo de selección", conteos(flujo))
seccion("Faltantes por variable de consulta", faltantes(consultas))
seccion("Faltantes por variable del neonato", faltantes(neonatos))
seccion("Valores binarios no estándar", no_estandar)
seccion("Valores fuera de los rangos plausibles",
        bind_rows(rangos(consultas, "Consulta"), rangos(neonatos, "Neonato")))
print(doc, target = file.path(temporal, "informe_auditoria_v2.docx"))

print(conteos(c(lectura_fechas_eg,
                consultas_no_clasificables = sum(is.na(consultas$rop_consulta)))), n = Inf)
print(conteos(resumen_rn), n = Inf)
print(conteos(flujo), n = Inf)

en_rango <- function(x, inferior, superior) all(is.na(x) | between(x, inferior, superior))
dias_eg <- (consultas$eg - floor(consultas$eg)) * 7
textos_oculares <- c(consultas$rop_od_texto, consultas$rop_oi_texto)
stopifnot(
  !any(c("hcl", "paciente", "fecha_nacimiento", "fn") %in% names(analitica)),
  !anyNA(analitica$id_rn), !anyDuplicated(analitica$id_rn),
  en_rango(consultas$eg, 22, 42), en_rango(analitica$eg, 22, 42),
  !any(!is.na(vacio_na(consultas$eg_semanas_dias)) & is.na(consultas$eg)),
  en_rango(consultas$peso, 400, 4500), en_rango(analitica$peso, 400, 4500),
  all(is.na(dias_eg) | (abs(dias_eg - round(dias_eg)) < 1e-8 & round(dias_eg) %in% 0:6)),
  !any(grepl("PRE[ -]?PLUS|  ", textos_oculares)),
  !any(textos_oculares %in% c("NORMA", "NORML")),
  all(neonatos$rop_tipo1 == (neonatos$tipo1_etrop | neonatos$tipo1_agresiva | neonatos$tipo1_estadio_4_5))
)

saveRDS(consultas, file.path(temporal, "ROP_consultas_maestra.rds"))
saveRDS(neonatos, file.path(temporal, "ROP_neonatos_maestra.rds"))
saveRDS(analitica, file.path(temporal, "ROP_neonatos_analitica.rds"))
guardar_csv(analitica, "ROP_neonatos_analitica.csv")

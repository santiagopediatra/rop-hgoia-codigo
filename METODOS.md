# Métodos y reproducibilidad

## Punto de partida

La versión analítica del 15 de diciembre de 2026 parte de las bases validadas el 3 de diciembre. Contienen 693 consultas de 536 neonatos. El archivo Excel original no se conservó. El repositorio permite examinar el método sin acceder a datos clínicos. Para repetir el análisis se necesitan los insumos institucionales en un entorno autorizado.

## Preparación desde las bases congeladas

Trabaje en una copia privada. Coloque en `auditoria_rop_v2/data_frozen/` los siguientes archivos.

- `ROP_consultas_ANONIMA.rds`, `ROP_consultas_maestra.rds`, `ROP_neonatos_analitica.rds` y `ROP_neonatos_maestra.rds`.
- `originales.md5` con la suma MD5 y el nombre de cada archivo, separados por espacios.
- `correcciones_post.csv` con las columnas id_rn, variable, valor_anterior, valor_nuevo y eg_verificada. Esta última columna debe incorporarse desde la verificación clínica de la edad gestacional en semanas. En la versión pública se trasladaron al archivo privado los identificadores y los valores individuales que el código interno comprobaba directamente.
- `SimKid_fent0.rda` con el objeto fent0 para las comparaciones de peso por semana de gestación.

El paso 00 comprueba la integridad de las bases, aplica dos correcciones de peso y verifica que al revertirlas se recupera cada objeto original. Si ya existe una copia corregida, la verifica. Genera los archivos de control y contrasta 19 recuentos. La función leer_v2 recalcula las variables derivadas del peso al leer los datos.

## Cohorte y análisis

La auditoría agrupa consultas por fecha de nacimiento, historia clínica y nombre normalizado. Si falta la historia usa fecha y nombre. Si falta la fecha o el nombre conserva las consultas por separado. Registra discordancias entre visitas. Clasifica ROP cuando existe al menos una consulta positiva y ausencia de ROP cuando todas son negativas. La definición operativa de gravedad combina los indicadores ETROP, ROP agresiva y estadios 4 o 5. El tratamiento registrado se analiza por separado.

La fecha de referencia es el nacimiento más 28 días. Se incluyen neonatos con fecha de referencia entre el 1 de diciembre de 2019 y el 30 de junio de 2024, edad gestacional menor de 37 semanas y desenlace clasificable. De los 463 elegibles, 48 presentaron ROP documentada, 16 cumplieron la definición de gravedad y 31 tenían tratamiento registrado.

| Paso | Función |
|---|---|
| 04_analisis_final | Compara criterios de tamizaje, calcula intervalos binomiales exactos e intervalos creíbles y evalúa el seguimiento incompleto. |
| 05_analisis_neonatal | Resume las características neonatales, la frecuencia de ROP y la oportunidad del primer examen. |
| 06_sensibilidad_tratados | Calcula la cobertura entre tratados y evalúa los casos sin verificación final. |
| 08_respuesta_revisor | Examina estratos, hallazgos por ojo y percentiles de peso. |
| 09_verificacion_final | Contrasta cohortes, cuantifica datos faltantes y genera las tablas, las figuras y el informe. |

Entre los 415 neonatos sin ROP documentada, 278 tuvieron examen final verificado y 137 quedaron sin verificación. Los análisis de sensibilidad abordan esta incertidumbre. Los recuentos fijos sirven para comprobar la cohorte estudiada y deben revisarse antes de adaptar los scripts a otra población.

## Auditoría histórica del Excel

El script maestro.R ejecuta lectura, limpieza, consolidación neonatal y control de calidad. Requiere tidyverse, readxl, stringi, lubridate, stringdist y officer. Las rutas de las dos versiones de Excel figuran en 01_lectura_auditoria.R. Además utiliza ROP_691_neonatos_base_analitica.rds y, en depuracion/, ubicacion_errores_ROP_corregido.csv y reglas_privadas.rds.

El último archivo es una lista de R con adicionales (dos filas con id_neonato, problema y anotar_en_excel), reclasificados (cinco identificadores), id_eg, eg_inicial, eg_destino, id_peso, peso_comprobacion y peso_inicial. Estos campos permiten aplicar las excepciones verificadas sin exponer casos en el código. R/normalizar.R ofrece una función auxiliar para variantes de NORMAL. La limpieza principal aplica su propia normalización ocular.

El Excel disponible contiene 694 consultas. La ejecución se detiene en la limpieza por una corrección sin correspondencia, otra en conflicto y cinco reclasificaciones en conflicto. Los pasos posteriores de esa ruta no pudieron validarse de extremo a extremo. No sustituya las bases congeladas con estas salidas.

## Verificación del análisis

En R 4.5.0 se regeneraron las cuatro bases corregidas y se comprobó la igualdad de los objetos con las referencias internas. Los 26 CSV principales y los 18 intermedios coincidieron byte por byte. Esta comparación corresponde al análisis desde las bases congeladas. Conserve en privado las bases, los registros, las figuras individuales, los informes y todos los archivos generados.

# Retinopatía del prematuro en el HGOIA

Código R para evaluar la cobertura de criterios de tamizaje y realizar análisis de sensibilidad. La versión del 15 de diciembre de 2026 analiza 463 neonatos elegibles de una cohorte de 536. Las comprobaciones del código corresponden a esa cohorte.

## Reproducción en un entorno autorizado

Se probó con R 4.5.0. Instale las dependencias en R con

```r
install.packages(c("here","dplyr","tidyr","ggplot2","ragg","officer","flextable","zip"))
```

La ejecución comienza después de la depuración y las correcciones individuales. Prepare los siguientes insumos institucionales en el orden y formato de la auditoría original.

- En `auditoria_rop_v2/data_frozen/` coloque `ROP_neonatos_analitica.rds`, `ROP_neonatos_analitica_v20261215.rds`, `ROP_neonatos_maestra_v20261215.rds`, `ROP_consultas_maestra_v20261215.rds` y la referencia `SimKid_fent0.rda`.
- En `auditoria_rop_v2/salidas_v2/` coloque únicamente `Controls.csv` y `Weight_audit.csv` de la auditoría previa. El análisis usa las filas 7 a 15 de la columna actual de Controls para el resumen de cobertura.

Desde la raíz ejecute

```sh
Rscript auditoria_rop_v2/maestro_v2.R
```

Los pasos 04 a 09 generan tablas, figuras y un informe en salidas_v2. Los datos, las correcciones y los resultados individuales quedan fuera del repositorio. Mantenga bajo acceso restringido las salidas, el ZIP generado y los registros de consola porque contienen información individual.

# =============================================================================
# DOCUMENTACIÓN DE CAMPOS - CSVs en output/
# =============================================================================
# Este archivo documenta la estructura de cada CSV generado por la extracción.
# Luego se cargan los datos y se renombran/normalizan columnas para el dashboard.
# =============================================================================

library(readr)
library(dplyr)

DATA_DIR <- "output/"

# =============================================================================
# 1. produccion.csv  (231 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaca
#   - Grupo            : Número de grupo/lote
#   - Estatus          : Estado reproductivo (Preñ, Preñ2, Insem, Vacia, Alta, Matar, Abort)
#   - DIM              : Días en leche (Days In Milk)
#   - Leche_AM         : Producción de leche AM (kg)
#   - Leche_Total      : Producción total 24h (kg)
#   - Leche_Anterior   : Producción anterior 24h (kg)
#   - Variacion        : Variación diaria de producción (kg)
#   - CCS              : Conteo de Células Somáticas

produccion <- read_csv(file.path(DATA_DIR, "produccion.csv"), show_col_types = FALSE)
cat("produccion.csv - Filas:", nrow(produccion), "- Columnas:", ncol(produccion), "\n")
cat("  Campos:", paste(names(produccion), collapse = ", "), "\n\n")

# =============================================================================
# 2. mastitis.csv  (235 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaca
#   - Edad             : Edad del animal (años)
#   - Lact_N           : Número de lactación
#   - Lact_Dias        : Días en lactación
#   - Leche_24h        : Producción de leche 24h (kg)
#   - Dias_Enferma     : Días desde el evento de mastitis (**** = primer registro)
#   - Fecha_Evento     : Fecha del evento de mastitis
#   - Comentario_1     : Ubicación del cuarto afectado (AI, AD, PI, PD, SUBCLINICA)
#   - Comentario_2     : Tratamiento aplicado

mastitis <- read_csv(file.path(DATA_DIR, "mastitis.csv"), show_col_types = FALSE)
cat("mastitis.csv - Filas:", nrow(mastitis), "- Columnas:", ncol(mastitis), "\n")
cat("  Campos:", paste(names(mastitis), collapse = ", "), "\n\n")

# =============================================================================
# 3. ordenio.csv  (411 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaca
#   - Grupo            : Número de grupo/lote
#   - Fecha_Sig_Rev    : Fecha del siguiente evento/revisión
#   - Evento           : Tipo de evento (VACUNA, PREPARTO, PARTO, SECADO, AVF BOVIS PREPA, AVF 1°INSEM VQ, AVF HIPRABO 12M)
#   - Comentario       : Comentario adicional

ordenio <- read_csv(file.path(DATA_DIR, "ordenio.csv"), show_col_types = FALSE)
cat("ordenio.csv - Filas:", nrow(ordenio), "- Columnas:", ncol(ordenio), "\n")
cat("  Campos:", paste(names(ordenio), collapse = ", "), "\n\n")

# =============================================================================
# 4. inseminadas.csv  (48 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaca
#   - Localidad        : Grupo/lote de la vaca
#   - Lact_N           : Número de lactación
#   - Fecha_Parto      : Fecha del último parto
#   - Estatus          : Estado (Insem)
#   - Fecha_Insem      : Fecha de inseminación
#   - Toro             : Nombre del toro usado
#   - Cant_Insem       : Cantidad de inseminaciones
#   - Dias_Insem       : Días desde la inseminación
#   - Dias_Abiertos    : Días abiertos
#   - Prod_Promedio    : Producción promedio (kg)

inseminadas <- read_csv(file.path(DATA_DIR, "inseminadas.csv"), show_col_types = FALSE)
cat("inseminadas.csv - Filas:", nrow(inseminadas), "- Columnas:", ncol(inseminadas), "\n")
cat("  Campos:", paste(names(inseminadas), collapse = ", "), "\n\n")

# =============================================================================
# 5. prenez.csv  (51 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaca
#   - Estatus          : Estado (Insem, Matar)
#   - Grupo            : Número de grupo/lote
#   - Lact_N           : Número de lactación
#   - Dias_Lact        : Días en lactación
#   - Servicios        : Número de servicios/inseminaciones
#   - Fecha_Ult_Insem  : Fecha de última inseminación
#   - Dias_Ult_Insem   : Días desde última inseminación
#   - IEP              : Intervalo Entre Partos estimado

prenez <- read_csv(file.path(DATA_DIR, "prenez.csv"), show_col_types = FALSE)
cat("prenez.csv - Filas:", nrow(prenez), "- Columnas:", ncol(prenez), "\n")
cat("  Campos:", paste(names(prenez), collapse = ", "), "\n\n")

# =============================================================================
# 6. preniez_vacas.csv  (51 registros) — Duplicado de prenez.csv
# =============================================================================
# Campos: (idénticos a prenez.csv)
#   - ID_Vaca, Estatus, Grupo, Lact_N, Dias_Lact, Servicios,
#     Fecha_Ult_Insem, Dias_Ult_Insem, IEP

preniez_vacas <- read_csv(file.path(DATA_DIR, "preniez_vacas.csv"), show_col_types = FALSE)
cat("preniez_vacas.csv - Filas:", nrow(preniez_vacas), "- Columnas:", ncol(preniez_vacas), "\n")
cat("  Campos:", paste(names(preniez_vacas), collapse = ", "), "\n\n")

# =============================================================================
# 7. vacas_gestantes.csv  (77 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaca
#   - Localidad        : Grupo/lote
#   - Lact_N           : Número de lactación
#   - Fecha_Parto_Ant  : Fecha del parto anterior
#   - DIM              : Días en leche
#   - Estatus          : Estado (Preñ, Preñ2, Prepa, Seca)
#   - Dias_Gestacion   : Días de gestación
#   - Servicios        : Número de servicios
#   - Dias_Abiertos    : Días abiertos
#   - Prod_Promedio    : Producción promedio (kg)

gestantes <- read_csv(file.path(DATA_DIR, "vacas_gestantes.csv"), show_col_types = FALSE)
cat("vacas_gestantes.csv - Filas:", nrow(gestantes), "- Columnas:", ncol(gestantes), "\n")
cat("  Campos:", paste(names(gestantes), collapse = ", "), "\n\n")

# =============================================================================
# 8. vacas_para_secar.csv  (96 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaca
#   - Grupo            : Número de grupo/lote
#   - Estatus          : Estado reproductivo (Preñ, Preñ2, Insem)
#   - DIM              : Días en leche
#   - Dias_al_Secado   : Días faltantes para secado (negativos = ya pasó la fecha)
#   - Dias_al_Parto    : Días faltantes para el parto
#   - Prod_Actual      : Producción actual (kg)
#   - Fecha_Secado_Rec : Fecha recomendada de secado
#   - Fecha_Parto_Est  : Fecha estimada de parto

para_secar <- read_csv(file.path(DATA_DIR, "vacas_para_secar.csv"), show_col_types = FALSE)
cat("vacas_para_secar.csv - Filas:", nrow(para_secar), "- Columnas:", ncol(para_secar), "\n")
cat("  Campos:", paste(names(para_secar), collapse = ", "), "\n\n")

# =============================================================================
# 9. vacas_problema.csv  (18 registros)
# =============================================================================
# Campos:
#   - ID_Vaca            : Identificador de la vaca
#   - Estatus            : Estado (Insem, Matar, Abort)
#   - Grupo              : Número de grupo/lote
#   - DIM                : Días en leche
#   - Fecha_Ult_Parto    : Fecha del último parto
#   - Comentarios        : Comentarios/diagnóstico
#   - Prod_24h           : Producción 24h (kg)
#   - Nro_Inseminaciones : Número de inseminaciones realizadas
#   - Fecha_Ult_Insem    : Fecha de última inseminación

problema <- read_csv(file.path(DATA_DIR, "vacas_problema.csv"), show_col_types = FALSE)
cat("vacas_problema.csv - Filas:", nrow(problema), "- Columnas:", ncol(problema), "\n")
cat("  Campos:", paste(names(problema), collapse = ", "), "\n\n")

# =============================================================================
# 10. vacas_secas.csv  (17 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaca
#   - Grupo            : Número de grupo/lote
#   - Estatus          : Estado (Prepa, Seca)
#   - Fecha_Secado     : Fecha en que se secó la vaca
#   - Dias_Seca        : Días desde el secado
#   - Lact_N           : Número de lactación anterior
#   - Dias_Lact_Ant    : Días en lactación anterior
#   - Fecha_Ult_Insem  : Fecha de última inseminación
#   - Toro             : Nombre del toro usado
#   - Fecha_Parto_Est  : Fecha estimada de parto
#   - Intervalo_Parto  : Intervalo entre partos (días)

secas <- read_csv(file.path(DATA_DIR, "vacas_secas.csv"), show_col_types = FALSE)
cat("vacas_secas.csv - Filas:", nrow(secas), "- Columnas:", ncol(secas), "\n")
cat("  Campos:", paste(names(secas), collapse = ", "), "\n\n")

# =============================================================================
# 11. proximas_parto.csv  (26 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaca
#   - Grupo            : Número de grupo/lote
#   - Nombre           : Nombre de la vaca
#   - Lact_N           : Número de lactación
#   - DIM              : Días en leche
#   - Fecha_Parto_Est  : Fecha estimada de parto
#   - Dias_Faltan      : Días faltantes (negativos = ya pasó)
#   - Estatus          : Estado (Preñ, Preñ2)

prox_parto <- read_csv(file.path(DATA_DIR, "proximas_parto.csv"), show_col_types = FALSE)
cat("proximas_parto.csv - Filas:", nrow(prox_parto), "- Columnas:", ncol(prox_parto), "\n")
cat("  Campos:", paste(names(prox_parto), collapse = ", "), "\n\n")

# =============================================================================
# 12. vaquillas_general.csv  (32 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaquilla
#   - Grupo            : Número de grupo/lote
#   - Fecha_Nac        : Fecha de nacimiento
#   - Edad_Meses       : Edad en meses
#   - Categoria        : Categoría (Tern = ternera)
#   - Toro_Padre       : Padre (toro) y madre

vaquillas <- read_csv(file.path(DATA_DIR, "vaquillas_general.csv"), show_col_types = FALSE)
cat("vaquillas_general.csv - Filas:", nrow(vaquillas), "- Columnas:", ncol(vaquillas), "\n")
cat("  Campos:", paste(names(vaquillas), collapse = ", "), "\n\n")

# =============================================================================
# 13. vaquillas_parto.csv  (18 registros)
# =============================================================================
# Campos:
#   - ID_Vaca          : Identificador de la vaquilla
#   - Grupo            : Número de grupo/lote
#   - Nombre           : Nombre de la vaquilla
#   - Estatus          : Estado (Preñ)
#   - Edad_1ra_Ins     : Edad a la primera inseminación (meses)
#   - Fecha_Insem      : Fecha de inseminación
#   - Toro             : Nombre del toro usado
#   - Fecha_Parto_Est  : Fecha estimada de parto
#   - Dias_Faltan      : Días faltantes para el parto
#   - Edad_Est_Parto   : Edad estimada al parto (meses)

vaq_parto <- read_csv(file.path(DATA_DIR, "vaquillas_parto.csv"), show_col_types = FALSE)
cat("vaquillas_parto.csv - Filas:", nrow(vaq_parto), "- Columnas:", ncol(vaq_parto), "\n")
cat("  Campos:", paste(names(vaq_parto), collapse = ", "), "\n\n")

# =============================================================================
# 14. vaquillas_preniez.csv  (30 registros)
# =============================================================================
# Campos:
#   - ID_Vaca            : Identificador de la vaquilla
#   - Reg                : Registro (igual a ID_Vaca)
#   - Estatus            : Estado (Insem)
#   - Grupo              : Número de grupo/lote
#   - Edad_1ra_Ins       : Edad a la primera inseminación (meses)
#   - Nro_Inseminaciones : Número de inseminaciones
#   - Fecha_Ult_Insem    : Fecha de última inseminación
#   - Dias_desde_Insem   : Días desde la última inseminación
#   - Edad_Meses_Act     : Edad actual en meses

vaq_preniez <- read_csv(file.path(DATA_DIR, "vaquillas_preniez.csv"), show_col_types = FALSE)
cat("vaquillas_preniez.csv - Filas:", nrow(vaq_preniez), "- Columnas:", ncol(vaq_preniez), "\n")
cat("  Campos:", paste(names(vaq_preniez), collapse = ", "), "\n\n")

# =============================================================================
# RESUMEN GENERAL
# =============================================================================
cat("============================================\n")
cat("RESUMEN DE ARCHIVOS CSV\n")
cat("============================================\n")
cat(sprintf("%-25s %5s filas x %2s cols\n", "produccion.csv",       nrow(produccion),     ncol(produccion)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "mastitis.csv",         nrow(mastitis),       ncol(mastitis)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "ordenio.csv",          nrow(ordenio),        ncol(ordenio)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "inseminadas.csv",      nrow(inseminadas),    ncol(inseminadas)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "prenez.csv",           nrow(prenez),         ncol(prenez)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "preniez_vacas.csv",    nrow(preniez_vacas),  ncol(preniez_vacas)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "vacas_gestantes.csv",  nrow(gestantes),      ncol(gestantes)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "vacas_para_secar.csv", nrow(para_secar),     ncol(para_secar)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "vacas_problema.csv",   nrow(problema),       ncol(problema)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "vacas_secas.csv",      nrow(secas),          ncol(secas)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "proximas_parto.csv",   nrow(prox_parto),     ncol(prox_parto)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "vaquillas_general.csv",nrow(vaquillas),      ncol(vaquillas)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "vaquillas_parto.csv",  nrow(vaq_parto),      ncol(vaq_parto)))
cat(sprintf("%-25s %5s filas x %2s cols\n", "vaquillas_preniez.csv",nrow(vaq_preniez),    ncol(vaq_preniez)))


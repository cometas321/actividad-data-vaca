# =============================================================================
# PIPELINE: Procesamiento de Reportes Ganaderos (DairyPlan) desde PDF
# =============================================================================
# Salida: UN solo CSV con todos los registros de todos los PDFs y todas
#         las páginas/hojas. Cada fila = un registro tal como aparece en el PDF.
# =============================================================================
# Librerías requeridas:
#   install.packages(c("pdftools", "stringr", "dplyr", "tidyr", "purrr",
#                      "readr", "tibble", "lubridate"))
# =============================================================================

library(pdftools)
library(stringr)
library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(tibble)
library(lubridate)

# =============================================================================
# CONFIGURACIÓN GLOBAL
# =============================================================================

CONFIG <- list(
  # Carpeta con los PDFs de entrada
  input_dir  = "Input/",
  # CSV de salida: queda en la misma carpeta de entrada
  output_csv = "Input/reporte_ganadero_completo.csv",
  # Columna clave
  key_col    = "nro_vaca",
  encoding   = "UTF-8",
  verbose    = TRUE
)

# =============================================================================
# MÓDULO 1: LECTURA DE PDFs
# =============================================================================

#' Lee TODAS las páginas de TODOS los PDFs en una carpeta.
#' Retorna un tibble largo: ruta_pdf | nombre_pdf | nro_pagina | texto_pagina
leer_pdfs <- function(dir = CONFIG$input_dir) {
  archivos <- list.files(dir,
    pattern = "\\.pdf$", full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(archivos) == 0) {
    stop(sprintf("No se encontraron PDFs en: %s", dir))
  }

  if (CONFIG$verbose) {
    message(sprintf("[1/4] Leyendo %d archivo(s) PDF...", length(archivos)))
  }

  map_dfr(archivos, function(ruta) {
    paginas <- tryCatch(
      pdftools::pdf_text(ruta),
      error = function(e) {
        warning(sprintf("Error leyendo %s: %s", basename(ruta), e$message))
        return(character(0))
      }
    )
    if (length(paginas) == 0) {
      return(tibble())
    }

    tibble(
      ruta_pdf     = ruta,
      nombre_pdf   = tools::file_path_sans_ext(basename(ruta)),
      nro_pagina   = seq_along(paginas),
      texto_pagina = paginas
    )
  })
}

# =============================================================================
# MÓDULO 2: DETECCIÓN DE SECCIONES
# =============================================================================

SECCIONES_PATRONES <- list(
  MASTITIS      = "(?i)vacas?\\s+a\\s+secar",
  ORDEÑO  = "(?i)vacas?\\s+inseminadas?",
  PRODUCCIÓN_DE_LECHE           = "(?i)mastitis",
  TEST_DE_PREÑEZ_VACAS             = "(?i)partos?|(?i)próximos?\\s+partos?",
           = "(?i)producción|(?i)produccion",
  tratamientos       = "(?i)tratamientos?|(?i)medicamentos?",
  revision_reproduct = "(?i)revisión\\s+reproductiva|(?i)revision\\s+reproductiva",
  vacas_enfermas     = "(?i)vacas?\\s+enfermas?|(?i)enfermedades?",
  destete            = "(?i)destete",
  terneras           = "(?i)terneras?",
  resumen_rodeo      = "(?i)resumen\\s+(?:del\\s+)?rodeo|(?i)totales?"
)

#' Asigna una sección a cada línea de texto de una página.
#' Devuelve tibble con columnas: linea | seccion
detectar_secciones <- function(texto) {
  lineas <- str_split(texto, "\n")[[1]]
  lineas <- str_trim(lineas)

  seccion_actual <- "sin_seccion"
  secciones <- character(length(lineas))

  for (i in seq_along(lineas)) {
    for (nom in names(SECCIONES_PATRONES)) {
      if (str_detect(lineas[i], SECCIONES_PATRONES[[nom]])) {
        seccion_actual <- nom
        break
      }
    }
    secciones[i] <- seccion_actual
  }

  tibble(linea = lineas, seccion = secciones) %>%
    filter(nchar(linea) > 0, seccion != "sin_seccion")
}

# =============================================================================
# MÓDULO 3: PARSEO POR SECCIÓN
# =============================================================================

extraer_nro_vaca <- function(linea) {
  patrones <- c(
    "(?i)(?:n[°º]?|nro\\.?|vaca|id)\\s*[:\\-]?\\s*(\\d{2,6})",
    "^(\\d{3,6})\\b"
  )
  for (p in patrones) {
    m <- str_match(linea, p)
    if (!is.na(m[1, 2])) {
      return(m[1, 2])
    }
  }
  NA_character_
}

# --- Parsers específicos ------------------------------------------------------

parsear_vacas_a_secar <- function(lineas) {
  map_dfr(lineas, function(l) {
    m <- str_match(
      l,
      "(\\d{3,6})\\s+(\\d{2}/\\d{2}/\\d{4})\\s+([\\d\\.]+)\\s+([\\d\\.]+)"
    )
    if (is.na(m[1, 1])) {
      return(tibble())
    }
    tibble(
      nro_vaca = m[1, 2],
      secar_fecha = dmy(m[1, 3]),
      secar_prod_act = as.numeric(m[1, 4]),
      secar_prod_ant = as.numeric(m[1, 5])
    )
  })
}

parsear_vacas_inseminadas <- function(lineas) {
  map_dfr(lineas, function(l) {
    m <- str_match(
      l,
      "(\\d{3,6})\\s+(\\d{2}/\\d{2}/\\d{4})\\s+(\\w+)\\s+(\\d+)"
    )
    if (is.na(m[1, 1])) {
      return(tibble())
    }
    tibble(
      nro_vaca = m[1, 2],
      insem_fecha = dmy(m[1, 3]),
      insem_toro = m[1, 4],
      insem_dias_abiertos = as.integer(m[1, 5])
    )
  })
}

parsear_mastitis <- function(lineas) {
  map_dfr(lineas, function(l) {
    m <- str_match(
      l,
      "(\\d{3,6})\\s+(\\d{2}/\\d{2}/\\d{4})\\s+(\\w+)\\s+([\\d\\.]+)"
    )
    if (is.na(m[1, 1])) {
      return(tibble())
    }
    tibble(
      nro_vaca = m[1, 2],
      mastitis_fecha = dmy(m[1, 3]),
      mastitis_cuartel = m[1, 4],
      mastitis_ccs = as.numeric(m[1, 5])
    )
  })
}

#' Parser genérico para secciones sin parser específico
parsear_generica <- function(lineas, prefijo) {
  registros <- list()
  reg_actual <- list()
  vaca_actual <- NA_character_

  for (l in lineas) {
    nro <- extraer_nro_vaca(l)
    if (!is.na(nro)) {
      if (!is.na(vaca_actual) && length(reg_actual) > 0) {
        reg_actual[[CONFIG$key_col]] <- vaca_actual
        registros[[length(registros) + 1]] <- reg_actual
      }
      vaca_actual <- nro
      reg_actual <- list()
    }
    m <- str_match(
      l,
      "^([A-Za-záéíóúÁÉÍÓÚñÑ][\\w\\s\\.]+?)\\s*[:\\-]\\s*(.+)$"
    )
    if (!is.na(m[1, 1])) {
      clave <- paste0(
        prefijo, "_",
        str_to_lower(str_replace_all(str_trim(m[1, 2]), "\\s+", "_"))
      )
      reg_actual[[clave]] <- str_trim(m[1, 3])
    }
  }

  # Guarda último registro
  if (!is.na(vaca_actual) && length(reg_actual) > 0) {
    reg_actual[[CONFIG$key_col]] <- vaca_actual
    registros[[length(registros) + 1]] <- reg_actual
  }

  if (length(registros) == 0) {
    return(tibble())
  }
  bind_rows(map(registros, as_tibble_row, .name_repair = "unique"))
}

#' Despacha al parser correcto según la sección
parsear_seccion <- function(nombre_sec, lineas) {
  tryCatch(
    switch(nombre_sec,
      vacas_a_secar = parsear_vacas_a_secar(lineas),
      vacas_inseminadas = parsear_vacas_inseminadas(lineas),
      mastitis = parsear_mastitis(lineas),
      parsear_generica(lineas, prefijo = nombre_sec)
    ),
    error = function(e) {
      warning(sprintf("Error en sección '%s': %s", nombre_sec, e$message))
      tibble()
    }
  )
}

# =============================================================================
# MÓDULO 4: PROCESAR UNA PÁGINA
# =============================================================================

#' Extrae todos los registros de UNA página de UN pdf.
#' Devuelve tibble con columnas de trazabilidad + datos de la sección.
procesar_pagina <- function(nombre_pdf, nro_pagina, texto) {
  lineas_sec <- detectar_secciones(texto)
  if (nrow(lineas_sec) == 0) {
    return(tibble())
  }

  secciones_unicas <- unique(lineas_sec$seccion)

  map_dfr(secciones_unicas, function(sec) {
    lineas <- lineas_sec$linea[lineas_sec$seccion == sec]
    df <- parsear_seccion(sec, lineas)
    if (nrow(df) == 0) {
      return(tibble())
    }

    # Columnas de trazabilidad al frente
    mutate(df,
      pdf_origen = nombre_pdf,
      pagina     = nro_pagina,
      seccion    = sec,
      .before    = everything()
    )
  })
}

# =============================================================================
# PIPELINE PRINCIPAL
# =============================================================================

ejecutar_pipeline <- function() {
  message("============================================================")
  message("  PIPELINE: Todos los PDFs + Todas las páginas → 1 CSV")
  message("============================================================")

  # PASO 1: Leer todos los PDFs página a página
  paginas_df <- leer_pdfs(CONFIG$input_dir)

  n_pdfs <- length(unique(paginas_df$nombre_pdf))
  n_paginas <- nrow(paginas_df)
  message(sprintf(
    "[2/4] Procesando %d páginas de %d PDF(s)...",
    n_paginas, n_pdfs
  ))

  # PASO 2: Parsear CADA página de CADA pdf
  registros_todos <- pmap_dfr(
    list(
      paginas_df$nombre_pdf,
      paginas_df$nro_pagina,
      paginas_df$texto_pagina
    ),
    function(nombre, pagina, texto) {
      if (CONFIG$verbose) {
        message(sprintf("  [%s] pág. %d", nombre, pagina))
      }
      procesar_pagina(nombre, pagina, texto)
    }
  )

  if (nrow(registros_todos) == 0) {
    stop("No se extrajo ningún registro. Revisa patrones y formato del PDF.")
  }

  # PASO 3: Exportar CSV único en la carpeta de entrada
  message(sprintf("[3/4] Exportando → %s", CONFIG$output_csv))
  write_csv(registros_todos, CONFIG$output_csv, na = "")

  message("============================================================")
  message(sprintf(
    "  ✅ %d registros × %d columnas exportados.",
    nrow(registros_todos), ncol(registros_todos)
  ))
  message(sprintf("  Archivo: %s", CONFIG$output_csv))
  message("============================================================")

  invisible(registros_todos)
}

# =============================================================================
# UTILIDADES DE DIAGNÓSTICO
# =============================================================================

#' Muestra qué secciones se detectaron en cada página de un PDF
diagnosticar_pdf <- function(ruta_pdf) {
  paginas <- pdftools::pdf_text(ruta_pdf)
  cat(sprintf("PDF: %s  (%d páginas)\n", basename(ruta_pdf), length(paginas)))
  for (i in seq_along(paginas)) {
    secs <- unique(detectar_secciones(paginas[i])$seccion)
    cat(sprintf(
      "  Pág %d → %s\n", i,
      if (length(secs) == 0) {
        "(sin secciones detectadas)"
      } else {
        paste(secs, collapse = ", ")
      }
    ))
  }
}

#' Muestra las primeras N líneas de una sección (de todas las páginas)
explorar_seccion <- function(ruta_pdf, nombre_seccion, n = 20) {
  paginas <- pdftools::pdf_text(ruta_pdf)
  todas <- map_dfr(paginas, detectar_secciones)
  lineas <- todas$linea[todas$seccion == nombre_seccion]
  if (length(lineas) == 0) {
    cat(
      "Sección no encontrada. Disponibles:",
      paste(unique(todas$seccion), collapse = ", "), "\n"
    )
    return(invisible(NULL))
  }
  cat(sprintf("=== Primeras %d líneas de [%s] ===\n", n, nombre_seccion))
  cat(head(lineas, n), sep = "\n")
}

# =============================================================================
# EJECUCIÓN
# =============================================================================
resultado <- ejecutar_pipeline()

# Diagnóstico de un PDF específico:
# diagnosticar_pdf("Input/reporte_enero.pdf")
# explorar_seccion("Input/reporte_enero.pdf", "vacas_inseminadas")

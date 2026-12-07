library(tidyverse)
library(haven)
library(here)

# 1. Función para importar módulos .DTA a nivel nacional
importar_modulo_dta <- function(carpeta_anio, patron_archivo) {
  
  ruta <- here(carpeta_anio)
  archivos <- list.files(
    path = ruta,
    pattern = paste0(".*", patron_archivo, ".*\\.dta$"),
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (length(archivos) == 0) {
    stop(paste("No se encontraron archivos .dta en", carpeta_anio, "con patrón:", patron_archivo))
  }
  
  message(paste("Procesando", length(archivos), "archivos .dta de", carpeta_anio, "-", patron_archivo))
  
  lista_df <- lapply(archivos, function(f) {
    df <- read_dta(f)
    colnames(df) <- tolower(colnames(df))
    
    # Seleccionamos solo las columnas necesarias para ahorrar RAM
    cols_necesarias <- intersect(
      colnames(df),
      c("directorio", "secuencia_p", "orden", "mes", "dpto", "area", "clase",
        "fex_c18", "fex_c", "p6040", "p6090", "p6920", "p6430", "p3069", "inglabo")
    )
    
    df %>%
      select(all_of(cols_necesarias)) %>%
      mutate(across(any_of(c("directorio", "secuencia_p", "orden", "dpto", "area")), as.character)) %>%
      # 'mes' se normaliza a entero para que "1" y "01" no queden como meses distintos
      # (afectaba la llave del join y el conteo n_meses usado para reescalar fex).
      mutate(across(any_of("mes"), ~ as.integer(as.character(.x))))
  })
  
  bind_rows(lista_df)
}

# 2. Función para unir módulos y filtrar Asalariados Formales del Sector Privado
preparar_base_anio <- function(carpeta_anio, smmlv_valor) {
  
  carac <- importar_modulo_dta(carpeta_anio, "Caracter")
  ocup  <- importar_modulo_dta(carpeta_anio, "Ocupados")
  
  base <- ocup %>%
    left_join(
      carac %>% select(directorio, secuencia_p, orden, any_of(c("mes", "area", "dpto", "p6090"))),
      by = c("directorio", "secuencia_p", "orden", "mes"),
      suffix = c("", ".carac")
    )
  
  # Resolver posibles variaciones de nombres entre meses
  if (!"fex_c18" %in% colnames(base) && "fex_c" %in% colnames(base)) base$fex_c18 <- base$fex_c
  if (!"area" %in% colnames(base) && "area.carac" %in% colnames(base)) base$area <- base$area.carac
  if (!"p6090" %in% colnames(base) && "p6090.carac" %in% colnames(base)) base$p6090 <- base$p6090.carac
  
  n_meses <- n_distinct(base$mes)
  message(paste("Meses detectados en", carpeta_anio, ":", n_meses))
  
  base_formal <- base %>%
    mutate(
      fex = as.numeric(fex_c18) / n_meses,
      area_clean = str_pad(str_extract(as.character(area), "\\d+"), 2, pad = "0"),
      es_cartagena = ifelse(!is.na(area_clean) & area_clean == "13", 1, 0),
      
      # Asalariado formal del sector privado
      asalariado_priv = ifelse(as.numeric(p6430) == 1, 1, 0),
      # NOTA v2: p6090 == 1 incluye afiliados cotizantes y beneficiarios. Para exigir cotización
      # contributiva puede añadirse p6100 == 1 (régimen contributivo) si está en la base.
      cotiza_salud    = ifelse(as.numeric(p6090) == 1, 1, 0),
      cotiza_pension  = ifelse(as.numeric(p6920) == 1, 1, 0),
      # NOTA v2: inglabo = ingreso laboral total (incluye segunda actividad e imputaciones DANE).
      # Prueba de robustez sugerida: usar p6500 (salario del empleo principal), base real de los aportes.
      salario_mensual = as.numeric(inglabo),
      w               = salario_mensual / smmlv_valor
    ) %>%
    filter(
      !is.na(fex),
      asalariado_priv == 1,
      cotiza_salud == 1,
      cotiza_pension == 1,
      !is.na(w),
      w > 0
    )
  
  return(base_formal)
}

# 3. Ejecutar para 2025 y 2026
res25 <- preparar_base_anio("Data_2025", 1423500)
res26 <- preparar_base_anio("Data_2026", 1750905)

# 4. Validación de población expandida
cat("Asalariados formales privados 2025 (Nacional):", format(round(sum(res25$fex)), big.mark = ","), "\n")
cat("Asalariados formales privados 2025 (Cartagena):", format(round(sum(res25$fex[res25$es_cartagena == 1])), big.mark = ","), "\n")
cat("Asalariados formales privados 2026 (Nacional):", format(round(sum(res26$fex)), big.mark = ","), "\n")
cat("Asalariados formales privados 2026 (Cartagena):", format(round(sum(res26$fex[res26$es_cartagena == 1])), big.mark = ","), "\n")

dir.create(here("output_temp"), showWarnings = FALSE)
saveRDS(res25, here("output_temp", "res25_formales.rds"))
saveRDS(res26, here("output_temp", "res26_formales.rds"))
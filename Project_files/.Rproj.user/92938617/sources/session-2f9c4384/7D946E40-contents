#############################################################
# FUNCIÓN: limpieza del corpus específica para el lematizado
# Autor: Juan Pablo Quintana
# Descripción:
#   Limpia textos con errores de OCR pero mantiene los saltos
#   de línea (colapsando múltiples en uno solo). Elimina ruido
#   y conserva números conceptuales como "Norma 3", "Creencia 1", etc.
#############################################################

library(tidyverse)
library(stringr)
library(here)

limpiar_texto_ocr <- function(carpeta_entrada = here("data", "raw"),   # 📂 Carpeta por defecto: data/raw
                              carpeta_salida  = here("data", "clean_ocr")) {
  
  # Crear carpeta de salida si no existe
  dir.create(carpeta_salida, recursive = TRUE, showWarnings = FALSE)
  
  # Listar todos los archivos .txt en la carpeta de entrada
  archivos <- list.files(carpeta_entrada, pattern = "\\.txt$", full.names = TRUE)
  
  resultados <- map_df(archivos, function(ruta) {
    # Leer líneas preservando saltos
    lineas <- read_lines(ruta)
    
    # Eliminar líneas vacías consecutivas (colapsar saltos múltiples)
    lineas <- lineas[lineas != ""]            # eliminar líneas completamente vacías
    lineas <- str_replace_all(lineas, "[ ]{2,}", " ")  # eliminar espacios múltiples
    
    # Limpieza línea por línea
    lineas_limpias <- map_chr(lineas, function(l) {
      l %>%
        str_replace_all("\\r", " ") %>%
        # Eliminar números aislados (paginación)
        str_replace_all("(?<![A-Za-zÁÉÍÓÚáéíóú])\\b\\d+\\b(?![\\.)\\]])", " ") %>%
        
        # ==========================================================
      # 🔹 CONSERVAR CONCEPTOS NUMERADOS (Norma 3, Creencia 1, Razón 2, etc.)
      # 👉 AQUÍ puedes agregar más palabras si lo necesitas
      # Ejemplo: agregar "principio" o "idea"
      # ==========================================================
      {
        conceptos_numerados <- c("Norma", "Cap[ií]tulo", "Art[ií]culo", 
                                 "Secci[oó]n", "Ley", "Creencia", "Raz[oó]n", 
                                 "Principio", "Idea")
        
        patron_conceptos <- paste0("(", paste(conceptos_numerados, collapse = "|"), ")\\s+(\\d+)")
        
        str_replace_all(., paste0("(?i)", patron_conceptos), "\\1 \\2")
      } %>%
        
        # Conservar enumeraciones "2.)" o "3)"
        str_replace_all(" (?=\\d+[\\.)\\]])", "") %>%
        # Eliminar notas al pie "confunden.1"
        str_replace_all("(?<=[[:punct:]])\\d+", "") %>%
        # Limpiar caracteres invisibles o símbolos de OCR
        str_replace_all("[[:cntrl:]]", " ") %>%
        str_replace_all("—|–|•|□", " ") %>%
        str_replace_all(" +", " ") %>%
        str_squish()
    })
    
    # Guardar cada archivo limpio con saltos reales
    nombre_archivo <- basename(ruta)
    ruta_salida <- file.path(carpeta_salida, nombre_archivo)
    write_lines(lineas_limpias, ruta_salida)
    
    tibble(obra = nombre_archivo, lineas = length(lineas_limpias))
  })
  
  message("✅ Limpieza completada. Archivos procesados desde: ", carpeta_entrada,
          "\n📁 Archivos guardados en: ", carpeta_salida)
  
  return(resultados)
}

# ------------------------------------------------------------
# ✅ EJEMPLO DE USO
# (ya no es necesario pasar rutas manualmente)
# ------------------------------------------------------------
resultados <- limpiar_texto_ocr()

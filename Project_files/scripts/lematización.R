#############################################################
# ESTUDIO DE LECTURA DISTANTE — VERSIÓN LEMATIZADA
# Autor: Juan Pablo Quintana
# Propósito:
#   Procesar corpus filosófico con lematización (nivel conceptual)
#   Incluye agrupación especial de tokens bajo lemas hipotéticos.
# Dependencias: tidyverse, udpipe, here, ggplot2, tidytext
#############################################################

library(tidyverse)
library(tidytext)
library(stringr)
library(here)
library(udpipe)
library(ggplot2)

#------------------------------------------------------------
# 1. Definir rutas
#------------------------------------------------------------
ruta_textos <- here("data", "clean_ocr")
ruta_stopwords <- here("data", "stopwords_personalizadas.txt")
ruta_intermedios <- here("data", "intermediate")
ruta_csv <- here("outputs", "csv")
ruta_plots <- here("outputs", "plots")

dir.create(ruta_intermedios, showWarnings = FALSE, recursive = TRUE)
dir.create(ruta_csv, showWarnings = FALSE, recursive = TRUE)
dir.create(ruta_plots, showWarnings = FALSE, recursive = TRUE)

#------------------------------------------------------------
# 2. Anotación con UDPipe
#------------------------------------------------------------
modelo_udpipe <- udpipe_load_model(udpipe_download_model(language = "spanish")$file_model)
textos_originales <- list.files(ruta_textos, pattern = "\\.txt$", full.names = TRUE) %>%
  map_df(~ tibble(obra = basename(.x), texto = read_file(.x)))

anotado <- udpipe_annotate(modelo_udpipe, x = textos_originales$texto, doc_id = textos_originales$obra)
anotado_df <- as_tibble(anotado)

#------------------------------------------------------------
# 3. Corrección de lemas y asignación de hipótesis
#------------------------------------------------------------
anotado_df <- anotado_df %>%
  mutate(
    # --- Casos "ser" ---
    lemma = case_when(
      token == "serfan" ~ "ser_v",
      token == "serían" ~ "ser_v",
      lemma %in% c("Ser") ~ "ser_v",
      lemma == "ser" & token != "ser" ~ "ser_v",
      token == "ser" ~ "ser_c",
      TRUE ~ lemma
    ),
    
    # --- Casos "poder" ---
    lemma = case_when(
      lemma %in% c("podrer", "podrar", "Podrar", "podrán", "podr", "podido", "podiar", "poir") ~ "poder_v",
      lemma %in% c("poder", "Poder") & token %in% c("poder", "Poder") ~ "poder_c",
      lemma == "poder" & token != "poder" ~ "poder_v",
      lemma == "poder." ~ "poder_c",
      TRUE ~ lemma
    ),
    
    # --- Casos hipotéticos personalizados ---
    lemma = case_when(
      token %in% c("p","'p","pn","P","p.","P.","p1","p2","p3","p;","p?","p”","“p”","“p") ~ "cr_hipotética",
      token %in% c("q","'q","Q","q1","q2","q3","qn") ~ "cr_hipotética",
      token %in% c("r","R.","r1") ~ "cr_hipotética",
      token %in% c("s","'s") ~ "cr_hipotética",
      token %in% c("D") ~ "cr_hipotética",
      token %in% c("t","t1","t2") ~ "cr_hipotética",
      token %in% c("S","S's","S.","S;","S?") ~ "s_hipotético",
      token %in% c("T","T.") ~ "s_hipotético",
      token %in% c("A","B","C") ~ "s_hipotético",
      TRUE ~ lemma
    )
  )

#------------------------------------------------------------
# 4. Corrección adicional de lemas
#------------------------------------------------------------
correcciones <- c(
  "indígeno" = "indígena",
  "indio" = "indígena",
  "Otro" = "otro",
  "atmar" = "atman",
  "Atman" = "atman"
)

anotado_df <- anotado_df %>%
  mutate(lemma = recode(lemma, !!!correcciones))

#------------------------------------------------------------
# 5. Filtrar stopwords y calcular frecuencias
#------------------------------------------------------------
stopwords_personalizadas <- readLines(ruta_stopwords, encoding = "UTF-8") %>%
  str_trim() %>%
  discard(~ .x == "")

tokens_lematizados <- anotado_df %>%
  select(doc_id, lemma) %>%
  rename(obra = doc_id, palabra = lemma) %>%
  filter(!is.na(palabra)) %>%
  filter(!palabra %in% stopwords_personalizadas) %>%
  filter(str_detect(palabra, "[[:alpha:]áéíóúñÁÉÍÓÚÑ]"))

frecuencias_lematizadas <- tokens_lematizados %>%
  count(obra, palabra, name = "frecuencia_absoluta") %>%
  group_by(obra) %>%
  mutate(total_palabras = sum(frecuencia_absoluta),
         frecuencia_relativa = frecuencia_absoluta / total_palabras) %>%
  ungroup() %>%
  arrange(obra, desc(frecuencia_relativa))

#############################################################
# FUNCIONES AUXILIARES PARA AJUSTAR FRECUENCIAS MANUALMENTE
# Autor: Juan Pablo Quintana
# Descripción:
#   Permiten agregar o eliminar palabras/lemas específicos
#   y recalcular automáticamente las frecuencias.
#############################################################

#------------------------------------------------------------
# 6. Función principal: ajustar_frecuencia()
#------------------------------------------------------------
ajustar_frecuencia <- function(df, 
                               agregar = NULL,   # vector de palabras a agregar
                               quitar = NULL,    # vector de palabras a eliminar
                               ruta_textos = ruta_textos,
                               stopwords = NULL) {
  # df: tabla de frecuencias actual (frecuencias_lematizadas o sin_lematizar)
  # agregar: vector de términos a añadir
  # quitar: vector de términos a eliminar
  # stopwords: lista de stopwords para filtrar si es necesario
  
  message("🔄 Ajustando frecuencias...")
  
  # Leer corpus de nuevo (solo para términos agregados)
  archivos_txt <- list.files(ruta_textos, pattern = "\\.txt$", full.names = TRUE)
  textos <- tibble(
    obra = basename(archivos_txt),
    texto = map_chr(archivos_txt, read_file)
  ) %>%
    mutate(
      texto = str_to_lower(texto),
      texto = str_replace_all(texto, "[[:punct:]]", " "),
      texto = str_replace_all(texto, "[[:digit:]]", " "),
      texto = str_squish(texto)
    ) %>%
    unnest_tokens(palabra, texto)
  
  # Aplicar stopwords si se proporcionan
  if (!is.null(stopwords)) {
    textos <- textos %>% filter(!palabra %in% stopwords)
  }
  
  # Eliminar palabras si existen en 'quitar'
  if (!is.null(quitar)) {
    df <- df %>% filter(!palabra %in% quitar)
    message("🗑️ Eliminadas: ", paste(quitar, collapse = ", "))
  }
  
  # Agregar palabras nuevas si existen en 'agregar'
  if (!is.null(agregar)) {
    nuevas <- textos %>%
      filter(palabra %in% agregar) %>%
      count(obra, palabra, name = "frecuencia_absoluta")
    
    if (nrow(nuevas) > 0) {
      message("➕ Agregadas: ", paste(unique(nuevas$palabra), collapse = ", "))
      df <- df %>%
        filter(!palabra %in% nuevas$palabra) %>%
        bind_rows(nuevas)
    } else {
      message("⚠️ Las palabras indicadas no se encontraron en los textos.")
    }
  }
  
  # Recalcular totales y frecuencias relativas
  df <- df %>%
    group_by(obra) %>%
    mutate(total_palabras = sum(frecuencia_absoluta),
           frecuencia_relativa = frecuencia_absoluta / total_palabras) %>%
    ungroup() %>%
    arrange(obra, desc(frecuencia_relativa))
  
  message("✅ Ajuste completado.")
  return(df)
}

#------------------------------------------------------------
# Ajustar manualmente (opcional)
#------------------------------------------------------------

frecuencias_lematizadas <- ajustar_frecuencia(
  frecuencias_lematizadas,
  agregar = c(
#    "cr_hipotética", "s_hipotético"                # términos que quieras añadir
    ), 
  quitar = c(
    "poder_v", "ser_v"                                      # términos que quieras eliminar
    ),
  ruta_textos = ruta_textos,
  stopwords = stopwords_personalizadas
)


#------------------------------------------------------------
# 7. Guardar y exportar
#------------------------------------------------------------
save(anotado_df, tokens_lematizados, frecuencias_lematizadas,
     file = file.path(ruta_intermedios, "preprocesado_lematizado.RData"))

fecha <- format(Sys.Date(), "%Y%m%d")
write_csv(frecuencias_lematizadas,
          file.path(ruta_csv, paste0("frecuencias_lematizadas_", fecha, ".csv")))


# B. Exportar correspondencia lema-token con frecuencia


message("🧩 Calculando frecuencias de tokens por lema...")

# Filtrar tokens válidos (como en tokens_lematizados)
tokens_filtrados <- anotado_df %>%
  select(doc_id, token, lemma) %>%
  rename(obra = doc_id) %>%
  filter(!is.na(lemma), !is.na(token)) %>%
  filter(!lemma %in% stopwords_personalizadas) %>%
  filter(str_detect(lemma, "[[:alpha:]áéíóúñÁÉÍÓÚÑ]")) %>%
  filter(str_detect(token, "[[:alpha:]áéíóúñÁÉÍÓÚÑ]"))

# Calcular frecuencia absoluta por token y lema
frecuencias_token_lema <- tokens_filtrados %>%
  count(obra, lemma, token, name = "token_freq") %>%
  arrange(obra, lemma, desc(token_freq))

# Guardar CSV
write_csv(
  frecuencias_token_lema,
  file.path(ruta_csv, paste0("frecuencias_token_lema_", fecha, ".csv"))
)

message("✅ Archivo generado: outputs/csv/frecuencias_token_lema_", fecha, ".csv")



#------------------------------------------------------------
# 8. Conteo total de lemas por obra
#------------------------------------------------------------

total_lemas_por_obra <- frecuencias_lematizadas %>%
  group_by(obra) %>%
  summarise(
    total_lemas = sum(frecuencia_absoluta),
    .groups = "drop"
  )

# Mostrar tabla en consola
print(total_lemas_por_obra)

# Exportar tabla a CSV
write_csv(
  total_lemas_por_obra,
  file.path(ruta_csv, paste0("total_lemas_por_obra_", fecha, ".csv"))
)

message("✅ Conteo total de lemas por obra completado.")

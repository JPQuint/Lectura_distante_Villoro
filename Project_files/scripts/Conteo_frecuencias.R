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
stopwords_personalizadas <- readLines(
  ruta_stopwords,
  encoding = "UTF-8"
) %>%
  str_trim()

# eliminar líneas vacías
stopwords_personalizadas <- stopwords_personalizadas[
  stopwords_personalizadas != ""
]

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
# FUNCIONES AUXILIARES PARA AGREGAR O QUITAR LEMAS
# Autor: Juan Pablo Quintana
# Descripción:
#   Permiten agregar o eliminar lemas existentes en el corpus
#   sin alterar las frecuencias originales ni crear nuevos conteos.
#############################################################

ajustar_frecuencia <- function(df, agregar = NULL, quitar = NULL) {
  message("🔄 Aplicando ajustes de inclusión/exclusión (sin modificar frecuencias)...")
  
  # Eliminar lemas si existen
  if (!is.null(quitar)) {
    df <- df %>% filter(!palabra %in% quitar)
    message("🗑️ Eliminados: ", paste(quitar, collapse = ", "))
  }
  
  # Agregar lemas previamente eliminados si existen en tokens_lematizados
  if (!is.null(agregar)) {
    lemas_existentes <- tokens_lematizados %>%
      filter(palabra %in% agregar) %>%
      count(obra, palabra, name = "frecuencia_absoluta") %>%
      group_by(obra) %>%
      mutate(total_palabras = sum(frecuencia_absoluta),
             frecuencia_relativa = frecuencia_absoluta / total_palabras) %>%
      ungroup()
    
    if (nrow(lemas_existentes) > 0) {
      message("➕ Reincorporados: ", paste(unique(lemas_existentes$palabra), collapse = ", "))
      df <- bind_rows(df, lemas_existentes)
    } else {
      message("⚠️ Ninguno de los lemas indicados existe en el corpus.")
    }
  }
  
  message("✅ Ajuste completado sin alterar conteos.")
  return(df)
}

#------------------------------------------------------------
# Ajustar manualmente (opcional)
#------------------------------------------------------------
frecuencias_lematizadas <- ajustar_frecuencia(
  frecuencias_lematizadas,
  agregar = c(
    # Ejemplo: "cr_hipotética"
  ),
  quitar = c(
    "poder_v", "ser_v"
  )
)

#------------------------------------------------------------
# 7. Guardar y exportar
#------------------------------------------------------------
save(anotado_df, tokens_lematizados, frecuencias_lematizadas,
     file = file.path(ruta_intermedios, "preprocesado_lematizado.RData"))

fecha <- format(Sys.Date(), "%Y%m%d")
write_csv(frecuencias_lematizadas,
          file.path(ruta_csv, paste0("frecuencias_lematizadas_", fecha, ".csv")))

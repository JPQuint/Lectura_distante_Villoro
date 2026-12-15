#############################################################
# ANÁLISIS DE CENTRALIDADES EN REDES DE COOCURRENCIAS
# (VERSIÓN CONSISTENTE CON RED INTERACTIVA)
# Autor: Juan Pablo Quintana
# ------------------------------------------------------------
# Calcula centralidades sobre redes con coocurrencias sumadas
# y estructura Louvain (sin direccionalidad)
#############################################################

library(tidyverse)
library(igraph)
library(here)
library(ggplot2)

#------------------------------------------------------------
# 1. Cargar corpus procesado
#------------------------------------------------------------
load(here("data", "intermediate", "preprocesado_lematizado.RData"))

#------------------------------------------------------------
# 2. Parámetros ajustables
#------------------------------------------------------------
ventana <- 5     # tamaño del contexto
top_n <- 10      # número de términos más frecuentes
cooc_n <- 3      # coocurrencias por lema
min_freq <- 3    # frecuencia mínima para considerar una coocurrencia
tipo <- "lematizado"

incluir_terminos <- c()
excluir_terminos <- c("ser_v", "poder_v")

#------------------------------------------------------------
# 3. Funciones auxiliares
#------------------------------------------------------------
coocurrencias_contextuales <- function(tokens, ventana = 5) {
  tokens <- tokens %>% mutate(pos = row_number())
  resultados <- map_dfr(1:nrow(tokens), function(i) {
    lema_central <- tokens$lema[i]
    rango <- (i + 1):(i + ventana)
    rango <- rango[rango <= nrow(tokens)]
    if (length(rango) == 0) return(NULL)
    tibble(lema_1 = lema_central, lema_2 = tokens$lema[rango])
  })
  resultados %>%
    filter(lema_1 != lema_2) %>%
    count(lema_1, lema_2, sort = TRUE, name = "n")
}

filtrar_terminos <- function(tokens) {
  tokens_filtrados <- tokens
  if (length(excluir_terminos) > 0)
    tokens_filtrados <- tokens_filtrados %>% filter(!(lema %in% excluir_terminos))
  if (length(incluir_terminos) > 0)
    tokens_filtrados <- tokens_filtrados %>%
      filter(lema %in% incluir_terminos | lema %in% unique(tokens$lema))
  tokens_filtrados
}

#------------------------------------------------------------
# 4. Cálculo y graficado de centralidades (coherente con red)
#------------------------------------------------------------
calcular_centralidades <- function(tokens, obra) {
  message("🔹 Procesando centralidades para: ", obra)
  
  tokens <- filtrar_terminos(tokens)
  
  # lemas más frecuentes
  top_lemas <- tokens %>%
    count(lema, sort = TRUE) %>%
    slice_max(n, n = top_n) %>%
    pull(lema)
  
  if (length(incluir_terminos) > 0)
    top_lemas <- union(top_lemas, incluir_terminos)
  
  # Calcular coocurrencias contextuales
  coocs <- coocurrencias_contextuales(tokens, ventana = ventana)
  
  # Filtrar y sumar coocurrencias bidireccionales (igual que la red)
  top_coocs <- coocs %>%
    filter(lema_1 %in% top_lemas) %>%
    filter(n >= min_freq) %>%
    group_by(lema_1) %>%
    slice_max(n, n = cooc_n) %>%
    ungroup() %>%
    mutate(
      from2 = pmin(lema_1, lema_2),
      to2   = pmax(lema_1, lema_2)
    ) %>%
    group_by(from2, to2) %>%
    summarise(value = sum(n), .groups = "drop") %>%
    rename(from = from2, to = to2)
  
  if (nrow(top_coocs) == 0) {
    message("⚠️ Sin coocurrencias suficientes para ", obra)
    return(NULL)
  }
  
  # Construir grafo no dirigido
  g <- graph_from_data_frame(top_coocs, directed = FALSE)
  
  # Detectar comunidades (solo para referencia)
  set.seed(217)
  clusters <- cluster_louvain(g)
  grupos <- membership(clusters)
  
  #--------------------------------------------------------
  # Calcular centralidades sobre esta red
  #--------------------------------------------------------
  grado <- degree(g, mode = "all")
  cercania <- closeness(g, normalized = TRUE)
  intermediacion <- betweenness(g, normalized = TRUE)
  
  df_centralidades <- tibble(
    lema = names(grado),
    grupo = grupos[names(grado)],
    grado = grado,
    cercania = cercania,
    intermediacion = intermediacion
  ) %>%
    arrange(desc(grado))
  
  # Guardar CSV
  nombre_csv <- paste0("centralidades_", tools::file_path_sans_ext(basename(obra)), ".csv")
  write_csv(df_centralidades, here("outputs", "plots", nombre_csv))
  
  #--------------------------------------------------------
  # Graficar centralidades
  #--------------------------------------------------------
  df_centralidades_long <- df_centralidades %>%
    pivot_longer(cols = c(grado, cercania, intermediacion),
                 names_to = "tipo", values_to = "valor")
  
  grafico <- ggplot(df_centralidades_long, aes(
    x = reorder(lema, valor),
    y = valor,
    fill = tipo
  )) +
    geom_col(show.legend = FALSE) +
    facet_wrap(~tipo, scales = "free_y") +
    coord_flip() +
    labs(
      title = paste("Centralidades por término:", obra),
      x = "Término", y = "Valor de centralidad"
    ) +
    theme_minimal(base_size = 14)
  
  # Guardar PNG
  nombre_png <- paste0("centralidades_", tools::file_path_sans_ext(basename(obra)), ".png")
  ggsave(here("outputs", "plots", nombre_png), grafico, width = 10, height = 6, dpi = 300)
  
  message("✅ Centralidades guardadas: ", nombre_csv, " y ", nombre_png)
  return(df_centralidades)
}

#------------------------------------------------------------
# 5. Aplicar a todas las obras
#------------------------------------------------------------
obras <- unique(tokens_lematizados$obra)
resultados <- list()

for (obra_i in obras) {
  tokens_obra <- tokens_lematizados %>% filter(obra == obra_i)
  resultados[[obra_i]] <- calcular_centralidades(tokens_obra, obra_i)
}

print("✅ Todas las centralidades han sido calculadas y guardadas (consistentes con la red sin direccionalidad).")

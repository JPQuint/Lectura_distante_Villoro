library(tidyverse)
library(igraph)
library(here)

#------------------------------------------------------------
# 1️⃣ Función auxiliar: coocurrencias contextuales (igual que en tu red)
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

#------------------------------------------------------------
# 2️⃣ Función principal: calcular modularidad con distintas seeds
#------------------------------------------------------------
calcular_modularidad_multiseed <- function(tokens, obra, seeds = 1:50,
                                           ventana = 5, top_n = 10, cooc_n = 3, min_freq = 3,
                                           excluir_terminos = c("ser_v", "poder_v")) {
  
  message("Analizando modularidad Louvain con múltiples seeds para: ", obra)
  
  #--------------------------------------------------------
  # Filtrar tokens de la obra y excluir términos no deseados
  #--------------------------------------------------------
  tokens_obra <- tokens %>%
    filter(obra == !!obra, !(lema %in% excluir_terminos))
  
  #--------------------------------------------------------
  # lemas más frecuentes (igual que en la red)
  #--------------------------------------------------------
  top_lemas <- tokens_obra %>%
    count(lema, sort = TRUE) %>%
    slice_max(n, n = top_n) %>%
    pull(lema)
  
  #--------------------------------------------------------
  # Calcular coocurrencias contextuales
  #--------------------------------------------------------
  coocs <- coocurrencias_contextuales(tokens_obra, ventana = ventana)
  
  #--------------------------------------------------------
  # Filtrar y colapsar coocurrencias (idéntico a la red)
  #--------------------------------------------------------
  top_coocs <- coocs %>%
    filter(lema_1 %in% top_lemas) %>%
    filter(n >= min_freq) %>%
    group_by(lema_1) %>%
    slice_max(n, n = cooc_n) %>%
    ungroup() %>%
    arrange(desc(n)) %>%
    rename(from = lema_1, to = lema_2, value = n) %>%
    mutate(from2 = pmin(from, to),
           to2   = pmax(from, to)) %>%
    group_by(from2, to2) %>%
    summarise(value = sum(value), .groups = "drop") %>%
    rename(from = from2, to = to2)
  
  #--------------------------------------------------------
  # Crear el grafo (idéntico a la red)
  #--------------------------------------------------------
  g <- igraph::graph_from_data_frame(top_coocs, directed = FALSE)
  V(g)$name <- sort(V(g)$name)  # asegurar orden estable
  
  #--------------------------------------------------------
  # Iterar sobre múltiples seeds
  #--------------------------------------------------------
  resultados <- map_dfr(seeds, function(seed) {
    set.seed(seed)
    clusters <- igraph::cluster_louvain(g)
    mod <- igraph::modularity(g, membership(clusters))
    tibble(seed = seed,
           modularidad = mod,
           n_grupos = length(unique(membership(clusters))))
  })
  
  #--------------------------------------------------------
  # Mostrar resumen en consola
  #--------------------------------------------------------
  message("📊 Modularidad promedio: ", round(mean(resultados$modularidad), 3))
  message("📈 Modularidad máxima: ", round(max(resultados$modularidad), 3))
  
  return(resultados)
}

#------------------------------------------------------------
# 3️⃣ Ejecutar para una obra específica
#------------------------------------------------------------
resultados_mod <- calcular_modularidad_multiseed(
  tokens = tokens_lematizados,
  obra = "Los retos de la sociedad por venir.txt",  # 🔹 cambia el nombre según la obra
  seeds = 1:250
)

#------------------------------------------------------------
# 4️⃣ Visualizar resultados
#------------------------------------------------------------
library(ggplot2)

ggplot(resultados_mod, aes(x = modularidad)) +
  geom_histogram(
    bins = 30,
    fill = "#97C2FC",
    color = "white",
    alpha = 0.8
  ) +
  geom_vline(aes(xintercept = mean(modularidad)),
             color = "#E63946", linetype = "dashed", size = 1.2) +
  geom_vline(aes(xintercept = max(modularidad)),
             color = "#2E8B57", linetype = "dotted", size = 1.2) +
  theme_minimal(base_size = 14) +
  labs(
    title = "Distribución de la modularidad Louvain por semilla",
    subtitle = "Línea roja = promedio, línea verde = máximo",
    x = "Valor de modularidad",
    y = "Frecuencia de aparición"
  )

#------------------------------------------------------------
# 5 Top 10 seeds con más modularidad
#------------------------------------------------------------

top10_mod <- resultados_mod %>%
  arrange(desc(modularidad)) %>%
  slice_head(n = 10)

print(top10_mod)


#############################################################
# COHERENCIA UMass POR NÚMERO DE TÓPICOS
# Autor: Juan Pablo Quintana
# Propósito:
#   - Cargar la segmentación previamente generada
#   - Calcular la coherencia UMass promedio para distintos k
#   - Exportar resultados
#   - Generar gráfica
#############################################################

library(tidyverse)
library(tidytext)
library(topicmodels)
library(furrr)
library(here)

#------------------------------------------------------------
# 1. Configuración
#------------------------------------------------------------
set.seed(123)
plan(multisession, workers = 6)

rango_k <- 2:12
top_n <- 10 # La cantidad de lemas (de mayor a menor frecuencia) con el que se 
# calcula la coherencia

#------------------------------------------------------------
# 2. Cargar datos
#------------------------------------------------------------
load(here("data","intermediate","segmentacion_lda.RData"))

dir.create(here("outputs","csv"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs","plots"), recursive = TRUE, showWarnings = FALSE)

#------------------------------------------------------------
# 3. Matriz binaria
#------------------------------------------------------------
dtm_binaria <- (as.matrix(dtm_lem) > 0) * 1

#------------------------------------------------------------
# 4. Función de coherencia UMass
#------------------------------------------------------------
calcular_coherencia_umass <- function(modelo, dtm_binaria, top_n = 10){
  
  beta <- tidy(modelo, matrix = "beta")
  
  top_terms <- beta %>%
    group_by(topic) %>%
    slice_max(beta, n = top_n, with_ties = FALSE) %>%
    summarise(terms = list(term), .groups = "drop")
  
  coherencias <- purrr::map_dbl(top_terms$terms, function(terms){
    
    pares <- combn(terms,2)
    
    w1 <- dtm_binaria[, pares[1,], drop = FALSE]
    w2 <- dtm_binaria[, pares[2,], drop = FALSE]
    
    d_w1w2 <- colSums(w1 & w2) + 1
    d_w2   <- colSums(w2) + 1
    
    mean(log(d_w1w2 / d_w2))
  })
  
  mean(coherencias)
}

#------------------------------------------------------------
# 5. Calcular coherencia para cada k
#------------------------------------------------------------
message("Calculando coherencia UMass...")

coherencia_df <- future_map_dfr(rango_k, function(k){
  
  modelo <- LDA(
    dtm_lem,
    k = k,
    control = list(seed = 123)
  )
  
  tibble(
    k = k,
    coherencia = calcular_coherencia_umass(
      modelo,
      dtm_binaria,
      top_n
    )
  )
  
})

#------------------------------------------------------------
# 6. Exportar resultados
#------------------------------------------------------------
write_csv(
  coherencia_df,
  here("outputs","csv","coherencia_por_k.csv")
)

save(
  coherencia_df,
  file = here(
    "data",
    "intermediate",
    "coherencia_por_k.RData"
  )
)

ranking_coherencia <- coherencia_df %>%
  arrange(desc(coherencia)) %>%
  mutate(ranking = row_number()) %>%
  relocate(ranking)

write_csv(
  ranking_coherencia,
  here("outputs","csv","ranking_coherencia.csv")
)

#------------------------------------------------------------
# 7. Mejor número de tópicos
#------------------------------------------------------------
k_mejor <- ranking_coherencia %>% slice(1)

message("-----------------------------------")
message("Mejor k según coherencia UMass")
print(k_mejor)
message("-----------------------------------")

#------------------------------------------------------------
# 8. Gráfica
#------------------------------------------------------------
grafica <- ggplot(
  coherencia_df,
  aes(
    x = k,
    y = coherencia
  )
) +
  geom_line(
    linewidth = 1.1,
    colour = "#1B263B"
  ) +
  geom_point(
    size = 3,
    colour = "#E63946"
  ) +
  scale_x_continuous(
    breaks = rango_k
  ) +
  labs(
    title = "Coherencia UMass vs número de tópicos",
    subtitle = paste(
      "Segmentación:",
      segmento_lemas,
      "lemas"
    ),
    x = "Número de tópicos (k)",
    y = "Coherencia promedio"
  ) +
  theme_minimal(base_size = 13)

print(grafica)

ggsave(
  here(
    "outputs",
    "plots",
    paste0(
      "Coherencia_vs_k_seg",
      segmento_lemas,
      ".png"
    )
  ),
  grafica,
  width = 9,
  height = 5,
  dpi = 300
)

message("Proceso finalizado correctamente.")
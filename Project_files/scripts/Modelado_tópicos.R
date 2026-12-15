#############################################################
# MODELADO Y VISUALIZACIONES — CORPUS LEMATIZADO
# Autor: Juan Pablo Quintana
# Propósito:
#   - Cargar corpus lematizado
#   - Segmentar opcionalmente (ajustable)
#   - Excluir lemas personalizados
#   - Modelar tópicos con LDA (k óptimo y manual)
#   - Visualizar top términos, distribución y evolución narrativa
#############################################################

library(tidyverse)
library(tidytext)
library(topicmodels)
library(here)
library(ggplot2)
library(tm)
library(RColorBrewer)
library(slam)
library(tidyr)

#------------------------------------------------------------
# 1. Cargar datos procesados
#------------------------------------------------------------
load(here("data", "intermediate", "preprocesado_lematizado.RData"))

#------------------------------------------------------------
# 2. Configuración general
#------------------------------------------------------------
set.seed(123)

segmento_lemas <- 500  # 🔧 tamaño ajustable del segmento
segmentar_corpus <- TRUE  # 🔧 segmentar o no
lemmas_excluir <- c("ser_v", "poder_v")  # 🔧 lemas a excluir
k_manual <- 8                # 🔧 tópicos manuales

#------------------------------------------------------------
# 3. Limpieza y segmentación
#------------------------------------------------------------
tokens_lematizados <- tokens_lematizados %>%
  filter(!lema %in% lemmas_excluir)

if (segmentar_corpus) {
  message("Segmentando el corpus cada ", segmento_lemas, " lemas...")
  
  tokens_segmentados <- tokens_lematizados %>%
    group_by(obra) %>%
    mutate(segmento_id = ceiling(row_number() / segmento_lemas)) %>%
    ungroup() %>%
    mutate(segmento = paste(obra, segmento_id, sep = "_"))
  
  dtm_lem <- tokens_segmentados %>%
    count(segmento, lema, sort = TRUE) %>%
    cast_dtm(document = segmento, term = lema, value = n)
  
  message("✅ Corpus segmentado correctamente.")
  
} else {
  dtm_lem <- tokens_lematizados %>%
    count(obra, lema, sort = TRUE) %>%
    cast_dtm(document = obra, term = lema, value = n)
}

# Eliminar documentos vacíos
dtm_lem <- dtm_lem[slam::row_sums(dtm_lem) > 0, ]

#------------------------------------------------------------
# 4. Guardar segmentación para usar en el script de métricas
#------------------------------------------------------------
save(tokens_lematizados, tokens_segmentados, dtm_lem, segmento_lemas, lemmas_excluir,
     file = here("data", "intermediate", "segmentacion_lda.RData"))

message("✅ Segmentación y configuración guardadas para cálculos de perplejidad/coherencia.")

#------------------------------------------------------------
# 5. Modelado LDA manual
#------------------------------------------------------------
lda_manual <- LDA(dtm_lem, k = k_manual, control = list(seed = 123))

#------------------------------------------------------------
# 5.1 Exportar top 10 lemas por tópico
#------------------------------------------------------------

top_terminos_csv <- tidy(
  lda_manual,
  matrix = "beta"
) %>%
  group_by(topic) %>%
  slice_max(
    beta,
    n = 10
  ) %>%
  arrange(
    topic,
    desc(beta)
  ) %>%
  mutate(
    ranking = row_number()
  ) %>%
  ungroup() %>%
  rename(
    topico = topic,
    lema = term,
    probabilidad_beta = beta
  ) %>%
  select(
    topico,
    ranking,
    lema,
    probabilidad_beta
  )

write_csv(
  top_terminos_csv,
  here(
    "outputs",
    "csv",
    paste0(
      "Top10_lemas_por_topico_k",
      k_manual,
      ".csv"
    )
  )
)

message(
  "✅ CSV de tópicos exportado."
)
#------------------------------------------------------------
# 6. Visualización: top 10 términos por tópico
#------------------------------------------------------------
mostrar_topicos <- function(modelo, tipo = "lematizado", k) {
  tidy(modelo, matrix = "beta") %>%
    group_by(topic) %>%
    slice_max(beta, n = 10) %>%
    ungroup() %>%
    ggplot(aes(x = reorder_within(term, beta, topic),
               y = beta, fill = factor(topic))) +
    geom_col(show.legend = FALSE) +
    facet_wrap(~ topic, scales = "free_y") +
    scale_x_reordered() +
    coord_flip() +
    labs(title = paste("Principales términos por tópico (", tipo, ", k=", k, ")", sep = ""),
         x = NULL, y = "Probabilidad β") +
    scale_fill_brewer(palette = "Set3") +
    theme_minimal(base_size = 12)
}

plot_lem_manual <- mostrar_topicos(lda_manual, "lematizado", k_manual)
ggsave(here("outputs", "plots", paste0("LDA_lematizado_k", k_manual, "_manual.png")),
       plot_lem_manual, width = 10, height = 6, dpi = 300)

#------------------------------------------------------------
# 7. Distribución de tópicos por obra o segmento
#------------------------------------------------------------
visualizar_theta <- function(modelo, tipo = "lematizado", k, segmentar = FALSE) {
  
  # Extraer theta
  theta <- tidy(modelo, matrix = "gamma") %>%
    rename(
      proporcion = gamma,
      doc = document
    )
  
  # Top 3 términos para identificar cada tópico
  top_terminos <- tidy(modelo, matrix = "beta") %>%
    group_by(topic) %>%
    slice_max(beta, n = 3) %>%
    summarise(
      terminos = paste(term, collapse = ", "),
      .groups = "drop"
    )
  
  #----------------------------------------------------------
  # Identificar obra
  #----------------------------------------------------------
  
  if (segmentar) {
    
    theta <- theta %>%
      mutate(
        obra = str_remove(doc, "_[0-9]+$"),
        segmento = as.integer(str_extract(doc, "[0-9]+$"))
      ) %>%
      
      # Promedio de theta por obra y tópico
      group_by(obra, topic) %>%
      summarise(
        proporcion = mean(proporcion),
        .groups = "drop"
      )
    
  } else {
    
    theta <- theta %>%
      mutate(obra = doc)
  }
  
  
  #----------------------------------------------------------
  # Ordenar tópicos DE MAYOR A MENOR dentro de cada obra
  #----------------------------------------------------------
  
  theta <- theta %>%
    group_by(obra) %>%
    mutate(
      orden_stack = rank(
        -proporcion,
        ties.method = "first"
      )
    ) %>%
    ungroup()
  
  
  #----------------------------------------------------------
  # Añadir términos descriptivos
  #----------------------------------------------------------
  
  theta <- theta %>%
    left_join(
      top_terminos,
      by = "topic"
    )
  
  
  #----------------------------------------------------------
  # Gráfica
  #----------------------------------------------------------
  
  ggplot(
    theta,
    aes(
      x = obra,
      y = proporcion,
      fill = factor(topic),
      
      # CLAVE:
      # controla el orden del apilamiento individualmente
      # para cada obra
      group = -orden_stack
    )
  ) +
    
    geom_col(
      position = "fill"
    ) +
    
    labs(
      title = paste0(
        "Distribución de tópicos por obra (k=",
        k,
        ")"
      ),
      x = "Obra",
      y = "Proporción (θ)",
      fill = "Tópicos"
    ) +
    
    scale_fill_brewer(
      palette = "Set3"
    ) +
    
    theme_minimal(
      base_size = 12
    ) +
    
    theme(
      axis.text.x = element_text(
        angle = 30,
        hjust = 1
      )
    )
}

#------------------------------------------------------------
# 7.1 Generar y guardar distribución theta
#------------------------------------------------------------

plot_theta_manual <- visualizar_theta(
  modelo = lda_manual,
  tipo = "lematizado",
  k = k_manual,
  segmentar = segmentar_corpus
)

ggsave(
  here(
    "outputs",
    "plots",
    paste0(
      "Theta_lematizado_k",
      k_manual,
      "_manual.png"
    )
  ),
  plot = plot_theta_manual,
  width = 10,
  height = 6,
  dpi = 300
)

message("✅ Gráfica de distribución theta guardada.")

#------------------------------------------------------------
# 8. Evolución narrativa de los tópicos
#------------------------------------------------------------
if (segmentar_corpus) {
  message("Generando evolución temática narrativa...")
  
  theta_segmentos <- tidy(lda_manual, matrix = "gamma") %>%
    rename(proporcion = gamma, doc = document, topico = topic) %>%
    separate(doc, into = c("obra", "segmento_id"), sep = "_", remove = FALSE) %>%
    mutate(segmento_id = as.integer(segmento_id)) %>%
    arrange(obra, segmento_id)
  
  ggplot(theta_segmentos, aes(x = segmento_id, y = proporcion, fill = factor(topico))) +
    geom_area(alpha = 0.8, color = "white", linewidth = 0.1) +
    facet_wrap(~ obra, scales = "free_x") +
    scale_fill_brewer(palette = "Set3") +
    labs(
      title = paste("Evolución temática por segmentos (k=", k_manual, ")", sep = ""),
      subtitle = paste0("Cada franja representa un tópico. Segmentación: ", segmento_lemas, " lemas."),
      x = "Posición secuencial del texto", y = "Proporción del tópico (θ)", fill = "Tópico"
    ) +
    theme_minimal(base_size = 13) +
    theme(strip.text = element_text(face = "bold", size = 12),
          legend.position = "bottom")
  
  ggsave(
    here("outputs", "plots", paste0("Evolucion_tematica_k", k_manual, ".png")),
    width = 12, height = 7, dpi = 300
  )
  
  message("✅ Evolución temática guardada.")
}

message("🎨 Visualizaciones completadas.")


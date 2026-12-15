#############################################################
# ANÁLISIS TF-IDF — VERSIÓN LEMATIZADA
# Autor: Juan Pablo Quintana
# Propósito:
#   Calcular y visualizar términos distintivos (TF-IDF)
#   para el corpus lematizado, con opción de exclusión.
#############################################################

library(tidyverse)
library(tidytext)
library(ggplot2)
library(here)

#------------------------------------------------------------
# 1. Cargar datos procesados (solo lematizado)
#------------------------------------------------------------
load(here("data", "intermediate", "preprocesado_lematizado.RData"))


#------------------------------------------------------------
# 2. Definir lista opcional de exclusión
#------------------------------------------------------------

# 👉 Aquí puedes añadir los lemas que NO quieres considerar en el TF-IDF
excluir_tfidf <- c(
  "cr_hipotética", "s_hipotético", "ser_v", "poder_v"
                   )

#------------------------------------------------------------
# 3. Función para calcular TF-IDF
#------------------------------------------------------------
calcular_tfidf <- function(tokens, tipo = "lematizado", excluir = NULL) {
  message("Calculando TF-IDF para corpus ", tipo, " ...")
  
  # Eliminar términos si se especifican
  if (!is.null(excluir)) {
    tokens <- tokens %>% filter(!lema %in% excluir)
    message("❌ Términos excluidos: ", paste(excluir, collapse = ", "))
  }
  
  # Calcular frecuencias y TF-IDF
  freqs <- tokens %>%
    count(obra, lema, sort = TRUE, name = "frecuencia_absoluta")
  
  tfidf <- freqs %>%
    bind_tf_idf(term = lema, document = obra, n = frecuencia_absoluta) %>%
    arrange(desc(tf_idf))
  
  return(tfidf)
}

#------------------------------------------------------------
# 4. Calcular TF-IDF lematizado
#------------------------------------------------------------
tfidf_lem <- calcular_tfidf(tokens_lematizados,
                            tipo = "lematizado",
                            excluir = excluir_tfidf)

#------------------------------------------------------------
# 5. Exportar CSV
#------------------------------------------------------------
fecha <- format(Sys.Date(), "%Y%m%d")
write_csv(tfidf_lem,
          here("outputs", "csv", paste0("tfidf_lematizado_", fecha, ".csv")))

#------------------------------------------------------------
# 6. Visualización
#------------------------------------------------------------
top_tfidf_lem <- tfidf_lem %>%
  group_by(obra) %>%
  slice_max(tf_idf, n = 10) %>%
  ungroup()

ggplot(top_tfidf_lem, aes(
  x = reorder_within(lema, tf_idf, obra),
  y = tf_idf,
  fill = obra
)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ obra, scales = "free_y") +
  scale_x_reordered() +
  coord_flip() +
  labs(
    title = "Términos más distintivos por obra (TF-IDF, versión lematizada)",
    subtitle = "lemas frecuentes localmente pero poco comunes globalmente",
    x = NULL, y = "Valor TF-IDF"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(face = "bold", size = 12),
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray30"),
    axis.text.y = element_text(size = 10),
    panel.grid.major.y = element_blank()
  )

ggsave(here("outputs", "plots", paste0("tfidf_lematizado_", fecha, ".png")),
       width = 10, height = 6, dpi = 300)

print("=== TOP 10 términos distintivos (lematizado) ===")
print(top_tfidf_lem %>% select(obra, lema, tf_idf))

message("✅ TF-IDF lematizado completado.")

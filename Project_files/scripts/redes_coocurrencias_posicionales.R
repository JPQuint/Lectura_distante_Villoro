#############################################################
# REDES DE COOCURRENCIAS CONTEXTUALES POR OBRA (MEJORADA + FILTROS)
# Autor: Juan Pablo Quintana
# Propósito:
#   - Generar una red de coocurrencias estable por cada obra (.txt)
#   - Usar ventana contextual ±5 lemas
#   - Filtrar top términos y coocurrencias principales
#   - Escalar nodos por centralidad, colorear comunidades
#   - Permitir incluir/excluir términos manualmente
#   - Posibilidad de ocular y volver a mostrar nodos
#############################################################

library(tidyverse)
library(igraph)
library(visNetwork)
library(here)
library(htmltools)
library(RColorBrewer)

#------------------------------------------------------------
# 1. Cargar corpus procesado
#------------------------------------------------------------
load(here("data", "intermediate", "preprocesado_lematizado.RData"))

#------------------------------------------------------------
# 2. Función para calcular coocurrencias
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
# 3. Control de términos
#------------------------------------------------------------
incluir_terminos <- c()
excluir_terminos <- c("ser_v", "poder_v")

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
# 4. Función auxiliar para aclarar colores en R
#------------------------------------------------------------
lightenColor <- function(hex_color, factor = 0.35) {
  rgb_val <- col2rgb(hex_color) / 255
  aclarado <- rgb_val + (1 - rgb_val) * factor
  rgb(aclarado[1], aclarado[2], aclarado[3])
}

#------------------------------------------------------------
# 5. Construcción de red interactiva (corregido y completo)
#------------------------------------------------------------
construir_red_coocurrencias <- function(tokens, obra, tipo = "lematizado",
                                        top_n = 10, cooc_n = 3,
                                        ventana = 5, min_freq = 3) {
  message("Construyendo red contextual para ", obra, " (", tipo, ") ...")
  
  #--------------------------------------------------------
  # 1️⃣ Filtrar tokens e identificar lemas más frecuentes
  #--------------------------------------------------------
  tokens <- filtrar_terminos(tokens)
  
  top_lemas <- tokens %>%
    count(lema, sort = TRUE) %>%
    slice_max(n, n = top_n) %>%
    pull(lema)
  
  if (length(incluir_terminos) > 0)
    top_lemas <- union(top_lemas, incluir_terminos)
  
  #--------------------------------------------------------
  # 2️⃣ Calcular coocurrencias contextuales
  #--------------------------------------------------------
  coocs <- coocurrencias_contextuales(tokens, ventana = ventana)
  
  #--------------------------------------------------------
  # 3️⃣ Filtrar coocurrencias relevantes y ordenarlas (descendente)
  #--------------------------------------------------------
  top_coocs <- coocs %>%
    filter(lema_1 %in% top_lemas) %>%
    filter(n >= min_freq) %>%
    group_by(lema_1) %>%
    slice_max(n, n = cooc_n) %>%
    ungroup() %>%
    arrange(desc(n)) %>%   # 🔹 orden descendente
    rename(from = lema_1, to = lema_2, value = n)
  
  #--------------------------------------------------------
  # 4️⃣ Verificar si hay datos suficientes
  #--------------------------------------------------------
  if (nrow(top_coocs) == 0) {
    message("⚠️ No hay coocurrencias suficientes para ", obra)
    return(NULL)
  }
  
  #--------------------------------------------------------
  # Colapsar coocurrencias duplicadas (manteniendo lemas originales)
  #--------------------------------------------------------
  top_coocs <- top_coocs %>%
    mutate(
      from2 = pmin(from, to),
      to2   = pmax(from, to)
    ) %>%
    group_by(from2, to2) %>%
    summarise(value = sum(value), .groups = "drop") %>%
    rename(from = from2, to = to2)
  
  #--------------------------------------------------------
  # 5️⃣ Construcción del grafo, comunidades y nodos
  #--------------------------------------------------------
  g <- igraph::graph_from_data_frame(top_coocs, directed = FALSE)
  
  # 🔹 Resumen estructural
  num_nodos <- igraph::vcount(g)
  num_aristas <- igraph::ecount(g)
  message("📊 Red ", obra, " → ", num_nodos, " nodos y ", num_aristas, " aristas.")
  
  # 🔹 Calcular grados del grafo (por si quieres usarlos en análisis)
  grados <- igraph::degree(g, mode = "all")
  
  # 🔹 Detección de comunidades (Louvain)
  set.seed(13)  # reproducible
  clusters <- igraph::cluster_louvain(g)
  grupos <- igraph::membership(clusters)
  
  # 🔹 Calcular modularidad de la red (mide la fuerza de las comunidades)
  modularidad <- igraph::modularity(g, grupos)
  
  # Mostrar el valor en consola
  message("📊 Modularidad de la red: ", round(modularidad, 3))
  
  
  # 🔹 Forzar que los grupos estén en orden numérico 1,2,3,...
  grupos <- as.numeric(factor(grupos, levels = sort(unique(grupos))))
  
  #--------------------------------------------------------
  # Calcular frecuencias absolutas de los lemas en el corpus
  #--------------------------------------------------------
  freqs <- tokens %>%
    count(lema, name = "freq")
  
  #--------------------------------------------------------
  # Crear nodos: tamaño por frecuencia absoluta + grupo Louvain
  #--------------------------------------------------------
  nodos <- data.frame(
    id = V(g)$name,
    label = V(g)$name,
    group = grupos
  ) %>%
    left_join(freqs, by = c("id" = "lema")) %>%
    mutate(
      value = ifelse(is.na(freq), 1, (freq / max(freq)) * 50)  # tamaño por frecuencia
    )
  
  #--------------------------------------------------------
  # 6️⃣ Paleta de colores (intercambio azul ↔ amarillo)
  #--------------------------------------------------------
  paleta_colores <- c(
    "#97C2FC", # azul
    "#FFFF00", # amarillo
    "#FB7E81", # rojo
    "#7BE141", # verde
    "#E78AC3", # rosa
    "#66C2A5", # verde menta
    "#E5C494", # beige
    "#B3B3B3"  # gris
  )
  
  #--------------------------------------------------------
  # 7️⃣ Crear nodos y enlaces con control absoluto de grosor
  #--------------------------------------------------------
  nodos <- data.frame(
    id = V(g)$name,
    label = V(g)$name,
    group = grupos
  ) %>%
    left_join(freqs, by = c("id" = "lema")) %>%
    mutate(
      value = ifelse(is.na(freq), 1, (freq / max(freq)) * 50)  # tamaño por frecuencia
    )
  
  # Extraer aristas con valores de coocurrencia
  enlaces <- igraph::as_data_frame(g, what = "edges")
  
  # 🔹 Asegurarse de que la columna 'value' existe (si no, crearla con peso por defecto)
  if (!"value" %in% names(enlaces)) {
    enlaces$value <- 1
  }
  
  # 🔹 Crear grosor absoluto con límite visual
  enlaces <- enlaces %>%
    mutate(width = pmin(value / 8, 20))  # escala absoluta + tope visual
  
  vis <- visNetwork(nodos, enlaces, width = "100%", height = "100vh") %>%
    visEdges(
      smooth = FALSE,
      color = list(color = "gray", highlight = "#E63946"),
      font = list(
        size = 16,
        align = "horizontal",
        color = "#E63946",        # color del texto
        strokeWidth = 2,          # grosor del borde del texto
        strokeColor = "black"     # color del borde (halo blanco)
      )
    ) %>%
    visNodes(
      color = list(border = "black"),
      font = list(
        size = 22,
        color = "black",
        face = "arial",
        vadjust = 0,
        strokeWidth = 0,       # sin halo
        multi = TRUE
      ),
      shadow = list(enabled = FALSE),
      scaling = list(min = 10, max =45)
    )
  
  # Asignar colores por grupo
  grupos_unicos <- sort(unique(nodos$group))
  set.seed(13)  # 🔒 evitar que visNetwork altere el orden de los grupos
  for (i in seq_along(grupos_unicos)) {
    base_col <- paleta_colores[i %% length(paleta_colores) + 1]
    vis <- vis %>%
      visGroups(
        groupname = as.character(grupos_unicos[i]),
        color = list(
          background = base_col,
          border = "black",
          highlight = list(
            background = base_col,
            border = "black"
          )
        )
      )
  }
  
  #--------------------------------------------------------
  # 9️⃣ Interacciones (hover + eliminar nodos + mostrar pesos)
  #--------------------------------------------------------
  vis <- vis %>%
    visPhysics(
      solver = "forceAtlas2Based",
      forceAtlas2Based = list(
        gravitationalConstant = -80,   # separa más
        centralGravity = 0.01,        # menor = red más expandida
        springLength = 120,            # distancia natural entre nodos
        springConstant = 0.02          # menor = enlaces más flexibles
      ),
      maxVelocity = 30,
      minVelocity = 1,
      stabilization = TRUE
    ) %>%
    visInteraction(
      hover = TRUE,
      dragNodes = TRUE,
      zoomView = TRUE
    ) %>%
    visOptions(
      highlightNearest = list(enabled = TRUE, degree = 1),
      nodesIdSelection = list(enabled = TRUE, useLabels = TRUE)
    ) %>%
    visEvents(
      selectNode = "
      function(nodes) {
        // 🔸 Preguntar si se desea ocultar el nodo
        if (confirm('¿Ocultar este nodo?')) {
          this.body.data.nodes.update({id: nodes.nodes[0], hidden: true});
          return;
        }

        const nodeId = nodes.nodes[0];
        const connectedEdges = this.getConnectedEdges(nodeId);
        let edges = this.body.data.edges.get(connectedEdges);
        edges = Array.isArray(edges) ? edges.sort((a, b) => b.value - a.value) : [];

        // 🔹 Mostrar los pesos sobre las aristas conectadas (como etiquetas temporales)
        edges.forEach(e => {
          this.body.data.edges.update({
            id: e.id,
            label: e.value.toString(),
            font: {size: 14, color: '#E63946', background: 'rgba(255,255,255,0.8)'}
          });
        });

        // 🔹 Crear lista de vecinos ordenada por peso
        const neighbors = edges.map(e => {
          const otherNode = (e.from === nodeId) ? e.to : e.from;
          const otherLabel = this.body.data.nodes.get(otherNode)?.label || '—';
          return `${otherLabel}: ${e.value}`;
        });

        // 🔹 Crear o actualizar cuadro de información
        let infoDiv = document.getElementById('infoNode');
        if (!infoDiv) {
          infoDiv = document.createElement('div');
          infoDiv.id = 'infoNode';
          infoDiv.style.position = 'absolute';
          infoDiv.style.top = '10px';
          infoDiv.style.left = '10px';
          infoDiv.style.zIndex = 999;
          infoDiv.style.backgroundColor = 'rgba(255,255,255,0.9)';
          infoDiv.style.border = '1px solid #444';
          infoDiv.style.borderRadius = '8px';
          infoDiv.style.padding = '10px';
          infoDiv.style.maxWidth = '300px';
          infoDiv.style.fontSize = '14px';
          infoDiv.style.boxShadow = '0px 2px 6px rgba(0,0,0,0.3)';
          this.canvas.frame.parentElement.appendChild(infoDiv);
        }

        const nodeLabel = this.body.data.nodes.get(nodeId).label;
        infoDiv.innerHTML = `<strong>Nodo seleccionado:</strong> ${nodeLabel}<br><br>` +
                            `<strong>Coocurrencias (descendente):</strong><br>` +
                            neighbors.join('<br>');
      }
    ",
      deselectNode = "
      function(nodes) {
        const edges = this.body.data.edges.get();
        const cleaned = edges.map(e => ({
          id: e.id,
          from: e.from,
          to: e.to,
          color: {color: 'gray', highlight: '#E63946'},
          value: e.value,
          font: {size: 14, color: 'gray', background: null}
        }));

        this.body.data.edges.clear();
        this.body.data.edges.add(cleaned);
        this.redraw();

        const infoDiv = document.getElementById('infoNode');
        if (infoDiv) infoDiv.remove();
      }
    ",
      afterDrawing = "
      function() {
        if (!document.getElementById('resetNodes')) {
          var button = document.createElement('button');
          button.id = 'resetNodes';
          button.innerHTML = '🔁 Mostrar todos los nodos';
          button.style.position = 'absolute';
          button.style.top = '10px';
          button.style.right = '10px';
          button.style.zIndex = 999;
          button.style.backgroundColor = '#1B263B';
          button.style.color = 'white';
          button.style.padding = '6px 10px';
          button.style.border = 'none';
          button.style.borderRadius = '8px';
          button.style.cursor = 'pointer';
          button.onclick = () => {
            this.body.data.nodes.get().forEach(n => {
              this.body.data.nodes.update({id: n.id, hidden: false});
            });
          };
          this.canvas.frame.parentElement.appendChild(button);
        }
      }
    "
    ) %>%
    visLayout(randomSeed = 13)
  
  
  #--------------------------------------------------------
  # ⓫ Devolver red lista
  #--------------------------------------------------------
  red <- tagList(
    tags$h2(
      paste0("Red de coocurrencias contextuales (", tipo, "): ", obra),
      style = "text-align:center; color:#2C3E50; margin-top:10px;"
    ),
    tags$h4(
      paste0("Modularidad Louvain: ", round(modularidad, 3)),
      style = "text-align:center; color:#555;"
    ),
    vis
  )
  
  
  return(red)
}

#------------------------------------------------------------
# 6. Generar redes
#------------------------------------------------------------
generar_redes_por_obra <- function(tokens, tipo = "lematizado") {
  obras <- unique(tokens$obra)
  for (obra_i in obras) {
    message("🔹 Procesando: ", obra_i)
    tokens_obra <- tokens %>% filter(obra == obra_i)
    red <- construir_red_coocurrencias(tokens_obra, obra = obra_i, tipo = tipo)
    if (!is.null(red)) {
      nombre_salida <- paste0(
        "red_cooc_", tipo, "_",
        tools::file_path_sans_ext(basename(obra_i)), ".html"
      )
      htmltools::save_html(red,
                           file = here("outputs", "plots", nombre_salida),
                           background = "white"
      )
      message("✅ Red guardada: ", nombre_salida)
    }
  }
}


#------------------------------------------------------------
# 7. Ejecutar
#------------------------------------------------------------
generar_redes_por_obra(tokens_lematizados, tipo = "lematizado")
print("✅ Redes generadas con hover original restaurado y colores fijos.")

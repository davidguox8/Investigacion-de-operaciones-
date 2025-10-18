# Script R: Problema de asignación 3x3 + gráfica y guardado
# Instalar paquetes si no están
if(!require(clue)) install.packages("clue", repos="https://cloud.r-project.org")
if(!require(igraph)) install.packages("igraph", repos="https://cloud.r-project.org")

library(clue)
library(igraph)

# -------------------------
# 1) Definir matriz C (costos en horas)
# -------------------------
C <- matrix(c(8,6,10,
              9,12,7,
              14,9,12),
            nrow = 3,
            byrow = TRUE)
rownames(C) <- c("A","B","C")   # Trabajadores
colnames(C) <- c("T1","T2","T3") # Tareas

cat("Matriz de costos (C):\n")
print(C)

# -------------------------
# 2) Resolver asignación (método húngaro por solve_LSAP)
# -------------------------
sol <- solve_LSAP(C)  # devuelve el índice de la columna asignada por fila

assignment <- data.frame(
  Trabajador = rownames(C),
  Tarea = colnames(C)[sol],
  Costo = C[cbind(1:nrow(C), sol)]
)
cat("\nAsignación óptima:\n")
print(assignment)
cat("Costo total mínimo =", sum(assignment$Costo), "\n\n")

# -------------------------
# 3) Graficar con igraph (bipartito).        
#    - Nodos trabajadores arriba
#    - Nodos tareas abajo
#    - Aristas seleccionadas en rojo y más gruesas
# -------------------------
workers <- rownames(C)
tasks <- colnames(C)

# Crear grafo vacío y agregar vértices (primero trabajadores, luego tareas)
g <- graph.empty() %>%
  add_vertices(length(workers), name = workers, type = rep(TRUE, length(workers))) %>%
  add_vertices(length(tasks), name = tasks, type = rep(FALSE, length(tasks)))

# Agregar todas las aristas (grafo bipartito completo) con peso = costo
edge_list <- c()
edge_weights <- c()
for(i in seq_along(workers)){
  for(j in seq_along(tasks)){
    edge_list <- c(edge_list, workers[i], tasks[j])
    edge_weights <- c(edge_weights, C[i, j])
  }
}
g <- add_edges(g, edge_list)
E(g)$weight <- edge_weights

# Marcar aristas seleccionadas por la solución
E(g)$color <- "grey80"
E(g)$width <- 1
selected <- c()
for(i in seq_along(workers)){
  # get.edge.ids busca por pares de nombres
  e_id <- get.edge.ids(g, vp = c(workers[i], colnames(C)[sol[i]]))
  selected <- c(selected, e_id)
}
# Resaltar seleccionadas
E(g)$color[selected] <- "red"
E(g)$width[selected] <- 3

# Layout: colocar trabajadores en y=2 y tareas en y=1
layout <- matrix(NA, nrow = vcount(g), ncol = 2)
layout[1:length(workers), 1] <- seq(1, length(workers))
layout[1:length(workers), 2] <- 2
layout[(length(workers)+1):vcount(g), 1] <- seq(1, length(tasks))
layout[(length(workers)+1):vcount(g), 2] <- 1

# Opciones visuales
vertex_colors <- c(rep("lightblue", length(workers)), rep("lightgreen", length(tasks)))
vertex_sizes <- 30
vertex_labels <- V(g)$name

# Dibujar en la ventana de RStudio
plot(g, layout = layout,
     vertex.color = vertex_colors,
     vertex.size = vertex_sizes,
     vertex.label = vertex_labels,
     vertex.label.cex = 1.1,
     edge.label = E(g)$weight,
     main = "Asignación: trabajadores (arriba) - tareas (abajo)\nAristas rojas = asignación óptima")

# -------------------------
# 4) Guardar la gráfica como PNG (archivo en el directorio de trabajo)
# -------------------------
png_filename <- "asignacion_grafica.png"
png(width = 900, height = 600, filename = png_filename)
plot(g, layout = layout,
     vertex.color = vertex_colors,
     vertex.size = vertex_sizes,
     vertex.label = vertex_labels,
     vertex.label.cex = 1.1,
     edge.label = E(g)$weight,
     main = "Asignación: trabajadores (arriba) - tareas (abajo)\nAristas rojas = asignación óptima")
dev.off()
cat("Gráfica guardada en:", file.path(getwd(), png_filename), "\n")


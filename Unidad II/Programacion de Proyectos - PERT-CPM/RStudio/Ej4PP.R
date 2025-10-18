# Instalar librerías si no las tienes
# install.packages("DiagrammeR")
# install.packages("igraph")

library(DiagrammeR)
library(igraph)

# Definir actividades y tiempos
activities <- data.frame(
  Activity = c("A", "B", "C", "D"),
  Duration = c(2, 3, 2, 2),
  Predecessors = c("", "A", "A", "B,C")
)

# Mostrar tabla
print(activities)

# Crear las relaciones (edges)
edges <- data.frame(
  from = c("A", "A", "B", "C"),
  to = c("B", "C", "D", "D")
)

# Crear grafo
g <- graph_from_data_frame(edges, directed = TRUE)

# Calcular rutas y duración total
path_lengths <- all_simple_paths(g, from="A", to="D")
routes <- lapply(path_lengths, as_ids)

durations <- c()
for (r in routes) {
  d <- sum(activities$Duration[match(r, activities$Activity)])
  durations <- c(durations, d)
}
names(durations) <- sapply(routes, paste, collapse = " → ")

cat("\nRutas posibles y duración total:\n")
print(durations)

# Ruta crítica
critical_path <- names(durations)[which.max(durations)]
cat("\nRuta crítica:", critical_path, "Duración total:", max(durations), "días\n")

# Dibujar red
grViz("
digraph cpm1 {
  rankdir=LR;
  node [shape=circle style=filled color=lightblue];
  A -> B;
  A -> C;
  B -> D;
  C -> D;
}
")

library(DiagrammeR)
library(igraph)

# Definir actividades
activities2 <- data.frame(
  Activity = c("A", "B", "C", "D"),
  Duration = c(2, 3, 2, 1),
  Predecessors = c("", "A", "B", "C")
)

print(activities2)

# Crear relaciones
edges2 <- data.frame(
  from = c("A", "B", "C"),
  to = c("B", "C", "D")
)

# Crear grafo
g2 <- graph_from_data_frame(edges2, directed = TRUE)

# Calcular rutas
path_lengths2 <- all_simple_paths(g2, from="A", to="D")
routes2 <- lapply(path_lengths2, as_ids)

durations2 <- c()
for (r in routes2) {
  d <- sum(activities2$Duration[match(r, activities2$Activity)])
  durations2 <- c(durations2, d)
}
names(durations2) <- sapply(routes2, paste, collapse = " → ")

cat("\nRutas posibles y duración total:\n")
print(durations2)

# Ruta crítica
critical_path2 <- names(durations2)[which.max(durations2)]
cat("\nRuta crítica:", critical_path2, "Duración total:", max(durations2), "días\n")

# Dibujar red
grViz("
digraph cpm2 {
  rankdir=LR;
  node [shape=circle style=filled color=lightgreen];
  A -> B;
  B -> C;
  C -> D;
}
")

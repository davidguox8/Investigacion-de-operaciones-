# ===== PROBLEMA 5: Tráfico urbano =====
library(igraph)
edges5 <- data.frame(
  from=c("A","A","B","C","C","D","E","F"),
  to=c("B","C","D","D","E","F","F","G"),
  weight=c(3,2,5,4,6,3,2,4)
)
g5 <- graph_from_data_frame(edges5, directed=FALSE)
sp5 <- shortest_paths(g5, from="A", to="G", weights=E(g5)$weight)

V(g5)$color <- ifelse(V(g5)$name %in% sp5$vpath[[1]], "lightblue","white")
E(g5)$color <- ifelse(is.element(seq_along(E(g5)), E(g5, path=sp5$vpath[[1]])), "red","grey80")
plot(g5, edge.label=E(g5)$weight, vertex.size=35,
     main="Ruta más corta A → G")
cat("Ruta más corta:", sp5$vpath[[1]], "\n")
cat("Distancia total =", sum(E(g5)$weight[E(g5, path=sp5$vpath[[1]])]), "\n")

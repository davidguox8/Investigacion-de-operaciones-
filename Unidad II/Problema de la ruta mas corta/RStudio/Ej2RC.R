# ===== PROBLEMA 2: Transporte entre almacenes =====
library(igraph)
edges2 <- data.frame(
  from=c("W","W","X","X","Y"),
  to=c("X","Y","Y","Z","Z"),
  weight=c(3,6,2,5,4)
)
g2 <- graph_from_data_frame(edges2, directed=FALSE)
sp2 <- shortest_paths(g2, from="W", to="Z", weights=E(g2)$weight)

V(g2)$color <- ifelse(V(g2)$name %in% sp2$vpath[[1]], "lightgreen","white")
E(g2)$color <- ifelse(is.element(seq_along(E(g2)), E(g2, path=sp2$vpath[[1]])), "red","grey80")
plot(g2, edge.label=E(g2)$weight, vertex.size=35,
     main="Ruta más corta W → Z")
cat("Ruta más corta:", sp2$vpath[[1]], "\n")
cat("Distancia total =", sum(E(g2)$weight[E(g2, path=sp2$vpath[[1]])]), "\n")

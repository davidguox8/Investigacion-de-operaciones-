# ===== PROBLEMA 4: Aeropuertos conectados =====
library(igraph)
edges4 <- data.frame(
  from=c("M","M","N","N","O","P"),
  to=c("N","O","O","P","P","Q"),
  weight=c(4,3,2,7,4,6)
)
g4 <- graph_from_data_frame(edges4, directed=FALSE)
sp4 <- shortest_paths(g4, from="M", to="Q", weights=E(g4)$weight)

V(g4)$color <- ifelse(V(g4)$name %in% sp4$vpath[[1]], "lightgreen","white")
E(g4)$color <- ifelse(is.element(seq_along(E(g4)), E(g4, path=sp4$vpath[[1]])), "red","grey80")
plot(g4, edge.label=E(g4)$weight, vertex.size=35,
     main="Ruta más corta M → Q")
cat("Ruta más corta:", sp4$vpath[[1]], "\n")
cat("Distancia total =", sum(E(g4)$weight[E(g4, path=sp4$vpath[[1]])]), "\n")

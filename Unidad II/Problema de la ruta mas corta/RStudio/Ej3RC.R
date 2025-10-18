# ===== PROBLEMA 3: Transporte en planta =====
library(igraph)
edges3 <- data.frame(
  from=c("1","1","1","2","2","3","4","5"),
  to=c("2","3","6","3","4","6","5","6"),
  weight=c(7,9,14,10,15,2,6,9)
)
g3 <- graph_from_data_frame(edges3, directed=FALSE)
sp3 <- shortest_paths(g3, from="1", to="5", weights=E(g3)$weight)

V(g3)$color <- ifelse(V(g3)$name %in% sp3$vpath[[1]], "lightblue","white")
E(g3)$color <- ifelse(is.element(seq_along(E(g3)), E(g3, path=sp3$vpath[[1]])), "red","grey80")
plot(g3, edge.label=E(g3)$weight, vertex.size=35,
     main="Ruta más corta 1 → 5")
cat("Ruta más corta:", sp3$vpath[[1]], "\n")
cat("Distancia total =", sum(E(g3)$weight[E(g3, path=sp3$vpath[[1]])]), "\n")

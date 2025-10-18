# ===== PROBLEMA 1: Ruta más corta =====
if(!require(igraph)) install.packages("igraph", repos="https://cloud.r-project.org")
library(igraph)

edges1 <- data.frame(
  from = c("A","A","B","B","C","C","D","D","E"),
  to   = c("B","C","C","D","D","E","E","F","F"),
  weight = c(4,2,1,5,8,10,2,6,3)
)

g1 <- graph_from_data_frame(edges1, directed=FALSE)
sp1 <- shortest_paths(g1, from="A", to="F", weights=E(g1)$weight)
V(g1)$color <- ifelse(V(g1)$name %in% sp1$vpath[[1]], "lightgreen", "white")
E(g1)$color <- ifelse(is.element(seq_along(E(g1)), E(g1, path=sp1$vpath[[1]])), "red", "grey80")

plot(g1, edge.label=E(g1)$weight, vertex.size=35,
     main="Ruta más corta A → F")
cat("Ruta más corta:", sp1$vpath[[1]], "\n")
cat("Distancia total =", sum(E(g1)$weight[E(g1, path=sp1$vpath[[1]])]), "\n")

# ===== PROBLEMA 5: Proyectos vs Equipos =====
if(!require(clue)) install.packages("clue", repos="https://cloud.r-project.org")
if(!require(igraph)) install.packages("igraph", repos="https://cloud.r-project.org")
library(clue)
library(igraph)

# Matriz de costos
C5 <- matrix(c(11,14,6,
               8,10,7,
               9,12,8), nrow=3, byrow=TRUE)
rownames(C5) <- c("Equipo1","Equipo2","Equipo3")
colnames(C5) <- c("ProyectoA","ProyectoB","ProyectoC")

print("Matriz de costos (Equipos vs Proyectos):")
print(C5)

# Resolver con método húngaro (LSAP)
sol5 <- solve_LSAP(C5)
assignment5 <- cbind(Equipo=rownames(C5),
                     Proyecto=colnames(C5)[sol5],
                     Costo=C5[cbind(1:3,sol5)])
print(assignment5)
cat("Costo total mínimo =", sum(C5[cbind(1:3,sol5)]), "\n")

# Grafo bipartito
g5 <- graph_from_incidence_matrix(C5)
E(g5)$color <- "grey80"; E(g5)$width <- 1
for(i in 1:3){
  e <- get.edge.ids(g5, c(rownames(C5)[i], colnames(C5)[sol5[i]]))
  E(g5)$color[e] <- "red"; E(g5)$width[e] <- 3
}
plot(g5,
     vertex.color=c(rep("lightblue",3),rep("lightgreen",3)),
     vertex.size=30, vertex.label.cex=1.2,
     main="Asignación 5: Proyectos vs Equipos")

# ===== PROBLEMA 2: Camiones vs Rutas =====
library(clue); library(igraph)

C2 <- matrix(c(12,8,10,
               7,9,11,
               9,6,9), nrow=3, byrow=TRUE)
rownames(C2) <- c("C1","C2","C3")
colnames(C2) <- c("R1","R2","R3")

print("Matriz de costos (Camiones vs Rutas):")
print(C2)

sol2 <- solve_LSAP(C2)
assignment2 <- cbind(Camion=rownames(C2),
                     Ruta=colnames(C2)[sol2],
                     Costo=C2[cbind(1:3,sol2)])
print(assignment2)
cat("Combustible total mínimo =", sum(C2[cbind(1:3,sol2)]), "\n")

g2 <- graph_from_incidence_matrix(C2)
E(g2)$color <- "grey80"; E(g2)$width <- 1
for(i in 1:3){
  e <- get.edge.ids(g2, c(rownames(C2)[i], colnames(C2)[sol2[i]]))
  E(g2)$color[e] <- "red"; E(g2)$width[e] <- 3
}
plot(g2,
     vertex.color=c(rep("skyblue",3),rep("lightgreen",3)),
     vertex.size=30, vertex.label.cex=1.2,
     main="Asignación 2: Camiones vs Rutas")

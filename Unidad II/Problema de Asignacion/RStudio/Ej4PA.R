# ===== PROBLEMA 4: Máquinas vs Productos =====
library(clue); library(igraph)

C4 <- matrix(c(10,12,15,
               8,9,10,
               9,7,8), nrow=3, byrow=TRUE)
rownames(C4) <- c("M1","M2","M3")
colnames(C4) <- c("A","B","C")

print("Matriz de costos (Máquinas vs Productos):")
print(C4)

sol4 <- solve_LSAP(C4)
assignment4 <- cbind(Maquina=rownames(C4),
                     Producto=colnames(C4)[sol4],
                     Costo=C4[cbind(1:3,sol4)])
print(assignment4)
cat("Horas mínimas totales =", sum(C4[cbind(1:3,sol4)]), "\n")

g4 <- graph_from_incidence_matrix(C4)
E(g4)$color <- "grey80"; E(g4)$width <- 1
for(i in 1:3){
  e <- get.edge.ids(g4, c(rownames(C4)[i], colnames(C4)[sol4[i]]))
  E(g4)$color[e] <- "red"; E(g4)$width[e] <- 3
}
plot(g4,
     vertex.color=c(rep("orange",3),rep("lightgreen",3)),
     vertex.size=30, vertex.label.cex=1.2,
     main="Asignación 4: Máquinas vs Productos")

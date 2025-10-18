# ===== PROBLEMA 3: Profesores vs Cursos =====
library(clue); library(igraph)

C3 <- matrix(c(5,7,8,
               6,4,9,
               7,5,6), nrow=3, byrow=TRUE)
rownames(C3) <- c("P1","P2","P3")
colnames(C3) <- c("Matemáticas","Física","Historia")

print("Matriz de costos (Profesores vs Cursos):")
print(C3)

sol3 <- solve_LSAP(C3)
assignment3 <- cbind(Profesor=rownames(C3),
                     Curso=colnames(C3)[sol3],
                     Costo=C3[cbind(1:3,sol3)])
print(assignment3)
cat("Dificultad mínima total =", sum(C3[cbind(1:3,sol3)]), "\n")

g3 <- graph_from_incidence_matrix(C3)
E(g3)$color <- "grey80"; E(g3)$width <- 1
for(i in 1:3){
  e <- get.edge.ids(g3, c(rownames(C3)[i], colnames(C3)[sol3[i]]))
  E(g3)$color[e] <- "red"; E(g3)$width[e] <- 3
}
plot(g3,
     vertex.color=c(rep("lightpink",3),rep("lightgreen",3)),
     vertex.size=30, vertex.label.cex=1.2,
     main="Asignación 3: Profesores vs Cursos")

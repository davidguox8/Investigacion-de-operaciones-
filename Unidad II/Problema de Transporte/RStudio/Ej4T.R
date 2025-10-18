# ===== PROBLEMA 4 =====
library(lpSolve); library(igraph)

costs4 <- matrix(c(6,8,10,
                   9,7,4,
                   5,3,8), nrow=3, byrow=TRUE)
supply4 <- c(40,30,20)
demand4 <- c(30,40,20)

sol4 <- lp.transport(costs4, "min", row.signs=rep("<=",3), row.rhs=supply4,
                     col.signs=rep(">=",3), col.rhs=demand4)
sol4$solution
cat("Costo mínimo total =", sol4$objval, "\n")

edges4 <- data.frame(
  from=rep(c("F1","F2","F3"), each=3),
  to=rep(c("P1","P2","P3"), times=3),
  weight=as.vector(costs4),
  flow=as.vector(sol4$solution)
)
g4 <- graph_from_data_frame(edges4)
E(g4)$color <- ifelse(E(g4)$flow>0,"red","grey80")
E(g4)$width <- edges4$flow/8 + 1
plot(g4, vertex.color=c(rep("lightblue",3),rep("lightgreen",3)),
     vertex.size=40, edge.label=E(g4)$flow,
     main="Problema 4: Fábricas → Proyectos")

# ===== PROBLEMA 3 =====
library(lpSolve); library(igraph)

costs3 <- matrix(c(5,2,
                   8,4,
                   6,7), nrow=3, byrow=TRUE)
supply3 <- c(40,25,35)
demand3 <- c(45,55)

sol3 <- lp.transport(costs3, "min", row.signs=rep("<=",3), row.rhs=supply3,
                     col.signs=rep(">=",2), col.rhs=demand3)
sol3$solution
cat("Costo mínimo total =", sol3$objval, "\n")

edges3 <- data.frame(
  from=rep(c("P1","P2","P3"), each=2),
  to=rep(c("PL1","PL2"), times=3),
  weight=as.vector(costs3),
  flow=as.vector(sol3$solution)
)
g3 <- graph_from_data_frame(edges3)
E(g3)$color <- ifelse(E(g3)$flow>0,"red","grey80")
E(g3)$width <- edges3$flow/10 + 1
plot(g3, vertex.color=c(rep("lightblue",3),rep("lightgreen",2)),
     vertex.size=40, edge.label=E(g3)$flow,
     main="Problema 3: Puertos → Plantas")

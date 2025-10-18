# ===== PROBLEMA 2 =====
library(lpSolve); library(igraph)

costs2 <- matrix(c(4,8,8,
                   6,5,9,
                   8,9,6), nrow=3, byrow=TRUE)
supply2 <- c(30,50,20)
demand2 <- c(20,70,10)

sol2 <- lp.transport(costs2, "min", row.signs=rep("<=",3), row.rhs=supply2,
                     col.signs=rep(">=",3), col.rhs=demand2)
sol2$solution
cat("Costo mínimo total =", sol2$objval, "\n")

edges2 <- data.frame(
  from=rep(c("C1","C2","C3"), each=3),
  to=rep(c("T1","T2","T3"), times=3),
  weight=as.vector(costs2),
  flow=as.vector(sol2$solution)
)
g2 <- graph_from_data_frame(edges2)
E(g2)$color <- ifelse(E(g2)$flow>0,"red","grey80")
E(g2)$width <- edges2$flow/7 + 1
plot(g2, vertex.color=c(rep("lightblue",3),rep("lightgreen",3)),
     vertex.size=40, edge.label=E(g2)$flow,
     main="Problema 2: Centros → Tiendas")

# ===== PROBLEMA 5 =====
library(lpSolve); library(igraph)

costs5 <- matrix(c(3,1,7,
                   4,2,6), nrow=2, byrow=TRUE)
supply5 <- c(50,60)
demand5 <- c(30,50,30)

sol5 <- lp.transport(costs5, "min", row.signs=rep("<=",2), row.rhs=supply5,
                     col.signs=rep(">=",3), col.rhs=demand5)
sol5$solution
cat("Costo mínimo total =", sol5$objval, "\n")

edges5 <- data.frame(
  from=rep(c("P1","P2"), each=3),
  to=rep(c("M1","M2","M3"), times=2),
  weight=as.vector(costs5),
  flow=as.vector(sol5$solution)
)
g5 <- graph_from_data_frame(edges5)
E(g5)$color <- ifelse(E(g5)$flow>0,"red","grey80")
E(g5)$width <- edges5$flow/10 + 1
plot(g5, vertex.color=c(rep("lightblue",2),rep("lightgreen",3)),
     vertex.size=40, edge.label=E(g5)$flow,
     main="Problema 5: Productores → Mercados")

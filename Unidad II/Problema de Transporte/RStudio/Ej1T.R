# ===== PROBLEMA 1: Fábricas a Almacenes =====
if(!require(lpSolve)) install.packages("lpSolve", repos="https://cloud.r-project.org")
if(!require(igraph)) install.packages("igraph", repos="https://cloud.r-project.org")
library(lpSolve); library(igraph)

costs1 <- matrix(c(8,6,10,
                   9,12,13), nrow=2, byrow=TRUE)
supply1 <- c(35,50)
demand1 <- c(30,35,20)

sol1 <- lp.transport(costs1, "min", row.signs=rep("<=",2), row.rhs=supply1,
                     col.signs=rep(">=",3), col.rhs=demand1)
sol1$solution
cat("Costo mínimo total =", sol1$objval, "\n")

# Graficar red
edges <- data.frame(
  from=rep(c("F1","F2"), each=3),
  to=rep(c("A1","A2","A3"), times=2),
  weight=as.vector(costs1),
  flow=as.vector(sol1$solution)
)
g <- graph_from_data_frame(edges)
E(g)$color <- ifelse(E(g)$flow>0,"red","grey80")
E(g)$width <- edges$flow/5 + 1
plot(g, vertex.color=c(rep("lightblue",2),rep("lightgreen",3)),
     vertex.size=40, vertex.label.cex=1.2,
     edge.label=E(g)$flow,
     main="Problema 1: Fábricas → Almacenes")

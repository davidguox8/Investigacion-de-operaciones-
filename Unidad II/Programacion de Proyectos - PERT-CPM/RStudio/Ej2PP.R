library(igraph)
df <- data.frame(
  id=c("A","B","C","D","E","F"),
  preds=c("","A","A","B","C","D,E"),
  to=c(1,1,1,2,1,2),
  tm=c(2,3,2,4,2,3),
  tp=c(3,5,3,6,3,4)
)
df$te <- (df$to + 4*df$tm + df$tp)/6
edges <- do.call(rbind, lapply(1:nrow(df), function(i){
  if(df$preds[i]=="")return(NULL)
  cbind(unlist(strsplit(df$preds[i],",")), df$id[i])
}))
g <- graph_from_edgelist(as.matrix(edges), directed=TRUE)
ES<-EF<-LS<-LF<-rep(0,nrow(df));names(ES)=names(EF)=names(LS)=names(LF)=df$id
te<-setNames(df$te,df$id)
topo<-as_ids(topo_sort(g))
for(v in topo){pred<-names(neighbors(g,v,mode="in"))
ES[v]<-ifelse(length(pred)==0,0,max(EF[pred]));EF[v]<-ES[v]+te[v]}
dur_total<-max(EF);term<-names(V(g))[degree(g,mode="out")==0]
LF[term]<-dur_total;LS[term]<-LF[term]-te[term]
for(v in rev(topo)){suc<-names(neighbors(g,v,mode="out"))
if(length(suc)>0){LF[v]<-min(LS[suc]);LS[v]<-LF[v]-te[v]}}
Holg<-LS-ES;crit<-names(Holg[Holg==0])
cat("Duración esperada:",dur_total,"\nRuta crítica:",paste(crit,collapse="→"),"\n")
cols<-ifelse(V(g)$name%in%crit,"red","lightblue")
plot(g,vertex.color=cols,vertex.size=35,vertex.label.cex=1.1,edge.arrow.size=0.5,main="Red PERT - Ejercicio 2")

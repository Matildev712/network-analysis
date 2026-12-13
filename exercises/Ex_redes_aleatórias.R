require(igraph)
#Ex 7
#a
#sample_gnm <- Generate random graphs according to the G(n,m) Erdős-Rényi model - Random graph with a fixed number of edges and vertices.
rn1 <- sample_gnm(1000,25000)#ao gerra redes por este metodo gera redes não orientadas,modelo ergos reni
ecount(rn1)
deg <- degree(rn1)
table(deg) #minimo e 26 e maximo e 72
mean(deg)
ht <- mean(deg*deg)/(mean(deg)^2)#heterogeneidade
ht

#b
mean_distance(rn1)
diameter(rn1)#lmax

#c
transitivity(rn1,type="global")


#Ex8
rn8 <- sample_gnp(1000,0.05)
#a
ecount(rn8)
edge_density(rn8)

#b
deg8 <- degree(rn8)
table(deg8)
summary(deg8)
ht <- mean(deg8^2)/mean(deg8)^2
ht

#c
mean_distance(rn8)
diameter(rn8)
#d
transitivity(rn8,type="global")
transitivity(rn8,type="local")
mean(transitivity(rn8,type="local"))

#EXEMPLO MODELO SMALL WORLDS
ex <- sample_smallworld(1,20,2,0)
plot(ex)
E(ex)#listagem das ligações
table(degree(ex))
transitivity(ex,type="global")
mean_distance(ex)


set.seed(2025)
ex2 <- sample_smallworld(1,20,2,0.1)
plot(ex2)
E(ex2)
mean_distance(ex2)
transitivity(ex2,type="global")

ex3 <- sample_smallworld(2,3,1,0)
plot(ex3)
degree(ex3)
transitivity(ex3)

#Ex9
#a
rn9a <- sample_smallworld(1,100,2,0)
vcount(rn9a) 
ecount(rn9a)
transitivity(rn9a,type="global")
transitivity(rn9a,type="local")
mean_distance(rn9a)
degree(rn9a)

#b
rn9b <- sample_smallworld(1,100,2,0.01)
vcount(rn9b)
ecount(rn9b)
transitivity(rn9b,type="global")
transitivity(rn9b,type="local")
table(transitivity(rn9b,type="local"))
mean_distance(rn9b)
degree(rn9b)
table(degree(rn9b))

#c
rn9c <- sample_smallworld(1,100,2,0.1)
vcount(rn9c)
ecount(rn9c)
transitivity(rn9c,type="global")
transitivity(rn9c,type="local")
table(transitivity(rn9c,type="local"))
mean_distance(rn9c)
deg9c <- degree(rn9c)
table(degree(rn9c))
ht <- mean(deg9c^2)/mean(deg9c)^2
ht

#Ex12
degs <- c(1,2,3,2)
rn12 <- sample_degseq(degs)
plot(rn12)#nao representou lacetes
E(rn12)

#ex14
degs2 <- c(1,2,2,3,4)
rn14 <- sample_degseq(degs2)
plot(rn14)
E(rn14)


#ex 15
rn15 <- sample_pa(n=200,power=1,m=1,directed = F)
#b
vcount(rn15)
ecount(rn15)
#c
transitivity(rn15, type="global")
mean_distance(rn15)
diameter(rn15)
deg15 <- degree(rn15)
mean(deg15)
deg15
ht <- mean(deg15^2)/mean(deg15)^2
ht

#exemplo
ex4 <- sample_gnm(15,15)
plot(ex4) #por default é nao orientada

ex5 <- sample_gnp(15,0.1)
plot(ex5)#por default é não orinetada

ex6 <- sample_smallworld(1,15,1,0.1)
plot(ex6)#por default é não é orientada

ex7 <- sample_pa(15,1,1)
plot(ex7)#por default é orientada


#Ex17
rn17 <- make_graph(edge=c(1,2,1,3,2,3,3,4,3,5,4,5,5,6,5,7,6,7,7,8,7,9,8,9,2,4,4,6,6,8),n=9,directed=F);
x = 9;
for (i in 1:191) {
  rn17 <- add_vertices(rn17,1)
  new<-floor(runif(1,min=1,max=x));
  nn<-neighbors(rn17,new);
  x=x+1;
  rn17<-add_edges(rn17,c(new,x));
  newr<-runif(1);
  if (newr<0.5) {
    deg <- degree(rn17,new,mode="all");
    new1 <- floor(runif(1,min=1,max=deg));
    rn17 <- add_edges(rn17,c(x,nn[new1])) }
  else {
    new2<-new;
    while (new==new2) new2<-floor(runif(1,min=1,max=x-1));
    rn17<-add_edges(rn17,c(new2,x))};
}
plot(rn17)
#b
vcount(rn17)
ecount(rn17)
#c
transitivity(rn17, type="global")
mean_distance(rn17)
diameter(rn17)
deg17 <- degree(rn17)
mean(deg17)
deg17
table(deg17)
ht <- mean(deg17^2)/mean(deg17)^2
ht

#ex18
rn18 <- make_graph(edge=c(1,2,1,3,2,3,3,4,3,5,4,5,5,6,5,7,6,7,7,8,7,9,8,9,2,4,4,6,6,8),n=9,directed=F);
x = 9;
for (i in 1:191) {
  rn18 <- add_vertices(rn18,1)
  new<-floor(runif(1,min=1,max=x));
  nn<-neighbors(rn18,new);
  x=x+1;
  rn18<-add_edges(rn18,c(new,x));
  newr<-runif(1);
  if (newr<0.75) {
    deg <- degree(rn18,new,mode="all");
    new1 <- floor(runif(1,min=1,max=deg));
    rn18 <- add_edges(rn18,c(x,nn[new1])) }
  else {
    new2<-new;
    while (new==new2) new2<-floor(runif(1,min=1,max=x-1));
    rn18<-add_edges(rn18,c(new2,x))};
}#a diferença entre este e o do ex 17 e que a probabilidade e masi elevada
#b
vcount(rn18)
ecount(rn18)
#c
transitivity(rn18, type="global")
mean_distance(rn18)
diameter(rn18)
deg18 <- degree(rn18)
mean(deg18)
deg18
table(deg18)
ht <- mean(deg18^2)/mean(deg18)^2
ht
which.max(deg18)#devolve o nodo com maior grau

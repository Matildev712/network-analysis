library(igraph)


#Ex 4
za <- graph("Zachary")


#a
plot(za)
cliques(za)
sapply(cliques(za),length)
largest_cliques(za)

#Ex5

ceb <- cluster_edge_betweenness(za)
plot(ceb,za)
length(ceb)
membership(ceb)#ver a que comunidade pertence cada nodo
table(membership(ceb))


#Ex7
modularity(ceb)
cfg <- cluster_fast_greedy(za)
plot(cfg,za)
length(cfg)
membership(cfg)
table(membership(cfg))
modularity(cfg)



cl <- cluster_louvain(za)
plot(cl,za)
length(cl)
membership(cl)
table(membership(cl))
modularity(cl)


cl2 <- cluster_louvain(za)
plot(cl2,za)
length(cl2)
membership(cl2)
table(membership(cl2))
modularity(cl2)

co <- cluster_optimal(za)
plot(co,za)
length(co)
membership(co)
table(membership(co))
modularity(co)

clp <- cluster_label_prop(za)
plot(clp,za)
length(clp)
membership(clp)
table(membership(clp))
modularity(clp)

clp2 <- cluster_label_prop(za)
plot(clp2,za)
length(clp2)
membership(clp2)
table(membership(clp2))
modularity(clp2)



pnorm(0.6,0.63,0.0357)
pnorm(0,3*0.01,0.005*sqrt(3))
pnorm(0,0.03,0.0087)

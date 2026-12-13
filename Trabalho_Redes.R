
library(igraph)
festa <-read_graph("trab.txt",format=c("edgelist"),directed=F)

coords <- layout_with_fr(festa, niter=1000)
plot(festa, layout= coords, vertex.size=5)

#a) Indique a dimensão e o número de ligações da rede. Determine a densidade e classifique a rede.
    vcount(festa)
    ecount(festa)
    edge_density(festa)

#b) Obtenha o grau médio e a distribuição de grau. Caracterize a distribuição de grau
#(mediana, quartis, etc.) e comente. Calcule o parâmetro de heterogeneidade. Indique o
#que pode concluir quanto à existência de hubs.

    
    deg <- degree(festa, mode="all")
    deg
    mean(deg)
    # Estatísticas descritivas do grau
    summary(deg)
    sd(deg)
    
    # Histograma da distribuição de grau
    hist(
      deg,
      breaks = 30,
      main = "Distribuição do Grau - Rede da Festa",
      xlab = "Grau(Número de ligações)",
      ylab = "Frequência de nós",
      col = "skyblue",
      border = "white"
    )

# Parâmetro de heterogeneidade
    H <- mean(deg^2) / (mean(deg)^2)
    H


#c) Estude a associação de grau e indique o que poderá concluir-se.
    assortativity_degree(festa)
    


#d) Determine a média dos comprimentos dos caminhos mais curtos. Indique o que pode
#concluir-se quanto à distância média

    distances(festa)
    mean_distance(festa)

#e) Determine os coeficientes de clustering dos nodos e da rede.
#Diga o que pode concluirse quanto à existência de triângulos.

    transitivity(festa,type="local")
    transitivity(festa,type="global")
    summary(transitivity(festa,type="local"))



#f) Efetue a decomposição de core da rede. Indique o número de conchas existentes e a
#dimensão de cada uma. Indique o que poderá concluir-se.

    kc <- coreness(festa)
    
   
    unique_kc <- sort(unique(kc))
    
    # Criar uma paleta com tantas cores quantas conchas existirem
    pal <- rainbow(length(unique_kc))
    
    # Mapear corretamente cada valor de coreness à cor correspondente
    core_colors <- pal[match(kc, unique_kc)]
    
   
    plot(festa,
         layout= coords,
         vertex.size = 5,
         vertex.color = core_colors,
         vertex.label = kc,
         vertex.label.color = "black",
         edge.color = "grey80",
         main = "Decomposição de k-core (cores únicas por concha)")
    
    table(kc)
    
    
    #Graficodo maior core
    
    max_core <- max(kc)
    max_core
    
    # Extrair apenas os nós pertencentes ao core máximo
    festa_core28 <- induced_subgraph(festa, which(kc == max_core))
    
    # Verificar quantos nós e arestas tem este núcleo
    vcount(festa_core28)
    ecount(festa_core28)

     
   plot(
  festa_core28,
  layout=coords,
  vertex.size = 6,
  vertex.color = "#ff0055",        
  vertex.label.color = rgb(0,0,0,1),  
  vertex.label.cex = 0.8,         
  edge.color = "grey60",
  main = "Subgrafo do maior core (k = 28)"
)
    
    

    
#PARTE II
   
   
  # Q1. Utilize o igraph para R para gerar uma rede, pelo modelo Preferential Attachment, com 500 nodos e com cerca de 1000 ligações. Indique os scripts utilizados e justifique.
  # Para a rede resultante:
 set.seed(0586)  
   aleatoria <- sample_pa(n=500,power = 1,m=2,directed=F)#para obtermos 1000 ligações porcada nodo 2 ligações tem de ser criadas
   deg <- degree(aleatoria)
   plot(aleatoria, 
        vertex.size = 6.5,
       # vertex.label = NA, 
       # vertex.label.color = rgb(0,0,0,1),
        vertex.color = "skyblue",
        edge.color = rgb(0,0,0,0.2), # arestas semitransparentes
        edge.width = 0.5,
        layout = layout_with_fr(aleatoria))
   
   #enfase nos hubs
   plot(aleatoria, 
        vertex.size = sqrt(deg) * 2,
        # vertex.label = NA, 
        # vertex.label.color = rgb(0,0,0,1),
        vertex.color = "skyblue",
        edge.color = rgb(0,0,0,0.2), # arestas semitransparentes
        edge.width = 0.5,
        layout = layout_with_fr(aleatoria))
   
   
  #   - determine a densidade e classifique a rede;
   edge_density(aleatoria)
  # - indique se a rede é conexa;
   is_connected(aleatoria)
  # - obtenha o grau médio e a distribuição de grau. Caracterize a distribuição de grau  (mediana, quartis, etc.) e comente;
   deg2 <- degree(aleatoria, mode="all")
   deg2
   mean(deg2)
   # Estatísticas descritivas do grau
   summary(deg2)
   sd(deg2)
   
   # Histograma da distribuição de grau
   hist(
     deg2,
     breaks = 10,
     main = "Distribuição do Grau - Rede com modelo BA",
     xlab = "Grau(Número de ligações)",
     ylab = "Frequência de nós",
     col = "skyblue",
     border = "white"
   )
  

  # - calcule o parâmetro de heterogeneidade. Indique o que pode concluir quanto à existência
  # de hubs;
   # Parâmetro de heterogeneidade
   H2 <- mean(deg2^2) / (mean(deg2)^2)
   H2
   
  # - estude a associação de grau e indique o que poderá concluir-se;
   assortativity_degree(aleatoria)
  # - determine a média dos comprimentos dos caminhos mais curtos e o diâmetro da rede. Indique o que pode concluir-se quanto à distância média;
   distances(aleatoria)
   mean_distance(aleatoria)
   diameter(aleatoria)
  # - determine os coeficientes de clustering da rede. Diga o que pode concluir-se quanto à existência de triângulos.
   transitivity(aleatoria,type="local")
   transitivity(aleatoria,type="global")
   summary(transitivity(aleatoria,type="local"))

   
   
   
  #Q2. Altere a rede obtida em Q1, considerando que cada ligação tem probabilidade de 0,1 de ser removida.
  # Para a rede resultante:
   set.seed(0586)
   
   ligacoes <- E(aleatoria)
   
   # vetor lógico: TRUE se a aresta deve ser removida
   remover <- runif(length(ligacoes)) < 0.1  
   
   sum(remover)
   
   # remover as arestas correspondentes
   Q1_mod <- delete_edges(aleatoria, ligacoes[remover])
   
   plot(Q1_mod,
        vertex.size = 6.5,
        vertex.color = "skyblue",
        edge.color = rgb(0,0,0,0.2),
        edge.width = 0.5,
        layout = layout_with_fr(Q1_mod, niter = 1000) * 2)
   
   deg5 <- degree(Q1_mod)
   plot(Q1_mod,
        vertex.size = sqrt(deg5) * 2 ,
        vertex.color = "skyblue",
        edge.color = rgb(0,0,0,0.2),
        edge.width = 0.5,
        layout = layout_with_fr(Q1_mod, niter = 1000) * 2)
   
  #   - indique o número de ligações removidas;
   length(remover_ligacoes)
  # - determine a densidade e classifique a rede;
   edge_density(Q1_mod)
  # - indique se a rede é conexa;
   is_connected(Q1_mod)
   components(Q1_mod)
  
  # - obtenha o grau médio e a distribuição de grau. Caracterize a distribuição de grau (mediana, quartis, etc.) e comente;
   deg3 <- degree(Q1_mod, mode="all")
   deg3
   mean(deg3)
   # Estatísticas descritivas do grau
   summary(deg3)
   sd(deg3)
   
   # Histograma da distribuição de grau
   hist(
     deg3,
     breaks = 10,
     main = "Distribuição do Grau - Rede Q1_mod",
     xlab = "Grau(Número de ligações)",
     ylab = "Frequência de nós",
     col = "skyblue",
     border = "white"
   )
   
  # - calcule o parâmetro de heterogeneidade. Indique o que pode concluir quanto à existência de hubs;
   H3 <- mean(deg3^2) / (mean(deg3)^2)
   H3
  # - estude a associação de grau e indique o que poderá concluir-se;
   assortativity_degree(Q1_mod)
  # - determine a média dos comprimentos dos caminhos mais curtos e o diâmetro da rede. Indique o que pode concluir-se quanto à distância média;
   distances(Q1_mod)
   mean_distance(Q1_mod)
   diameter(Q1_mod)
  # - determine o coeficiente de clustering da rede. Diga o que pode concluir-se quanto à existência de triângulos;
   transitivity(Q1_mod,type="local")
   transitivity(Q1_mod,type="global")
   summary(transitivity(Q1_mod,type="local"))
   

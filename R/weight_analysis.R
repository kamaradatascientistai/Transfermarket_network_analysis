require(ggplot2)
library(ggrepel)

edges   <- read.csv("C:/Users/maiso/Desktop/d2sn/sna/football_transferts/data/csv/edges.csv")


#both
ggplot(edges, aes(x = both)) +
          stat_density(geom = 'line', alpha = 1.5) +
          geom_histogram(aes(y = ..density..), binwidth = 1,color = 'white', fill = 'red', alpha = 0.2)+
          scale_x_continuous(
            limits = c(0, 30),
            name ='score/100'
          )+
          scale_y_continuous(
          limits = c(0, 0.4),
          name = "densité de probabilité",
          sec.axis = sec_axis( trans=~(./0.00025), name = 'nombre de liens')
        )   + 
          theme(axis.ticks.y.right = element_line(color = "red"),
                axis.line.y.right = element_line(color = 'red'),
                axis.text.y.right = element_text(color = 'red'),
                axis.title.y.right = element_text(color = 'red')) +
          ggtitle('Distribution des scores par nombre de liens') + 
  
          geom_vline(aes(xintercept=11.5),color="blue", linetype="dashed", size=0.2)+
          geom_vline(aes(xintercept=18.5),color="red", linetype="dashed", size=0.2)

sum(edges$both<11.5)/nrow(edges)

sum(edges$both>=18.5)/nrow(edges)

1-sum(edges$both<11.5)/nrow(edges) -sum(edges$both>=18.5)/nrow(edges)

#money
ggplot(edges, aes(x = tr_mio)) +
  stat_density(geom = 'line', alpha = 1.5) +
  geom_histogram(aes(y = ..density..), binwidth = 1,color = 'white', fill = 'red', alpha = 0.2)+
  scale_x_continuous(
    limits = c(0, 50),
    name ='montant en millions'
  )+
  scale_y_continuous(
    limits = c(0, 0.15),
    name = "densité de probabilité",
    sec.axis = sec_axis( trans=~(./0.000055), name = 'nombre de liens')
  )   + 
  theme(axis.ticks.y.right = element_line(color = "red"),
        axis.line.y.right = element_line(color = 'red'),
        axis.text.y.right = element_text(color = 'red'),
        axis.title.y.right = element_text(color = 'red')) +
  ggtitle('Distribution montants par lien') + 
  
  geom_vline(aes(xintercept=11.5),color="blue", linetype="dashed", size=0.2)+
  geom_vline(aes(xintercept=18.5),color="red", linetype="dashed", size=0.2)



#distribtuion by in/out degree

network_stats <- read.csv("C:/Users/maiso/Desktop/d2sn/sna/football_transferts/data/csv/network_stats.csv")

ggplot(network_stats, aes(x=indegree, y=outdegree,label=Label)) +   
  geom_text_repel() +

  geom_point()+
  geom_smooth(method=lm)+scale_x_continuous(
    name ="In degree sens vente"
  )+
  scale_y_continuous(
    name = "Outdegree sens achat"
  )+
  ggtitle('Indegree vs outdegree')

summary(network_stats$degree)

#effectif liens

ggplot(data=data.frame(table(edges$cnt)), aes(x=Var1, y=Freq)) +
  geom_bar(stat="identity", fill="skyblue")+
  theme_minimal()+scale_x_discrete(
    name ='Nombre de transferts'
  )+
  scale_y_continuous(
    name = "Nombre de liens"
  ) +
  ggtitle('Fréquence des transferts par lien')

#transferts vs montant


ggplot(edges, aes(x=tr_mio, y=cnt)) +   
  #geom_text_repel() +
  
  geom_point()+
  geom_smooth(method=lm)+scale_x_continuous(
    name ="Montant du lien en  millions d'euros"
  )+
  scale_y_continuous(
    name = "Nombre de transferts du lien"
  )+ geom_text(x = 25, y = 300, label = lm_eqn(edges), parse = TRUE) +
  ggtitle('Fréquence des transferts vs montants transferts')


summary(lm(tr_mio ~ cnt, edges)
)

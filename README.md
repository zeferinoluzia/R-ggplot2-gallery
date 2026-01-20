# R-ggplot2-gallery
All my R scripts using ggplot to create some cool graphics. 

## Stacked barcharts within grouped barchart

 ```r
# importing data
setwd("C:\\Users\\luzia\\OneDrive\\Área de Trabalho")
#Libs
library(reshape2)
library(ggplot2)

# organizing data to show in this order
list2$person <- factor(list2$person, levels = c("March", "April", "May", "June", "July", "August", "September", "October", "November", "December"))

#plot
ggplot(list2, aes(x = cat, y = value, fill = Lineage)) + 
  geom_bar(stat = 'identity', position = 'stack') + facet_grid(~ person)+ scale_fill_manual(values=c("#816C58", "#D24900", "#613318","#855723","#B99C6B","#8F3B1B","#D57500")) +
  ylab("Whole Genomes") + xlab(NULL) + theme(axis.text.x = element_text(size = 8), axis.title.x =element_text(size = 8))

#saving 
ggsave("C:\\Users\\luzia\\OneDrive\\Área de Trabalho\\tiff4.tiff",width=15,height=8,dpi=1200)
```
<img width="18000" height="9600" alt="png4" src="https://github.com/user-attachments/assets/a6922f25-08b2-4186-a1e0-5ba263bebfa6" />

## Barchart for 16S generas abudance 
 ```r
# Libraries  --------------------------------------------------------------

library(reshape2)
library(ggplot2)
library(tidyverse)
library(ggstream)
library(ggridges)
library(scales)
library(dplyr)
library(tidyr)


# Data modification  ------------------------------------------------------------

data15 <- `15_dias`  %>%
  group_by(x, Generos) %>%
  summarise(n = sum(value)) %>%
  mutate(percentage = n / sum(n))

data_A <- Amontada  %>%
  group_by(x, Generos) %>%
  summarise(n = sum(value)) %>%
  mutate(percentage = n / sum(n))


# plot --------------------------------------------------------------------

col1 <- c("#F19C79", "#D24900", "#625834","#2D1E2F","#B99C6B","#8F3B1B","#D57500","#293132","#474044","#F2BAC9","#547AA5")
col2 <- c("#DAEDBD","#7DBBC3","#2F2504","#B20D30","#C17817","#2A4D14","#FFCAD4","#45425A","#084887","#109648")
col4 <- c("#DAEDBD","#B20D30","#7DBBC3","#2F2504","#C17817","#2A4D14","#FFCAD4")

bd <- ggplot(data_A, aes(x="", y=percentage, fill=Generos)) + geom_bar(width = 1, stat = "identity",alpha = 0.8) + 
  scale_fill_manual(values=col4) + facet_grid(~x) +
  ylab(NULL) + xlab(NULL) + #titulos
  theme_minimal()+ scale_y_continuous(labels=scales::percent)+ theme(strip.text = element_text(size=15.5))
bd + theme(axis.text.y = element_text(size = 13), axis.title.y =element_text(size = 20),legend.title=element_text(size=17),legend.text=element_text(size=15))

#saving
ggsave("C:\\Users\\luzia\\OneDrive\\Área de Trabalho\\Amontada.png",width=15,height=8,dpi=1200)
 ```
 <img width="18000" height="9600" alt="15dias" src="https://github.com/user-attachments/assets/e6f4a1c8-7661-451c-b5ca-7c33cb2e3a31" />

 ```r
library(reshape2)
library(ggplot2)
library(tidyverse)
library(ggstream)
library(ggridges)
library(scales)
library(dplyr)
library(tidyr)


da_gen <- ninho_generos  %>%
  group_by(especie, genero) %>%
  summarise(n = sum(value)) %>%
  mutate(percentage = n / sum(n))

corl <- c("#E07A5F","#3D405B","#81B29A","#F2CC8F","#036016","#FFA9E7","#9395D3","#313715","#FCFC62","#E7DFE8","#601700","#50B2C0","#C6D8AF","#98DFEA","#BB9F06","#657153","#41521F","#3C91E6")

da_gen$especie <- factor(da_gen$especie, levels = c("P. cuvieri", "L. vastus", "A. hylaedactyla"))
bp <- ggplot(da_gen, aes(x="", y=percentage, fill=genero)) + geom_bar(width = 1, stat = "identity",alpha = 0.8) + 
  scale_fill_manual(values=corl) + facet_grid(~especie) + scale_y_continuous(labels=scales::percent) +
  ylab("Percentage of sequences") + xlab(NULL) + theme_minimal() + theme(strip.text = element_text(size=18))
#tamanhos da legenda/eixos

bp

bp +  theme(axis.text.y = element_text(size = 20), axis.title.y =element_text(size = 20),legend.title=element_text(size=15),legend.text=element_text(size=12)) #mudar facet grid font size
ggsave("C:\\Users\\luzia\\OneDrive\\Área de Trabalho\\barras_per2.png",width=15,height=8,dpi=1200)


# pelo menos 2 generos ----------------------------------------------------

da_less <- oth_less  %>%
  group_by(especie, genero) %>% #a ordem disso influencia em ficar a barra cheia ou nn 
  summarise(n = sum(value)) %>%
  mutate(percentage = n / sum(n))

col2 <- c("#DAEDBD","#7DBBC3","#2F2504","#B20D30","#C17817","#2A4D14","#FFCAD4","#45425A","#084887","#109648")

da_less$especie <- factor(da_less$especie, levels = c("P. cuvieri", "L. vastus", "A. hylaedactyla"))
da_less$genero <- factor(da_less$genero, levels = c("Comamonas","Enterobacter","Bacillus","Chryseobacterium","Pseudomonas", "Aeromonas","Serratia","Acidovorax","Kurthia","Others"))
bl <- ggplot(da_less, aes(x="", y=percentage, fill=genero)) + geom_bar(width = 1, stat = "identity",alpha = 0.8) + 
  scale_fill_manual(values=col2) + facet_grid(~especie) + scale_y_continuous(labels=scales::percent) +
  ylab(NULL) + xlab(NULL) + theme_minimal() + theme(strip.text = element_text(size=18,face="italic")) #muda p/italico
#tamanhos da legenda/eixos

bl + theme(axis.text.y = element_text(size = 20), axis.title.y =element_text(size = 20),legend.title=element_blank(),legend.text=element_text(size=20,face="italic")) #mudar facet grid font size


ggsave("C:\\Users\\luzia\\OneDrive\\Área de Trabalho\\ordfinal.tiff",width=15,height=10,dpi=1200)
 ```
<img width="18000" height="12000" alt="ordfinal" src="https://github.com/user-attachments/assets/ff4289d4-35e4-4da1-ac05-91b813b8128a" />

## Phylum Pizza Charts 
 ``` r
 # libraries ---------------------------------------------------------------

library(ggplot2)
library(dplyr)
library(ggpubr)

#pizzachart

# data modification -------------------------------------------------------

data2 <- pc_pizza  %>%
  group_by(Phylum) %>%
  summarise(n = sum(value)) %>%
  mutate(percentage = n / sum(n))

data3 <- lv_pizza  %>%
  group_by(Phylum) %>%
  summarise(n = sum(value)) %>%
  mutate(percentage = n / sum(n))

data4 <- ah_pizza  %>%
  group_by(Phylum) %>%
  summarise(n = sum(value)) %>%
  mutate(percentage = n / sum(n))

data5 <- tl_pizza  %>%
  group_by(Phylum) %>%
  summarise(n = sum(value)) %>%
  mutate(percentage = n / sum(n))

# color -------------------------------------------------------------------

col5 <- c("#92140C","#001524","#548C2F","#FF7D00")


# plot --------------------------------------------------------------------

pc <- ggplot(data2, aes(x="", y=percentage, fill=Phylum)) +
  geom_bar(stat="identity") +  scale_fill_manual(values=col5) +
  coord_polar("y", start=0) + theme_void() +  theme(legend.position="none")

lv <- ggplot(data3, aes(x="", y=percentage, fill=Phylum)) +
  geom_bar(stat="identity") +  scale_fill_manual(values=col5) +
  coord_polar("y", start=0) + theme_void() +  theme(legend.position="none")

ah <- ggplot(data4, aes(x="", y=percentage, fill=Phylum)) +
  geom_bar(stat="identity") +  scale_fill_manual(values=col5) +
  coord_polar("y", start=0) + theme_void() +  theme(legend.position="none")

tl <- ggplot(data5, aes(x="", y=percentage, fill=Phylum)) +
  geom_bar(stat="identity") +  scale_fill_manual(values=col5) +
  coord_polar("y", start=0) + theme_void() 

# ploting together --------------------------------------------------------

ggarrange(pc, lv, ah, tl + rremove("x.text"), 
          labels = c("A", "B", "C","D"),
          ncol = 1, nrow = 4)


# saving ------------------------------------------------------------------

ggsave("C:\\Users\\luzia\\OneDrive\\Área de Trabalho\\tl.png",width=15,height=8,dpi=1200)

adjusted at GIMP! (TEXT AND STUFF)
 ```
<img width="9683" height="9568" alt="phylum" src="https://github.com/user-attachments/assets/c5af20ac-f214-4bd0-95bd-0924ab53d5f5" />





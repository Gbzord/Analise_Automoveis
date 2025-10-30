library(dplyr)
library(data.table)
library(readr) # Pra uso do read_csv()

dados <- read_csv("C:/Users/36129382024.2n/Downloads/dados_shiny_2022081822.csv")

colnames(dados)


#Modelo
#Ano
#Acessórios: 
[27] "AIR BAG"               "ALARME"               
[29] "AR CONDICIONADO"       "BLINDADO"             
[31] "CÂMERA DE RÉ"          "DIREÇÃO HIDRÁULICA"   
[33] "SENSOR DE RÉ"          "SOM"                  
[35] "TRAVA ELÉTRICA"        "VIDRO ELÉTRICO"

#UF

library(ggplot2)

modelo <- 'corolla xei 16v'
uf <- c('mt','se')

dados_select <- dados%>%filter(MODELO == modelo & UF %in% uf)

##Valor médio ao longo do tempo

mediana_data <- dados_select%>%
  group_by(DATA_COLETA_METADADOS,UF)%>%
  summarise(mediaValor =  median(VALOR))

mediana_data %>% ggplot () + 
  geom_line(aes(x = DATA_COLETA_METADADOS, y = mediaValor , group = UF, color = UF ),size = 1) 
  + ggtitle("Média Valor")




## Variação de valores por UF
## Valor min , max , medida/mediana , variacao(amplitude) , outlier


dados_select %>% 
  ggplot() +
  geom_boxplot(aes(x = UF , y = VALOR, fill = UF)) 
  + ggtitle('Variação de Preço por UF')



## Variação KM , VALOR e UF
dados_select %>% ggplot()+
                    geom_point(aes(x = QUILOMETRAGEM , y = VALOR, color = UF))+
                    ggtitle('Distribuição do Valor e KM por UF')

## Frequência relativa do cambio dos automoveis
#Barras (vertical/horizontal) - pizza()
freq_cambio <- dados_select  %>%
  group_by(CÂMBIO) %>%
  summarise(qtd = n()) %>%
  #adicionar coluna a nova base
  mutate(prop = qtd/sum(qtd)*100) %>%
  #posição do y gerar (pizza)
  mutate(ypos = cumsum(prop) - 0.5*prop)

freq_cambio %>% ggplot(aes(x = '', y=prop , fill = CÂMBIO )) +
    geom_bar(stat='identity') +
    coord_polar( 'y' , start = 0) +
    theme_void() + theme(legend.position = "none")+
    geom_text(aes(y = ypos , label = paste(CÂMBIO,'\n', round(prop,2),'%')), color = 'white', size =6)+
ggtitle ('Quantidade por CAMBIO')


## Variação de Preço/Valor por tipo de anúncio
## Frequência por direção  (hidraulica , eletrica . mecanica etc...)


## Frequência por cor

dados_select %>%
  group_by(COR) %>%
  summarise(QTD = n()) %>%
  ggplot() + geom_bar(aes(x = reorder(COR,QTD) , fill = QTD,y = QTD), stat = 'identity') +
  xlab('COR') + ggtitle("Quantidade por cor") +
  theme(legend.position = 'none')


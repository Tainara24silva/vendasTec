vendasTec <- read.csv("C:/Users/EFG/Downloads/vendasTec - Página1.csv")
head(vendasTec)

#Criando uma nova coluna chamada de faturamento
vendasTec$faturamento <- vendasTec$quantidade * vendasTec$preco_unitario
head(vendasTec)

#produtos mais vendidos(qtd)
library(dplyr)

produto_mais_vendido <-vendasTec %>%
  group_by(mercadoria) %>%
  summarise(
    total_vendido = sum(quantidade),
    faturamento_total = sum(faturamento),
    media_venda = mean(quantidade)
  )
produto_mais_vendido

#03 Faturamento do mes
faturamento_mensal <- vendasTec %>%
  group_by(mes)%>%
  summarise(total_faturamento = sum(faturamento))
faturamento_mensal

#04 Grafico de faturamento mensal
library(ggplot2)
ggplot(faturamento_mensal, aes(x=mes, y=total_faturamento, group = 1)) +
  geom_line(size=1.2) +
  geom_point(size=3) +
  labs(
    title = "Faturamento Mensal",
    x= "Mês",
    y="Total Faturado"
  )
# 05 Produto mias vendido (gráficos de barras)
ggplot(produto_mais_vendido, aes(x=mercadoria, y=total_vendido))+
  geom_bar(stat="identity")+
labs(
  title = "Quantidade vendida por produtos",
  x="Produto",
  y="Quantidade"
)

# limpar ambiente
rm(list = ls())

## fazer uma profecia(previsão) de vendas

#install
#install.packages("tidyverse")
#install.packages("fpp2")

# carregar bibliotecas
library(tidyverse)
library(fpp2)

# importar ficheiro csv
sales <- read.csv("real_sales_per_day.csv")

#ver nome das colunas
colnames(sales)

# transformar em séries temporal
?ts

sales_ts <- ts(sales[,2], start = c(1992,1), frequency = 12)

# visualizar a série temporal
autoplot(sales_ts) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$") + 
  theme_minimal()

# criar a 1st dif
D_sales <- diff(sales_ts)

# visualizar a série temporal em diferenças
autoplot(D_sales) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$") + 
  theme_minimal()

#gráfico sazonal
ggseasonplot(sales_ts) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$")

## subseries
ggsubseriesplot(sales_ts) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$")

# random walk - modelo de previsão mais simples
?snaive

# Estimar o modelo com sazonalidade
fit_snaive <- snaive(D_sales)
summary(fit_snaive)
checkresiduals(fit_snaive)


# Estimar o modelo sem sazonalidade
fit_snaive_noseason <- naive(D_sales)
summary(fit_snaive_noseason)

#grafico com previsões com sazonalidade
autoplot(fit_snaive) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$")

# grafico com previsões sem sazonalidade
autoplot(fit_snaive_noseason) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$")

#alisamento exponencial
?ets

#esimar o modelo
fit_ets <- ets(sales_ts)
summary(fit_ets)
checkresiduals(fit_ets)

#grafico da decomposição da série
autoplot(fit_ets) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$")

# previsões para os próximos 12 meses (h)
forecast_ets <- forecast(fit_ets, h = 12)
autoplot(forecast_ets) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$")

# estimar modelo auto ARIMA - SARIMA 
fit_arima <- auto.arima(sales_ts, d=1,D=1,stepwise = FALSE, trace=TRUE, approximation = FALSE)
summary(fit_arima)
checkresiduals(fit_arima)

sqrt(39129) #calcular raiz quadrada

# previsão para os próximos 12 meses	
forecast_arima <- forecast(fit_arima, h = 12)
autoplot(forecast_arima) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$")

?autoplot
#
autoplot(forecast_arima, include = 60) + 
  ggtitle("Vendas mensais") +
  ylab("Vendas M$")

# ver valores da previsão
forecast_arima

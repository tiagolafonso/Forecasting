#limpar ambiente
rm(list = ls())

library(tidyverse)
library(fpp2)
library(quantmod)

# novartis - getSymbols (quantmod)
novartis <- getSymbols("NVS",
          auto.assign = FALSE,
          from = "2015-01-01",
          to = "2016-01-01")

# visualizar a série temporal
plot(as.ts(novartis$NVS.Open))

#explorara dados com chartSeries
chartSeries(novartis, type= "line")
chartSeries(novartis,
  type= c("auto","line", "bars","candlestick","matchsticks"))

#PACF ggdisplay
ggtsdisplay(novartis$NVS.Open, lag.max = 20)

#auto arima
fit_arima <- auto.arima(novartis$NVS.Open,
  trace = TRUE,
  stepwise = TRUE)
summary(fit_arima)

# Estimar ARIMA (1,1,1)
fit_arima_111 <- arima(novartis$NVS.Open, order = c(1,1,1))
summary(fit_arima_111)

sqrt(1.317)
sqrt(1.302) #ARIMA 1,1,1

# Forecast para os próximos 30 dias 
#auto arima
forecast_arima <- forecast(fit_arima, h = 30)
autoplot(forecast_arima) +
  ggtitle("Previsão do preço de abertura da Novartis") +
  ylab("Preço de abertura (USD)")

# Forecaste ARIMA 1,1,1
forecast_arima_111 <- forecast(fit_arima_111, h = 30)
autoplot(forecast_arima_111) +
  ggtitle("Previsão do preço de abertura da Novartis") +
  ylab("Preço de abertura (USD)")

#ets
fit_ets <- ets(novartis$NVS.Open)
summary(fit_ets)

# Forecast para os próximos 30 dias
forecast_ets <- forecast(fit_ets, h = 30)
autoplot(forecast_ets) +
  ggtitle("Previsão do preço de abertura da Novartis") +
  ylab("Preço de abertura (USD)")

# Será que existem diferenças entre os dias da semana?
# Será que existem oscilações positivas em algum dia da semana?

# converter para calendário
novartis<- as.data.frame(novartis)

#adicionar colunas
novartis$Date <- rownames(novartis)
novartis$Date <- as.Date(novartis$Date)


#Criar um calendário com os dias da semana
#Criar mydates
mydates <- seq(as.Date("2015-01-01"),
        as.Date("2016-01-01"),
        by = "days")

#converter para data frame
mydates_df <- data.frame(Date = mydates)

# Juntar os dados da Novartis com o calendário com merge
#full join
novartis_calendar <- merge(novartis, mydates_df,
                  by = "Date", all.y = TRUE)

# 5º dia é a segunda feira
# retirar 4 dias para começar segunda feira
novartis_calendar <- novartis_calendar[5:nrow(novartis_calendar),]

# remover domingos - 7º dia
novartis_calendar <- novartis_calendar[-seq(from=7,
  nrow(novartis_calendar),
  by = 7),]

# remover sábados - 6º dia
novartis_calendar <- novartis_calendar[-seq(from=6,
  nrow(novartis_calendar),
  by = 6),]

# preencher os valores NA com o último valor disponível 
# (feriados) (last observation carried forward)
novartis_calendar <- na.locf(novartis_calendar)

#converter para ts
hightestprice <- ts(novartis_calendar$NVS.High,
  frequency = 5)

lowestprice <- ts(novartis_calendar$NVS.Low,
  frequency = 5)


# Gráfico sazonal com o nome dos dias de trabalho 
seasonplot(hightestprice, season.labels = c("Segunda", "Terça", "Quarta", "Quinta", "Sexta"),
  main = "Preço mais alto por dia da semana",
  ylab = "Preço (USD)")

seasonplot(lowestprice, season.labels = c("Segunda", "Terça", "Quarta", "Quinta", "Sexta"),
  main = "Preço mais baixo por dia da semana",
  ylab = "Preço (USD)")

#
monthplot(hightestprice,
  main = "Preço mais alto por mês",
  ylab = "Preço (USD)")

monthplot(hightestprice, base = median, col.base = "red",
  main = "Preço mais alto por mês",
  ylab = "Preço (USD)")

monthplot(lowestprice, base = median, col.base = "red",
  main = "Preço mais baxio por mês",
  ylab = "Preço (USD)")

plot(stl(hightestprice, s.window = "periodic"))

# 2 plots
par(mfrow = c(1,2), las = 1, bty = "l")
monthplot(hightestprice, base = median, col.base = "red",
  labels = c("Seg", "Ter", "Qua", "Qui", "Sex"),
  col = "darkgrey", lwd = 1.5,
  xlab = "Dia da semana",
  main = "Preço mais alto por dia",
  ylab = "Preço (USD)")
monthplot(lowestprice, base = median, col.base = "red",
  labels = c("Seg", "Ter", "Qua", "Qui", "Sex"),
  col = "darkgrey", lwd = 1.5,
  xlab = "Dia da semana",
  main = "Preço mais baixo por dia",
  ylab = "Preço (USD)")
par(mfrow = c(1,1))


#

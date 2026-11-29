#limpar
rm(list = ls())

#carregar pacotes
library(fpp2)
library(tidyverse)
library(readxl)

# importat ficheiro ipi_monthly.xlsx folha1
ipi <- read_excel("ipi_monthly.xlsx", sheet = "Folha1")

#converter para objeto de série temporal
ipi_ts <- ts(ipi[,2], start = c(2000, 1), frequency = 12)

# visualizar a série temporal
autoplot(ipi_ts) + 
  ggtitle("Índice de Produção Industrial") +
  ylab("IPI") + 
  theme_minimal()

# Criar 1st dif
D_ipi <- diff(ipi_ts)

# visualizar a série sazonal
autoplot(D_ipi) + 
  ggtitle("Índice de Produção Industrial") +
  ylab("IPI")+ 
  theme_minimal()

#subseries
ggsubseriesplot(D_ipi) + 
  ggtitle("Índice de Produção Industrial") +
  ylab("IPI")+
  theme_minimal()

# estimar random walk sem sazonalidade
fit_naive <- naive(D_ipi)
summary(fit_naive)

#sigma 26.104

#verificar resíduos do modelo
checkresiduals(fit_snaive)

# Estimar modelo com sazonalidade
fit_snaive <- snaive(D_ipi)
summary(fit_snaive)

#sigma residual: 6.9765

#verificar resíduos do modelo
checkresiduals(fit_snaive)

# grafico com previsões sem sazonalidade
autoplot(fit_snaive) + 
  ggtitle("Índice de Produção Industrial") +
  ylab("IPI")+ 
  theme_minimal()

#grafico com previsões com sazonalidade
autoplot(fit_snaive) + 
  ggtitle("Índice de Produção Industrial") +
  ylab("IPI") + 
  theme_minimal()

# alisamento exponencial
fit_ets <- ets(ipi_ts)
summary(fit_ets)

#sigma:  0.0489

#verificar resíduos do modelo
checkresiduals(fit_ets)

#grafico da decomposição da série
autoplot(fit_ets) + 
  ggtitle("Índice de Produção Industrial") +
  ylab("IPI")+ 
  theme_minimal()

# previsão para os próximos 36 meses
forecast_ets <- forecast(fit_ets, h = 36)
autoplot(forecast_ets) + 
  ggtitle("Índice de Produção Industrial") +
  ylab("IPI") + 
  theme_minimal()


#estimar modelo ARIMA - SARIMA
fit_arima <- auto.arima(ipi_ts, d=1,D=1,stepwise = FALSE, trace=TRUE, approximation = FALSE)
summary(fit_arima)

#sigma: 5.272571

#verificar resíduos do modelo
checkresiduals(fit_arima)

# previsão para os próximos 36 meses
forecast_arima <- forecast(fit_arima, h = 36)
autoplot(forecast_arima) + 
  ggtitle("Índice de Produção Industrial") +
  ylab("IPI")

#ver valores
forecast_arima


# Criar um ficheiro csv com os valores reais e as previsões dos modelos ets
results <- data.frame(
  Date = seq(as.Date("2026-01-01"), by = "month", length.out = 36),
  ETS_Forecast = forecast_ets$mean,
  ARIMA_Forecast = forecast_arima$mean
)

#
library(openxlsx)
#criar ficheiro excel
write.xlsx(results, "forecast_results.xlsx", rowNames = FALSE)

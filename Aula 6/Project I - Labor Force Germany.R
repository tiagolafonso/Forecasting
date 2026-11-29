# ==============================================================================
# Project I - Labor Force Germany
# Análise da Força de Trabalho na Alemanha (1990-2019)
# Métodos Econométricos - 2º Ciclo
# ==============================================================================

# --- 1. Carregar pacotes necessários -------------------------------------------

library(readxl)     # Leitura de ficheiros Excel
library(forecast)   # Modelação e previsão de séries temporais
library(tseries)    # Testes de estacionariedade (ADF, KPSS)
library(lmtest)     # Testes de diagnóstico (Breusch-Godfrey, etc.)
library(ggplot2)    # Visualização gráfica

# --- 2. Importação e preparação dos dados -------------------------------------

dados <- read_excel("lb_ger.xlsx")

# Criar objeto de série temporal (dados anuais, início em 1990)
y <- ts(dados$lb, start = 1990, frequency = 1)

# --- 3. Análise exploratória --------------------------------------------------

# Gráfico da série temporal
autoplot(y) +
  labs(title = "Força de Trabalho na Alemanha (1990–2019)",
       x = "Ano", y = "Milhões de pessoas") +
  theme_minimal()

# Estatísticas descritivas
summary(y)

# --- 4. Testes de estacionariedade --------------------------------------------

# Teste ADF (Augmented Dickey-Fuller)
# H0: A série tem raiz unitária (não estacionária)
adf_test <- adf.test(y)
print(adf_test)

# Teste KPSS
# H0: A série é estacionária
kpss_test <- kpss.test(y)
print(kpss_test)

# --- 5. Diferenciação (se necessário) -----------------------------------------

# Número de diferenças sugerido
ndiffs(y)

# Série diferenciada
dy <- diff(y)

# Gráfico da série diferenciada
autoplot(dy) +
  labs(title = "Primeira Diferença da Força de Trabalho",
       x = "Ano", y = "Variação (milhões)") +
  theme_minimal()

# Testes de estacionariedade na série diferenciada
adf.test(dy)
kpss.test(dy)

# --- 6. Análise ACF e PACF ---------------------------------------------------

# ACF e PACF da série original
Acf(y, main = "ACF - Série Original")
Pacf(y, main = "PACF - Série Original")

# ACF e PACF da série diferenciada
Acf(dy, main = "ACF - Primeira Diferença")
Pacf(dy, main = "PACF - Primeira Diferença")

# --- 7. Estimação do modelo ARIMA ---------------------------------------------

# Seleção automática do modelo ARIMA (critério AICc)
modelo_auto <- auto.arima(y, seasonal = FALSE, stepwise = FALSE, approximation = FALSE)
summary(modelo_auto)

# Modelo ARIMA manual (exemplo: ARIMA(1,1,0))
modelo_manual <- Arima(y, order = c(1, 1, 0))
summary(modelo_manual)

# Comparação de modelos via critérios de informação
cat("\n--- Critérios de Informação ---\n")
cat("Modelo auto.arima - AICc:", modelo_auto$aicc, "\n")
cat("Modelo ARIMA(1,1,0) - AICc:", modelo_manual$aicc, "\n")

# --- 8. Diagnóstico dos resíduos ---------------------------------------------

# Resíduos do modelo selecionado
checkresiduals(modelo_auto)

# Teste de Ljung-Box (autocorrelação dos resíduos)
Box.test(residuals(modelo_auto), lag = 10, type = "Ljung-Box")

# Teste de normalidade dos resíduos (Shapiro-Wilk)
shapiro.test(residuals(modelo_auto))

# --- 9. Previsão --------------------------------------------------------------

# Previsão para os próximos 5 anos
previsao <- forecast(modelo_auto, h = 5)
print(previsao)

# Gráfico da previsão
autoplot(previsao) +
  labs(title = "Previsão da Força de Trabalho na Alemanha",
       x = "Ano", y = "Milhões de pessoas") +
  theme_minimal()

# --- 10. Modelo de tendência linear -------------------------------------------

# Regressão linear simples: lb = a + b*t
tempo <- time(y)
modelo_lm <- lm(y ~ tempo)
summary(modelo_lm)

# Teste de Breusch-Godfrey para autocorrelação nos resíduos
bgtest(modelo_lm)

# Teste de Durbin-Watson
dwtest(modelo_lm)

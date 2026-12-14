##Disciplina: Análise de Séries Temporiais ##
##Docente: Suélio Alves de Moura##
##Discente: Arthur Victor Ramos Vidal De Negreiros##
##Atividade Aplicada - entrega 27/10/2026 - base própria: pedidos diários da "Pizzaria A"##

## Este script junta, na ordem das aulas, os scripts passados pelo professor:
##   PARTE 1 - DATA_SET_NO_R.R
##   PARTE 2 - AULA_PRATICA.R (suavização exponencial)
##   PARTE 3 - AULAS_20OUT2026_22OUT2026.R (processos não estacionários / SARIMA)
## (o script AULA_PRATICA_CONTINUACAO.R, de verossimilhança, não entra: ele usa um vetor de
##  exemplo e não a série, então não faz parte da análise da base)
## As bases de exemplo das aulas foram trocadas pela base própria. Linhas modificadas: # [ALTERADO].
## Como todas as bases de exemplo viraram a mesma série, os gráficos que se repetiam foram
## deixados uma vez só (o que foi retirado está indicado com # [REMOVIDO - repetido]).
##
## Base: base_pizzaria_A.xlsx, aba "Dados" - 287 dias (13/08/2018 a 26/05/2019) = 41 semanas.
## Série DIÁRIA com ciclo SEMANAL -> frequency = 7 (no lugar do 12 das séries mensais das aulas).
## Por isso as defasagens pensadas para dados mensais (12, 24, 36, 48) viraram múltiplos de 7.
##
## EIXO DO TEMPO: com frequency = 7 o R conta o tempo em semanas (1, 2, ..., 41) e era isso que
## aparecia no eixo x (0, 10, 20...). Nos gráficos abaixo o eixo x mostra os MESES (ago/18 ... mai/19)
## e nas FAC/FACP a defasagem aparece em DIAS (1, 2, ..., 21) no lugar de 0.5, 1.0, 1.5 (semanas).


###########################################################################
#### PARTE 1 - DATA_SET_NO_R.R
###########################################################################

##Disciplina: Análise de Séries Temporiais ##
##Docente: Suélio Alves de Moura##

#definir o diretório de trabalho#
#setwd("caminho/da/pasta/do/repositorio")  # [ALTERADO] defina aqui a pasta onde está a base_pizzaria_A.xlsx

#### Data sets no R
library(readxl)                                                                    # [ALTERADO] pacote para ler a base
library(forecast)                                                                  # [ALTERADO]
library(fpp2)                                                                      # [ALTERADO]
dados_excel <- read_xlsx("base_pizzaria_A.xlsx", sheet = "Dados")                  # [ALTERADO] base própria no lugar de data()
dados_excel$data <- as.Date(dados_excel$data)                                      # [ALTERADO] data no formato Date
head(dados_excel)
View(dados_excel)
ts_pedidos <- ts(data = dados_excel$pedidos, start = c(1,1), frequency = 7)        # [ALTERADO] série diária, ciclo semanal
ts_pedidos   ## pedidos por dia  # [ALTERADO] no lugar de AirPassengers / lynx / Nile / USAccDeaths

start(ts_pedidos)  ## onde a série temporal inicia   # [ALTERADO] base
end(ts_pedidos)   ## onde a série temporal termina   # [ALTERADO] base
class(ts_pedidos) ## informa a classe dos dados      # [ALTERADO] base

## [ALTERADO] Eixo x em meses ------------------------------------------------------------
## Cada mês ganha uma marca no eixo, no dia 1 do mês (vale também para os 14 dias de previsão).
meses_pt  <- c("jan","fev","mar","abr","mai","jun","jul","ago","set","out","nov","dez")
datas_ext <- seq(min(dados_excel$data), by = "day", length.out = nrow(dados_excel) + 14)
tempo_ext <- 1 + (0:(length(datas_ext) - 1)) / 7          # o mesmo tempo (em semanas) que o ts usa
marca     <- format(datas_ext, "%d") == "01"                # marca no dia 1 de cada mês
quebras   <- tempo_ext[marca]
rotulos   <- paste0(meses_pt[as.integer(format(datas_ext[marca], "%m"))], "/", format(datas_ext[marca], "%y"))
eixo_mes  <- scale_x_continuous(breaks = quebras, labels = rotulos, name = "Mês")              # para autoplot()
eixo_mes_base <- function() axis(1, at = quebras, labels = rotulos, cex.axis = 0.75)          # para plot()

plot(ts_pedidos,xlab='Mês',ylab='Número de pedidos',type='o',xaxt='n')  # [ALTERADO] base, rótulos e eixo de meses
eixo_mes_base()                                                           # [ALTERADO]

## [ALTERADO] mesmo gráfico destacando domingos (vermelho), segundas e terças (azul) e a média antes/depois do salto (semana 22)
domingos   <- dados_excel$dia_semana == "domingo"
seg_ter    <- dados_excel$dia_semana %in% c("segunda-feira", "terça-feira")
antes      <- dados_excel$semana <= 21
media_antes  <- mean(dados_excel$pedidos[antes])
media_depois <- mean(dados_excel$pedidos[!antes])
plot(ts_pedidos, col = "grey45", xlab = 'Mês', ylab = 'Número de pedidos', xaxt = 'n')
eixo_mes_base()
points(time(ts_pedidos)[domingos], ts_pedidos[domingos], pch = 19, col = "red", cex = 0.7)
points(time(ts_pedidos)[seg_ter], ts_pedidos[seg_ter], pch = 19, col = "blue", cex = 0.5)
segments(1, media_antes, 22, media_antes, lwd = 3, col = "darkgreen")
segments(22, media_depois, max(time(ts_pedidos)), media_depois, lwd = 3, col = "darkgreen")
abline(v = 22, lty = 2)
legend("topleft", c("domingos", "segundas e terças", "média do período"), col = c("red", "blue", "darkgreen"),
       pch = c(19, 19, NA), lty = c(NA, NA, 1), lwd = c(NA, NA, 3), bty = "n", cex = 0.8)
c(media_antes, media_depois)

#plot.ts(cbind(...))   # [REMOVIDO - repetido] só há uma série; a comparação com a média móvel está na Parte 2

aggregate(ts_pedidos,nfrequency = 1, FUN = sum) ## somas semanais   # [ALTERADO] base (com frequency 7, nfrequency 1 = semana)

aggregate(ts_pedidos,nfreq = 1, FUN = mean)  ## médias semanais     # [ALTERADO] base

##Por dia da semana
monthplot(ts_pedidos, col.base = 2, labels = c("seg","ter","qua","qui","sex","sáb","dom"),
          xlab = "Dia da semana", ylab = "Número de pedidos")  # [ALTERADO] base e rótulos (ciclo = semana)

##Extraindo uma janela
janela<-window(ts_pedidos,start=c(20,1),end=c(24,7))  # [ALTERADO] base e janela (semanas 20 a 24, onde o nível muda)
data.frame(data = dados_excel$data[134:168], pedidos = as.numeric(janela))  # [ALTERADO] mostra a janela com as datas


#Importando e visualizando os dados#
# [REMOVIDO - repetido] bloco pwt8 / write.table / read.table / plot(dados): era a leitura de uma
# base de exemplo; aqui a base própria já foi lida acima e o gráfico seria o mesmo da série.


###########################################################################
#### PARTE 2 - AULA_PRATICA.R
###########################################################################

##Disciplina: Análise de Séries Temporiais ##
##Docente: Suélio Alves de Moura##

##Unidade 1 - Análises de Séries Temporais: Modelos Univariados
## Aula: Modelos de suavização exponencial##

#Modelo de suavização exponencial##
#Instalando Bibliotecas no R#

bibliotecas = c("forecast", "fpp2", "readxl")
#install.packages(bibliotecas)   # [ALTERADO] comentado: rodar só na primeira vez

library(forecast)
library(fpp2)
library(readxl)

#Série de pedidos   # [ALTERADO] no lugar de gold / co2 / AirPassengers / woolyrnq
autoplot(ts_pedidos) + ylab("Número de pedidos") + eixo_mes  # [ALTERADO] base, rótulo e eixo de meses
decomppedidos <- decompose(ts_pedidos, type='additive')     # [ALTERADO] base
autoplot(decomppedidos) + eixo_mes                          # [ALTERADO] eixo de meses
?decompose
ggseasonplot(ts_pedidos, season.labels = c("seg","ter","qua","qui","sex","sáb","dom")) +
  xlab("Dia da semana") + ylab("Número de pedidos") + labs(colour = "Semana") + ggtitle("Pedidos por dia da semana (uma linha por semana)")  # [ALTERADO] base e rótulos (sem eles o R começa a semana no domingo e chama a semana de "year")
# [REMOVIDO - repetido] demais autoplot/decompose/ggseasonplot da mesma série e a janela "beer"

##Criando Objetos 'ts' para Séries Temporais a partir de dados reais##
# [REMOVIDO - repetido] a base e o objeto ts_pedidos já foram criados na Parte 1


#forecast::autoplot(ts_pedidos)  # [REMOVIDO - repetido] -> ver o gráfico acima
mdl1 <- ses(ts_pedidos, h =14)  # [ALTERADO] base e h (14 dias = 2 semanas)
mdl1$model
summary(mdl1)                   # [ALTERADO] resumo com AIC e medidas de erro
autoplot(mdl1) + ylab("Número de pedidos") + eixo_mes  # [ALTERADO] eixo de meses

mdl2 <- holt(ts_pedidos, h =14)  # [ALTERADO] base e h
mdl2$model
summary(mdl2)                    # [ALTERADO]
autoplot(mdl2) + ylab("Número de pedidos") + eixo_mes  # [ALTERADO] eixo de meses

#Estimando o Modelo com o R#


#serie temporal ts_pedidos suavizada utilizando media movel centrada#   # [ALTERADO]
mm_centrada_7 <- ma(ts_pedidos,order=7)    # [ALTERADO] base e ordem (7 dias = 1 semana; no original 6 meses)
mm_centrada_14 <- ma(ts_pedidos,order=14)  # [ALTERADO] base e ordem (14 dias = 2 semanas; no original 12 meses)
summary(mm_centrada_7)                     # [ALTERADO]

plot(ts_pedidos, xaxt='n', xlab='Mês', ylab='Número de pedidos')  # [ALTERADO] base e eixo de meses
eixo_mes_base()                                                   # [ALTERADO]
lines(mm_centrada_7,col="red",lty=5,lwd =2)    # [ALTERADO]
lines(mm_centrada_14,col="blue",lty=1,lwd =3)  # [ALTERADO]
legend('topleft', legend=c("ts_pedidos", "mm_centrada_7","mm_centrada_14"),  # [ALTERADO]
         bty = "n",col=c("black","red", "blue"), lty=c(1,5,1), cex=0.8,
         lwd =c(1,2,3))


#Suavização Exponencial Simples (SES) e de Holt (SEH)#
# [REMOVIDO - repetido] SES e Holt já ajustados acima (mdl1 e mdl2)

#Holt-Winters Aditivo e Multiplicativo#
# [REMOVIDO - repetido] gráficos da série e decomposição (já feitos acima)
previsao_pedidos_aditivo = hw(ts_pedidos, seasonal = "additive", PI= F)              # [ALTERADO] base
previsao_pedidos_multiplicativo = hw(ts_pedidos, seasonal = "multiplicative", PI = F) # [ALTERADO] base
previsao_pedidos_aditivo$model                                                         # [ALTERADO] parâmetros e AIC
previsao_pedidos_multiplicativo$model                                                  # [ALTERADO]
autoplot(ts_pedidos) + ylab("Número de pedidos") +                                     # [ALTERADO] base e rótulo
  autolayer(previsao_pedidos_aditivo, series="HW Add.") +                              # [ALTERADO]
  autolayer(previsao_pedidos_multiplicativo, series="HW Mult.") + eixo_mes             # [ALTERADO] eixo de meses
accuracy(previsao_pedidos_aditivo)                                                     # [ALTERADO] medidas de erro
accuracy(previsao_pedidos_multiplicativo)                                              # [ALTERADO]

## [ALTERADO] Resíduos dos modelos de suavização são ruído branco? (teste de Ljung-Box, como no SARIMA)
## lag = 14 -> testa as autocorrelações das 2 primeiras semanas (série diária, ciclo de 7 dias)
Box.test(residuals(mdl1), lag = 14, type = "Ljung-Box")                             # SES
Box.test(residuals(mdl2), lag = 14, type = "Ljung-Box")                             # Holt
Box.test(residuals(previsao_pedidos_aditivo), lag = 14, type = "Ljung-Box")         # HW aditivo
Box.test(residuals(previsao_pedidos_multiplicativo), lag = 14, type = "Ljung-Box")  # HW multiplicativo


###########################################################################
#### PARTE 3 - AULAS_20OUT2026_22OUT2026.R
###########################################################################

##Disciplina: Tópicos Avançados em Métodos Estatísticos para Ciência ##
##Docente: Suélio Moura##
# Aula: Processos não estacionários

#Instalação dos pacotes necessários
###################
#install.packages("urca") # Unit root and cointegration tests for time series data   # [ALTERADO] comentado
library(urca)
#install.packages("TSA") # Time Series Analysis                                       # [ALTERADO] comentado
library(TSA)
#install.packages("forecast") # Forecasting Functions for Time Series and Linear Models # [ALTERADO] comentado
library(forecast)
#install.packages("lmtest") # Testing Linear Regression Models                         # [ALTERADO] comentado
library(lmtest)
#install.packages("normtest") # Tests for Normality                                    # [ALTERADO] comentado
#library(normtest)   # [ALTERADO] comentado: saiu do CRAN (dá erro onde não estiver instalado) e não é usado
#install.packages("FinTS") # Analysis of Financial Time Series                         # [ALTERADO] comentado
library(FinTS)
#install.packages("xlsx") # Read, write, format Excel                                  # [ALTERADO] comentado
#library(xlsx)       # [ALTERADO] comentado: precisa de Java e não é usado (a leitura é feita com readxl)

# [REMOVIDO - repetido] leitura da base (IBC-BR -> base própria, já lida na Parte 1), gráficos da série,
# monthplot e decomposição (já feitos nas Partes 1 e 2), e os autoplot(acf/pacf) de austres/AirPassengers.

#Testar estatisticamente as percepções identificadas
#Observar a FAC (Função de Autocorrelação) e a FACP;
## [ALTERADO] a série entra como as.numeric() para o eixo "Lag" ficar em dias (1 a 21)
require(TSA)
acf(as.numeric(ts_pedidos), lag.max = 21, main = "FAC - pedidos diários", xlab = "Defasagem (dias)")    # [ALTERADO] base, lag.max (3 semanas; no original 36) e lag em dias
pacf(as.numeric(ts_pedidos), lag.max = 21, main = "FACP - pedidos diários", xlab = "Defasagem (dias)") # [ALTERADO] base e lag em dias

#Formas para o teste ADF
library(urca)
require(urca)
adf.drift <- ur.df(y = ts_pedidos, type = c("drift"), lags = 14, selectlags = "AIC")  # [ALTERADO] base e lags (2 semanas; no original 24 = 2 anos)
acf(adf.drift@res, lag.max = 21, xlab = "Defasagem (dias)")  # [ALTERADO] lag.max (3 semanas)

summary(adf.drift)

#até aqui Aula DO DIA 22/10/2026

x = Box.test(ts_pedidos, lag = 14, type="Ljung-Box")  # [ALTERADO] base e lag (padrão do R é lag = 1; 14 = 2 semanas)
print(x)

adf.drift@teststat #estatística de teste
adf.drift@cval #valores tabulados por MacKinnon (1996)
# [REMOVIDO - repetido] summary(adf.drift) - já mostrado acima

plot(diff(ts_pedidos, lag = 1, differences = 1), xaxt='n', xlab='Mês', ylab='Diferença de 1 dia')  # [ALTERADO] base e eixo de meses
eixo_mes_base()                                                                                       # [ALTERADO]

acf(as.numeric(diff(ts_pedidos, lag = 1, differences = 1)), lag.max = 21, drop.lag.0 = T,
    main = "FAC - primeira diferença", xlab = "Defasagem (dias)")  # [ALTERADO] base, lag.max e lag em dias

##Modelando a ST##
#Identificação
layout(1:2)
acf(as.numeric(diff(diff(log(ts_pedidos), lag = 1, differences = 1), lag = 7, differences = 1)), lag.max = 28, drop.lag.0 = T,
    main = "FAC - diferença simples e sazonal do log", xlab = "Defasagem (dias)")  # [ALTERADO] base, lag sazonal 7 (no original 12), lag.max 28 (no original 48), lag em dias
pacf(as.numeric(diff(diff(log(ts_pedidos), lag = 1, differences = 1),lag = 7, differences = 1)), lag.max = 28,
     main = "FACP - diferença simples e sazonal do log", xlab = "Defasagem (dias)") # [ALTERADO] base, lag sazonal 7, lag.max 28, lag em dias
layout(1)                                                                          # [ALTERADO] volta a 1 gráfico por tela

#Estimação
#modelo  SARIMA(1,1,1)(1,1,1)7    # [ALTERADO] período sazonal 7
library("forecast")
fit.ped <- Arima(ts_pedidos, order = c(1,1,1), seasonal = c(1,1,1), method = "ML", lambda = 0)  # [ALTERADO] base
summary(fit.ped)

#Verificar se os parâmetros do modelo são significativos
# função de teste de significância dos parâmetros

t.test <- function(modelo_arima){
  # estatística t
  coef <- modelo_arima$coef
  se <- sqrt(diag(modelo_arima$var.coef))
  t <- abs(coef/se)
  # Teste t
  ok <- t > qt(0.975, length(modelo_arima$x) - sum(modelo_arima$arma[c(1,2,3,4,6,7)]))
  resul <- data.frame(Coef = coef, sd = se, t = t, rej_H0 = ok)
  return(resul)
}

# teste de significância para o modelo SARIMA(1,1,1)(1,1,1)7   # [ALTERADO]
t.test(fit.ped)


#SARIMA(0,1,1)(0,1,1)7   # [ALTERADO]
fit.ped <- Arima(ts_pedidos, order = c(0,1,1), seasonal = c(0,1,1), method = "ML", lambda = 0)  # [ALTERADO] base
summary(fit.ped)

t.test(fit.ped)

#Diagnóstico
## [ALTERADO] no lugar de tsdiag(fit.ped, gof.lag = 20): mesmos 3 painéis do tsdiag
## (resíduos padronizados, FAC dos resíduos e p-valores do Ljung-Box), com o eixo x em meses
## e a defasagem em dias.
res_pad   <- residuals(fit.ped) / sqrt(fit.ped$sigma2)
p_valores <- sapply(1:21, function(L) Box.test(residuals(fit.ped), lag = L, type = "Ljung-Box")$p.value)
layout(1:3)
plot(res_pad, type = "h", xaxt = "n", xlab = "Mês", ylab = "Resíduo padronizado", main = "Resíduos padronizados")
eixo_mes_base(); abline(h = 0)
acf(as.numeric(residuals(fit.ped)), lag.max = 21, main = "FAC dos resíduos", xlab = "Defasagem (dias)")
plot(1:21, p_valores, ylim = c(0, 1), xlab = "Defasagem (dias)", ylab = "p-valor", main = "p-valores do Ljung-Box")
abline(h = 0.05, lty = 2, col = "blue")
layout(1)

#Previsão
require(forecast)
prev <- forecast(object = fit.ped, h=14, level = 0.95)  # [ALTERADO] h = 14 dias (no original 12 meses)
plot(prev, xaxt = 'n', xlab = 'Mês', ylab = 'Número de pedidos')  # [ALTERADO] eixo de meses
eixo_mes_base()                                                   # [ALTERADO]
accuracy(fit.ped)

# Projeto: Roteiro/resumo para projeção

#pacotes utilizados
library(fpp3)
library(tidyverse)
library(readxl)
library(GGally)
library(urca)

# carregar os dados 
# Caminho do arquivo 
arquivo <- "projecoes_atividade.xlsx"

# Ler a planilha "PIM_Eviews"
dados <- read_excel(
  path = arquivo,
  sheet = "PIM_Eviews")


# Converter para tsibble, ajustar os dados e selecionar as colunas
dados_pim <- dados |> 
  mutate(date = yearmonth(date)) |> 
  as_tsibble(
    index = date,                    # índice temporal
    key = NULL                       # sem chaves adicionais
  ) |> 
  select(date, PIM_INDICE, PIM_IT, IC, NUCI, ANFAVEA, ABPO, ABCR_PESADOS)# selecionar as colunas desejadas  

# 1º gráfico: visualização da serie ---------------------------------------------------------

# gráfico para série temporal da pim transformação
#esse fica visível no relatório

autoplot(dados_pim, PIM_INDICE) +
  labs(y = "Ìndice",
       x = "",
       title = "Produção Industrial Mensal - (PIM)",
       subtitle = "Indústria de Transformação")



# esse não fica visivel no relatório
autoplot(dados_pim, PIM_INDICE) +
  labs(y = "Ìndice",
       x = "",
       title = "Produção Industrial Mensal - (PIM)",
       subtitle = "Indústria de Transformação",
       caption = "Fonte: IBGE | Elaboração própria"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 18, color = "#1a1a1a"),
    plot.subtitle = element_text(hjust = 0.5, face = "italic", size = 14, color = "#555555"),
    axis.title.y = element_text(face = "bold", size = 12, color = "#333333"),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank()
  )

# Análise: O gráfico mostra uma tendência de crescimento da série até 2014. 
# A partir desse ponto, observa-se uma queda que levou a série a patamares mais baixos, 
# e permaneceu mesmo após os impactos da Covid-19 em 2020. 
# Além disso, a série apresenta um claro comportamento sazonal: em outubro ocorrem 
# picos de alta produção, enquanto em fevereiro os níveis são mais baixos.


# 2º gráfico: decomposição da serie ----------------------------
# Órgãos estatísticos costumam utilizar o método X-11 para a decomposição de séries temporais. 
# O IBGE também faz uso dessa metodologia, que será aplicada neste exercício. 
# Esse é o método mais adequado para séries econômicas, pois incorpora efeitos sazonais, 
# ajusta dias úteis, considera feriados e outros fatores de previsão. 
# Além do X-11, a decomposição de séries temporais também pode ser feita pelos métodos 
# clássicos (aditivo e multiplicativo), STL ou SEATS.

x11_dcmp <- dados_pim|>
  model(x11 = X_13ARIMA_SEATS(PIM_INDICE ~ x11())) |>
  components()
autoplot(x11_dcmp) 

x11_dcmp |> gg_subseries(seasonal) #maiores picos de produção são em outubro e os menores 
#em fevereiro



autoplot(x11_dcmp) +
  labs(
    title = "Decomposição da PIM - Indústria de Transformação",
    subtitle = "Método: x-11",
    x = "",
    caption = "Fonte: IBGE | Elaboração própria"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 18, color = "#1a1a1a"),
    plot.subtitle = element_text(hjust = 0.5, face = "italic", size = 14, color = "#555555"),
    plot.caption = element_text(hjust = 0, size = 10, face = "italic", color = "gray40")
  )


#transformação de dados -------------------------------------------------------

# Para facilitar a previsão e a análise dos modelos, será aplicada uma transformação
# dos dados em variação percentual em relação ao mesmo mês do ano anterior. Com isso,
# torna-se mais simples modelar a série em variação percentual do que em nível.
# É esperado que, dessa forma, os efeitos sazonais e de tendência sejam eliminados,
# tornando a série estacionária. A transformação em variação percentual pode ser feita
# da seguinte maneira:

dados_pim |> mutate(PIM_IT = (PIM_INDICE / lag(PIM_INDICE, 12) - 1))

# analisando preditores -----------------------------------------------------

# O objetivo é prever a PIM transformação utilizando o método ARIMA, incluindo 
#também preditores. Para a PIM transformação, algumas variáveis antecedentes 
#costumam ser bons indicativos da produção industrial.O índice ABCR reflete o 
#fluxo de veículos pesados nas rodovias, associado ao ritmo da atividade 
#econômica, já que o transporte rodoviário corresponde a grande parte do 
#transporte de cargas brasileiro. Outro indicador frequentemente utilizado é a produção 
#de autoveículos divulgada pela Fenabrave. Além dessas variáveis, serão testadas
#também variáveis da produção de papelão (ABPO), Nível de Utilização da Capacidade
#Instalada e um indicador da sondagem da indústria realizada pela FGV.

# Um passo importante, mas não determinante, é analisar a relação das váriaveis preditoras com a série 
# a ser estimada. A função ggpairs() do pacote GGally apresenta um ótimo recurso para esse
#obejtivo. Como resultado, será obtido um conjunto de gráficos que mostram a correlação,
#dispersão e distribuição dos dados com relação a série da indústria. Essa e outras análises
#serão feitas a partir do ano de janeiro de 2010 até dezembro de 2021, período que temos
#disponível para toda a base de dados que está sendo utilizada. Os 3 primeiros meses de março
#estão sendo ocultados para que a previsão possa ser feita posteriormente. 

# ocultar isso no relatório 
dados_pim_it <- dados_pim |> 
  filter(date >= yearmonth("2010 Jan") & date <= yearmonth("2021 Dec"))

pim_it_teste <- dados_pim |> tail(3)

dados_pim_it |> GGally::ggpairs(columns = 3:8)

# escrever uma análise dos dados: Ao analisar o gráfico, observa-se uma forte
# correlação positiva entre a PIM e as variáveis explicativas, especialemte 
# para ABCR e NUCI. Os gráficos de dispersão
# mostram relações positivas consistentes, embora em menor intensidade no caso da ANFAVEA.



#estacionariedade das series ---------------------------------------

# Uma propriedade importante é a estacionariedade da série. 
# Uma série temporal estacionária apresenta propriedades estatísticas constantes ao longo do tempo, 
# enquanto séries com tendência ou sazonalidade não são estacionárias. 
# Tanto a nossa série de previsão quanto os possíveis preditores estão em variação percentual ano a ano, 
# o que, na maioria dos casos, é suficiente para torná-las estacionárias. 
# Ainda assim, é importante realizar testes para confirmar essa propriedade e, quando necessário, 
# aplicar diferenciação nos dados.

#Teste de rapiz unitária
#Utilizaremos o teste de raíz unitária KPSS

dados_pim_it |> features(PIM_IT, unitroot_kpss)

# Para a PIM Transformação, o teste indica que a série é estacionária. O mesmo 
# procedimento deve ser aplicado a todas as outras variáveis candidatas a preditoras 
# do modelo. Os resultados mostraram que apenas a ABCR não apresentou comportamento 
# estacionário. Diante disso, a série foi mais uma vez diferenciada e o teste novo teste
# indicou estacionariedade.


dados_pim_it |> features(IC, unitroot_kpss)
dados_pim_it |> features(NUCI, unitroot_kpss)
dados_pim_it |> features(ANFAVEA, unitroot_kpss)
dados_pim_it |> features(ABPO, unitroot_kpss)
dados_pim_it |> features(ABCR_PESADOS, unitroot_kpss)

dados_pim_it |>
  mutate(diff_abcr = difference(ABCR_PESADOS)) |>
  features(diff_abcr, unitroot_kpss)



#uma forma adequada é usarmos o teste unitroot_ndiffs() para saber o número adequado de diferenciações 
dados_pim_it |> features(ABCR_PESADOS, unitroot_ndiffs)

#Conforme visto anteriormente, o número necessário de diferenciações é um. 
#Embora essa variável possa precisar de diferenciação, optou-se por não transformá-la
#manualmente e deixar que o ARIMA determine automaticamente o grau necessário de diferenciações. 
#Todas as outras variáveis preditoras e de interesse já são estacionárias, o 
#que acredito que trará consistência ao modelo de previsão.

# Para este exercício, foram criados diferentes modelos utilizando as variáveis 
#preditoras disponíveis.No total, foram testadas 11 combinações de modelos. 
#Dada a quantidade de variáveis preditoras,todas as combinações possíveis não
#poderiam ser testadas nesse documento. Acredito que a análise dessas 11 combinações
#permitirá escolher um modelo adequado e promissor para modelar a série da 
#indústria de transformação.

modelos_pim <-  dados_pim_it |> 
  model(modelo1 = ARIMA(PIM_IT),
        modelo2 = ARIMA(PIM_IT ~ ABPO + ANFAVEA),
        modelo3 = ARIMA(PIM_IT ~ NUCI + ANFAVEA),
        modelo4 = ARIMA(PIM_IT ~ ABPO + ANFAVEA + ABCR_PESADOS),
        modelo5 = ARIMA(PIM_IT ~ ABCR_PESADOS),
        modelo6 = ARIMA(PIM_IT ~ ABCR_PESADOS + ABPO),
        modelo7 = ARIMA(PIM_IT ~ ABPO + ANFAVEA + ABCR_PESADOS + NUCI),
        modelo8 = ARIMA(PIM_IT ~ ABPO + NUCI),
        modelo9 = ARIMA(PIM_IT ~ IC + ANFAVEA + ABCR_PESADOS),
        modelo10 = ARIMA(PIM_IT ~ IC + NUCI + ANFAVEA + ABPO + ABCR_PESADOS),
        modelo11 = ARIMA(PIM_IT ~ IC + NUCI + ABPO + ABCR_PESADOS))


#Pelo critério de seleção baseado no AICc, o modelo que apresentou melhor 
#desempenho é o Modelo 10.

report(modelos_pim) |> arrange(AICc)

report(modelos_pim[["modelo10"]][[1]]) #reportar o primeiro modelo

#O modelo selecionado como o melhor é um LM com erros ARIMA(1,0,3)(0,0,1)[12], 
#com 11 coeficientes estimados. Ele incorpora todas as cinco variáveis preditoras 
#utilizadas no exercício, que, pelo seu histórico e relação com a indústria, apresentam 
#bom poder de previsão para a PIM.

modelos_pim |>
  select(modelo10) |>
  gg_tsresiduals()

# Ao observar o gráfico dos resíduos, nota-se um bom comportamento na trajetória
# visual dos dados, sem a presença clara de uma tendência, por exemplo. O gráfico
# de autocorrelação não aponta qualquer efeito significativo nos lags, o que 
# permite inferir que os erros não estão autocorrelacionados. 
# Em seguida, introduzimos o teste Ljung-Box nos resíduos para avaliar se, de fato,
# os erros se comportam como um ruído branco.

modelo_escolhido <- modelos_pim |> select(modelo10)

augment(modelo_escolhido) |> 
  features(.innov, ljung_box, dof = 11, lag = 18)

# O teste de Ljung-Box nos resíduos do modelo10 (lag = 18) apresentou p-valor = 0.247,
# indicando ausência de autocorrelação significativa. Os resíduos se comportam como ruído branco,
# sugerindo que o modelo é adequado.

residuos_augment <- augment(modelo_escolhido)$.innov
teste_cointegracao <- ur.df(residuos_augment, type = "none", selectlags = "AIC")
summary(teste_cointegracao)

#O teste ADF aplicado aos resíduos rejeitou a hipótese de raiz unitária
#(estatística = -8.38 < crítico de 1%). Isso indica que os resíduos são estacionários,
#o que confirma a uma cointegração entre as variáveis do modelo.

dados_pim_it |>
  left_join(residuals(modelo_escolhido), by = "date") |>
  pivot_longer(
    cols = c(IC, NUCI, ANFAVEA, ABPO, ABCR_PESADOS), 
               names_to = "regressores", values_to = "x") |>
  ggplot(aes(x = x, y = .resid)) +
  geom_point() +
  facet_wrap(. ~ regressores, scales = "free_x") +
  labs(y = "Resíduos", x = "")

dados_pim_it |>
  left_join(residuals(modelo_escolhido), by = "date") |>
  pivot_longer(
    cols = c(IC, NUCI, ANFAVEA, ABPO, ABCR_PESADOS), 
    names_to = "regressores", 
    values_to = "x"
  ) |>
  ggplot(aes(x = x, y = .resid)) +
  geom_point(color = "#2c7fb8", alpha = 0.7, size = 2) +
  facet_wrap(. ~ regressores, scales = "free_x") +
  labs(
    title = "Resíduos dos Modelos em Função dos Regressores",
    subtitle = "Análise de resíduos para cada variável explicativa",
    x = "",
    y = "Resíduos"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5, color = "#1a1a1a"),
    plot.subtitle = element_text(size = 14, hjust = 0.5, color = "#4d4d4d"),
    strip.text = element_text(face = "bold", size = 12),
    axis.title.y = element_text(face = "bold"),
    panel.grid.major = element_line(color = "#d9d9d9"),
    panel.grid.minor = element_blank()
  )

#O gráfico de resíduos do modelo 10 em relação às regressoras IC, NUCI,
#ABPO, ANFAVEA e ABCR_PESADOS mostra que os erros estão distribuídos de 
#forma aproximadamente aleatória em torno de zero. Pequenos outliers 
#aparecem em alguns casos, mas não comprometem a validade geral do modelo.


#Outro ponto importante é analisar o gráfico de resíduos versus valores ajustados. 
#A dispersão aleatória observada sugere que os resíduos apresentam homocedasticidade.


augment(modelo_escolhido) |>
  ggplot(aes(x = .fitted, y = .resid)) +
  geom_point() + labs(x = "Valores Ajustados", y = "Residuos")




augment(modelo_escolhido) |>
  ggplot(aes(x = .fitted, y = .resid)) +
  geom_point(color = "#2c7fb8", alpha = 0.7, size = 2) +
  labs(
    title = "Resíduos vs. Valores Ajustados",
    subtitle = "Análise de resíduos do modelo selecionado",
    x = "Valores Ajustados",
    y = "Resíduos"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5, color = "#1a1a1a"),
    plot.subtitle = element_text(size = 14, hjust = 0.5, color = "#4d4d4d"),
    axis.title = element_text(face = "bold"),
    panel.grid.major = element_line(color = "#d9d9d9"),
    panel.grid.minor = element_blank()
  )


#fica com o código a mostra
augment(modelo_escolhido) |> 
  ggplot(aes(x = date)) +
  geom_line(aes(y = PIM_IT * 100, color = "Original")) +
  geom_line(aes(y = .fitted * 100, color = "Ajustado"))+
  scale_color_manual(values = c("Original" = "black", "Ajustado" = "#2c7fb8"))+
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Produção Industrial Mensal (PIM)",
       subtitle = "Indústria de transformação",
       y = "Variação Percentual",
       x = "",
       color = "Série")

#gráfico personalizado
augment(modelo_escolhido) |> 
  ggplot(aes(x = date)) +
  geom_line(aes(y = PIM_IT * 100, color = "Original")) +
  geom_line(aes(y = .fitted * 100, color = "Ajustado"))+
  scale_color_manual(values = c("Original" = "black", "Ajustado" = "#2c7fb8"))+
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Produção Industrial Mensal (PIM)",
       subtitle = "Indústria de transformação",
       y = "Variação Percentual",
       x = "",
       color = "Série") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
    plot.subtitle = element_text(hjust = 0.5, face = "italic", size = 14),
    axis.title.y = element_text(face = "bold", size = 12),
    axis.text = element_text(size = 11)
  )


# Embora o teste de estacionariedade tenha indicado que a variável 
# ABCR_PESADOS não é estacionária quando analisada isoladamente, 
# o ajuste do modelo ARIMA com preditores resultou em resíduos estacionários. 
# Isso sugere que a não-estacionariedade dessa variável foi compensada no 
# processo de modelagem, seja pela relação com a variável resposta ou pela 
# estrutura do próprio ARIMA. Portanto, a inclusão de ABCR_PESADOS não comprometeu 
# a validade estatística do modelo, já que a estacionariedade dos resíduos — 
# condição essencial para a consistência das estimativas e previsões — foi atendida.

#Previsão para 3 meses a frente ------------------------------------------

pim_novos_dados <- new_data(dados_pim_it, 3) |> 
  mutate(IC = c(-0.121,-0.112, -0.0930),
         NUCI = c(0.0102, 0.0102, 0.0233),
         ANFAVEA = c(0.0533, -0.00366, 0.0910),
         ABPO = c(-0.0810, -0.118, -0.0935),
         ABCR_PESADOS = c(0.00549, 0.0118, 0.0218))


forecast(modelo_escolhido, new_data = pim_novos_dados) |> 
  autoplot(dados_pim_it) +
  labs(y = "Variação Percentual")


#não fica visível no relatório   
forecast(modelo_escolhido, new_data = pim_novos_dados) |> 
  autoplot(dados_pim_it) +
  labs(
    y = "Variação Percentual",
    x = "",
    title = "Previsão da Produção Industrial Mensal (PIM)",
    subtitle = "Indústria de Transformação",
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 18, color = "#1a1a1a"),
    plot.subtitle = element_text(hjust = 0.5, face = "italic", size = 14, color = "#555555"),
    axis.title.y = element_text(face = "bold", size = 12, color = "#333333"),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank())



#extraindo os valores médios da previsão

resultado_previsão <- forecast(modelo_escolhido, new_data = pim_novos_dados) |> 
  as_tibble() %>%      # converte para tibble se quiser manipular facilmente
  select(date, .mean)

tabela_resultado <- resultado_previsão |> left_join(pim_it_teste, by = 'date') |> 
  select(date, PIM_IT, .mean) |> 
  rename(Período = date,
         `PIM Transformação` = PIM_IT,
         Previsão = .mean)



#vamos ver a acurácia do modelo

fc <- forecast(modelo_escolhido, new_data = pim_novos_dados)

acuracia <-  bind_rows(
  accuracy(modelo_escolhido),
  accuracy(fc, pim_it_teste)
)

#O modelo apresenta bom ajuste aos dados de treino, com erros médios próximos 
#de zero e resíduos comportando-se como ruído branco. Nas previsões para os 3 
#meses seguintes, os erros permanecem baixos e não há viés significativo.







############################################################
# Projeto: monitor de preços agrícolas
############################################################
# Resumo do Script 01
#
# Este script corresponde à primeira etapa do projeto.
#
# O objetivo aqui é preparar e analisar a primeira base de dados
# do projeto: os preços recebidos pelo produtor no Paraná,
# disponibilizados pelo DERAL/SEAB-PR.
#
# Neste primeiro script, vamos trabalhar somente com a base do DERAL.
#
# A base traz preços mensais recebidos pelos produtores.
# Isso significa que não estamos olhando preço de supermercado,
# nem preço internacional, mas sim o preço médio recebido
# pelos produtores no Paraná.
#
# Neste projeto, vamos analisar:
# - milho
# - soja
# - trigo
#
# Período:
# - janeiro de 2010 até dezembro de 2024
#
# Nesta etapa, ainda não vamos usar:
# - CEPEA
# - CONAB
# - IPCA
# - Yahoo Finance
# - CBOT
#
# A ideia é começar simples e deixar a primeira base bem organizada.
#
# Ao final deste script, teremos:
#
# 1) Uma base tratada com:
#    - data
#    - ano
#    - mês
#    - cultura
#    - preço nominal
#    - unidade
#    - fonte
#
# 2) Algumas análises iniciais:
#    - preço médio
#    - menor preço
#    - maior preço
#    - desvio padrão
#    - coeficiente de variação
#    - preço médio anual
#    - variação percentual mensal
#    - índice de preço com janeiro de 2010 = 100
#
# 3) Alguns gráficos iniciais:
#    - evolução mensal dos preços
#    - evolução em índice
#    - preço médio anual
#    - boxplot por mês
#    - volatilidade anual
#
# Em outras palavras:
# o Script 01 limpa, organiza e faz a primeira análise
# dos preços agrícolas do DERAL.
############################################################


############################################################
# Estrutura esperada das pastas
#
# O projeto deve estar organizado assim:
#
# monitor_precos_agricola/
#   01_dados_brutos/
#     deral_precos_recebidos_produtor_2010_2024_PR.xls
#
#   02_dados_tratados/
#   03_scripts/
#   04_graficos/
#   05_relatorios/
#
# O arquivo usado neste script deve estar dentro da pasta:
# 01_dados_brutos
#
# Nome do arquivo:
# deral_precos_recebidos_produtor_2010_2024_PR.xls
############################################################


############################################################
# Pacotes
#
# Se for a primeira vez usando este computador,
# instale os pacotes abaixo no Console:
#
# install.packages("tidyverse")
# install.packages("readxl")
#
# Depois disso, basta carregar os pacotes com library().
############################################################

library(tidyverse)
library(readxl)


############################################################
# Parte 1 - Caminho do arquivo do DERAL
#
# Aqui não vamos abrir o arquivo ainda.
# Vamos apenas guardar o caminho dele em um objeto.
#
# Isso facilita o restante do script, porque toda vez que
# precisarmos ler o arquivo, usamos o objeto arquivo_deral.
############################################################

arquivo_deral <- "01_dados_brutos/deral_precos_recebidos_produtor_2010_2024_PR.xls"

arquivo_deral

# O que deve aparecer:
# "01_dados_brutos/deral_precos_recebidos_produtor_2010_2024_PR.xls"
#
# Isso mostra apenas o caminho que será usado.
# Se o arquivo estiver com outro nome, ajuste somente essa linha.


############################################################
# Parte 2 - Criando as pastas de saída
#
# Estas pastas vão guardar os arquivos tratados,
# os gráficos e os relatórios.
#
# Se a pasta já existir, não tem problema.
# O R apenas mantém a pasta como está.
############################################################

dir.create("02_dados_tratados", showWarnings = FALSE)
dir.create("04_graficos", showWarnings = FALSE)
dir.create("05_relatorios", showWarnings = FALSE)


############################################################
# Parte 3 - Definindo os meses
#
# No arquivo do DERAL, os meses aparecem em colunas:
# JAN, FEV, MAR, ABR, MAI, JUN, JUL, AGO, SET, OUT, NOV, DEZ.
#
# Para trabalhar melhor no R, vamos transformar esses meses
# em números:
#
# jan = 1
# fev = 2
# mar = 3
# ...
# dez = 12
############################################################

meses_sigla <- c(
  "jan", "fev", "mar", "abr", "mai", "jun",
  "jul", "ago", "set", "out", "nov", "dez"
)

meses_nome <- c(
  "Janeiro", "Fevereiro", "Março", "Abril",
  "Maio", "Junho", "Julho", "Agosto",
  "Setembro", "Outubro", "Novembro", "Dezembro"
)

tabela_meses <- tibble(
  mes_sigla = meses_sigla,
  mes = 1:12,
  nome_mes = meses_nome
)

tabela_meses

# O que deve aparecer:
# uma tabela com 12 linhas.
#
# Essa tabela será usada depois para transformar:
# - jan em mês 1
# - fev em mês 2
# - mar em mês 3
# e assim por diante.


############################################################
# Parte 4 - Função simples para converter preço em número
#
# Em algumas planilhas, o número pode vir como texto.
#
# Exemplo:
# "120,50"
#
# Para o R calcular média, desvio padrão e gráficos,
# esse valor precisa virar número:
#
# 120.50
#
# Esta função faz essa conversão.
############################################################

converter_preco <- function(x) {
  
  x <- as.character(x)
  x <- str_trim(x)
  x <- str_squish(x)
  
  x[x == ""] <- NA
  x[x == "-"] <- NA
  x[x == ".."] <- NA
  x[x == "..."] <- NA
  
  tem_virgula <- str_detect(x, ",")
  
  x[tem_virgula] <- str_replace_all(x[tem_virgula], "\\.", "")
  x[tem_virgula] <- str_replace_all(x[tem_virgula], ",", ".")
  
  as.numeric(x)
}

# Exemplo simples:
converter_preco("120,50")
converter_preco("95.4")

# O esperado:
# - "120,50" vira 120.5
# - "95.4" continua 95.4
#
# Essa função será usada nas colunas de preço.


############################################################
# Parte 5 - Lendo a aba do milho
#
# Primeiro vamos ler a aba MILHO.
#
# A planilha do DERAL foi feita para ser visualizada no Excel.
# Por isso, antes da tabela principal, existem algumas linhas
# de título e explicação.
#
# O skip = 7 pula essas linhas iniciais.
############################################################

milho_bruto <- read_xls(
  arquivo_deral,
  sheet = "MILHO",
  skip = 7,
  col_names = FALSE,
  na = c("", "NA", "-", "..", "...")
)

head(milho_bruto, 10)

# O que deve aparecer:
# - uma coluna com o ano
# - colunas com os meses
# - alguns valores de preços
#
# Neste momento, os nomes das colunas ainda aparecem como:
# ...1, ...2, ...3 etc.
#
# Isso é normal, porque ainda vamos renomear.


############################################################
# Parte 6 - Limpando a aba do milho
#
# Agora vamos:
# - remover colunas totalmente vazias
# - manter apenas ano + 12 meses
# - colocar nomes nas colunas
# - filtrar o período de 2010 a 2024
############################################################

milho_bruto <- milho_bruto[, 1:13]

names(milho_bruto) <- c("ano", meses_sigla)

milho_bruto <- milho_bruto |>
  slice(-1)

head(milho_bruto)

milho_tratado <- milho_bruto |>
  mutate(
    ano = as.integer(ano)
  ) |>
  filter(ano >= 2010, ano <= 2024)

# Agora a tabela deve aparecer com colunas:
# ano, jan, fev, mar, abr, mai, jun, jul, ago, set, out, nov, dez.

head(milho_tratado)
tail(milho_tratado)

# O que foi feito:
#
# mutate() criou uma versão numérica da coluna ano.
# parse_number() pegou apenas o número dentro do texto.
# filter() manteve somente os anos entre 2010 e 2024.
#
# O esperado agora é aparecer somente o período do projeto.


############################################################
# Parte 7 - Transformando o milho para formato longo
#
# A tabela ainda está no formato largo:
#
# ano | jan | fev | mar | ...
#
# Para análise no R, é melhor deixar no formato longo:
#
# ano | mes | preco
#
# Para isso usamos pivot_longer().
############################################################

milho_longo <- milho_tratado |>
  pivot_longer(
    cols = jan:dez,
    names_to = "mes_sigla",
    values_to = "preco_nominal"
  ) |>
  left_join(tabela_meses, by = "mes_sigla") |>
  mutate(
    preco_nominal = converter_preco(preco_nominal),
    data = as.Date(paste(ano, mes, "01", sep = "-")),
    cultura = "Milho",
    unidade = "R$/60 kg",
    fonte = "DERAL/SEAB-PR"
  ) |>
  select(
    data,
    ano,
    mes,
    nome_mes,
    cultura,
    preco_nominal,
    unidade,
    fonte
  ) |>
  arrange(data)

head(milho_longo)
tail(milho_longo)
dim(milho_longo)
summary(milho_longo)

# O esperado:
# - 180 linhas
# - 8 colunas
#
# Por quê?
# 15 anos x 12 meses = 180 linhas.
#
# Agora cada linha representa:
# uma cultura em um mês específico.


############################################################
# Parte 8 - Lendo a aba da soja
############################################################

soja_bruto <- read_xls(
  arquivo_deral,
  sheet = "SOJA",
  skip = 7,
  col_names = FALSE,
  na = c("", "NA", "-", "..", "...")
)

head(soja_bruto, 10)

soja_bruto <- soja_bruto |>
  select(where(~ !all(is.na(.x))))

soja_bruto <- soja_bruto[, 1:13]

names(soja_bruto) <- c("ano", meses_sigla)

soja_bruto <- soja_bruto |>
  slice(-1)

head(soja_bruto)

soja_tratado <- soja_bruto |>
  mutate(
    ano = as.integer(ano)
  ) |>
  filter(ano >= 2010, ano <= 2024)

head(soja_tratado)
tail(soja_tratado)

soja_longo <- soja_tratado |>
  pivot_longer(
    cols = jan:dez,
    names_to = "mes_sigla",
    values_to = "preco_nominal"
  ) |>
  left_join(tabela_meses, by = "mes_sigla") |>
  mutate(
    preco_nominal = converter_preco(preco_nominal),
    data = as.Date(paste(ano, mes, "01", sep = "-")),
    cultura = "Soja",
    unidade = "R$/60 kg",
    fonte = "DERAL/SEAB-PR"
  ) |>
  select(
    data,
    ano,
    mes,
    nome_mes,
    cultura,
    preco_nominal,
    unidade,
    fonte
  ) |>
  arrange(data)

head(soja_longo)
tail(soja_longo)
dim(soja_longo)
summary(soja_longo)

# O esperado para soja:
# - 180 linhas
# - 8 colunas


############################################################
# Parte 9 - Lendo a aba do trigo
############################################################

trigo_bruto <- read_xls(
  arquivo_deral,
  sheet = "TRIGO",
  skip = 7,
  col_names = FALSE,
  na = c("", "NA", "-", "..", "...")
)

head(trigo_bruto, 10)

trigo_bruto <- trigo_bruto |>
  select(where(~ !all(is.na(.x))))

trigo_bruto <- trigo_bruto[, 1:13]

names(trigo_bruto) <- c("ano", meses_sigla)

trigo_bruto <- trigo_bruto |>
  slice(-1)

head(trigo_bruto)

trigo_tratado <- trigo_bruto |>
  mutate(
    ano = as.integer(ano)
  ) |>
  filter(ano >= 2010, ano <= 2024)

head(trigo_tratado)
tail(trigo_tratado)

trigo_longo <- trigo_tratado |>
  pivot_longer(
    cols = jan:dez,
    names_to = "mes_sigla",
    values_to = "preco_nominal"
  ) |>
  left_join(tabela_meses, by = "mes_sigla") |>
  mutate(
    preco_nominal = converter_preco(preco_nominal),
    data = as.Date(paste(ano, mes, "01", sep = "-")),
    cultura = "Trigo",
    unidade = "R$/60 kg",
    fonte = "DERAL/SEAB-PR"
  ) |>
  select(
    data,
    ano,
    mes,
    nome_mes,
    cultura,
    preco_nominal,
    unidade,
    fonte
  ) |>
  arrange(data)

head(trigo_longo)
tail(trigo_longo)
dim(trigo_longo)
summary(trigo_longo)

# O esperado para trigo:
# - 180 linhas
# - 8 colunas


############################################################
# Parte 10 - Juntando milho, soja e trigo
#
# Agora que as três culturas estão no mesmo formato,
# podemos juntar tudo em uma única base.
#
# Para isso usamos bind_rows().
############################################################

precos_deral <- bind_rows(
  milho_longo,
  soja_longo,
  trigo_longo
) |>
  arrange(cultura, data)

head(precos_deral)
tail(precos_deral)
dim(precos_deral)
glimpse(precos_deral)
summary(precos_deral)

# O esperado:
# - 540 linhas
# - 8 colunas
#
# Por quê?
# 3 culturas x 15 anos x 12 meses = 540 linhas.
#
# Essa é a primeira base organizada do projeto.


############################################################
# Parte 11 - Conferindo a quantidade por cultura, ano e mês
#
# Aqui não estamos conferindo arquivo.
# Estamos conferindo se a base tratada ficou coerente.
############################################################

precos_deral |>
  count(cultura)

precos_deral |>
  count(ano)

precos_deral |>
  count(mes, nome_mes)

precos_deral |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    primeiro_mes = min(data),
    ultimo_mes = max(data),
    qtd_sem_preco = sum(is.na(preco_nominal))
  )

# O esperado:
# - 180 linhas para Milho
# - 180 linhas para Soja
# - 180 linhas para Trigo
# - 540 linhas no total
# - 15 anos
# - 12 meses
#
# Se aparecer algum NA em preço, não necessariamente é erro.
# Pode ser algum mês sem informação na própria base.
# Mas é importante observar.


############################################################
# Parte 12 - Criando índice de preço
#
# Agora vamos criar um índice para comparar a evolução
# dos preços entre as culturas.
#
# A ideia é:
# janeiro de 2010 = 100
#
# Exemplo:
# - índice 100: preço igual ao de janeiro de 2010
# - índice 150: preço 50% maior que janeiro de 2010
# - índice 200: preço dobrou em relação a janeiro de 2010
############################################################

precos_deral <- precos_deral |>
  group_by(cultura) |>
  mutate(
    preco_jan_2010 = preco_nominal[ano == 2010 & mes == 1][1],
    indice_jan_2010_100 = (preco_nominal / preco_jan_2010) * 100
  ) |>
  ungroup()

precos_deral |>
  filter(ano == 2010, mes == 1)

precos_deral |>
  select(data, cultura, preco_nominal, preco_jan_2010, indice_jan_2010_100) |>
  head(20)

# O esperado:
# em janeiro de 2010, o índice deve aparecer como 100
# para milho, soja e trigo.
#
# Esse índice é útil porque permite comparar a evolução
# das três culturas no mesmo gráfico.


############################################################
# Parte 13 - Calculando variação percentual mensal
#
# Agora vamos calcular quanto o preço mudou de um mês
# para o mês seguinte.
#
# Exemplo:
# Se o preço era 100 em janeiro e foi para 110 em fevereiro,
# a variação foi de 10%.
############################################################

precos_deral <- precos_deral |>
  arrange(cultura, data) |>
  group_by(cultura) |>
  mutate(
    variacao_mensal_perc = ((preco_nominal / lag(preco_nominal)) - 1) * 100
  ) |>
  ungroup()

precos_deral |>
  select(data, cultura, preco_nominal, variacao_mensal_perc) |>
  head(20)

# É normal a primeira linha de cada cultura aparecer com NA
# na variação mensal.
#
# Isso acontece porque janeiro de 2010 não tem mês anterior
# dentro da base para comparar.


############################################################
# Parte 14 - Resumo estatístico por cultura
#
# Agora vamos calcular estatísticas básicas para cada cultura.
############################################################

resumo_estatistico <- precos_deral |>
  group_by(cultura) |>
  summarise(
    qtd_meses = n(),
    qtd_sem_preco = sum(is.na(preco_nominal)),
    preco_medio = mean(preco_nominal, na.rm = TRUE),
    desvio_padrao = sd(preco_nominal, na.rm = TRUE),
    coeficiente_variacao_perc = (desvio_padrao / preco_medio) * 100,
    menor_preco = min(preco_nominal, na.rm = TRUE),
    maior_preco = max(preco_nominal, na.rm = TRUE),
    unidade = first(unidade),
    .groups = "drop"
  ) |>
  arrange(desc(coeficiente_variacao_perc))

resumo_estatistico

# Como interpretar:
#
# preco_medio:
# preço médio da cultura no período.
#
# desvio_padrao:
# mostra o quanto o preço oscilou em torno da média.
#
# coeficiente_variacao_perc:
# ajuda a comparar a volatilidade entre culturas.
#
# menor_preco e maior_preco:
# mostram os extremos encontrados no período.
#
# A cultura com maior coeficiente de variação teve maior
# oscilação relativa de preço.


############################################################
# Parte 15 - Identificando os meses de maior e menor preço
############################################################

maior_menor_preco <- precos_deral |>
  group_by(cultura) |>
  summarise(
    menor_preco = min(preco_nominal, na.rm = TRUE),
    data_menor_preco = data[which.min(preco_nominal)],
    maior_preco = max(preco_nominal, na.rm = TRUE),
    data_maior_preco = data[which.max(preco_nominal)],
    .groups = "drop"
  )

maior_menor_preco

# Essa tabela ajuda a responder:
# - em que mês ocorreu o menor preço de cada cultura?
# - em que mês ocorreu o maior preço de cada cultura?


############################################################
# Parte 16 - Preço médio anual
#
# Agora vamos transformar a série mensal em resumo anual.
#
# Isso não substitui a análise mensal.
# Serve apenas para enxergar melhor os movimentos por ano.
############################################################

preco_medio_anual <- precos_deral |>
  group_by(cultura, ano) |>
  summarise(
    preco_medio_anual = mean(preco_nominal, na.rm = TRUE),
    menor_preco_ano = min(preco_nominal, na.rm = TRUE),
    maior_preco_ano = max(preco_nominal, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(cultura, ano)

preco_medio_anual

# O esperado:
# - 45 linhas
#
# Por quê?
# 3 culturas x 15 anos = 45 linhas.


############################################################
# Parte 17 - Sazonalidade média por mês
#
# Aqui vamos calcular a média histórica de cada mês.
#
# A pergunta é:
# alguns meses costumam apresentar preços maiores ou menores?
############################################################

sazonalidade_mensal <- precos_deral |>
  group_by(cultura, mes, nome_mes) |>
  summarise(
    preco_medio_mes = mean(preco_nominal, na.rm = TRUE),
    desvio_padrao_mes = sd(preco_nominal, na.rm = TRUE),
    menor_preco_mes = min(preco_nominal, na.rm = TRUE),
    maior_preco_mes = max(preco_nominal, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(cultura, mes)

sazonalidade_mensal

# Essa tabela mostra, para cada cultura,
# a média de janeiro, fevereiro, março e assim por diante.
#
# Ela ajuda a observar possíveis padrões sazonais.


############################################################
# Parte 18 - Volatilidade anual
#
# Agora vamos calcular a volatilidade dentro de cada ano.
#
# Para isso, usamos novamente o coeficiente de variação.
############################################################

volatilidade_anual <- precos_deral |>
  group_by(cultura, ano) |>
  summarise(
    preco_medio_ano = mean(preco_nominal, na.rm = TRUE),
    desvio_padrao_ano = sd(preco_nominal, na.rm = TRUE),
    coeficiente_variacao_anual = (desvio_padrao_ano / preco_medio_ano) * 100,
    menor_preco_ano = min(preco_nominal, na.rm = TRUE),
    maior_preco_ano = max(preco_nominal, na.rm = TRUE),
    amplitude_ano = maior_preco_ano - menor_preco_ano,
    .groups = "drop"
  ) |>
  arrange(desc(coeficiente_variacao_anual))

volatilidade_anual

# Como interpretar:
#
# coeficiente_variacao_anual:
# mostra quanto o preço oscilou dentro daquele ano.
#
# amplitude_ano:
# mostra a diferença entre o maior e o menor preço do ano.
#
# Os primeiros anos da tabela são os anos de maior oscilação.


############################################################
# Parte 19 - Maiores preços da base
############################################################

maiores_precos <- precos_deral |>
  arrange(desc(preco_nominal)) |>
  select(data, ano, mes, nome_mes, cultura, preco_nominal, unidade) |>
  head(15)

maiores_precos

# Essa tabela mostra os 15 maiores preços encontrados
# em toda a base.


############################################################
# Parte 20 - Menores preços da base
############################################################

menores_precos <- precos_deral |>
  arrange(preco_nominal) |>
  select(data, ano, mes, nome_mes, cultura, preco_nominal, unidade) |>
  head(15)

menores_precos

# Essa tabela mostra os 15 menores preços encontrados
# em toda a base.


############################################################
# Parte 21 - Preparando o nome dos meses para os gráficos
#
# Aqui vamos transformar nome_mes em fator.
#
# Isso serve para o gráfico aparecer na ordem correta:
# Janeiro, Fevereiro, Março...
#
# Se não fizermos isso, o R pode ordenar os meses
# em ordem alfabética.
############################################################

precos_deral <- precos_deral |>
  mutate(
    nome_mes = factor(nome_mes, levels = meses_nome)
  )

sazonalidade_mensal <- sazonalidade_mensal |>
  mutate(
    nome_mes = factor(nome_mes, levels = meses_nome)
  )


############################################################
# Parte 22 - Gráfico 1: evolução mensal dos preços
#
# Este gráfico mostra o preço nominal ao longo do tempo.
############################################################

grafico_serie_temporal <- ggplot(
  precos_deral,
  aes(x = data, y = preco_nominal, color = cultura)
) +
  geom_line(size = 0.8) +
  facet_wrap(~ cultura, scales = "free_y", ncol = 1) +
  labs(
    title = "Preços mensais recebidos pelo produtor no Paraná",
    subtitle = "DERAL/SEAB-PR - 2010 a 2024",
    x = "Ano",
    y = "Preço nominal",
    color = "Cultura"
  ) +
  theme_minimal()

grafico_serie_temporal

ggsave(
  filename = "04_graficos/grafico_01_serie_temporal_precos_deral.png",
  plot = grafico_serie_temporal,
  width = 12,
  height = 8,
  dpi = 300
)

# O que observar:
# - períodos de alta
# - períodos de queda
# - culturas que oscilaram mais
# - anos em que os preços subiram com mais força


############################################################
# Parte 23 - Gráfico 2: índice janeiro de 2010 = 100
#
# Este gráfico compara a evolução das três culturas.
############################################################

grafico_indice <- ggplot(
  precos_deral,
  aes(x = data, y = indice_jan_2010_100, color = cultura)
) +
  geom_line(size = 0.8) +
  labs(
    title = "Evolução dos preços em índice",
    subtitle = "Janeiro de 2010 = 100",
    x = "Ano",
    y = "Índice de preço",
    color = "Cultura"
  ) +
  theme_minimal()

grafico_indice

ggsave(
  filename = "04_graficos/grafico_02_indice_jan_2010_100.png",
  plot = grafico_indice,
  width = 12,
  height = 6,
  dpi = 300
)

# Como interpretar:
# se uma cultura chega a índice 200,
# significa que o preço dobrou em relação a janeiro de 2010.


############################################################
# Parte 24 - Gráfico 3: preço médio anual
############################################################

grafico_preco_medio_anual <- ggplot(
  preco_medio_anual,
  aes(x = ano, y = preco_medio_anual, color = cultura)
) +
  geom_line(size = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~ cultura, scales = "free_y", ncol = 1) +
  labs(
    title = "Preço médio anual por cultura",
    subtitle = "DERAL/SEAB-PR - 2010 a 2024",
    x = "Ano",
    y = "Preço médio anual",
    color = "Cultura"
  ) +
  theme_minimal()

grafico_preco_medio_anual

ggsave(
  filename = "04_graficos/grafico_03_preco_medio_anual_deral.png",
  plot = grafico_preco_medio_anual,
  width = 12,
  height = 8,
  dpi = 300
)

# Esse gráfico resume cada ano em um valor médio.
# Ele é mais simples de interpretar do que olhar mês a mês.


############################################################
# Parte 25 - Gráfico 4: boxplot por mês
#
# O boxplot mostra a distribuição dos preços em cada mês.
#
# Ele ajuda a observar se algum mês costuma ter:
# - preço mais alto
# - preço mais baixo
# - maior variação
############################################################

grafico_boxplot_mes <- ggplot(
  precos_deral,
  aes(x = nome_mes, y = preco_nominal)
) +
  geom_boxplot() +
  facet_wrap(~ cultura, scales = "free_y", ncol = 1) +
  labs(
    title = "Distribuição dos preços por mês",
    subtitle = "DERAL/SEAB-PR - 2010 a 2024",
    x = "Mês",
    y = "Preço nominal"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

grafico_boxplot_mes

ggsave(
  filename = "04_graficos/grafico_04_boxplot_precos_por_mes.png",
  plot = grafico_boxplot_mes,
  width = 12,
  height = 8,
  dpi = 300
)

# Como interpretar:
#
# - a linha dentro da caixa é a mediana;
# - caixas maiores indicam maior variação;
# - pontos isolados indicam valores fora do padrão;
# - diferenças entre meses podem indicar sazonalidade.


############################################################
# Parte 26 - Gráfico 5: volatilidade anual
############################################################

grafico_volatilidade <- ggplot(
  volatilidade_anual,
  aes(x = ano, y = coeficiente_variacao_anual, color = cultura)
) +
  geom_line(size = 0.8) +
  geom_point(size = 2) +
  labs(
    title = "Volatilidade anual dos preços",
    subtitle = "Coeficiente de variação anual - DERAL/SEAB-PR",
    x = "Ano",
    y = "Coeficiente de variação anual (%)",
    color = "Cultura"
  ) +
  theme_minimal()

grafico_volatilidade

ggsave(
  filename = "04_graficos/grafico_05_volatilidade_anual_deral.png",
  plot = grafico_volatilidade,
  width = 12,
  height = 6,
  dpi = 300
)

# Esse gráfico mostra em quais anos os preços oscilaram mais.
# Isso é importante para discutir risco e instabilidade de mercado.


############################################################
# Parte 27 - Salvando a base tratada
#
# Agora vamos salvar a base principal tratada.
#
# Essa será a principal saída do Script 01.
############################################################

write_csv(
  precos_deral,
  "02_dados_tratados/precos_deral_pr_2010_2024_tratado.csv"
)

# Arquivo gerado:
# 02_dados_tratados/precos_deral_pr_2010_2024_tratado.csv
#
# Esse arquivo será usado nas próximas etapas do projeto.


############################################################
# Parte 28 - Salvando os relatórios em CSV
#
# Além da base principal, vamos salvar as tabelas de resumo.
############################################################

write_csv(
  resumo_estatistico,
  "05_relatorios/resumo_estatistico_deral_2010_2024.csv"
)

write_csv(
  maior_menor_preco,
  "05_relatorios/maior_menor_preco_deral_2010_2024.csv"
)

write_csv(
  preco_medio_anual,
  "05_relatorios/preco_medio_anual_deral_2010_2024.csv"
)

write_csv(
  sazonalidade_mensal,
  "05_relatorios/sazonalidade_mensal_deral_2010_2024.csv"
)

write_csv(
  volatilidade_anual,
  "05_relatorios/volatilidade_anual_deral_2010_2024.csv"
)

write_csv(
  maiores_precos,
  "05_relatorios/maiores_precos_deral_2010_2024.csv"
)

write_csv(
  menores_precos,
  "05_relatorios/menores_precos_deral_2010_2024.csv"
)

# Esses relatórios podem ser abertos no Excel
# e usados depois no dashboard ou no texto do projeto.


############################################################
# Parte 29 - Resultado final do Script 01
############################################################

precos_deral |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    primeiro_mes = min(data),
    ultimo_mes = max(data),
    qtd_sem_preco = sum(is.na(preco_nominal))
  )

precos_deral |>
  count(cultura)

precos_deral |>
  count(ano)

resumo_estatistico

# Resultado esperado:
#
# - 540 linhas na base final
# - 3 culturas
# - período de 2010 a 2024
# - 180 linhas por cultura
# - 36 linhas por ano
#
# Por que 36 linhas por ano?
#
# 3 culturas x 12 meses = 36 linhas.
#
# Se esses resultados aparecerem, a primeira etapa do projeto
# está pronta.


############################################################
# Dúvidas comuns desta etapa
############################################################

# 1) Por que usamos só o DERAL neste primeiro script?
# Porque o DERAL já possui dados mensais completos para o Paraná
# no período do projeto.

# 2) Por que não usamos CONAB?
# Porque as séries da CONAB não estão completas para todas as culturas
# no período de 2010 a 2024.

# 3) Por que não usamos CEPEA agora?
# Porque o CEPEA pode entrar depois como comparação.
# Como a base do DERAL já está pronta, começamos por ela.

# 4) Por que não usamos cevada?
# Porque a primeira versão do projeto precisa ser simples.
# Soja, milho e trigo já permitem fazer uma boa análise de preços.

# 5) O que é preço nominal?
# É o preço original da época, sem correção pela inflação.

# 6) O que é índice janeiro de 2010 = 100?
# É uma forma de comparar a evolução das culturas.
# Janeiro de 2010 vira a base 100.
# Depois, valores acima de 100 indicam aumento em relação a esse mês.

# 7) Por que a primeira variação mensal aparece como NA?
# Porque janeiro de 2010 não tem mês anterior dentro da base.

# 8) O que é coeficiente de variação?
# É uma medida de oscilação relativa.
# Ele ajuda a comparar qual cultura teve maior volatilidade.

# 9) Qual é a principal saída deste script?
# A principal saída é:
#
# 02_dados_tratados/precos_deral_pr_2010_2024_tratado.csv
#
# Esse arquivo será usado nas próximas aulas.
############################################################


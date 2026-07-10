############################################################
# Projeto: monitor de preços agrícolas
############################################################
# Script 03 - análise exploratória dos preços reais
############################################################
# Resumo do Script 03
#
# No Script 01, organizamos os preços mensais recebidos
# pelo produtor no Paraná, a partir da base do DERAL.
#
# No Script 02, corrigimos esses preços pela inflação,
# usando o IPCA/IBGE.
#
# Agora, no Script 03, vamos analisar os preços reais,
# ou seja, os preços já corrigidos para valores
# de dezembro de 2024.
#
# Culturas analisadas:
# - Milho
# - Soja
# - Trigo
#
# Período:
# - janeiro de 2010 até dezembro de 2024
#
# Neste script, vamos fazer:
#
# 1) Leitura da base corrigida pelo IPCA
# 2) Conferência da base
# 3) Resumo estatístico dos preços reais
# 4) Classificação dos preços em faixas
# 5) Análise anual dos preços reais
# 6) Análise de volatilidade anual
# 7) Análise exploratória por mês
# 8) Gráficos exploratórios
# 9) Salvamento das bases, gráficos e relatórios
#
# A ideia ainda não é fazer previsão ou regressão.
# Isso fica para outro momento.
#
# Aqui o foco é entender o comportamento histórico
# dos preços agrícolas corrigidos pela inflação.
############################################################


############################################################
# Estrutura esperada das pastas
#
# monitor_precos_agricola/
#
#   01_dados_brutos/
#
#   02_dados_tratados/
#     precos_deral_corrigidos_ipca_2010_2024.csv
#
#   03_scripts/
#   04_graficos/
#   05_relatorios/
############################################################


############################################################
# Pacotes
############################################################

library(tidyverse)
library(lubridate)


############################################################
# Parte 1 - Caminho da base corrigida pelo IPCA
#
# Esta base foi gerada no Script 02.
#
# Ela já contém:
# - preços nominais do DERAL
# - IPCA do mês correspondente
# - fator de correção
# - preço real em valores de dezembro de 2024
############################################################

arquivo_base_ipca <- "02_dados_tratados/precos_deral_corrigidos_ipca_2010_2024.csv"


############################################################
# Parte 2 - Lendo a base
#
# read_csv() lê a base salva em CSV.
#
# ymd() transforma a coluna data em formato de data.
############################################################

base_etapa2 <- read_csv(
  arquivo_base_ipca,
  show_col_types = FALSE
) |>
  mutate(
    data = ymd(data)
  )

head(base_etapa2)
tail(base_etapa2)
dim(base_etapa2)
glimpse(base_etapa2)

# O esperado:
#
# - 540 linhas
# - 3 culturas
# - período de 2010 a 2024
#
# Por que 540 linhas?
#
# 3 culturas x 15 anos x 12 meses = 540 observações.


############################################################
# Parte 3 - Conferência inicial da base
############################################################

base_etapa2 |>
  count(cultura)

base_etapa2 |>
  count(ano)

base_etapa2 |>
  count(mes, nome_mes)

base_etapa2 |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    primeiro_mes = min(data),
    ultimo_mes = max(data),
    qtd_sem_preco_real = sum(is.na(preco_real_dez_2024))
  )

# O esperado:
#
# - Milho = 180 linhas
# - Soja = 180 linhas
# - Trigo = 180 linhas
# - total_linhas = 540
# - primeiro_mes = 2010-01-01
# - ultimo_mes = 2024-12-01
# - qtd_sem_preco_real = 0


############################################################
# Parte 4 - Organizando a ordem dos meses
#
# O R pode ordenar os meses em ordem alfabética.
#
# Para evitar isso, vamos definir a ordem correta:
# Janeiro, Fevereiro, Março, ..., Dezembro.
############################################################

meses_nome <- c(
  "Janeiro", "Fevereiro", "Março", "Abril",
  "Maio", "Junho", "Julho", "Agosto",
  "Setembro", "Outubro", "Novembro", "Dezembro"
)

base_etapa2 <- base_etapa2 |>
  mutate(
    nome_mes = factor(nome_mes, levels = meses_nome)
  )

head(base_etapa2)

# A base continua com as mesmas linhas.
# Apenas organizamos a ordem dos meses para os gráficos.


############################################################
# Parte 5 - Referência histórica por cultura
#
# Como milho, soja e trigo têm preços médios diferentes,
# não é adequado usar uma mesma faixa de preço em reais
# para todas as culturas.
#
# Por isso, primeiro calculamos a média e o desvio padrão
# de cada cultura.
#
# Depois, cada cultura será comparada com seu próprio histórico.
############################################################

referencia_cultura <- base_etapa2 |>
  group_by(cultura) |>
  summarise(
    qtd_meses = n(),
    media_preco_real = mean(preco_real_dez_2024, na.rm = TRUE),
    desvio_padrao_real = sd(preco_real_dez_2024, na.rm = TRUE),
    menor_preco_real = min(preco_real_dez_2024, na.rm = TRUE),
    maior_preco_real = max(preco_real_dez_2024, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    coeficiente_variacao_real =
      (desvio_padrao_real / media_preco_real) * 100,
    limite_baixo =
      media_preco_real - desvio_padrao_real,
    limite_alto =
      media_preco_real + desvio_padrao_real
  ) |>
  arrange(desc(coeficiente_variacao_real))

referencia_cultura

# Como interpretar:
#
# media_preco_real:
# preço médio corrigido pela inflação.
#
# desvio_padrao_real:
# mostra a dispersão dos preços.
#
# coeficiente_variacao_real:
# mostra a oscilação relativa em porcentagem.
#
# limite_baixo:
# média menos um desvio padrão.
#
# limite_alto:
# média mais um desvio padrão.
#
# Esses limites serão usados para classificar os preços
# dentro do padrão de cada cultura.


############################################################
# Parte 6 - Juntando a referência à base principal
#
# left_join() junta duas tabelas.
#
# Aqui, vamos juntar pela coluna cultura.
#
# Assim:
# - linhas de Milho recebem a média e limites do Milho;
# - linhas de Soja recebem a média e limites da Soja;
# - linhas de Trigo recebem a média e limites do Trigo.
############################################################

base_etapa3 <- base_etapa2 |>
  left_join(
    referencia_cultura |>
      select(
        cultura,
        media_preco_real,
        desvio_padrao_real,
        limite_baixo,
        limite_alto
      ),
    by = "cultura"
  )

head(base_etapa3)
dim(base_etapa3)
glimpse(base_etapa3)

# O esperado:
#
# - a base continua com 540 linhas
# - novas colunas foram acrescentadas
# - nenhuma linha foi perdida


############################################################
# Parte 7 - Classificando os preços reais
#
# Agora vamos criar uma classificação para cada mês.
#
# A regra será:
#
# preço real abaixo do limite baixo:
# - Abaixo do padrão histórico
#
# preço real acima do limite alto:
# - Acima do padrão histórico
#
# caso contrário:
# - Dentro do padrão histórico
#
# Essa classificação respeita o comportamento de cada cultura.
############################################################

base_etapa3 <- base_etapa3 |>
  mutate(
    faixa_preco_real = case_when(
      preco_real_dez_2024 < limite_baixo ~
        "Abaixo do padrão histórico",
      preco_real_dez_2024 > limite_alto ~
        "Acima do padrão histórico",
      TRUE ~
        "Dentro do padrão histórico"
    )
  )

base_etapa3 |>
  select(
    data,
    cultura,
    preco_real_dez_2024,
    media_preco_real,
    limite_baixo,
    limite_alto,
    faixa_preco_real
  ) |>
  head(20)

# O esperado:
#
# cada linha agora possui uma classificação de preço.
#
# Essa classificação foi feita dentro de cada cultura,
# não usando um valor fixo igual para todas.


############################################################
# Parte 8 - Contagem das faixas por cultura
#
# Agora vamos contar quantos meses ficaram em cada faixa.
############################################################

contagem_faixas <- base_etapa3 |>
  group_by(cultura, faixa_preco_real) |>
  summarise(
    qtd_meses = n(),
    .groups = "drop"
  ) |>
  group_by(cultura) |>
  mutate(
    percentual = (qtd_meses / sum(qtd_meses)) * 100
  ) |>
  ungroup() |>
  arrange(cultura, desc(qtd_meses))

contagem_faixas

# O esperado:
#
# Para cada cultura, a soma de qtd_meses deve dar 180.
#
# Essa tabela mostra se a cultura passou mais meses:
# - abaixo do padrão;
# - dentro do padrão;
# - acima do padrão.


############################################################
# Parte 9 - Resumo estatístico dos preços reais
############################################################

resumo_precos_reais <- base_etapa3 |>
  group_by(cultura) |>
  summarise(
    qtd_meses = n(),
    preco_real_medio = mean(preco_real_dez_2024, na.rm = TRUE),
    desvio_padrao_real = sd(preco_real_dez_2024, na.rm = TRUE),
    coeficiente_variacao_real =
      (desvio_padrao_real / preco_real_medio) * 100,
    menor_preco_real = min(preco_real_dez_2024, na.rm = TRUE),
    maior_preco_real = max(preco_real_dez_2024, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(coeficiente_variacao_real))

resumo_precos_reais

# Como interpretar:
#
# preco_real_medio:
# média dos preços corrigidos para dezembro de 2024.
#
# coeficiente_variacao_real:
# mede a oscilação relativa da cultura.
#
# Quanto maior o coeficiente de variação,
# maior a instabilidade relativa dos preços.


############################################################
# Parte 10 - Preço real médio anual
#
# Agora vamos resumir os 12 meses de cada ano
# em uma média anual.
############################################################

preco_real_anual <- base_etapa3 |>
  group_by(cultura, ano) |>
  summarise(
    preco_real_medio_anual =
      mean(preco_real_dez_2024, na.rm = TRUE),
    menor_preco_real_ano =
      min(preco_real_dez_2024, na.rm = TRUE),
    maior_preco_real_ano =
      max(preco_real_dez_2024, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(cultura, ano)

head(preco_real_anual)
tail(preco_real_anual)
dim(preco_real_anual)

# O esperado:
#
# - 45 linhas
#
# Por quê?
#
# 3 culturas x 15 anos = 45 linhas.


############################################################
# Parte 11 - Classificando os anos
#
# Agora vamos criar uma referência anual para cada cultura.
#
# Isso evita classificar milho, soja e trigo
# usando um mesmo valor fixo em reais.
############################################################

referencia_anual <- preco_real_anual |>
  group_by(cultura) |>
  summarise(
    media_anual_historica =
      mean(preco_real_medio_anual, na.rm = TRUE),
    desvio_anual_historico =
      sd(preco_real_medio_anual, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    limite_baixo_anual =
      media_anual_historica - desvio_anual_historico,
    limite_alto_anual =
      media_anual_historica + desvio_anual_historico
  )

referencia_anual

preco_real_anual <- preco_real_anual |>
  left_join(
    referencia_anual,
    by = "cultura"
  ) |>
  mutate(
    indice_anual_relativo =
      (preco_real_medio_anual / media_anual_historica) * 100,
    classificacao_ano = case_when(
      preco_real_medio_anual < limite_baixo_anual ~
        "Ano abaixo do padrão histórico",
      preco_real_medio_anual > limite_alto_anual ~
        "Ano acima do padrão histórico",
      TRUE ~
        "Ano dentro do padrão histórico"
    )
  ) |>
  arrange(cultura, ano)

preco_real_anual

# Como interpretar:
#
# indice_anual_relativo = 100:
# ano igual à média histórica da própria cultura.
#
# acima de 100:
# ano acima da média histórica da própria cultura.
#
# abaixo de 100:
# ano abaixo da média histórica da própria cultura.


############################################################
# Parte 12 - Anos de maior preço real
############################################################

anos_maiores_precos <- preco_real_anual |>
  arrange(cultura, desc(preco_real_medio_anual)) |>
  select(
    cultura,
    ano,
    preco_real_medio_anual,
    indice_anual_relativo,
    classificacao_ano
  )

anos_maiores_precos

# Essa tabela mostra, para cada cultura,
# os anos de maior preço real médio.


############################################################
# Parte 13 - Anos de menor preço real
############################################################

anos_menores_precos <- preco_real_anual |>
  arrange(cultura, preco_real_medio_anual) |>
  select(
    cultura,
    ano,
    preco_real_medio_anual,
    indice_anual_relativo,
    classificacao_ano
  )

anos_menores_precos

# Essa tabela mostra, para cada cultura,
# os anos de menor preço real médio.


############################################################
# Parte 14 - Volatilidade anual
#
# Agora vamos medir a oscilação dos preços dentro de cada ano.
#
# Para isso, usamos o coeficiente de variação anual.
############################################################

volatilidade_anual <- base_etapa3 |>
  group_by(cultura, ano) |>
  summarise(
    preco_real_medio_ano =
      mean(preco_real_dez_2024, na.rm = TRUE),
    desvio_padrao_real_ano =
      sd(preco_real_dez_2024, na.rm = TRUE),
    coeficiente_variacao_anual =
      (desvio_padrao_real_ano / preco_real_medio_ano) * 100,
    menor_preco_real_ano =
      min(preco_real_dez_2024, na.rm = TRUE),
    maior_preco_real_ano =
      max(preco_real_dez_2024, na.rm = TRUE),
    amplitude_real_ano =
      maior_preco_real_ano - menor_preco_real_ano,
    .groups = "drop"
  ) |>
  arrange(cultura, desc(coeficiente_variacao_anual))

volatilidade_anual

# Como interpretar:
#
# coeficiente_variacao_anual:
# mostra a oscilação percentual do preço dentro do ano.
#
# amplitude_real_ano:
# mostra a diferença entre o maior e o menor preço real do ano.


############################################################
# Parte 15 - Classificação da volatilidade anual
#
# Agora vamos classificar a volatilidade de cada ano
# considerando o padrão de cada cultura.
############################################################

referencia_volatilidade <- volatilidade_anual |>
  group_by(cultura) |>
  summarise(
    media_volatilidade =
      mean(coeficiente_variacao_anual, na.rm = TRUE),
    desvio_volatilidade =
      sd(coeficiente_variacao_anual, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    limite_baixo_volatilidade =
      media_volatilidade - desvio_volatilidade,
    limite_alto_volatilidade =
      media_volatilidade + desvio_volatilidade
  )

referencia_volatilidade

volatilidade_anual <- volatilidade_anual |>
  left_join(
    referencia_volatilidade,
    by = "cultura"
  ) |>
  mutate(
    classificacao_volatilidade = case_when(
      coeficiente_variacao_anual < limite_baixo_volatilidade ~
        "Baixa volatilidade",
      coeficiente_variacao_anual > limite_alto_volatilidade ~
        "Alta volatilidade",
      TRUE ~
        "Volatilidade dentro do padrão"
    )
  ) |>
  arrange(cultura, desc(coeficiente_variacao_anual))

volatilidade_anual

# Agora conseguimos identificar quais anos tiveram
# volatilidade alta, baixa ou dentro do padrão
# para cada cultura.


############################################################
# Parte 16 - Análise exploratória por mês
#
# Agora vamos analisar se alguns meses costumam ficar
# acima ou abaixo da média da própria cultura.
#
# Esta é uma análise exploratória de sazonalidade.
# Ela não é uma decomposição formal da série temporal.
############################################################

sazonalidade_real <- base_etapa3 |>
  group_by(cultura, mes, nome_mes) |>
  summarise(
    preco_real_medio_mes =
      mean(preco_real_dez_2024, na.rm = TRUE),
    desvio_padrao_real_mes =
      sd(preco_real_dez_2024, na.rm = TRUE),
    menor_preco_real_mes =
      min(preco_real_dez_2024, na.rm = TRUE),
    maior_preco_real_mes =
      max(preco_real_dez_2024, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(
    referencia_cultura |>
      select(
        cultura,
        media_preco_real
      ),
    by = "cultura"
  ) |>
  mutate(
    indice_sazonal =
      (preco_real_medio_mes / media_preco_real) * 100,
    classificacao_mes = case_when(
      indice_sazonal < 95 ~
        "Mês abaixo da média da cultura",
      indice_sazonal > 105 ~
        "Mês acima da média da cultura",
      TRUE ~
        "Mês próximo da média da cultura"
    )
  ) |>
  arrange(cultura, mes)

sazonalidade_real

# Como interpretar:
#
# índice sazonal = 100:
# mês igual à média histórica da cultura.
#
# acima de 100:
# mês acima da média da cultura.
#
# abaixo de 100:
# mês abaixo da média da cultura.


############################################################
# Parte 17 - Preparando os meses para os gráficos
############################################################

base_etapa3 <- base_etapa3 |>
  mutate(
    nome_mes = factor(nome_mes, levels = meses_nome)
  )

sazonalidade_real <- sazonalidade_real |>
  mutate(
    nome_mes = factor(nome_mes, levels = meses_nome)
  )


############################################################
# Parte 18 - Gráfico 1: boxplot dos preços reais por cultura
############################################################

grafico_boxplot_precos_reais <- ggplot(
  base_etapa3,
  aes(x = cultura, y = preco_real_dez_2024)
) +
  geom_boxplot() +
  labs(
    title = "Distribuição dos preços reais por cultura",
    subtitle = "DERAL/SEAB-PR e IPCA/IBGE - valores de dezembro de 2024",
    x = "Cultura",
    y = "Preço real em R$/60 kg"
  ) +
  theme_minimal()

grafico_boxplot_precos_reais

ggsave(
  filename = "04_graficos/grafico_09_boxplot_precos_reais_por_cultura.png",
  plot = grafico_boxplot_precos_reais,
  width = 10,
  height = 6,
  dpi = 300
)


############################################################
# Parte 19 - Gráfico 2: preço real médio por cultura
############################################################

grafico_media_real_cultura <- ggplot(
  resumo_precos_reais,
  aes(x = cultura, y = preco_real_medio, fill = cultura)
) +
  geom_col() +
  labs(
    title = "Preço real médio por cultura",
    subtitle = "DERAL/SEAB-PR e IPCA/IBGE - 2010 a 2024",
    x = "Cultura",
    y = "Preço real médio em R$/60 kg",
    fill = "Cultura"
  ) +
  theme_minimal()

grafico_media_real_cultura

ggsave(
  filename = "04_graficos/grafico_10_preco_real_medio_por_cultura.png",
  plot = grafico_media_real_cultura,
  width = 9,
  height = 6,
  dpi = 300
)


############################################################
# Parte 20 - Gráfico 3: classificação mensal dos preços
############################################################

grafico_faixas_mensais <- ggplot(
  contagem_faixas,
  aes(x = cultura, y = qtd_meses, fill = faixa_preco_real)
) +
  geom_col(position = "dodge") +
  labs(
    title = "Classificação mensal dos preços reais",
    subtitle = "Faixas calculadas com base no histórico de cada cultura",
    x = "Cultura",
    y = "Quantidade de meses",
    fill = "Classificação"
  ) +
  theme_minimal()

grafico_faixas_mensais

ggsave(
  filename = "04_graficos/grafico_11_classificacao_mensal_precos_reais.png",
  plot = grafico_faixas_mensais,
  width = 11,
  height = 6,
  dpi = 300
)


############################################################
# Parte 21 - Gráfico 4: índice anual relativo
############################################################

grafico_indice_anual <- ggplot(
  preco_real_anual,
  aes(x = ano, y = indice_anual_relativo, fill = cultura)
) +
  geom_col(position = "dodge") +
  labs(
    title = "Preço real anual em relação à média de cada cultura",
    subtitle = "Índice 100 = média anual histórica da própria cultura",
    x = "Ano",
    y = "Índice anual relativo",
    fill = "Cultura"
  ) +
  theme_minimal()

grafico_indice_anual

ggsave(
  filename = "04_graficos/grafico_12_indice_anual_relativo_precos_reais.png",
  plot = grafico_indice_anual,
  width = 13,
  height = 7,
  dpi = 300
)


############################################################
# Parte 22 - Gráfico 5: sazonalidade exploratória
############################################################

grafico_sazonalidade <- ggplot(
  sazonalidade_real,
  aes(x = nome_mes, y = indice_sazonal, fill = cultura)
) +
  geom_col(position = "dodge") +
  labs(
    title = "Comportamento médio dos preços reais por mês",
    subtitle = "Índice 100 = média histórica da própria cultura",
    x = "Mês",
    y = "Índice sazonal",
    fill = "Cultura"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

grafico_sazonalidade

ggsave(
  filename = "04_graficos/grafico_13_sazonalidade_exploratoria_precos_reais.png",
  plot = grafico_sazonalidade,
  width = 13,
  height = 7,
  dpi = 300
)


############################################################
# Parte 23 - Gráfico 6: volatilidade anual
############################################################

grafico_volatilidade <- ggplot(
  volatilidade_anual,
  aes(x = ano, y = coeficiente_variacao_anual, fill = cultura)
) +
  geom_col(position = "dodge") +
  labs(
    title = "Volatilidade anual dos preços reais",
    subtitle = "Coeficiente de variação anual por cultura",
    x = "Ano",
    y = "Coeficiente de variação (%)",
    fill = "Cultura"
  ) +
  theme_minimal()

grafico_volatilidade

ggsave(
  filename = "04_graficos/grafico_14_volatilidade_anual_precos_reais.png",
  plot = grafico_volatilidade,
  width = 13,
  height = 7,
  dpi = 300
)


############################################################
# Parte 24 - Salvando a base principal da etapa 3
############################################################

write_csv(
  base_etapa3,
  "02_dados_tratados/base_etapa3_analise_exploratoria_precos_reais.csv"
)


############################################################
# Parte 25 - Salvando os relatórios
############################################################

write_csv(
  referencia_cultura,
  "05_relatorios/referencia_historica_por_cultura.csv"
)

write_csv(
  contagem_faixas,
  "05_relatorios/classificacao_mensal_precos_reais.csv"
)

write_csv(
  resumo_precos_reais,
  "05_relatorios/resumo_precos_reais_por_cultura.csv"
)

write_csv(
  preco_real_anual,
  "05_relatorios/preco_real_medio_anual_classificado.csv"
)

write_csv(
  anos_maiores_precos,
  "05_relatorios/anos_maiores_precos_reais.csv"
)

write_csv(
  anos_menores_precos,
  "05_relatorios/anos_menores_precos_reais.csv"
)

write_csv(
  volatilidade_anual,
  "05_relatorios/volatilidade_anual_precos_reais.csv"
)

write_csv(
  sazonalidade_real,
  "05_relatorios/sazonalidade_exploratoria_precos_reais.csv"
)


############################################################
# Parte 26 - Conferência final
############################################################

base_etapa3 |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    primeiro_mes = min(data),
    ultimo_mes = max(data),
    qtd_sem_preco_real = sum(is.na(preco_real_dez_2024)),
    qtd_sem_classificacao = sum(is.na(faixa_preco_real))
  )

base_etapa3 |>
  count(cultura)

contagem_faixas |>
  group_by(cultura) |>
  summarise(
    total_meses_classificados = sum(qtd_meses),
    .groups = "drop"
  )

preco_real_anual |>
  count(cultura)

sazonalidade_real |>
  count(cultura)

volatilidade_anual |>
  count(cultura)

file.exists("02_dados_tratados/base_etapa3_analise_exploratoria_precos_reais.csv")
file.exists("04_graficos/grafico_09_boxplot_precos_reais_por_cultura.png")
file.exists("04_graficos/grafico_10_preco_real_medio_por_cultura.png")
file.exists("04_graficos/grafico_11_classificacao_mensal_precos_reais.png")
file.exists("04_graficos/grafico_12_indice_anual_relativo_precos_reais.png")
file.exists("04_graficos/grafico_13_sazonalidade_exploratoria_precos_reais.png")
file.exists("04_graficos/grafico_14_volatilidade_anual_precos_reais.png")

# Resultado esperado:
#
# - total_linhas = 540
# - total_culturas = 3
# - primeiro_mes = 2010-01-01
# - ultimo_mes = 2024-12-01
# - qtd_sem_preco_real = 0
# - qtd_sem_classificacao = 0
#
# Por cultura:
# - Milho = 180 linhas
# - Soja = 180 linhas
# - Trigo = 180 linhas
#
# Contagem das faixas:
# - 180 meses classificados para cada cultura
#
# Preço real anual:
# - 15 linhas para cada cultura
#
# Sazonalidade:
# - 12 linhas para cada cultura
#
# Volatilidade anual:
# - 15 linhas para cada cultura
#
# Se esses resultados aparecerem,
# a etapa exploratória dos preços reais está pronta.


############################################################
# Perguntas para interpretação dos resultados
############################################################

# 1) Qual cultura apresentou maior preço real médio
#    no período de 2010 a 2024?

# 2) Qual cultura apresentou maior coeficiente
#    de variação no período completo?

# 3) Qual cultura teve mais meses classificados
#    como acima do seu padrão histórico?

# 4) Quais foram os anos de maior preço real médio
#    para milho, soja e trigo?

# 5) Os anos de maior preço real foram os mesmos
#    para as três culturas?

# 6) Quais anos apresentaram maior volatilidade
#    dentro de cada cultura?

# 7) Quais meses apresentaram índice sazonal
#    acima de 100 em cada cultura?

# 8) Por que não seria correto usar um único limite
#    em reais para classificar milho, soja e trigo?

# 9) O que muda quando usamos preço real
#    em vez de preço nominal?

# 10) O que os gráficos indicam sobre o comportamento
#     dos preços agrícolas no Paraná?
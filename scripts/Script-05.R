############################################################
# Projeto: monitor de preços agrícolas
############################################################
# Script 05 - fechamento final do projeto e geração
# dos arquivos prontos para o dashboard
############################################################
# Resumo do Script 05
#
# No Script 01, organizamos os preços mensais do DERAL.
#
# No Script 02, corrigimos os preços pela inflação
# com o IPCA/IBGE.
#
# No Script 03, fizemos a análise exploratória
# dos preços reais.
#
# No Script 04, aplicamos:
# - regressão linear
# - regressão logística
#
# Agora, no Script 05, vamos fechar o projeto.
#
# O objetivo deste script é:
#
# 1) Ler as principais saídas já geradas
#    nos Scripts 03 e 04
#
# 2) Organizar tabelas finais para o dashboard
#
# 3) Consolidar indicadores por cultura
#
# 4) Consolidar séries mensais e anuais
#
# 5) Consolidar volatilidade e sazonalidade
#
# 6) Organizar os resultados da regressão linear
#    e da regressão logística
#
# 7) Criar uma base única da decomposição STL
#    com tendência, sazonalidade e resíduo
#
# 8) Salvar todos os CSVs finais na pasta:
#    06_dashboard/
#
# Culturas analisadas:
# - Milho
# - Soja
# - Trigo
#
# Período:
# - janeiro de 2010 até dezembro de 2024
#
# Arquivos de entrada esperados:
#
# 02_dados_tratados/base_etapa3_analise_exploratoria_precos_reais.csv
# 02_dados_tratados/resultados_regressao_linear_2010_2024.csv
# 02_dados_tratados/previsoes_regressao_linear_2025_2026.csv
# 02_dados_tratados/resultados_regressao_logistica_teste_2022_2024.csv
# 05_relatorios/metricas_regressao_logistica_por_cultura.csv
# 05_relatorios/matriz_confusao_milho.csv
# 05_relatorios/matriz_confusao_soja.csv
# 05_relatorios/matriz_confusao_trigo.csv
#
# Pasta de saída criada neste script:
#
# 06_dashboard/
############################################################


############################################################
# Estrutura esperada das pastas
#
# monitor_precos_agricola/
#
#   01_dados_brutos/
#
#   02_dados_tratados/
#     precos_deral_pr_2010_2024_tratado.csv
#     ipca_ibge_tratado_2010_2024.csv
#     precos_deral_corrigidos_ipca_2010_2024.csv
#     base_etapa3_analise_exploratoria_precos_reais.csv
#     resultados_regressao_linear_2010_2024.csv
#     previsoes_regressao_linear_2025_2026.csv
#     base_classificacao_logistica_2010_2024.csv
#     resultados_regressao_logistica_teste_2022_2024.csv
#
#   03_scripts/
#
#   04_graficos/
#
#   05_relatorios/
#     metricas_regressao_logistica_por_cultura.csv
#     matriz_confusao_milho.csv
#     matriz_confusao_soja.csv
#     matriz_confusao_trigo.csv
#
#   06_dashboard/
############################################################


############################################################
# Pacotes
#
# tidyverse:
# - leitura dos arquivos
# - manipulação das tabelas
# - agrupamentos
# - criação de colunas
# - gráficos
#
# lubridate:
# - tratamento da coluna de data
#
# Caso ainda não estejam instalados:
#
# install.packages("tidyverse")
# install.packages("lubridate")
############################################################

library(tidyverse)
library(lubridate)


############################################################
# Parte 1 - Caminhos dos arquivos de entrada
#
# Aqui usamos exatamente as saídas já geradas
# pelos scripts anteriores.
############################################################

arquivo_base_etapa3 <-
  "02_dados_tratados/base_etapa3_analise_exploratoria_precos_reais.csv"

arquivo_resultados_linear <-
  "02_dados_tratados/resultados_regressao_linear_2010_2024.csv"

arquivo_previsoes_futuras <-
  "02_dados_tratados/previsoes_regressao_linear_2025_2026.csv"

arquivo_resultados_logistica <-
  "02_dados_tratados/resultados_regressao_logistica_teste_2022_2024.csv"

arquivo_metricas_logistica <-
  "05_relatorios/metricas_regressao_logistica_por_cultura.csv"

arquivo_matriz_confusao_milho <-
  "05_relatorios/matriz_confusao_milho.csv"

arquivo_matriz_confusao_soja <-
  "05_relatorios/matriz_confusao_soja.csv"

arquivo_matriz_confusao_trigo <-
  "05_relatorios/matriz_confusao_trigo.csv"


############################################################
# Parte 2 - Criando a pasta final do dashboard
#
# dir.create() cria a pasta caso ela ainda não exista.
############################################################

dir.create(
  "06_dashboard",
  showWarnings = FALSE
)


############################################################
# Parte 3 - Conferindo os arquivos de entrada
#
# file.exists() verifica se cada arquivo realmente existe.
#
# Vamos montar uma tabela de conferência.
############################################################

conferencia_arquivos <- tibble(
  nome_arquivo = c(
    "base_etapa3",
    "resultados_linear",
    "previsoes_futuras",
    "resultados_logistica",
    "metricas_logistica",
    "matriz_confusao_milho",
    "matriz_confusao_soja",
    "matriz_confusao_trigo"
  ),
  caminho = c(
    arquivo_base_etapa3,
    arquivo_resultados_linear,
    arquivo_previsoes_futuras,
    arquivo_resultados_logistica,
    arquivo_metricas_logistica,
    arquivo_matriz_confusao_milho,
    arquivo_matriz_confusao_soja,
    arquivo_matriz_confusao_trigo
  )
) |>
  mutate(
    existe = file.exists(caminho)
  )

conferencia_arquivos

# O esperado:
# a coluna existe deve mostrar TRUE para todos os arquivos.

if (any(conferencia_arquivos$existe == FALSE)) {
  stop(
    "Um ou mais arquivos de entrada não foram encontrados. Revise os Scripts 03 e 04 ou confira os caminhos do Script 05."
  )
}


############################################################
# Parte 4 - Lendo os arquivos principais
#
# A base principal vem do Script 03.
#
# As bases de regressão e classificação vêm do Script 04.
############################################################

base_etapa3 <- read_csv(
  arquivo_base_etapa3,
  show_col_types = FALSE
) |>
  mutate(
    data = ymd(data)
  )

resultados_regressao_linear <- read_csv(
  arquivo_resultados_linear,
  show_col_types = FALSE
)

previsoes_futuras <- read_csv(
  arquivo_previsoes_futuras,
  show_col_types = FALSE
)

resultados_regressao_logistica <- read_csv(
  arquivo_resultados_logistica,
  show_col_types = FALSE
) |>
  mutate(
    data = ymd(data)
  )

metricas_classificacao <- read_csv(
  arquivo_metricas_logistica,
  show_col_types = FALSE
)

matriz_confusao_milho <- read_csv(
  arquivo_matriz_confusao_milho,
  show_col_types = FALSE
)

matriz_confusao_soja <- read_csv(
  arquivo_matriz_confusao_soja,
  show_col_types = FALSE
)

matriz_confusao_trigo <- read_csv(
  arquivo_matriz_confusao_trigo,
  show_col_types = FALSE
)

head(base_etapa3)
dim(base_etapa3)
glimpse(base_etapa3)

# O esperado:
# - 540 linhas
# - 3 culturas
# - janeiro de 2010 até dezembro de 2024


############################################################
# Parte 5 - Conferindo as colunas mínimas da base principal
#
# Aqui vamos garantir que a base final do Script 03
# realmente tem as colunas necessárias.
############################################################

colunas_necessarias_base <- c(
  "data",
  "ano",
  "mes",
  "nome_mes",
  "cultura",
  "preco_real_dez_2024"
)

colunas_faltantes_base <- setdiff(
  colunas_necessarias_base,
  names(base_etapa3)
)

colunas_faltantes_base

if (length(colunas_faltantes_base) > 0) {
  stop(
    paste(
      "A base_etapa3 está sem estas colunas:",
      paste(colunas_faltantes_base, collapse = ", ")
    )
  )
}

# O esperado:
# character(0)


############################################################
# Parte 6 - Conferência geral da base principal
############################################################

validacao_base_dashboard <- base_etapa3 |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    primeiro_mes = min(data),
    ultimo_mes = max(data),
    qtd_sem_preco_real =
      sum(is.na(preco_real_dez_2024)),
    qtd_preco_real_infinito =
      sum(is.infinite(preco_real_dez_2024))
  )

validacao_base_dashboard

base_etapa3 |>
  count(cultura)

base_etapa3 |>
  count(ano)

# O esperado:
#
# total_linhas = 540
# total_culturas = 3
# primeiro_mes = 2010-01-01
# ultimo_mes = 2024-12-01
# qtd_sem_preco_real = 0
# qtd_preco_real_infinito = 0
#
# Por cultura:
# - 180 linhas para Milho
# - 180 linhas para Soja
# - 180 linhas para Trigo

if (
  validacao_base_dashboard |>
  pull(qtd_sem_preco_real) > 0
) {
  stop(
    "Existem preços reais ausentes na base do Script 03. Revise o Script 03 antes de continuar."
  )
}

if (
  validacao_base_dashboard |>
  pull(qtd_preco_real_infinito) > 0
) {
  stop(
    "Existem preços reais infinitos na base do Script 03. Revise os Scripts 02 e 03 antes de continuar."
  )
}


############################################################
# Parte 7 - Organizando a série mensal do dashboard
#
# Vamos criar a principal base mensal do painel.
#
# Também vamos criar:
# - índice base 100
# - variação mensal percentual
# - variação em 12 meses
# - variação acumulada desde o início
############################################################

meses_nome <- c(
  "Janeiro", "Fevereiro", "Março", "Abril",
  "Maio", "Junho", "Julho", "Agosto",
  "Setembro", "Outubro", "Novembro", "Dezembro"
)

dashboard_serie_mensal <- base_etapa3 |>
  mutate(
    nome_mes = factor(nome_mes, levels = meses_nome)
  ) |>
  arrange(cultura, data) |>
  group_by(cultura) |>
  mutate(
    indice_base_100 =
      (preco_real_dez_2024 / first(preco_real_dez_2024)) * 100,
    variacao_mensal_percentual =
      ((preco_real_dez_2024 / lag(preco_real_dez_2024)) - 1) * 100,
    variacao_12_meses_percentual =
      ((preco_real_dez_2024 / lag(preco_real_dez_2024, 12)) - 1) * 100,
    variacao_acumulada_percentual =
      ((preco_real_dez_2024 / first(preco_real_dez_2024)) - 1) * 100
  ) |>
  ungroup() |>
  select(
    data,
    ano,
    mes,
    nome_mes,
    cultura,
    preco_real_dez_2024,
    indice_base_100,
    variacao_mensal_percentual,
    variacao_12_meses_percentual,
    variacao_acumulada_percentual
  )

head(dashboard_serie_mensal)
glimpse(dashboard_serie_mensal)

# O que observar:
#
# preco_real_dez_2024:
# é a série principal do projeto.
#
# indice_base_100:
# coloca as culturas na mesma escala inicial.
#
# variacao_mensal_percentual:
# compara com o mês imediatamente anterior.
#
# variacao_12_meses_percentual:
# compara com o mesmo mês do ano anterior.
#
# variacao_acumulada_percentual:
# mede a mudança acumulada desde 2010.


############################################################
# Parte 8 - Resumo geral do projeto
#
# Essa tabela é ótima para cards do dashboard.
############################################################

dashboard_resumo_projeto <- tibble(
  total_linhas_base = nrow(base_etapa3),
  total_linhas_dashboard = nrow(dashboard_serie_mensal),
  total_culturas = n_distinct(dashboard_serie_mensal$cultura),
  ano_inicial = min(dashboard_serie_mensal$ano),
  ano_final = max(dashboard_serie_mensal$ano)
)

dashboard_resumo_projeto


############################################################
# Parte 9 - Resumo geral por cultura
#
# Aqui vamos calcular:
# - preço médio
# - mediana
# - preço mínimo
# - preço máximo
# - amplitude
# - desvio padrão
# - coeficiente de variação
# - preço inicial
# - preço final
# - variação total do período
############################################################

dashboard_resumo_cultura <- dashboard_serie_mensal |>
  group_by(cultura) |>
  summarise(
    meses_total = n(),
    preco_medio = mean(preco_real_dez_2024, na.rm = TRUE),
    preco_mediano = median(preco_real_dez_2024, na.rm = TRUE),
    preco_minimo = min(preco_real_dez_2024, na.rm = TRUE),
    preco_maximo = max(preco_real_dez_2024, na.rm = TRUE),
    amplitude = preco_maximo - preco_minimo,
    desvio_padrao = sd(preco_real_dez_2024, na.rm = TRUE),
    coeficiente_variacao =
      (desvio_padrao / preco_medio) * 100,
    preco_inicial = first(preco_real_dez_2024),
    preco_final = last(preco_real_dez_2024),
    variacao_total_percentual =
      ((preco_final / preco_inicial) - 1) * 100,
    .groups = "drop"
  ) |>
  arrange(desc(coeficiente_variacao))

dashboard_resumo_cultura

# O que observar:
#
# coeficiente_variacao:
# mede a volatilidade relativa da cultura.
#
# Quanto maior esse valor,
# maior a instabilidade dos preços.


############################################################
# Parte 10 - Indicadores finais do período
#
# Essa tabela é ideal para cards:
# - último preço real
# - última variação mensal
# - última variação em 12 meses
# - índice base 100 final
############################################################

dashboard_indicadores_finais <- dashboard_serie_mensal |>
  group_by(cultura) |>
  summarise(
    data_final = last(data),
    ultimo_preco_real = last(preco_real_dez_2024),
    ultima_variacao_mensal = last(variacao_mensal_percentual),
    ultima_variacao_12_meses = last(variacao_12_meses_percentual),
    indice_base_100_final = last(indice_base_100),
    .groups = "drop"
  )

dashboard_indicadores_finais


############################################################
# Parte 11 - Série anual por cultura
#
# Vamos resumir por ano:
# - preço médio anual
# - preço mínimo e máximo do ano
# - desvio padrão anual
# - coeficiente de variação anual
# - variação anual total
############################################################

dashboard_serie_anual <- dashboard_serie_mensal |>
  group_by(cultura, ano) |>
  summarise(
    preco_medio_anual = mean(preco_real_dez_2024, na.rm = TRUE),
    preco_minimo_anual = min(preco_real_dez_2024, na.rm = TRUE),
    preco_maximo_anual = max(preco_real_dez_2024, na.rm = TRUE),
    desvio_padrao_anual = sd(preco_real_dez_2024, na.rm = TRUE),
    coeficiente_variacao_anual =
      (desvio_padrao_anual / preco_medio_anual) * 100,
    preco_inicial_ano = first(preco_real_dez_2024),
    preco_final_ano = last(preco_real_dez_2024),
    variacao_anual_percentual =
      ((preco_final_ano / preco_inicial_ano) - 1) * 100,
    .groups = "drop"
  ) |>
  arrange(cultura, ano)

head(dashboard_serie_anual, 20)
dim(dashboard_serie_anual)

# O esperado:
# 3 culturas x 15 anos = 45 linhas


############################################################
# Parte 12 - Tabela de volatilidade anual
#
# Aqui vamos deixar uma base específica de volatilidade
# para facilitar os gráficos do dashboard.
############################################################

dashboard_volatilidade_anual <- dashboard_serie_anual |>
  select(
    cultura,
    ano,
    desvio_padrao_anual,
    coeficiente_variacao_anual
  ) |>
  arrange(cultura, ano)

dashboard_volatilidade_anual


############################################################
# Parte 13 - Sazonalidade média por mês
#
# Vamos calcular o padrão sazonal de cada cultura.
#
# O índice sazonal será:
#
# média do preço daquele mês /
# média geral da cultura * 100
############################################################

media_cultura <- dashboard_serie_mensal |>
  group_by(cultura) |>
  summarise(
    media_preco_cultura =
      mean(preco_real_dez_2024, na.rm = TRUE),
    .groups = "drop"
  )

dashboard_sazonalidade_mensal <- dashboard_serie_mensal |>
  group_by(cultura, mes, nome_mes) |>
  summarise(
    media_preco_mes =
      mean(preco_real_dez_2024, na.rm = TRUE),
    desvio_preco_mes =
      sd(preco_real_dez_2024, na.rm = TRUE),
    coeficiente_variacao_mes =
      (desvio_preco_mes / media_preco_mes) * 100,
    .groups = "drop"
  ) |>
  left_join(
    media_cultura,
    by = "cultura"
  ) |>
  mutate(
    indice_sazonal =
      (media_preco_mes / media_preco_cultura) * 100
  ) |>
  arrange(cultura, mes)

dashboard_sazonalidade_mensal

# Interpretação:
#
# índice sazonal = 100:
# mês igual à média histórica da cultura.
#
# acima de 100:
# mês acima da média histórica.
#
# abaixo de 100:
# mês abaixo da média histórica.


############################################################
# Parte 14 - Ranking dos meses por preço médio
#
# Essa tabela ajuda o dashboard a mostrar
# quais meses tendem a ser mais caros e mais baratos.
############################################################

dashboard_ranking_meses <- dashboard_sazonalidade_mensal |>
  group_by(cultura) |>
  arrange(desc(indice_sazonal), .by_group = TRUE) |>
  mutate(
    ranking_preco_medio = row_number()
  ) |>
  ungroup()

dashboard_ranking_meses


############################################################
# Parte 15 - Extremos históricos de preço
#
# Vamos identificar:
# - os 5 meses mais caros
# - os 5 meses mais baratos
# por cultura
############################################################

top_maiores_precos <- dashboard_serie_mensal |>
  group_by(cultura) |>
  arrange(desc(preco_real_dez_2024), .by_group = TRUE) |>
  slice_head(n = 5) |>
  mutate(
    tipo_extremo = "Maior preço"
  ) |>
  ungroup()

top_menores_precos <- dashboard_serie_mensal |>
  group_by(cultura) |>
  arrange(preco_real_dez_2024, .by_group = TRUE) |>
  slice_head(n = 5) |>
  mutate(
    tipo_extremo = "Menor preço"
  ) |>
  ungroup()

dashboard_extremos_precos <- bind_rows(
  top_maiores_precos,
  top_menores_precos
) |>
  arrange(cultura, tipo_extremo, desc(preco_real_dez_2024))

dashboard_extremos_precos


############################################################
# Parte 16 - Base comparativa em índice base 100
#
# Essa base é ideal para gráfico comparativo
# entre culturas numa mesma escala.
############################################################

dashboard_comparativo_base100 <- dashboard_serie_mensal |>
  select(
    data,
    ano,
    mes,
    nome_mes,
    cultura,
    indice_base_100
  ) |>
  arrange(cultura, data)

head(dashboard_comparativo_base100)


############################################################
# Parte 17 - Organizando os resultados da regressão linear
#
# O Script 04 já gerou:
# - histórico observado
# - histórico estimado
# - erro da estimação
#
# Aqui vamos só organizar para o dashboard.
############################################################

colunas_necessarias_linear <- c(
  "cultura",
  "ano",
  "preco_real_medio_anual",
  "tempo",
  "preco_estimado_modelo",
  "erro_estimacao"
)

colunas_faltantes_linear <- setdiff(
  colunas_necessarias_linear,
  names(resultados_regressao_linear)
)

colunas_faltantes_linear

if (length(colunas_faltantes_linear) > 0) {
  stop(
    paste(
      "A base resultados_regressao_linear está sem estas colunas:",
      paste(colunas_faltantes_linear, collapse = ", ")
    )
  )
}

dashboard_regressao_linear <- resultados_regressao_linear |>
  rename(
    preco_observado = preco_real_medio_anual,
    preco_estimado = preco_estimado_modelo,
    erro = erro_estimacao
  ) |>
  arrange(cultura, ano)

head(dashboard_regressao_linear)
dim(dashboard_regressao_linear)


############################################################
# Parte 18 - Resumo da regressão linear por cultura
#
# Aqui vamos calcular:
# - preço observado médio
# - preço estimado médio
# - erro médio absoluto
# - RMSE
############################################################

dashboard_resumo_regressao_linear <- dashboard_regressao_linear |>
  group_by(cultura) |>
  summarise(
    media_preco_observado = mean(preco_observado, na.rm = TRUE),
    media_preco_estimado = mean(preco_estimado, na.rm = TRUE),
    erro_medio_absoluto = mean(abs(erro), na.rm = TRUE),
    rmse = sqrt(mean(erro^2, na.rm = TRUE)),
    .groups = "drop"
  )

dashboard_resumo_regressao_linear


############################################################
# Parte 19 - Organizando as projeções lineares
#
# Essa tabela já veio pronta do Script 04.
############################################################

colunas_necessarias_previsoes <- c(
  "cultura",
  "ano",
  "tempo",
  "preco_real_estimado"
)

colunas_faltantes_previsoes <- setdiff(
  colunas_necessarias_previsoes,
  names(previsoes_futuras)
)

colunas_faltantes_previsoes

if (length(colunas_faltantes_previsoes) > 0) {
  stop(
    paste(
      "A base previsoes_futuras está sem estas colunas:",
      paste(colunas_faltantes_previsoes, collapse = ", ")
    )
  )
}

dashboard_previsoes_tendencia <- previsoes_futuras |>
  rename(
    preco_estimado_tendencia = preco_real_estimado
  ) |>
  arrange(ano, cultura)

dashboard_previsoes_tendencia

# O esperado:
# - 6 linhas
# - 3 culturas x 2 anos futuros


############################################################
# Parte 20 - Organizando os resultados da logística
#
# Vamos verificar as colunas mínimas e depois organizar
# a base de probabilidades do período de teste.
############################################################

colunas_necessarias_logistica <- c(
  "data",
  "ano",
  "mes",
  "cultura",
  "variacao_mes_anterior",
  "variacao_mensal_real",
  "preco_subiu",
  "probabilidade_aumento",
  "classe_prevista"
)

colunas_faltantes_logistica <- setdiff(
  colunas_necessarias_logistica,
  names(resultados_regressao_logistica)
)

colunas_faltantes_logistica

if (length(colunas_faltantes_logistica) > 0) {
  stop(
    paste(
      "A base resultados_regressao_logistica está sem estas colunas:",
      paste(colunas_faltantes_logistica, collapse = ", ")
    )
  )
}

dashboard_probabilidades_logisticas <- resultados_regressao_logistica |>
  mutate(
    classe_observada_texto = case_when(
      preco_subiu == 1 ~ "Preço aumentou",
      preco_subiu == 0 ~ "Preço não aumentou"
    ),
    classe_prevista_texto = case_when(
      classe_prevista == 1 ~ "Preço aumentou",
      classe_prevista == 0 ~ "Preço não aumentou"
    )
  ) |>
  select(
    data,
    ano,
    mes,
    cultura,
    variacao_mes_anterior,
    variacao_mensal_real,
    preco_subiu,
    classe_observada_texto,
    probabilidade_aumento,
    classe_prevista,
    classe_prevista_texto
  ) |>
  arrange(cultura, data)

head(dashboard_probabilidades_logisticas)
dim(dashboard_probabilidades_logisticas)

# O esperado:
# - 108 linhas
# - 36 linhas por cultura


############################################################
# Parte 21 - Organizando as métricas da classificação
#
# Essa tabela já veio pronta do Script 04.
############################################################

dashboard_metricas_classificacao <- metricas_classificacao |>
  arrange(desc(acuracia_percentual))

dashboard_metricas_classificacao


############################################################
# Parte 22 - Métricas em formato longo
#
# Essa base ajuda muito na criação de gráficos
# comparando várias métricas ao mesmo tempo.
############################################################

dashboard_metricas_longas <- dashboard_metricas_classificacao |>
  select(
    cultura,
    acuracia_percentual,
    sensibilidade_percentual,
    especificidade_percentual,
    taxa_falso_positivo_percentual,
    taxa_falso_negativo_percentual
  ) |>
  pivot_longer(
    cols = c(
      acuracia_percentual,
      sensibilidade_percentual,
      especificidade_percentual,
      taxa_falso_positivo_percentual,
      taxa_falso_negativo_percentual
    ),
    names_to = "metrica",
    values_to = "valor_percentual"
  ) |>
  mutate(
    metrica = case_when(
      metrica == "acuracia_percentual" ~ "Acurácia",
      metrica == "sensibilidade_percentual" ~ "Sensibilidade",
      metrica == "especificidade_percentual" ~ "Especificidade",
      metrica == "taxa_falso_positivo_percentual" ~ "Falso positivo",
      metrica == "taxa_falso_negativo_percentual" ~ "Falso negativo"
    )
  )

dashboard_metricas_longas


############################################################
# Parte 23 - Juntando as matrizes de confusão
#
# O Script 04 salvou uma matriz para cada cultura.
# Agora vamos juntá-las em uma única tabela.
############################################################

dashboard_matriz_confusao <- bind_rows(
  matriz_confusao_milho |>
    mutate(cultura = "Milho"),
  matriz_confusao_soja |>
    mutate(cultura = "Soja"),
  matriz_confusao_trigo |>
    mutate(cultura = "Trigo")
) |>
  arrange(cultura)

dashboard_matriz_confusao

# Em geral, as colunas esperadas aqui serão:
# - Observado
# - Previsto
# - Freq
# - cultura
#
# Se o R tiver salvo com nomes ligeiramente diferentes,
# a tabela ainda continuará útil no dashboard.


############################################################
# Parte 24 - Decomposição STL da soja
#
# Vamos separar a série em:
# - tendência
# - sazonalidade
# - resíduo
#
# Isso será muito útil no dashboard final.
############################################################

base_soja_stl <- dashboard_serie_mensal |>
  filter(cultura == "Soja") |>
  arrange(data)

serie_soja_ts <- ts(
  base_soja_stl$preco_real_dez_2024,
  start = c(2010, 1),
  frequency = 12
)

decomposicao_soja <- stl(
  serie_soja_ts,
  s.window = "periodic"
)

dashboard_decomp_soja <- as_tibble(
  decomposicao_soja$time.series
) |>
  mutate(
    data = base_soja_stl$data,
    cultura = "Soja"
  ) |>
  rename(
    sazonal = seasonal,
    tendencia = trend,
    residuo = remainder
  ) |>
  select(
    data,
    cultura,
    tendencia,
    sazonal,
    residuo
  )

head(dashboard_decomp_soja)


############################################################
# Parte 25 - Decomposição STL do milho
############################################################

base_milho_stl <- dashboard_serie_mensal |>
  filter(cultura == "Milho") |>
  arrange(data)

serie_milho_ts <- ts(
  base_milho_stl$preco_real_dez_2024,
  start = c(2010, 1),
  frequency = 12
)

decomposicao_milho <- stl(
  serie_milho_ts,
  s.window = "periodic"
)

dashboard_decomp_milho <- as_tibble(
  decomposicao_milho$time.series
) |>
  mutate(
    data = base_milho_stl$data,
    cultura = "Milho"
  ) |>
  rename(
    sazonal = seasonal,
    tendencia = trend,
    residuo = remainder
  ) |>
  select(
    data,
    cultura,
    tendencia,
    sazonal,
    residuo
  )

head(dashboard_decomp_milho)


############################################################
# Parte 26 - Decomposição STL do trigo
############################################################

base_trigo_stl <- dashboard_serie_mensal |>
  filter(cultura == "Trigo") |>
  arrange(data)

serie_trigo_ts <- ts(
  base_trigo_stl$preco_real_dez_2024,
  start = c(2010, 1),
  frequency = 12
)

decomposicao_trigo <- stl(
  serie_trigo_ts,
  s.window = "periodic"
)

dashboard_decomp_trigo <- as_tibble(
  decomposicao_trigo$time.series
) |>
  mutate(
    data = base_trigo_stl$data,
    cultura = "Trigo"
  ) |>
  rename(
    sazonal = seasonal,
    tendencia = trend,
    residuo = remainder
  ) |>
  select(
    data,
    cultura,
    tendencia,
    sazonal,
    residuo
  )

head(dashboard_decomp_trigo)


############################################################
# Parte 27 - Juntando as decomposições
############################################################

dashboard_decomposicao_stl <- bind_rows(
  dashboard_decomp_soja,
  dashboard_decomp_milho,
  dashboard_decomp_trigo
) |>
  arrange(cultura, data)

head(dashboard_decomposicao_stl)
dim(dashboard_decomposicao_stl)

# O esperado:
# - 540 linhas
# - 180 por cultura


############################################################
# Parte 28 - Gráfico da série histórica real
############################################################

grafico_serie_historica <- ggplot(
  dashboard_serie_mensal,
  aes(
    x = data,
    y = preco_real_dez_2024
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ cultura,
    scales = "free_y",
    ncol = 1
  ) +
  labs(
    title = "Série histórica dos preços reais",
    subtitle = "Período de 2010 a 2024",
    x = "Data",
    y = "Preço real em R$/60 kg"
  ) +
  theme_minimal()

grafico_serie_historica

ggsave(
  filename =
    "04_graficos/grafico_19_serie_historica_precos_reais.png",
  plot = grafico_serie_historica,
  width = 11,
  height = 9,
  dpi = 300
)


############################################################
# Parte 29 - Gráfico do índice base 100
############################################################

grafico_indice_base100 <- ggplot(
  dashboard_serie_mensal,
  aes(
    x = data,
    y = indice_base_100,
    color = cultura
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  labs(
    title = "Comparativo das culturas em índice base 100",
    subtitle = "Todas as culturas começam em 100 no início da série",
    x = "Data",
    y = "Índice base 100",
    color = "Cultura"
  ) +
  theme_minimal()

grafico_indice_base100

ggsave(
  filename =
    "04_graficos/grafico_20_comparativo_indice_base100.png",
  plot = grafico_indice_base100,
  width = 11,
  height = 6,
  dpi = 300
)


############################################################
# Parte 30 - Gráfico da volatilidade anual
############################################################

grafico_volatilidade_anual <- ggplot(
  dashboard_volatilidade_anual,
  aes(
    x = ano,
    y = coeficiente_variacao_anual
  )
) +
  geom_col() +
  facet_wrap(
    ~ cultura,
    scales = "free_y",
    ncol = 1
  ) +
  labs(
    title = "Volatilidade anual dos preços reais",
    subtitle = "Coeficiente de variação anual por cultura",
    x = "Ano",
    y = "Coeficiente de variação (%)"
  ) +
  theme_minimal()

grafico_volatilidade_anual

ggsave(
  filename =
    "04_graficos/grafico_21_volatilidade_anual_precos.png",
  plot = grafico_volatilidade_anual,
  width = 11,
  height = 9,
  dpi = 300
)


############################################################
# Parte 31 - Gráfico da sazonalidade mensal
############################################################

grafico_sazonalidade <- ggplot(
  dashboard_sazonalidade_mensal,
  aes(
    x = nome_mes,
    y = indice_sazonal,
    group = cultura
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ cultura,
    scales = "free_y",
    ncol = 1
  ) +
  labs(
    title = "Padrão sazonal médio dos preços",
    subtitle = "Índice sazonal por mês e cultura",
    x = "Mês",
    y = "Índice sazonal"
  ) +
  theme_minimal()

grafico_sazonalidade

ggsave(
  filename =
    "04_graficos/grafico_22_sazonalidade_precos.png",
  plot = grafico_sazonalidade,
  width = 11,
  height = 9,
  dpi = 300
)


############################################################
# Parte 32 - Gráfico da tendência linear histórica e futura
############################################################

base_grafico_tendencia <- dashboard_regressao_linear |>
  select(
    cultura,
    ano,
    preco_observado,
    preco_estimado
  ) |>
  pivot_longer(
    cols = c(
      preco_observado,
      preco_estimado
    ),
    names_to = "tipo_valor",
    values_to = "preco"
  ) |>
  mutate(
    tipo_valor = case_when(
      tipo_valor == "preco_observado" ~ "Histórico observado",
      tipo_valor == "preco_estimado" ~ "Histórico estimado"
    )
  )

base_grafico_previsao <- dashboard_previsoes_tendencia |>
  mutate(
    tipo_valor = "Projeção da tendência",
    preco = preco_estimado_tendencia
  ) |>
  select(
    cultura,
    ano,
    tipo_valor,
    preco
  )

base_grafico_tendencia_total <- bind_rows(
  base_grafico_tendencia,
  base_grafico_previsao
)

grafico_tendencia_futura <- ggplot(
  base_grafico_tendencia_total,
  aes(
    x = ano,
    y = preco,
    color = tipo_valor
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  geom_point(
    size = 2
  ) +
  facet_wrap(
    ~ cultura,
    scales = "free_y",
    ncol = 1
  ) +
  labs(
    title = "Tendência linear histórica e projeções",
    subtitle = "Histórico observado, estimado e projeções para 2025 e 2026",
    x = "Ano",
    y = "Preço real em R$/60 kg",
    color = "Tipo de valor"
  ) +
  theme_minimal()

grafico_tendencia_futura

ggsave(
  filename =
    "04_graficos/grafico_23_tendencia_linear_e_projecoes.png",
  plot = grafico_tendencia_futura,
  width = 11,
  height = 9,
  dpi = 300
)


############################################################
# Parte 33 - Gráfico das probabilidades logísticas
############################################################

grafico_probabilidades_teste <- ggplot(
  dashboard_probabilidades_logisticas,
  aes(
    x = data,
    y = probabilidade_aumento
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  geom_point(
    size = 2
  ) +
  geom_hline(
    yintercept = 0.50,
    linetype = "dashed"
  ) +
  facet_wrap(
    ~ cultura,
    ncol = 1
  ) +
  labs(
    title = "Probabilidade estimada de aumento do preço",
    subtitle = "Período de teste: 2022 a 2024",
    x = "Data",
    y = "Probabilidade de aumento"
  ) +
  theme_minimal()

grafico_probabilidades_teste

ggsave(
  filename =
    "04_graficos/grafico_24_probabilidades_regressao_logistica_teste.png",
  plot = grafico_probabilidades_teste,
  width = 11,
  height = 9,
  dpi = 300
)


############################################################
# Parte 34 - Salvando os CSVs finais do dashboard
#
# Estes arquivos vão alimentar o painel final.
############################################################

write_csv(
  dashboard_resumo_projeto,
  "06_dashboard/dashboard_resumo_projeto.csv"
)

write_csv(
  dashboard_resumo_cultura,
  "06_dashboard/dashboard_resumo_cultura.csv"
)

write_csv(
  dashboard_indicadores_finais,
  "06_dashboard/dashboard_indicadores_finais.csv"
)

write_csv(
  dashboard_serie_mensal,
  "06_dashboard/dashboard_serie_mensal_precos.csv"
)

write_csv(
  dashboard_serie_anual,
  "06_dashboard/dashboard_serie_anual_precos.csv"
)

write_csv(
  dashboard_volatilidade_anual,
  "06_dashboard/dashboard_volatilidade_anual.csv"
)

write_csv(
  dashboard_sazonalidade_mensal,
  "06_dashboard/dashboard_sazonalidade_mensal.csv"
)

write_csv(
  dashboard_ranking_meses,
  "06_dashboard/dashboard_ranking_meses.csv"
)

write_csv(
  dashboard_extremos_precos,
  "06_dashboard/dashboard_extremos_precos.csv"
)

write_csv(
  dashboard_comparativo_base100,
  "06_dashboard/dashboard_comparativo_base100.csv"
)

write_csv(
  dashboard_regressao_linear,
  "06_dashboard/dashboard_regressao_linear_historica.csv"
)

write_csv(
  dashboard_resumo_regressao_linear,
  "06_dashboard/dashboard_resumo_regressao_linear.csv"
)

write_csv(
  dashboard_previsoes_tendencia,
  "06_dashboard/dashboard_previsoes_tendencia_2025_2026.csv"
)

write_csv(
  dashboard_probabilidades_logisticas,
  "06_dashboard/dashboard_probabilidades_logisticas_teste.csv"
)

write_csv(
  dashboard_metricas_classificacao,
  "06_dashboard/dashboard_metricas_classificacao.csv"
)

write_csv(
  dashboard_metricas_longas,
  "06_dashboard/dashboard_metricas_longas.csv"
)

write_csv(
  dashboard_matriz_confusao,
  "06_dashboard/dashboard_matriz_confusao.csv"
)

write_csv(
  dashboard_decomposicao_stl,
  "06_dashboard/dashboard_decomposicao_stl.csv"
)


############################################################
# Parte 35 - Conferindo se os arquivos foram salvos
#
# O esperado é TRUE para todos os arquivos.
############################################################

file.exists("06_dashboard/dashboard_resumo_projeto.csv")
file.exists("06_dashboard/dashboard_resumo_cultura.csv")
file.exists("06_dashboard/dashboard_indicadores_finais.csv")
file.exists("06_dashboard/dashboard_serie_mensal_precos.csv")
file.exists("06_dashboard/dashboard_serie_anual_precos.csv")
file.exists("06_dashboard/dashboard_volatilidade_anual.csv")
file.exists("06_dashboard/dashboard_sazonalidade_mensal.csv")
file.exists("06_dashboard/dashboard_ranking_meses.csv")
file.exists("06_dashboard/dashboard_extremos_precos.csv")
file.exists("06_dashboard/dashboard_comparativo_base100.csv")
file.exists("06_dashboard/dashboard_regressao_linear_historica.csv")
file.exists("06_dashboard/dashboard_resumo_regressao_linear.csv")
file.exists("06_dashboard/dashboard_previsoes_tendencia_2025_2026.csv")
file.exists("06_dashboard/dashboard_probabilidades_logisticas_teste.csv")
file.exists("06_dashboard/dashboard_metricas_classificacao.csv")
file.exists("06_dashboard/dashboard_metricas_longas.csv")
file.exists("06_dashboard/dashboard_matriz_confusao.csv")
file.exists("06_dashboard/dashboard_decomposicao_stl.csv")
file.exists("04_graficos/grafico_19_serie_historica_precos_reais.png")
file.exists("04_graficos/grafico_20_comparativo_indice_base100.png")
file.exists("04_graficos/grafico_21_volatilidade_anual_precos.png")
file.exists("04_graficos/grafico_22_sazonalidade_precos.png")
file.exists("04_graficos/grafico_23_tendencia_linear_e_projecoes.png")
file.exists("04_graficos/grafico_24_probabilidades_regressao_logistica_teste.png")


############################################################
# Parte 36 - Conferência final das bases do dashboard
############################################################

dashboard_serie_mensal |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    primeiro_mes = min(data),
    ultimo_mes = max(data),
    qtd_sem_preco = sum(is.na(preco_real_dez_2024))
  )

dashboard_serie_anual |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    total_anos = n_distinct(ano)
  )

dashboard_probabilidades_logisticas |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    menor_probabilidade =
      min(probabilidade_aumento, na.rm = TRUE),
    maior_probabilidade =
      max(probabilidade_aumento, na.rm = TRUE),
    qtd_sem_probabilidade =
      sum(is.na(probabilidade_aumento))
  )

dashboard_decomposicao_stl |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    qtd_sem_tendencia = sum(is.na(tendencia)),
    qtd_sem_sazonal = sum(is.na(sazonal)),
    qtd_sem_residuo = sum(is.na(residuo))
  )

# O esperado:
#
# dashboard_serie_mensal:
# - 540 linhas
# - 3 culturas
#
# dashboard_serie_anual:
# - 45 linhas
# - 15 anos
# - 3 culturas
#
# dashboard_probabilidades_logisticas:
# - 108 linhas
# - 36 por cultura
#
# dashboard_decomposicao_stl:
# - 540 linhas

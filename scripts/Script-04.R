############################################################
# Projeto: monitor de preços agrícolas
############################################################
# Script 04 - estimação com regressão linear
# e classificação com regressão logística
############################################################
# Resumo do Script 04
#
# No Script 01, organizamos os preços mensais do DERAL.
#
# No Script 02, corrigimos os preços pela inflação
# utilizando o IPCA/IBGE.
#
# No Script 03, fizemos a análise exploratória
# dos preços reais.
#
# Agora, no Script 04, vamos aplicar duas técnicas
# de Mineração de Dados:
#
# 1) Regressão Linear
#    Utilizada para estimar valores numéricos contínuos.
#
# 2) Regressão Logística
#    Utilizada para prever categorias.
#
# Culturas analisadas:
# - Milho
# - Soja
# - Trigo
#
# Período:
# - janeiro de 2010 até dezembro de 2024
#
# Na primeira parte, a regressão linear será utilizada
# para estimar o preço real médio anual das culturas.
#
# A variável que queremos estimar será:
#
# preco_real_medio_anual
#
# A variável explicativa será:
#
# tempo
#
# A variável tempo representa quantos anos se passaram
# desde 2010:
#
# 2010 = 0
# 2011 = 1
# 2012 = 2
# ...
# 2024 = 14
#
# Na segunda parte, a regressão logística será utilizada
# para classificar se o preço aumentou ou não aumentou
# em relação ao mês anterior.
#
# A categoria será:
#
# 1 = o preço real aumentou
# 0 = o preço real não aumentou
#
# A variável explicativa será a variação percentual
# observada no mês anterior.
#
# A pergunta será:
#
# A variação do mês anterior ajuda a prever se o preço
# aumentará no mês atual?
#
# Funções principais utilizadas:
#
# lm()
# summary()
# predict()
# glm()
# table()

############################################################
# Estrutura esperada das pastas
#
# monitor_precos_agricola/
#
#   01_dados_brutos/
#
#   02_dados_tratados/
#     base_etapa3_analise_exploratoria_precos_reais.csv
#
#   03_scripts/
#   04_graficos/
#   05_relatorios/
############################################################


############################################################
# Pacotes
#
# tidyverse:
# - leitura dos arquivos
# - manipulação das tabelas
# - agrupamentos
# - criação dos gráficos
#
# lubridate:
# - leitura e organização da coluna de data
#
# Caso ainda não estejam instalados:
#
install.packages("tidyverse")
install.packages("lubridate")
############################################################

library(tidyverse)
library(lubridate)


############################################################
# Parte 1 - Caminho da base de entrada
#
# Vamos utilizar a principal saída do Script 03.
#
# Essa base já contém:
#
# - preços nominais
# - preços corrigidos pelo IPCA
# - referências históricas por cultura
# - classificação exploratória dos preços
############################################################

arquivo_base_etapa3 <- "02_dados_tratados/base_etapa3_analise_exploratoria_precos_reais.csv"


############################################################
# Parte 2 - Criando as pastas de saída
#
# dir.create() cria uma pasta caso ela ainda não exista.
#
# showWarnings = FALSE evita mensagens desnecessárias
# quando a pasta já estiver criada.
############################################################

dir.create(
  "02_dados_tratados",
  showWarnings = FALSE
)

dir.create(
  "04_graficos",
  showWarnings = FALSE
)

dir.create(
  "05_relatorios",
  showWarnings = FALSE
)


############################################################
# Parte 3 - Lendo a base
#
# read_csv() importa um arquivo no formato CSV.
#
# show_col_types = FALSE evita que o R mostre
# a mensagem com os tipos de todas as colunas.
#
# mutate() modifica ou cria colunas.
#
# ymd() transforma a coluna data em uma data reconhecida
# corretamente pelo R.
#
# O formato esperado é:
#
# ano-mês-dia
#
# Exemplo:
#
# 2010-01-01
############################################################

base_etapa3 <- read_csv(
  arquivo_base_etapa3,
  show_col_types = FALSE
) |>
  mutate(
    data = ymd(data)
  )

head(base_etapa3)

tail(base_etapa3)

dim(base_etapa3)

glimpse(base_etapa3)

# O esperado:
#
# - 540 linhas
# - uma linha para cada cultura em cada mês
# - 3 culturas
# - 15 anos
#
# A conta é:
#
# 3 culturas x 15 anos x 12 meses = 540 linhas


############################################################
# Parte 4 - Conferência inicial da base
#
# Antes de criar os modelos, precisamos verificar:
#
# - quantidade de linhas
# - quantidade de culturas
# - período da base
# - valores ausentes
# - valores infinitos
#
# Valores infinitos podem aparecer quando algum cálculo
# realiza uma divisão por zero.
#
# Esses valores não podem ser utilizados nos modelos.
############################################################

base_etapa3 |>
  count(cultura)

base_etapa3 |>
  count(ano)

base_etapa3 |>
  count(mes)

validacao_base_modelagem <- base_etapa3 |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    total_anos = n_distinct(ano),
    primeiro_mes = min(data),
    ultimo_mes = max(data),
    qtd_sem_preco_real =
      sum(is.na(preco_real_dez_2024)),
    qtd_preco_real_infinito =
      sum(is.infinite(preco_real_dez_2024))
  )

validacao_base_modelagem

# O esperado:
#
# total_linhas = 540
# total_culturas = 3
# total_anos = 15
# primeiro_mes = 2010-01-01
# ultimo_mes = 2024-12-01
# qtd_sem_preco_real = 0
# qtd_preco_real_infinito = 0
#
# Por cultura:
#
# Milho = 180 linhas
# Soja = 180 linhas
# Trigo = 180 linhas
#
# Por ano:
#
# cada ano deve possuir 36 linhas
#
# Por quê?
#
# 3 culturas x 12 meses = 36 linhas por ano


############################################################
# Parte 5 - Interrompendo o script se houver valores inválidos
#
# if() verifica uma condição.
#
# stop() interrompe o script e mostra uma mensagem.
#
# Esta verificação evita que um modelo seja treinado
# com valores ausentes ou infinitos.
############################################################

if (
  validacao_base_modelagem |>
  pull(qtd_sem_preco_real) > 0
) {
  stop(
    "Existem preços reais ausentes. Revise os Scripts 02 e 03 antes de continuar."
  )
}

if (
  validacao_base_modelagem |>
  pull(qtd_preco_real_infinito) > 0
) {
  stop(
    "Existem preços reais infinitos. Revise a base do IPCA e execute novamente os Scripts 02 e 03."
  )
}

# Se o script continuar normalmente,
# significa que não foram encontrados valores inválidos.


############################################################
# Parte 6 - Estimação e classificação
#
# Antes de iniciar os modelos, precisamos diferenciar
# dois tipos de problema.
#
# ESTIMAÇÃO
#
# O resultado previsto é um número contínuo.
#
# Exemplos:
#
# - preço de uma saca
# - produtividade em kg/ha
# - quantidade de chuva
# - custo de produção
#
# Neste script:
#
# vamos estimar o preço real médio anual.
#
#
# CLASSIFICAÇÃO
#
# O resultado previsto é uma categoria.
#
# Exemplos:
#
# - doente ou saudável
# - risco alto ou risco baixo
# - preço aumentou ou não aumentou
# - presença ou ausência de praga
#
# Neste script:
#
# vamos classificar se o preço aumentou
# em relação ao mês anterior.
############################################################


############################################################
# PARTE A - REGRESSÃO LINEAR
############################################################


############################################################
# Parte 7 - Criando a base anual
#
# A base atual possui preços mensais.
#
# Para visualizar uma tendência mais clara,
# vamos calcular o preço real médio de cada ano.
#
# group_by() cria grupos.
#
# Neste caso, os grupos serão formados por:
#
# - cultura
# - ano
#
# summarise() resume várias linhas em uma linha.
#
# mean() calcula a média.
#
# na.rm = TRUE informa que eventuais valores ausentes
# devem ser ignorados no cálculo.
#
# Como a base já foi validada, não esperamos valores ausentes.
############################################################

base_anual <- base_etapa3 |>
  group_by(
    cultura,
    ano
  ) |>
  summarise(
    preco_real_medio_anual =
      mean(
        preco_real_dez_2024,
        na.rm = TRUE
      ),
    .groups = "drop"
  ) |>
  mutate(
    tempo = ano - 2010
  ) |>
  arrange(
    cultura,
    ano
  )

head(base_anual)

tail(base_anual)

dim(base_anual)

glimpse(base_anual)

base_anual |>
  count(cultura)

# O esperado:
#
# - 45 linhas no total
# - 15 linhas para cada cultura
#
# A conta é:
#
# 3 culturas x 15 anos = 45 linhas
#
# A coluna tempo deverá aparecer assim:
#
# ano 2010 -> tempo 0
# ano 2011 -> tempo 1
# ano 2012 -> tempo 2
# ...
# ano 2024 -> tempo 14


############################################################
# Parte 8 - Por que criar a variável tempo?
#
# Poderíamos usar diretamente:
#
# preco_real_medio_anual ~ ano
#
# Porém, utilizando:
#
# tempo = ano - 2010
#
# a interpretação do intercepto fica mais simples.
#
# Quando tempo = 0:
#
# estamos no ano de 2010.
#
# Assim, o intercepto do modelo representa
# o preço estimado para o início do período.
#
# O coeficiente de tempo representa a mudança média
# estimada no preço a cada novo ano.
############################################################


############################################################
# Parte 9 - Separando os dados por cultura
#
# filter() mantém apenas as linhas que atendem
# a uma determinada condição.
#
# Vamos criar uma tabela para:
#
# - Milho
# - Soja
# - Trigo
#
# Cada cultura terá seu próprio modelo.
############################################################

dados_milho <- base_anual |>
  filter(
    cultura == "Milho"
  )

dados_soja <- base_anual |>
  filter(
    cultura == "Soja"
  )

dados_trigo <- base_anual |>
  filter(
    cultura == "Trigo"
  )

dados_milho

dados_soja

dados_trigo

# O esperado:
#
# - 15 linhas em dados_milho
# - 15 linhas em dados_soja
# - 15 linhas em dados_trigo
#
# Cada linha representa um ano.


############################################################
# Parte 10 - Modelo de regressão linear do milho
#
# lm() cria um modelo de regressão linear.
#
# A estrutura é:
#
# variável que queremos estimar ~ variável explicativa
#
# Neste modelo:
#
# variável estimada:
# preco_real_medio_anual
#
# variável explicativa:
# tempo
#
# data = dados_milho informa qual tabela será utilizada.
############################################################

modelo_linear_milho <- lm(
  preco_real_medio_anual ~ tempo,
  data = dados_milho
)

modelo_linear_milho

summary(modelo_linear_milho)

# O objeto modelo_linear_milho mostra a equação estimada.
#
# O summary() apresenta informações mais completas.
#
# No resultado, observar:
#
# 1) Estimate do intercepto
#
# Representa o preço real médio anual estimado
# para 2010, quando tempo é igual a zero.
#
# 2) Estimate de tempo
#
# Representa a mudança média estimada no preço
# a cada novo ano.
#
# Coeficiente positivo:
#
# indica tendência de crescimento.
#
# Coeficiente negativo:
#
# indica tendência de redução.
#
# 3) Pr(>|t|)
#
# É o p-valor.
#
# Um p-valor pequeno indica maior evidência
# de relação entre tempo e preço.
#
# Uma referência bastante usada é:
#
# p-valor menor que 0,05
#
# 4) Multiple R-squared
#
# É o R².
#
# Ele mostra quanto da variação do preço anual
# é explicada pelo tempo.
#
# Exemplo:
#
# R² = 0,60
#
# significa que aproximadamente 60% da variação observada
# foi explicada pela tendência temporal do modelo.
#
# O valor real será mostrado pelo R.
# Não existe um resultado fixo antes da execução.


############################################################
# Parte 11 - Modelo de regressão linear da soja
############################################################

modelo_linear_soja <- lm(
  preco_real_medio_anual ~ tempo,
  data = dados_soja
)

modelo_linear_soja

summary(modelo_linear_soja)

# A interpretação é a mesma utilizada no milho:
#
# - sinal do coeficiente de tempo
# - p-valor
# - R²


############################################################
# Parte 12 - Modelo de regressão linear do trigo
############################################################

modelo_linear_trigo <- lm(
  preco_real_medio_anual ~ tempo,
  data = dados_trigo
)

modelo_linear_trigo

summary(modelo_linear_trigo)

# Novamente, observar:
#
# - intercepto
# - coeficiente de tempo
# - p-valor
# - R²


############################################################
# Parte 13 - Calculando os preços estimados pelos modelos
#
# predict() utiliza um modelo já treinado
# para calcular uma estimativa.
#
# newdata informa em quais dados o modelo
# deverá realizar a estimativa.
#
# Aqui utilizamos os mesmos anos da base.
#
# Isso permite comparar:
#
# - preço realmente observado
# - preço estimado pela reta
#
# as.numeric() transforma o resultado do predict()
# em um vetor numérico simples.
############################################################

dados_milho <- dados_milho |>
  mutate(
    preco_estimado_modelo =
      as.numeric(
        predict(
          modelo_linear_milho,
          newdata = dados_milho
        )
      ),
    erro_estimacao =
      preco_real_medio_anual -
      preco_estimado_modelo
  )

dados_soja <- dados_soja |>
  mutate(
    preco_estimado_modelo =
      as.numeric(
        predict(
          modelo_linear_soja,
          newdata = dados_soja
        )
      ),
    erro_estimacao =
      preco_real_medio_anual -
      preco_estimado_modelo
  )

dados_trigo <- dados_trigo |>
  mutate(
    preco_estimado_modelo =
      as.numeric(
        predict(
          modelo_linear_trigo,
          newdata = dados_trigo
        )
      ),
    erro_estimacao =
      preco_real_medio_anual -
      preco_estimado_modelo
  )

head(dados_milho)

head(dados_soja)

head(dados_trigo)

# Agora cada tabela possui:
#
# preco_real_medio_anual:
# valor observado na base.
#
# preco_estimado_modelo:
# valor calculado pela reta de regressão.
#
# erro_estimacao:
# diferença entre o valor observado
# e o valor estimado.
#
# Erro positivo:
#
# o valor observado ficou acima da estimativa.
#
# Erro negativo:
#
# o valor observado ficou abaixo da estimativa.


############################################################
# Parte 14 - Juntando os resultados da regressão linear
#
# bind_rows() empilha as tabelas.
#
# Como as três tabelas possuem as mesmas colunas,
# podemos reuni-las em uma única base.
############################################################

resultados_regressao_linear <- bind_rows(
  dados_milho,
  dados_soja,
  dados_trigo
) |>
  arrange(
    cultura,
    ano
  )

head(resultados_regressao_linear)

tail(resultados_regressao_linear)

dim(resultados_regressao_linear)

resultados_regressao_linear |>
  count(cultura)

# O esperado:
#
# - 45 linhas no total
# - 15 linhas por cultura


############################################################
# Parte 15 - Criando os anos para estimativa futura
#
# A série original termina em 2024.
#
# Vamos calcular estimativas para:
#
# - 2025
# - 2026
#
# Essas datas são futuras em relação ao final da base.
#
# Para o modelo:
#
# 2025 -> tempo 15
# 2026 -> tempo 16
############################################################

anos_futuros <- tibble(
  ano = c(
    2025,
    2026
  )
) |>
  mutate(
    tempo = ano - 2010
  )

anos_futuros

# O esperado:
#
# ano 2025 | tempo 15
# ano 2026 | tempo 16


############################################################
# Parte 16 - Estimativas futuras para o milho
############################################################

previsoes_milho <- anos_futuros |>
  mutate(
    cultura = "Milho",
    preco_real_estimado =
      as.numeric(
        predict(
          modelo_linear_milho,
          newdata = anos_futuros
        )
      )
  ) |>
  select(
    cultura,
    ano,
    tempo,
    preco_real_estimado
  )

previsoes_milho


############################################################
# Parte 17 - Estimativas futuras para a soja
############################################################

previsoes_soja <- anos_futuros |>
  mutate(
    cultura = "Soja",
    preco_real_estimado =
      as.numeric(
        predict(
          modelo_linear_soja,
          newdata = anos_futuros
        )
      )
  ) |>
  select(
    cultura,
    ano,
    tempo,
    preco_real_estimado
  )

previsoes_soja


############################################################
# Parte 18 - Estimativas futuras para o trigo
############################################################

previsoes_trigo <- anos_futuros |>
  mutate(
    cultura = "Trigo",
    preco_real_estimado =
      as.numeric(
        predict(
          modelo_linear_trigo,
          newdata = anos_futuros
        )
      )
  ) |>
  select(
    cultura,
    ano,
    tempo,
    preco_real_estimado
  )

previsoes_trigo


############################################################
# Parte 19 - Juntando as estimativas futuras
############################################################

previsoes_futuras <- bind_rows(
  previsoes_milho,
  previsoes_soja,
  previsoes_trigo
) |>
  arrange(
    ano,
    cultura
  )

previsoes_futuras

dim(previsoes_futuras)

# O esperado:
#
# - 6 linhas
#
# A conta é:
#
# 3 culturas x 2 anos = 6 estimativas
#
# Atenção:
#
# essas estimativas representam apenas a continuação
# da tendência linear observada entre 2010 e 2024.
#
# Elas não consideram mudanças futuras no mercado.


############################################################
# Parte 20 - Preparando a base do gráfico linear
#
# pivot_longer() transforma colunas em linhas.
#
# Vamos colocar em uma única coluna:
#
# - preço observado
# - preço estimado
#
# Isso facilita a criação do gráfico.
############################################################

base_grafico_linear <- resultados_regressao_linear |>
  select(
    cultura,
    ano,
    preco_observado =
      preco_real_medio_anual,
    preco_estimado =
      preco_estimado_modelo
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
      tipo_valor == "preco_observado" ~
        "Preço observado",
      tipo_valor == "preco_estimado" ~
        "Preço estimado pela regressão"
    )
  )

head(base_grafico_linear)

# Cada ano aparece duas vezes:
#
# - uma linha para o preço observado
# - uma linha para o preço estimado


############################################################
# Parte 21 - Gráfico da regressão linear
#
# geom_line() desenha as linhas.
#
# geom_point() adiciona os pontos.
#
# facet_wrap() cria um painel para cada cultura.
#
# scales = "free_y" permite que cada cultura tenha
# sua própria escala vertical.
############################################################

grafico_regressao_linear <- ggplot(
  base_grafico_linear,
  aes(
    x = ano,
    y = preco,
    color = tipo_valor
  )
) +
  geom_line(
    size = 0.8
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
    title = "Regressão linear dos preços reais",
    subtitle = "Valores observados e estimados entre 2010 e 2024",
    x = "Ano",
    y = "Preço real médio em R$/60 kg",
    color = "Tipo de valor"
  ) +
  theme_minimal()

grafico_regressao_linear

ggsave(
  filename =
    "04_graficos/grafico_15_regressao_linear_precos_reais_2010_2024.png",
  plot = grafico_regressao_linear,
  width = 11,
  height = 9,
  dpi = 300
)

# O que observar:
#
# - se a linha estimada sobe ou desce;
# - se os preços observados ficam próximos da linha;
# - se existem anos muito distantes da tendência;
# - qual cultura apresenta uma tendência mais clara.
#
# Pontos muito afastados da linha indicam que o ano,
# sozinho, não explica bem aquele preço.


############################################################
# PARTE B - REGRESSÃO LOGÍSTICA
############################################################


############################################################
# Parte 22 - Definindo o problema de classificação
#
# A regressão logística será utilizada para prever
# uma categoria com duas possibilidades.
#
# A categoria será:
#
# 1 = o preço real aumentou em relação ao mês anterior
# 0 = o preço real não aumentou
#
# A variável explicativa será:
#
# variacao_mes_anterior
#
# Ela representa a variação percentual observada
# no mês anterior.
#
# Exemplo:
#
# Se o preço aumentou 4% no mês anterior,
# o modelo usa essa informação para calcular
# a probabilidade de o preço aumentar novamente.
#
# Essa escolha evita usar o próprio resultado atual
# para tentar prever a categoria atual.
############################################################


############################################################
# Parte 23 - Criando a variação mensal
#
# Primeiro, organizamos os dados por cultura e data.
#
# group_by(cultura) garante que o cálculo seja feito
# separadamente para cada cultura.
#
# lag() recupera o valor da linha anterior.
#
# Fórmula da variação:
#
# ((preço atual / preço anterior) - 1) x 100
############################################################

base_classificacao <- base_etapa3 |>
  arrange(
    cultura,
    data
  ) |>
  group_by(cultura) |>
  mutate(
    variacao_mensal_real =
      (
        (
          preco_real_dez_2024 /
            lag(preco_real_dez_2024)
        ) - 1
      ) * 100,
    variacao_mes_anterior =
      lag(variacao_mensal_real)
  ) |>
  ungroup()

base_classificacao |>
  select(
    data,
    cultura,
    preco_real_dez_2024,
    variacao_mensal_real,
    variacao_mes_anterior
  ) |>
  head(20)

# É normal aparecer NA no começo de cada cultura.
#
# Primeiro mês:
#
# não existe preço anterior para calcular a variação.
#
# Segundo mês:
#
# já existe a variação atual,
# mas ainda não existe uma variação anterior
# para usar como variável explicativa.


############################################################
# Parte 24 - Criando a categoria observada
#
# case_when() cria categorias a partir de condições.
#
# A regra será:
#
# variacao_mensal_real maior que zero:
#
# preco_subiu = 1
#
# variacao_mensal_real igual ou menor que zero:
#
# preco_subiu = 0
#
# Quando a variação estiver ausente:
#
# preco_subiu também ficará ausente.
############################################################

base_classificacao <- base_classificacao |>
  mutate(
    preco_subiu = case_when(
      is.na(variacao_mensal_real) ~
        NA_integer_,
      variacao_mensal_real > 0 ~
        1L,
      TRUE ~
        0L
    ),
    classe_observada = case_when(
      preco_subiu == 1 ~
        "Preço aumentou",
      preco_subiu == 0 ~
        "Preço não aumentou",
      TRUE ~
        NA_character_
    )
  ) |>
  filter(
    !is.na(variacao_mes_anterior),
    !is.na(preco_subiu)
  ) |>
  mutate(
    tempo = ano - 2010
  ) |>
  arrange(
    cultura,
    data
  )

head(base_classificacao)

dim(base_classificacao)

base_classificacao |>
  count(cultura)

base_classificacao |>
  count(
    cultura,
    preco_subiu
  )

# O esperado:
#
# - 534 linhas no total
# - 178 linhas para cada cultura
#
# Por que foram removidas 2 linhas de cada cultura?
#
# A primeira não possui variação mensal.
#
# A segunda possui variação atual,
# mas não possui a variação do mês anterior.
#
# A conta fica:
#
# 180 linhas originais - 2 = 178 linhas por cultura
#
# 178 x 3 culturas = 534 linhas


############################################################
# Parte 25 - Separando treino e teste
#
# O modelo precisa aprender com um conjunto de dados
# e depois ser avaliado em dados que não foram usados
# durante o treinamento.
#
# Treino:
#
# 2010 até 2021
#
# Teste:
#
# 2022 até 2024
#
# Como os dados possuem ordem temporal,
# usamos os anos anteriores para treinar
# e os anos posteriores para testar.
############################################################

dados_treino <- base_classificacao |>
  filter(
    ano <= 2021
  )

dados_teste <- base_classificacao |>
  filter(
    ano >= 2022
  )

dim(dados_treino)

dim(dados_teste)

dados_treino |>
  count(cultura)

dados_teste |>
  count(cultura)

dados_treino |>
  count(
    cultura,
    preco_subiu
  )

dados_teste |>
  count(
    cultura,
    preco_subiu
  )

# O esperado:
#
# TREINO:
#
# - 426 linhas no total
# - 142 linhas por cultura
#
# Por que 142?
#
# Em 2010, janeiro e fevereiro foram removidos.
#
# Restaram 10 meses de 2010.
#
# De 2011 até 2021:
#
# 11 anos x 12 meses = 132 meses
#
# 132 + 10 = 142 observações por cultura
#
#
# TESTE:
#
# - 108 linhas no total
# - 36 linhas por cultura
#
# A conta é:
#
# 3 anos x 12 meses = 36 linhas por cultura


############################################################
# Parte 26 - Separando treino e teste por cultura
############################################################

treino_milho <- dados_treino |>
  filter(
    cultura == "Milho"
  )

teste_milho <- dados_teste |>
  filter(
    cultura == "Milho"
  )

treino_soja <- dados_treino |>
  filter(
    cultura == "Soja"
  )

teste_soja <- dados_teste |>
  filter(
    cultura == "Soja"
  )

treino_trigo <- dados_treino |>
  filter(
    cultura == "Trigo"
  )

teste_trigo <- dados_teste |>
  filter(
    cultura == "Trigo"
  )

dim(treino_milho)
dim(teste_milho)

dim(treino_soja)
dim(teste_soja)

dim(treino_trigo)
dim(teste_trigo)

# O esperado para cada cultura:
#
# treino = 142 linhas
# teste = 36 linhas


############################################################
# Parte 27 - Regressão logística do milho
#
# glm() cria um modelo linear generalizado.
#
# family = "binomial" informa que a variável resposta
# possui apenas duas possibilidades:
#
# 0 ou 1
#
# A estrutura será:
#
# preco_subiu ~ variacao_mes_anterior
#
# O modelo calculará a probabilidade
# de o preço aumentar no mês atual.
############################################################

modelo_logistico_milho <- glm(
  preco_subiu ~ variacao_mes_anterior,
  data = treino_milho,
  family = "binomial"
)

modelo_logistico_milho

summary(modelo_logistico_milho)

# No summary(), observar:
#
# Estimate de variacao_mes_anterior:
#
# coeficiente positivo:
#
# aumentos no mês anterior tendem a elevar
# a probabilidade de novo aumento.
#
# coeficiente negativo:
#
# aumentos no mês anterior tendem a reduzir
# a probabilidade de novo aumento.
#
# Pr(>|z|):
#
# é o p-valor da regressão logística.
#
# Ele indica se existe evidência de relação
# entre a variação anterior e a categoria prevista.


############################################################
# Parte 28 - Regressão logística da soja
############################################################

modelo_logistico_soja <- glm(
  preco_subiu ~ variacao_mes_anterior,
  data = treino_soja,
  family = "binomial"
)

modelo_logistico_soja

summary(modelo_logistico_soja)


############################################################
# Parte 29 - Regressão logística do trigo
############################################################

modelo_logistico_trigo <- glm(
  preco_subiu ~ variacao_mes_anterior,
  data = treino_trigo,
  family = "binomial"
)

modelo_logistico_trigo

summary(modelo_logistico_trigo)


############################################################
# Parte 30 - Calculando probabilidades para o milho
#
# predict() aplica o modelo ao período de teste.
#
# type = "response" faz com que o resultado
# seja uma probabilidade entre 0 e 1.
#
# Depois transformamos a probabilidade em categoria.
#
# Regra:
#
# probabilidade maior ou igual a 0,50:
#
# classe prevista = 1
#
# probabilidade menor que 0,50:
#
# classe prevista = 0
############################################################

teste_milho <- teste_milho |>
  mutate(
    probabilidade_aumento =
      as.numeric(
        predict(
          modelo_logistico_milho,
          newdata = teste_milho,
          type = "response"
        )
      ),
    classe_prevista = case_when(
      probabilidade_aumento >= 0.50 ~
        1L,
      TRUE ~
        0L
    ),
    nome_classe_prevista = case_when(
      classe_prevista == 1 ~
        "Preço aumentou",
      TRUE ~
        "Preço não aumentou"
    )
  )

teste_milho |>
  select(
    data,
    cultura,
    variacao_mes_anterior,
    variacao_mensal_real,
    preco_subiu,
    probabilidade_aumento,
    classe_prevista
  ) |>
  head(12)

# A probabilidade deve ficar entre 0 e 1.
#
# Exemplo:
#
# probabilidade = 0,70
#
# significa 70% de probabilidade estimada
# de aumento do preço.


############################################################
# Parte 31 - Calculando probabilidades para a soja
############################################################

teste_soja <- teste_soja |>
  mutate(
    probabilidade_aumento =
      as.numeric(
        predict(
          modelo_logistico_soja,
          newdata = teste_soja,
          type = "response"
        )
      ),
    classe_prevista = case_when(
      probabilidade_aumento >= 0.50 ~
        1L,
      TRUE ~
        0L
    ),
    nome_classe_prevista = case_when(
      classe_prevista == 1 ~
        "Preço aumentou",
      TRUE ~
        "Preço não aumentou"
    )
  )


############################################################
# Parte 32 - Calculando probabilidades para o trigo
############################################################

teste_trigo <- teste_trigo |>
  mutate(
    probabilidade_aumento =
      as.numeric(
        predict(
          modelo_logistico_trigo,
          newdata = teste_trigo,
          type = "response"
        )
      ),
    classe_prevista = case_when(
      probabilidade_aumento >= 0.50 ~
        1L,
      TRUE ~
        0L
    ),
    nome_classe_prevista = case_when(
      classe_prevista == 1 ~
        "Preço aumentou",
      TRUE ~
        "Preço não aumentou"
    )
  )


############################################################
# Parte 33 - Juntando os resultados logísticos
############################################################

resultados_regressao_logistica <- bind_rows(
  teste_milho,
  teste_soja,
  teste_trigo
) |>
  arrange(
    cultura,
    data
  )

head(resultados_regressao_logistica)

tail(resultados_regressao_logistica)

dim(resultados_regressao_logistica)

resultados_regressao_logistica |>
  count(cultura)

# O esperado:
#
# - 108 linhas
# - 36 linhas por cultura


############################################################
# Parte 34 - Conferindo as probabilidades
############################################################

resultados_regressao_logistica |>
  summarise(
    total_linhas = n(),
    menor_probabilidade =
      min(probabilidade_aumento),
    maior_probabilidade =
      max(probabilidade_aumento),
    qtd_sem_probabilidade =
      sum(is.na(probabilidade_aumento)),
    qtd_sem_classe_prevista =
      sum(is.na(classe_prevista))
  )

# O esperado:
#
# total_linhas = 108
#
# menor_probabilidade:
# valor maior ou igual a zero
#
# maior_probabilidade:
# valor menor ou igual a um
#
# qtd_sem_probabilidade = 0
#
# qtd_sem_classe_prevista = 0


############################################################
# Parte 35 - Matriz de confusão do milho
#
# table() cria uma tabela cruzando:
#
# - categoria observada
# - categoria prevista
#
# factor() garante que as categorias 0 e 1
# apareçam na matriz mesmo se o modelo não prever
# alguma delas.
#
# pull() extrai uma coluna da tabela.
############################################################

matriz_confusao_milho <- table(
  Observado = factor(
    teste_milho |>
      pull(preco_subiu),
    levels = c(0, 1)
  ),
  Previsto = factor(
    teste_milho |>
      pull(classe_prevista),
    levels = c(0, 1)
  )
)

matriz_confusao_milho

# A matriz será organizada assim:
#
#                   PREVISTO
#                 0         1
# OBSERVADO 0     VN        FP
#           1     FN        VP
#
# VN = verdadeiro negativo
#
# O preço não aumentou e o modelo acertou.
#
# FP = falso positivo
#
# O modelo previu aumento,
# mas o preço não aumentou.
#
# FN = falso negativo
#
# O modelo previu que o preço não aumentaria,
# mas o preço realmente aumentou.
#
# VP = verdadeiro positivo
#
# O preço aumentou e o modelo acertou.


############################################################
# Parte 36 - Matriz de confusão da soja
############################################################

matriz_confusao_soja <- table(
  Observado = factor(
    teste_soja |>
      pull(preco_subiu),
    levels = c(0, 1)
  ),
  Previsto = factor(
    teste_soja |>
      pull(classe_prevista),
    levels = c(0, 1)
  )
)

matriz_confusao_soja


############################################################
# Parte 37 - Matriz de confusão do trigo
############################################################

matriz_confusao_trigo <- table(
  Observado = factor(
    teste_trigo |>
      pull(preco_subiu),
    levels = c(0, 1)
  ),
  Previsto = factor(
    teste_trigo |>
      pull(classe_prevista),
    levels = c(0, 1)
  )
)

matriz_confusao_trigo


############################################################
# Parte 38 - Extraindo os resultados do milho
#
# A matriz possui duas linhas e duas colunas.
#
# Posição [1, 1]:
# verdadeiro negativo
#
# Posição [1, 2]:
# falso positivo
#
# Posição [2, 1]:
# falso negativo
#
# Posição [2, 2]:
# verdadeiro positivo
############################################################

vn_milho <- as.numeric(
  matriz_confusao_milho[1, 1]
)

fp_milho <- as.numeric(
  matriz_confusao_milho[1, 2]
)

fn_milho <- as.numeric(
  matriz_confusao_milho[2, 1]
)

vp_milho <- as.numeric(
  matriz_confusao_milho[2, 2]
)


############################################################
# Parte 39 - Extraindo os resultados da soja
############################################################

vn_soja <- as.numeric(
  matriz_confusao_soja[1, 1]
)

fp_soja <- as.numeric(
  matriz_confusao_soja[1, 2]
)

fn_soja <- as.numeric(
  matriz_confusao_soja[2, 1]
)

vp_soja <- as.numeric(
  matriz_confusao_soja[2, 2]
)


############################################################
# Parte 40 - Extraindo os resultados do trigo
############################################################

vn_trigo <- as.numeric(
  matriz_confusao_trigo[1, 1]
)

fp_trigo <- as.numeric(
  matriz_confusao_trigo[1, 2]
)

fn_trigo <- as.numeric(
  matriz_confusao_trigo[2, 1]
)

vp_trigo <- as.numeric(
  matriz_confusao_trigo[2, 2]
)


############################################################
# Parte 41 - Calculando as métricas do milho
#
# ACURÁCIA
#
# Percentual total de previsões corretas.
#
# (VP + VN) / total
#
#
# SENSIBILIDADE
#
# Entre os meses que realmente tiveram aumento,
# quantos foram identificados pelo modelo?
#
# VP / (VP + FN)
#
#
# ESPECIFICIDADE
#
# Entre os meses que não tiveram aumento,
# quantos foram identificados corretamente?
#
# VN / (VN + FP)
#
#
# TAXA DE FALSO POSITIVO
#
# Entre os meses que não tiveram aumento,
# quantos foram classificados incorretamente como aumento?
#
# FP / (FP + VN)
#
#
# TAXA DE FALSO NEGATIVO
#
# Entre os meses que tiveram aumento,
# quantos não foram identificados?
#
# FN / (FN + VP)
############################################################

acuracia_milho <-
  (
    vp_milho + vn_milho
  ) /
  sum(matriz_confusao_milho) * 100

sensibilidade_milho <- if_else(
  vp_milho + fn_milho > 0,
  vp_milho /
    (vp_milho + fn_milho) * 100,
  NA_real_
)

especificidade_milho <- if_else(
  vn_milho + fp_milho > 0,
  vn_milho /
    (vn_milho + fp_milho) * 100,
  NA_real_
)

taxa_falso_positivo_milho <- if_else(
  fp_milho + vn_milho > 0,
  fp_milho /
    (fp_milho + vn_milho) * 100,
  NA_real_
)

taxa_falso_negativo_milho <- if_else(
  fn_milho + vp_milho > 0,
  fn_milho /
    (fn_milho + vp_milho) * 100,
  NA_real_
)


############################################################
# Parte 42 - Calculando as métricas da soja
############################################################

acuracia_soja <-
  (
    vp_soja + vn_soja
  ) /
  sum(matriz_confusao_soja) * 100

sensibilidade_soja <- if_else(
  vp_soja + fn_soja > 0,
  vp_soja /
    (vp_soja + fn_soja) * 100,
  NA_real_
)

especificidade_soja <- if_else(
  vn_soja + fp_soja > 0,
  vn_soja /
    (vn_soja + fp_soja) * 100,
  NA_real_
)

taxa_falso_positivo_soja <- if_else(
  fp_soja + vn_soja > 0,
  fp_soja /
    (fp_soja + vn_soja) * 100,
  NA_real_
)

taxa_falso_negativo_soja <- if_else(
  fn_soja + vp_soja > 0,
  fn_soja /
    (fn_soja + vp_soja) * 100,
  NA_real_
)


############################################################
# Parte 43 - Calculando as métricas do trigo
############################################################

acuracia_trigo <-
  (
    vp_trigo + vn_trigo
  ) /
  sum(matriz_confusao_trigo) * 100

sensibilidade_trigo <- if_else(
  vp_trigo + fn_trigo > 0,
  vp_trigo /
    (vp_trigo + fn_trigo) * 100,
  NA_real_
)

especificidade_trigo <- if_else(
  vn_trigo + fp_trigo > 0,
  vn_trigo /
    (vn_trigo + fp_trigo) * 100,
  NA_real_
)

taxa_falso_positivo_trigo <- if_else(
  fp_trigo + vn_trigo > 0,
  fp_trigo /
    (fp_trigo + vn_trigo) * 100,
  NA_real_
)

taxa_falso_negativo_trigo <- if_else(
  fn_trigo + vp_trigo > 0,
  fn_trigo /
    (fn_trigo + vp_trigo) * 100,
  NA_real_
)


############################################################
# Parte 44 - Criando a tabela final de métricas
############################################################

metricas_classificacao <- tibble(
  cultura = c(
    "Milho",
    "Soja",
    "Trigo"
  ),
  verdadeiro_negativo = c(
    vn_milho,
    vn_soja,
    vn_trigo
  ),
  falso_positivo = c(
    fp_milho,
    fp_soja,
    fp_trigo
  ),
  falso_negativo = c(
    fn_milho,
    fn_soja,
    fn_trigo
  ),
  verdadeiro_positivo = c(
    vp_milho,
    vp_soja,
    vp_trigo
  ),
  acuracia_percentual = c(
    acuracia_milho,
    acuracia_soja,
    acuracia_trigo
  ),
  sensibilidade_percentual = c(
    sensibilidade_milho,
    sensibilidade_soja,
    sensibilidade_trigo
  ),
  especificidade_percentual = c(
    especificidade_milho,
    especificidade_soja,
    especificidade_trigo
  ),
  taxa_falso_positivo_percentual = c(
    taxa_falso_positivo_milho,
    taxa_falso_positivo_soja,
    taxa_falso_positivo_trigo
  ),
  taxa_falso_negativo_percentual = c(
    taxa_falso_negativo_milho,
    taxa_falso_negativo_soja,
    taxa_falso_negativo_trigo
  )
) |>
  mutate(
    across(
      acuracia_percentual:
        taxa_falso_negativo_percentual,
      ~ round(.x, 2)
    )
  ) |>
  arrange(
    desc(acuracia_percentual)
  )

metricas_classificacao

# A tabela mostra:
#
# - quantidade de acertos e erros;
# - acurácia;
# - sensibilidade;
# - especificidade;
# - taxa de falso positivo;
# - taxa de falso negativo.
#
# Os valores não possuem um resultado fixo.
#
# Eles dependem das previsões produzidas
# pelos modelos com os dados reais.


############################################################
# Parte 45 - Interpretando os erros no contexto do projeto
#
# FALSO POSITIVO
#
# O modelo prevê aumento de preço,
# mas o preço não aumenta.
#
# Uma decisão baseada nessa previsão poderia levar
# alguém a esperar para vender acreditando
# que o preço subiria.
#
#
# FALSO NEGATIVO
#
# O modelo prevê que o preço não aumentará,
# mas o preço realmente aumenta.
#
# Uma decisão baseada nessa previsão poderia fazer
# alguém vender antes de uma valorização.
#
# Em outras aplicações agrícolas:
#
# Falso positivo:
# prever doença quando a planta está saudável.
#
# Falso negativo:
# não identificar uma doença realmente presente.
############################################################


############################################################
# Parte 46 - Gráfico das probabilidades logísticas
#
# geom_hline() adiciona uma linha horizontal.
#
# yintercept = 0.50 representa o limite
# usado para separar as categorias.
#
# Acima da linha:
#
# previsão de aumento.
#
# Abaixo da linha:
#
# previsão de não aumento.
############################################################

grafico_probabilidades <- ggplot(
  resultados_regressao_logistica,
  aes(
    x = data,
    y = probabilidade_aumento
  )
) +
  geom_line(
    size = 0.8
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
    subtitle = "Regressão logística no período de teste: 2022 a 2024",
    x = "Data",
    y = "Probabilidade de aumento"
  ) +
  theme_minimal()

grafico_probabilidades

ggsave(
  filename =
    "04_graficos/grafico_16_probabilidade_aumento_regressao_logistica.png",
  plot = grafico_probabilidades,
  width = 11,
  height = 9,
  dpi = 300
)

# O que observar:
#
# - probabilidades acima de 0,50;
# - probabilidades abaixo de 0,50;
# - meses em que o modelo demonstrou maior confiança;
# - diferenças entre as culturas.


############################################################
# Parte 47 - Gráfico da acurácia
#
# geom_col() cria barras usando valores já calculados.
#
# A altura da barra representa a acurácia
# obtida em cada cultura.
############################################################

grafico_acuracia <- ggplot(
  metricas_classificacao,
  aes(
    x = cultura,
    y = acuracia_percentual,
    fill = cultura
  )
) +
  geom_col() +
  labs(
    title = "Acurácia dos modelos de regressão logística",
    subtitle = "Teste realizado com os dados de 2022 a 2024",
    x = "Cultura",
    y = "Acurácia (%)",
    fill = "Cultura"
  ) +
  theme_minimal()

grafico_acuracia

ggsave(
  filename =
    "04_graficos/grafico_17_acuracia_regressao_logistica.png",
  plot = grafico_acuracia,
  width = 9,
  height = 6,
  dpi = 300
)


############################################################
# Parte 48 - Gráfico das taxas de erro
#
# Vamos comparar:
#
# - taxa de falso positivo
# - taxa de falso negativo
#
# pivot_longer() organiza as duas métricas
# em uma mesma coluna.
############################################################

base_grafico_erros <- metricas_classificacao |>
  select(
    cultura,
    taxa_falso_positivo_percentual,
    taxa_falso_negativo_percentual
  ) |>
  pivot_longer(
    cols = c(
      taxa_falso_positivo_percentual,
      taxa_falso_negativo_percentual
    ),
    names_to = "tipo_erro",
    values_to = "percentual"
  ) |>
  mutate(
    tipo_erro = case_when(
      tipo_erro ==
        "taxa_falso_positivo_percentual" ~
        "Falso positivo",
      tipo_erro ==
        "taxa_falso_negativo_percentual" ~
        "Falso negativo"
    )
  )

base_grafico_erros

grafico_taxas_erro <- ggplot(
  base_grafico_erros,
  aes(
    x = cultura,
    y = percentual,
    fill = tipo_erro
  )
) +
  geom_col(
    position = "dodge"
  ) +
  labs(
    title = "Taxas de falso positivo e falso negativo",
    subtitle = "Resultados da regressão logística por cultura",
    x = "Cultura",
    y = "Taxa de erro (%)",
    fill = "Tipo de erro"
  ) +
  theme_minimal()

grafico_taxas_erro

ggsave(
  filename =
    "04_graficos/grafico_18_taxas_erros_regressao_logistica.png",
  plot = grafico_taxas_erro,
  width = 10,
  height = 6,
  dpi = 300
)


############################################################
# Parte 49 - Salvando os resultados da regressão linear
############################################################

write_csv(
  resultados_regressao_linear,
  "02_dados_tratados/resultados_regressao_linear_2010_2024.csv"
)

write_csv(
  previsoes_futuras,
  "02_dados_tratados/previsoes_regressao_linear_2025_2026.csv"
)


############################################################
# Parte 50 - Salvando os resultados da regressão logística
############################################################

write_csv(
  base_classificacao,
  "02_dados_tratados/base_classificacao_logistica_2010_2024.csv"
)

write_csv(
  resultados_regressao_logistica,
  "02_dados_tratados/resultados_regressao_logistica_teste_2022_2024.csv"
)


############################################################
# Parte 51 - Salvando os relatórios
############################################################

write_csv(
  metricas_classificacao,
  "05_relatorios/metricas_regressao_logistica_por_cultura.csv"
)

write_csv(
  as.data.frame(matriz_confusao_milho),
  "05_relatorios/matriz_confusao_milho.csv"
)

write_csv(
  as.data.frame(matriz_confusao_soja),
  "05_relatorios/matriz_confusao_soja.csv"
)

write_csv(
  as.data.frame(matriz_confusao_trigo),
  "05_relatorios/matriz_confusao_trigo.csv"
)


############################################################
# Parte 52 - Conferindo os arquivos salvos
#
# file.exists() verifica se o arquivo existe.
#
# O esperado é TRUE para todos os resultados.
############################################################

file.exists(
  "02_dados_tratados/resultados_regressao_linear_2010_2024.csv"
)

file.exists(
  "02_dados_tratados/previsoes_regressao_linear_2025_2026.csv"
)

file.exists(
  "02_dados_tratados/base_classificacao_logistica_2010_2024.csv"
)

file.exists(
  "02_dados_tratados/resultados_regressao_logistica_teste_2022_2024.csv"
)

file.exists(
  "05_relatorios/metricas_regressao_logistica_por_cultura.csv"
)

file.exists(
  "05_relatorios/matriz_confusao_milho.csv"
)

file.exists(
  "05_relatorios/matriz_confusao_soja.csv"
)

file.exists(
  "05_relatorios/matriz_confusao_trigo.csv"
)

file.exists(
  "04_graficos/grafico_15_regressao_linear_precos_reais_2010_2024.png"
)

file.exists(
  "04_graficos/grafico_16_probabilidade_aumento_regressao_logistica.png"
)

file.exists(
  "04_graficos/grafico_17_acuracia_regressao_logistica.png"
)

file.exists(
  "04_graficos/grafico_18_taxas_erros_regressao_logistica.png"
)

# O esperado:
#
# TRUE para todos os arquivos.


############################################################
# Parte 53 - Conferência final da regressão linear
############################################################

resultados_regressao_linear |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    qtd_sem_preco_estimado =
      sum(is.na(preco_estimado_modelo)),
    qtd_sem_erro =
      sum(is.na(erro_estimacao))
  )

resultados_regressao_linear |>
  count(cultura)

previsoes_futuras |>
  count(cultura)

previsoes_futuras

# O esperado:
#
# resultados_regressao_linear:
#
# - total_linhas = 45
# - total_culturas = 3
# - qtd_sem_preco_estimado = 0
# - qtd_sem_erro = 0
#
# Por cultura:
#
# - Milho = 15 linhas
# - Soja = 15 linhas
# - Trigo = 15 linhas
#
# previsoes_futuras:
#
# - 2 linhas para cada cultura
# - 6 linhas no total


############################################################
# Parte 54 - Conferência final da regressão logística
############################################################

base_classificacao |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    qtd_sem_variacao_anterior =
      sum(is.na(variacao_mes_anterior)),
    qtd_sem_categoria =
      sum(is.na(preco_subiu))
  )

base_classificacao |>
  count(cultura)

resultados_regressao_logistica |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    menor_probabilidade =
      min(probabilidade_aumento),
    maior_probabilidade =
      max(probabilidade_aumento),
    qtd_sem_probabilidade =
      sum(is.na(probabilidade_aumento)),
    qtd_sem_classe_prevista =
      sum(is.na(classe_prevista))
  )

resultados_regressao_logistica |>
  count(cultura)

sum(matriz_confusao_milho)

sum(matriz_confusao_soja)

sum(matriz_confusao_trigo)

metricas_classificacao

# O esperado:
#
# base_classificacao:
#
# - total_linhas = 534
# - total_culturas = 3
# - 178 linhas por cultura
# - qtd_sem_variacao_anterior = 0
# - qtd_sem_categoria = 0
#
# resultados_regressao_logistica:
#
# - total_linhas = 108
# - total_culturas = 3
# - 36 linhas por cultura
# - menor probabilidade maior ou igual a 0
# - maior probabilidade menor ou igual a 1
# - qtd_sem_probabilidade = 0
# - qtd_sem_classe_prevista = 0
#
# Soma de cada matriz:
#
# - matriz do milho = 36
# - matriz da soja = 36
# - matriz do trigo = 36


############################################################
# Parte 55 - Perguntas para interpretação
############################################################

# 1) O coeficiente de tempo foi positivo ou negativo
#    no modelo linear de cada cultura?

# 2) O que o sinal do coeficiente indica?

# 3) Qual cultura apresentou o maior R²?

# 4) Em qual cultura o tempo explicou melhor
#    a variação dos preços anuais?

# 5) O p-valor de tempo foi menor que 0,05?

# 6) O que significa um p-valor maior que 0,05?

# 7) Qual foi o preço real estimado para 2025
#    em cada cultura?

# 8) Qual foi o preço real estimado para 2026
#    em cada cultura?

# 9) Por que essas estimativas não devem ser tratadas
#    como garantias de preço?

# 10) No modelo logístico, o coeficiente
#     da variação anterior foi positivo ou negativo?

# 11) A variação do mês anterior apresentou
#     relação estatisticamente relevante
#     com o aumento do preço atual?

# 12) Qual cultura apresentou maior acurácia?

# 13) Qual cultura apresentou maior sensibilidade?

# 14) Qual cultura apresentou maior especificidade?

# 15) Qual modelo teve mais falsos positivos?

# 16) Qual modelo teve mais falsos negativos?

# 17) O que um falso positivo representa
#     no contexto da previsão de preços?

# 18) O que um falso negativo representa?

# 19) A variação do mês anterior foi suficiente
#     para prever corretamente os aumentos de preços?

# 20) Quais variáveis poderiam melhorar os modelos?

# Possíveis respostas:
#
# - dólar
# - clima
# - produção
# - exportações
# - estoques
# - preços internacionais
# - custos de produção


############################################################
# Parte 56 - Dúvidas comuns
############################################################

# 1) Qual é a diferença entre estimação e classificação?
#
# Estimação prevê um valor numérico contínuo.
#
# Classificação prevê uma categoria.


# 2) Qual é a função da regressão linear?
#
# Encontrar uma relação entre uma variável explicativa
# e uma variável numérica que queremos estimar.


# 3) O que lm() faz?
#
# Cria um modelo de regressão linear.


# 4) O que summary() faz?
#
# Mostra informações detalhadas sobre o modelo,
# incluindo coeficientes, p-valores e R².


# 5) O que predict() faz?
#
# Utiliza um modelo já treinado
# para calcular estimativas ou probabilidades.


# 6) O que significa coeficiente positivo?
#
# Significa que, conforme a variável explicativa aumenta,
# o valor estimado também tende a aumentar.


# 7) O que significa coeficiente negativo?
#
# Significa que, conforme a variável explicativa aumenta,
# o valor estimado tende a diminuir.


# 8) O que é p-valor?
#
# É uma medida utilizada para avaliar
# a evidência estatística de uma relação.
#
# Uma referência comum é:
#
# p-valor menor que 0,05.


# 9) O que é R²?
#
# É a proporção da variação da variável estimada
# que o modelo consegue explicar.


# 10) Qual é a função da regressão logística?
#
# Calcular a probabilidade de uma observação
# pertencer a uma determinada categoria.


# 11) Por que usamos family = "binomial"?
#
# Porque a variável resposta possui duas categorias:
#
# 0 ou 1.


# 12) Por que usamos type = "response"?
#
# Para que predict() devolva uma probabilidade
# entre zero e um.


# 13) Por que usamos 0,50 como limite?
#
# É uma regra simples de classificação:
#
# probabilidade maior ou igual a 50%:
# classe 1.
#
# probabilidade menor que 50%:
# classe 0.


# 14) O que é uma matriz de confusão?
#
# É uma tabela que compara:
#
# - categoria realmente observada;
# - categoria prevista pelo modelo.


# 15) O que é acurácia?
#
# É o percentual total de previsões corretas.


# 16) O que é sensibilidade?
#
# É a capacidade do modelo de identificar
# os meses em que o preço realmente aumentou.


# 17) O que é especificidade?
#
# É a capacidade do modelo de identificar
# os meses em que o preço não aumentou.


# 18) Por que o modelo pode ter baixa acurácia?
#
# Porque os preços agrícolas dependem
# de muitas variáveis.
#
# Neste modelo, utilizamos apenas
# a variação observada no mês anterior.


# 19) A regressão prova que uma variável causa a outra?
#
# Não.
#
# A regressão identifica relações e padrões,
# mas não comprova causalidade sozinha.


# 20) Quais são as principais saídas deste script?
#
# Regressão linear:
#
# 02_dados_tratados/resultados_regressao_linear_2010_2024.csv
#
# 02_dados_tratados/previsoes_regressao_linear_2025_2026.csv
#
# Regressão logística:
#
# 02_dados_tratados/base_classificacao_logistica_2010_2024.csv
#
# 02_dados_tratados/resultados_regressao_logistica_teste_2022_2024.csv
#
# Relatório:
#
# 05_relatorios/metricas_regressao_logistica_por_cultura.csv
############################################################
############################################################
# Projeto: monitor de preços agrícolas
############################################################
# Script 02 - correção dos preços pela inflação
############################################################
# Resumo do Script 02
#
# No Script 01, trabalhamos com a base principal do projeto:
# os preços recebidos pelo produtor no Paraná, obtidos no DERAL.
#
# Foram selecionadas três culturas:
# - Milho
# - Soja
# - Trigo
#
# Período:
# - janeiro de 2010 até dezembro de 2024
#
# O problema é que os preços do DERAL estão em valores nominais.
#
# O que é preço nominal?
# É o valor registrado na época.
#
# Exemplo:
# R$ 40,00 em 2010 não possuem o mesmo poder de compra
# que R$ 40,00 em 2024.
#
# Por isso, neste Script 02, vamos usar uma segunda base:
#
# IPCA / IBGE
#
# O IPCA é um índice de inflação.
# Ele será usado para corrigir os preços do DERAL
# e transformar todos os valores em reais de dezembro de 2024.
#
# Neste script, vamos:
#
# 1) Ler a base tratada do DERAL gerada no Script 01
# 2) Ler a planilha do IPCA baixada do SIDRA/IBGE
# 3) Organizar o IPCA em formato mensal
# 4) Juntar o IPCA com os preços do DERAL
# 5) Criar o preço real corrigido para dezembro de 2024
# 6) Comparar preço nominal e preço real
# 7) Gerar gráficos e tabelas iniciais
# 8) Salvar a nova base tratada
#
# Ao final deste script, a saída principal será:
#
# 02_dados_tratados/precos_deral_corrigidos_ipca_2010_2024.csv
############################################################


############################################################
# Estrutura esperada das pastas
#
# monitor_precos_agricola/
#
#   01_dados_brutos/
#     deral_precos_recebidos_produtor_2010_2024_PR.xls
#     ipca_ibge_numero_indice_2010_2024.xlsx
#
#   02_dados_tratados/
#     precos_deral_pr_2010_2024_tratado.csv
#
#   03_scripts/
#   04_graficos/
#   05_relatorios/
############################################################


############################################################
# Pacotes
#
# Se for a primeira vez usando este computador, instale:
#
# install.packages("tidyverse")
# install.packages("readxl")
#
# Depois disso, basta carregar os pacotes com library().
############################################################

library(tidyverse)
library(readxl)


############################################################
# Parte 1 - Caminhos dos arquivos
#
# Neste script, vamos usar dois arquivos:
#
# 1) A base de preços do DERAL já tratada no Script 01
# 2) A base do IPCA baixada do SIDRA/IBGE
############################################################

arquivo_precos_deral <- "02_dados_tratados/precos_deral_pr_2010_2024_tratado.csv"

arquivo_ipca <- "01_dados_brutos/ipca_ibge_numero_indice_2010_2024.xlsx"


############################################################
# Parte 2 - Lendo a base tratada do DERAL
#
# Esta base já foi organizada no Script 01.
#
# Ela deve conter:
# - data
# - ano
# - mes
# - nome_mes
# - cultura
# - preco_nominal
# - unidade
# - fonte
# - indice_jan_2010_100
# - variacao_mensal_perc
############################################################

precos_deral <- read_csv(arquivo_precos_deral)

precos_deral <- precos_deral |>
  mutate(
    data = as.Date(data)
  )

head(precos_deral)
tail(precos_deral)
dim(precos_deral)
glimpse(precos_deral)

precos_deral |>
  count(cultura)

precos_deral |>
  count(ano)

# O esperado aqui:
# - 540 linhas
# - 3 culturas
# - 180 linhas para cada cultura
# - período de 2010 a 2024
#
# Por que 540 linhas?
#
# 3 culturas x 15 anos x 12 meses = 540 linhas.


############################################################
# Parte 3 - Conhecendo a base do IPCA
#
# O arquivo do IPCA possui duas abas:
# - Tabela
# - Notas
#
# A aba Tabela está organizada de forma diferente do DERAL.
#
# Na planilha do IPCA:
# - os meses estão nas colunas
# - existe uma única linha de valores para Brasil
#
# A tabela baixada possui:
# - janeiro de 2010 até dezembro de 2024
# - 180 meses
#
# Primeiro vamos abrir apenas a parte necessária da tabela.
############################################################

ipca_bruto <- read_excel(
  arquivo_ipca,
  sheet = "Tabela",
  skip = 3,
  n_max = 2,
  col_names = FALSE
)

ipca_bruto

# O que deve aparecer:
#
# Primeira linha:
# - nomes dos meses: janeiro 2010, fevereiro 2010...
#
# Segunda linha:
# - Brasil
# - valores do número-índice do IPCA
#
# É normal o R mostrar nomes temporários de colunas:
# ...1, ...2, ...3 etc.
#
# Isso acontece porque a planilha não possui um cabeçalho
# convencional para leitura automática.


############################################################
# Parte 4 - Separando os meses e os valores do IPCA
#
# A primeira coluna contém apenas o local: Brasil.
# Por isso, vamos removê-la nesta etapa.
#
# Depois, vamos criar duas listas:
# - uma com os meses
# - outra com os valores do IPCA
############################################################

ipca_meses <- as.character(
  unlist(ipca_bruto[1, -1])
)

ipca_valores <- as.character(
  unlist(ipca_bruto[2, -1])
)

head(ipca_meses)
tail(ipca_meses)

head(ipca_valores)
tail(ipca_valores)

length(ipca_meses)
length(ipca_valores)

# O esperado:
# - 180 meses
# - 180 valores do IPCA
#
# Esse número faz sentido porque:
# 15 anos x 12 meses = 180 observações.


############################################################
# Parte 5 - Criando uma função simples para converter números
#
# Dependendo da forma como o Excel lê os dados,
# o número-índice pode aparecer como texto.
#
# Exemplos possíveis:
# "3.040,23"
# "3040.23"
#
# Para fazer os cálculos, precisamos transformar esses valores
# em números reais do R.
#
# Esta função é parecida com a função usada no Script 01.
############################################################

converter_numero <- function(x) {
  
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

converter_numero("3.040,23")
converter_numero("3040.23")

# O esperado:
# - "3.040,23" vira 3040.23
# - "3040.23" continua 3040.23


############################################################
# Parte 6 - Criando a base mensal do IPCA
#
# Agora vamos transformar os meses e valores em uma tabela.
#
# Como o arquivo foi baixado exatamente para o período
# janeiro de 2010 até dezembro de 2024,
# vamos criar uma sequência mensal de datas.
############################################################

ipca_base <- tibble(
  periodo_original = ipca_meses,
  ipca_numero_indice = ipca_valores
)

ipca_base <- ipca_base |>
  mutate(
    ipca_numero_indice = converter_numero(ipca_numero_indice),
    data = seq(
      as.Date("2010-01-01"),
      as.Date("2024-12-01"),
      by = "month"
    ),
    ano = as.integer(format(data, "%Y")),
    mes = as.integer(format(data, "%m"))
  ) |>
  select(
    data,
    ano,
    mes,
    periodo_original,
    ipca_numero_indice
  ) |>
  arrange(data)

head(ipca_base)
tail(ipca_base)
dim(ipca_base)
glimpse(ipca_base)
summary(ipca_base)

# O esperado:
# - 180 linhas
# - 5 colunas
# - primeira data: 2010-01-01
# - última data: 2024-12-01
#
# Cada linha agora representa o IPCA de um mês.


############################################################
# Parte 7 - Conferindo a base tratada do IPCA
############################################################

ipca_base |>
  summarise(
    total_meses = n(),
    primeiro_mes = min(data),
    ultimo_mes = max(data),
    qtd_sem_ipca = sum(is.na(ipca_numero_indice))
  )

ipca_base |>
  count(ano)

# O esperado:
# - total_meses = 180
# - primeiro_mes = 2010-01-01
# - ultimo_mes = 2024-12-01
# - qtd_sem_ipca = 0
# - 12 linhas para cada ano
#
# Se isso aparecer, a base do IPCA está pronta para ser usada.


############################################################
# Parte 8 - Definindo o mês de referência da correção
#
# Todos os preços serão corrigidos para:
#
# dezembro de 2024
#
# Isso significa que vamos responder:
#
# quanto aquele preço antigo representaria em reais
# de dezembro de 2024?
#
# Para isso, precisamos guardar o número-índice
# correspondente a dezembro de 2024.
############################################################

ipca_dezembro_2024 <- ipca_base |>
  filter(ano == 2024, mes == 12) |>
  pull(ipca_numero_indice)

ipca_dezembro_2024

# O que deve aparecer:
# - um único valor numérico
#
# Esse é o número-índice de dezembro de 2024.
# Ele será a referência para corrigir todos os preços.


############################################################
# Parte 9 - Juntando preços do DERAL com IPCA
#
# Agora vamos unir:
# - a base de preços agrícolas
# - a base mensal do IPCA
#
# As duas bases possuem uma coluna em comum:
# - data
#
# Como cada preço do DERAL corresponde a um mês,
# ele receberá o IPCA daquele mesmo mês.
############################################################

base_etapa2 <- precos_deral |>
  left_join(
    ipca_base |>
      select(
        data,
        ipca_numero_indice
      ),
    by = "data"
  ) |>
  arrange(cultura, data)

head(base_etapa2)
tail(base_etapa2)
dim(base_etapa2)
glimpse(base_etapa2)

base_etapa2 |>
  summarise(
    qtd_sem_ipca = sum(is.na(ipca_numero_indice))
  )

# O esperado:
# - a base continua com 540 linhas
# - cada linha de preço agora possui o IPCA do mesmo mês
# - qtd_sem_ipca = 0
#
# Isso significa que todos os preços encontraram
# corretamente o IPCA correspondente.


############################################################
# Parte 10 - Criando o fator de correção
#
# O fator de correção mostra quanto devemos multiplicar
# um preço antigo para trazê-lo para valores de dezembro de 2024.
#
# Neste projeto, como o preço do DERAL é uma média mensal,
# usamos:
#
# fator = IPCA de dezembro de 2024 / IPCA do mês do preço
#
# Exemplo:
# se o fator de um mês antigo for 2,
# o valor corrigido será duas vezes o preço nominal.
############################################################

base_etapa2 <- base_etapa2 |>
  mutate(
    fator_correcao_dez_2024 = ipca_dezembro_2024 / ipca_numero_indice,
    preco_real_dez_2024 = preco_nominal * fator_correcao_dez_2024
  )

base_etapa2 |>
  select(
    data,
    cultura,
    preco_nominal,
    ipca_numero_indice,
    fator_correcao_dez_2024,
    preco_real_dez_2024
  ) |>
  head(20)

# Como interpretar:
#
# preco_nominal:
# é o preço original registrado pelo DERAL naquele mês.
#
# fator_correcao_dez_2024:
# é o valor usado para atualizar o preço.
#
# preco_real_dez_2024:
# é o preço corrigido para reais de dezembro de 2024.


############################################################
# Parte 11 - Conferindo dezembro de 2024
#
# Em dezembro de 2024, o fator de correção deve ser 1.
#
# Isso acontece porque estamos corrigindo dezembro de 2024
# para o próprio dezembro de 2024.
#
# Portanto:
# preço nominal = preço real em dezembro de 2024.
############################################################

base_etapa2 |>
  filter(ano == 2024, mes == 12) |>
  select(
    data,
    cultura,
    preco_nominal,
    fator_correcao_dez_2024,
    preco_real_dez_2024
  )

# O esperado:
# - fator_correcao_dez_2024 = 1
# - preco_nominal igual a preco_real_dez_2024
#
# Essa é uma conferência importante da correção.


############################################################
# Parte 12 - Criando índice do preço real
#
# No Script 01, criamos um índice com o preço nominal.
#
# Agora vamos criar um novo índice usando o preço real.
#
# A base será:
#
# janeiro de 2010 = 100
#
# Assim podemos observar se o preço realmente aumentou
# acima da inflação.
############################################################

base_etapa2 <- base_etapa2 |>
  group_by(cultura) |>
  mutate(
    preco_real_jan_2010 = preco_real_dez_2024[ano == 2010 & mes == 1][1],
    indice_real_jan_2010_100 = 
      (preco_real_dez_2024 / preco_real_jan_2010) * 100
  ) |>
  ungroup()

base_etapa2 |>
  filter(ano == 2010, mes == 1) |>
  select(
    data,
    cultura,
    preco_nominal,
    preco_real_dez_2024,
    indice_real_jan_2010_100
  )

# O esperado:
# - indice_real_jan_2010_100 = 100
#   para Milho, Soja e Trigo em janeiro de 2010.
#
# Este índice é diferente do índice nominal.
# Agora o efeito da inflação já foi retirado.


############################################################
# Parte 13 - Resumo dos preços nominais e reais
#
# Agora vamos comparar:
# - preço médio nominal
# - preço médio corrigido pela inflação
# - menor preço real
# - maior preço real
############################################################

resumo_nominal_real <- base_etapa2 |>
  group_by(cultura) |>
  summarise(
    qtd_meses = n(),
    preco_nominal_medio = mean(preco_nominal, na.rm = TRUE),
    preco_real_medio_dez_2024 = mean(preco_real_dez_2024, na.rm = TRUE),
    menor_preco_real_dez_2024 = min(preco_real_dez_2024, na.rm = TRUE),
    maior_preco_real_dez_2024 = max(preco_real_dez_2024, na.rm = TRUE),
    unidade = first(unidade),
    .groups = "drop"
  )

resumo_nominal_real

# Como interpretar:
#
# preco_nominal_medio:
# é a média dos valores exatamente como foram registrados.
#
# preco_real_medio_dez_2024:
# é a média depois de corrigir todos os meses
# para valores de dezembro de 2024.
#
# Para discutir evolução econômica, o preço real
# é mais adequado do que olhar apenas o preço nominal.


############################################################
# Parte 14 - Preço real médio anual
#
# Agora vamos calcular a média anual dos preços já corrigidos.
#
# Essa tabela ajuda a responder:
#
# Em quais anos cada cultura esteve realmente mais valorizada,
# descontando o efeito da inflação?
############################################################

preco_real_medio_anual <- base_etapa2 |>
  group_by(cultura, ano) |>
  summarise(
    preco_nominal_medio_anual = mean(preco_nominal, na.rm = TRUE),
    preco_real_medio_anual = mean(preco_real_dez_2024, na.rm = TRUE),
    menor_preco_real_ano = min(preco_real_dez_2024, na.rm = TRUE),
    maior_preco_real_ano = max(preco_real_dez_2024, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(cultura, ano)

preco_real_medio_anual

# O esperado:
# - 45 linhas
#
# Por quê?
# 3 culturas x 15 anos = 45 linhas.


############################################################
# Parte 15 - Maiores preços reais observados
#
# Aqui vamos identificar os meses em que os preços
# foram mais altos depois da correção pela inflação.
############################################################

maiores_precos_reais <- base_etapa2 |>
  arrange(desc(preco_real_dez_2024)) |>
  select(
    data,
    ano,
    mes,
    nome_mes,
    cultura,
    preco_nominal,
    preco_real_dez_2024,
    unidade
  ) |>
  head(15)

maiores_precos_reais

# Esses resultados podem ser diferentes dos maiores
# preços nominais observados no Script 01.
#
# Isso acontece porque agora os valores antigos
# foram trazidos para reais de dezembro de 2024.


############################################################
# Parte 16 - Preparando base para comparar nominal e real
#
# Para fazer um gráfico com duas linhas:
# - preço nominal
# - preço real
#
# vamos colocar essas duas medidas na mesma coluna.
############################################################

base_grafico_nominal_real <- base_etapa2 |>
  select(
    data,
    cultura,
    preco_nominal,
    preco_real_dez_2024
  ) |>
  pivot_longer(
    cols = c(preco_nominal, preco_real_dez_2024),
    names_to = "tipo_preco",
    values_to = "preco"
  ) |>
  mutate(
    tipo_preco = case_when(
      tipo_preco == "preco_nominal" ~ "Preço nominal",
      tipo_preco == "preco_real_dez_2024" ~ "Preço real - R$ de dez./2024"
    )
  )

head(base_grafico_nominal_real)

# Agora a base possui uma coluna indicando
# se o valor é nominal ou real.
#
# Isso facilita a construção do gráfico comparativo.


############################################################
# Parte 17 - Gráfico 1: preço nominal x preço real
#
# Este gráfico mostra por que a correção da inflação importa.
#
# A linha do preço real permite comparar os valores
# usando o mesmo poder de compra: dezembro de 2024.
############################################################

grafico_nominal_real <- ggplot(
  base_grafico_nominal_real,
  aes(x = data, y = preco, color = tipo_preco)
) +
  geom_line(size = 0.8) +
  facet_wrap(~ cultura, scales = "free_y", ncol = 1) +
  labs(
    title = "Preço nominal e preço corrigido pela inflação",
    subtitle = "DERAL/SEAB-PR e IPCA/IBGE - valores reais de dezembro de 2024",
    x = "Ano",
    y = "Preço em R$/60 kg",
    color = "Tipo de preço"
  ) +
  theme_minimal()

grafico_nominal_real

ggsave(
  filename = "04_graficos/grafico_06_preco_nominal_x_real_ipca.png",
  plot = grafico_nominal_real,
  width = 12,
  height = 9,
  dpi = 300
)

# O que observar:
#
# - os preços antigos ficam maiores quando trazidos
#   para valores de dezembro de 2024;
# - comparar apenas valores nominais pode exagerar
#   a impressão de crescimento ao longo do tempo;
# - a linha real é a mais adequada para analisar
#   valorização econômica da cultura.


############################################################
# Parte 18 - Gráfico 2: preço real médio anual
#
# Este gráfico mostra a evolução anual dos preços
# já descontando o efeito da inflação.
############################################################

grafico_preco_real_anual <- ggplot(
  preco_real_medio_anual,
  aes(x = ano, y = preco_real_medio_anual, color = cultura)
) +
  geom_line(size = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~ cultura, scales = "free_y", ncol = 1) +
  labs(
    title = "Preço real médio anual por cultura",
    subtitle = "Valores corrigidos para dezembro de 2024 pelo IPCA/IBGE",
    x = "Ano",
    y = "Preço real médio em R$/60 kg",
    color = "Cultura"
  ) +
  theme_minimal()

grafico_preco_real_anual

ggsave(
  filename = "04_graficos/grafico_07_preco_real_medio_anual.png",
  plot = grafico_preco_real_anual,
  width = 12,
  height = 9,
  dpi = 300
)

# Este gráfico ajuda a identificar:
# - anos de maior valorização real;
# - anos de queda real;
# - culturas com movimentos parecidos ou diferentes.


############################################################
# Parte 19 - Gráfico 3: índice do preço real
#
# Este gráfico usa:
#
# janeiro de 2010 = 100
#
# Mas, diferente do Script 01, agora o índice é calculado
# sobre preços corrigidos pela inflação.
############################################################

grafico_indice_real <- ggplot(
  base_etapa2,
  aes(x = data, y = indice_real_jan_2010_100, color = cultura)
) +
  geom_line(size = 0.8) +
  labs(
    title = "Evolução real dos preços agrícolas",
    subtitle = "Preços corrigidos pelo IPCA - janeiro de 2010 = 100",
    x = "Ano",
    y = "Índice de preço real",
    color = "Cultura"
  ) +
  theme_minimal()

grafico_indice_real

ggsave(
  filename = "04_graficos/grafico_08_indice_preco_real_ipca.png",
  plot = grafico_indice_real,
  width = 12,
  height = 6,
  dpi = 300
)

# Como interpretar:
#
# - índice acima de 100:
#   o preço real está acima do valor de janeiro de 2010;
#
# - índice abaixo de 100:
#   o preço real está abaixo do valor de janeiro de 2010;
#
# - este gráfico mostra valorização ou queda real,
#   e não apenas aumento provocado pela inflação.


############################################################
# Parte 20 - Salvando a base do IPCA tratada
#
# Vamos salvar a base mensal do IPCA já organizada.
#
# Isso permite reutilizá-la depois sem repetir
# todo o tratamento da planilha original.
############################################################

write_csv(
  ipca_base,
  "02_dados_tratados/ipca_ibge_tratado_2010_2024.csv"
)

# Arquivo gerado:
# 02_dados_tratados/ipca_ibge_tratado_2010_2024.csv


############################################################
# Parte 21 - Salvando a base final do Script 02
#
# Esta é a principal saída desta etapa.
#
# Ela contém:
# - preços do DERAL
# - IPCA correspondente ao mês
# - fator de correção
# - preço real em valores de dezembro de 2024
# - índice real com janeiro de 2010 = 100
############################################################

write_csv(
  base_etapa2,
  "02_dados_tratados/precos_deral_corrigidos_ipca_2010_2024.csv"
)

# Arquivo gerado:
# 02_dados_tratados/precos_deral_corrigidos_ipca_2010_2024.csv
#
# Esse arquivo será usado no Script 03
# para análises finais e construção do dashboard.


############################################################
# Parte 22 - Salvando os relatórios desta etapa
############################################################

write_csv(
  resumo_nominal_real,
  "05_relatorios/resumo_precos_nominais_reais_ipca.csv"
)

write_csv(
  preco_real_medio_anual,
  "05_relatorios/preco_real_medio_anual_ipca.csv"
)

write_csv(
  maiores_precos_reais,
  "05_relatorios/maiores_precos_reais_ipca.csv"
)

# Relatórios gerados:
#
# - resumo_precos_nominais_reais_ipca.csv
# - preco_real_medio_anual_ipca.csv
# - maiores_precos_reais_ipca.csv


############################################################
# Parte 23 - Conferência final do Script 02
############################################################

base_etapa2 |>
  summarise(
    total_linhas = n(),
    total_culturas = n_distinct(cultura),
    primeiro_mes = min(data),
    ultimo_mes = max(data),
    qtd_sem_preco = sum(is.na(preco_nominal)),
    qtd_sem_ipca = sum(is.na(ipca_numero_indice)),
    qtd_sem_preco_real = sum(is.na(preco_real_dez_2024))
  )

base_etapa2 |>
  count(cultura)

base_etapa2 |>
  count(ano)

base_etapa2 |>
  filter(ano == 2024, mes == 12) |>
  select(
    cultura,
    preco_nominal,
    fator_correcao_dez_2024,
    preco_real_dez_2024
  )

resumo_nominal_real

# Resultado esperado:
#
# - total_linhas = 540
# - total_culturas = 3
# - primeiro_mes = 2010-01-01
# - ultimo_mes = 2024-12-01
# - qtd_sem_ipca = 0
# - qtd_sem_preco_real = 0, desde que não exista
#   preço faltante na base original do DERAL
# - 180 linhas para cada cultura
# - 36 linhas para cada ano
#
# Em dezembro de 2024:
# - fator_correcao_dez_2024 deve ser 1
# - preco_nominal deve ser igual a preco_real_dez_2024
#
# Se esses resultados aparecerem, o Script 02 está pronto.


############################################################
# Dúvidas comuns desta etapa
############################################################

# 1) Por que usamos o IPCA?
# Porque os preços de anos diferentes não podem ser comparados
# diretamente sem considerar a inflação.
#
# R$ 40,00 em 2010 não representam o mesmo poder de compra
# que R$ 40,00 em 2024.


# 2) O que é preço nominal?
# É o preço original registrado na época pelo DERAL,
# sem qualquer correção pela inflação.


# 3) O que é preço real?
# É o preço depois da correção pela inflação.
#
# Neste projeto, todos os preços reais estão expressos
# em valores de dezembro de 2024.


# 4) Por que dezembro de 2024 foi escolhido como referência?
# Porque é o último mês do período analisado.
#
# Assim, todos os valores antigos são trazidos
# para o final da série histórica do projeto.


# 5) Por que usamos o IPCA do mesmo mês do preço?
# Porque o DERAL apresenta médias mensais de preços.
#
# Assim, associamos o preço médio de cada mês
# ao índice de inflação correspondente ao mesmo mês.


# 6) Por que o fator de correção em dezembro de 2024 é igual a 1?
# Porque dezembro de 2024 está sendo comparado com ele mesmo.
#
# Portanto, nesse mês, preço nominal e preço real são iguais.


# 7) O preço real sempre será maior que o preço nominal?
# Para os meses anteriores ao período de referência,
# normalmente sim, porque estamos atualizando valores antigos
# para reais de dezembro de 2024.
#
# Em dezembro de 2024, os dois valores são iguais.


# 8) O que muda na análise depois da correção?
# Agora podemos discutir se uma cultura realmente valorizou
# acima da inflação ou se apenas acompanhou o aumento geral
# dos preços na economia.


# 9) Qual é a principal saída deste script?
# A principal saída é:
#
# 02_dados_tratados/precos_deral_corrigidos_ipca_2010_2024.csv
#
# Essa será a base usada na próxima etapa do projeto.


# 10) O que poderá ser feito no Script 03?
# No Script 03, podemos trabalhar com:
# - volatilidade usando preços reais;
# - sazonalidade;
# - comparação entre culturas;
# - identificação de anos críticos;
# - preparação dos indicadores do dashboard.
############################################################
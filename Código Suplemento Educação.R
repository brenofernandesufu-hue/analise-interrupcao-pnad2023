# Definir diretório de trabalho
setwd("C:/Users/breno/Desktop/Dados PNAD R")

# ==============================================
# MONTAR BASE DE DADOS
# ==============================================

#Instalar e carregar pacotes
install.packages("PNADcIBGE")
install.packages("survey")
install.packages("srvyr")
install.packages("dplyr")
install.packages("tidyr")
install.packages("openxlsx")
library(PNADcIBGE)
library(survey)
library(srvyr)
library(dplyr)
library(tidyr)
library(openxlsx)


options (acipen = 999) #Não aparecer números muito pequenos ou muito grandes e formato exponencial

#VARIÁVEIS AUXILIARES (chave domicílio, chave pessoa, pesos)
# UF- Unidade da Federação
# UPA - Unidade Primária de Amostragem (UPA)
# Estrato
# V1008 - Número de seleção do domicílio
# V1014 - Painel
# V1028 -  Peso do domicílio e das pessoas
# V2003 - Número de ordem (chave pessoa)

#VARIÁVEIS GERAIS
#V1022 - Situação do domicílio
#V2005 - Posição no domicílio
#V2007 - Gênero
#V2009 - Idade do morador
#V2010 - Cor ou raça
#VI5002A - Beneficiário do Bolsa Família

#VARIÁVEIS EDUCAÇÃO
#V3002 - Frequenta a escola? 
#V3003A - Qual curso frequenta?
#V3008 - Anteriormente frequentou escola?
#V3009A - Qual foi o curso mais elevado que ... frequentou?
#V3014 - Concluiu o curso que frequentou?
#V3033A - Qual o principal motivo para não frequentar escola ou creche?
#V3034 - Por que motivo ... não frequenta escola?
#V3034A - Com que idade deixou de frequentar escola/curso pela última vez
#V3034B - Na época, qual foi o principal motivo de ter deixado de frequentar a escola/ o curso superior? Qual foi o principal motivo de nunca ter frequentado escola?
#V3034C - Atualmente, qual o principal motivo de não frequentar escola/curso superior ou outro curso (nível técnico, qualificação profissional ou pré-vestibular)? Qual foi o                                      principal motivo de nunca ter frequentado escola?

#VARIÁVEIS MERCADO DE TRABALHO E RENDIMENTOS
#V4001 - Na semana de ... a ... (semana de referência), ... trabalhou ou estagiou, durante pelo menos 1 hora, em alguma atividade remunerada em dinheiro?
#V4002- Na semana de ... a ... (semana de referência), ... trabalhou ou estagiou, durante pelo menos 1 hora, em alguma atividade remunerada em produtos, mercadorias, moradia, alimentação, etc.?
#V4005 - Na semana de ... a ... (semana de referência), ... tinha algum trabalho remunerado do qual estava temporariamente afastado?
#VD4002 - Condição de ocupação na semana de referência para pessoas de 14 anos ou mais de idade
#VD4031 - Horas habitualmente trabalhadas por semana em todos os trabalhos para pessoas de 14 anos ou mais de idade
#VD4019 - Rendimento mensal habitual de todos os trabalhos para pessoas de 14 anos ou mais de idade  (apenas para pessoas que receberam em dinheiro, produtos ou mercadorias em qualquer trabalho)
#VDI4046 - Rendimento recebido em todas as fontes (habitual de todos os trabalhos e efetivo de outras fontes)  (apenas para pessoas que receberam em dinheiro, produtos ou mercadorias em qualquer trabalho ou que receberam rendimentos em dinheiro de outras fontes) (Variável com imputação para moradores de domicílios que estão nas entrevistas 2, 3 ou 4)

variaveis = c(
  # VARIÁVEIS AUXILIARES
  "UF", "UPA", "Estrato", "V1008", "V1014", "V1028", "V2003",
  
  # VARIÁVEIS GERAIS
  "V1022", "V2005", "V2007", "V2009", "V2010", "VI5002A",
  
  # VARIÁVEIS EDUCAÇÃO
  "V3002", "V3009A", "V3033A", "V3034", "V3034A", "V3034B", "V3034C", "V3003A", 'V3014', "V3008",
  
  # VARIÁVEIS MERCADO DE TRABALHO E RENDIMENTOS
  "V4001", "V4002", "V4005", "VD4002", "VD4031", "VD4019", "VDI4046"
)

pnad_data = get_pnadc(year = 2023,
                            topic = 2,
                            labels = TRUE,
                            deflator = FALSE,
                            vars = variaveis)

df <- pnad_data$variables

#Gerar identificação única para cada domicílio

df <- df %>%
  mutate(
    id_domicilio = paste(UPA, V1008, V1014, sep = "_") # Segundo o IBGE A chave de domicílio é composta pelas variáveis: UPA + V1008 + V1014
  )

# ==============================================
# CRIAR VARIÁVEIS
# ==============================================

# Gerar escolaridade do responsável pelo domicilio

#  Listas de rótulos 

rot_infantil <- c("Classe de alfabetização - CA","Creche","Pré-escola","Alfabetização de jovens e adultos")
rot_fund     <- c("Antigo primário (elementar)","Antigo ginásio (médio 1º ciclo)",
                  "Regular do ensino fundamental ou do 1º grau",
                  "Educação de jovens e adultos (EJA) ou supletivo do 1º grau")
rot_medio    <- c("Antigo científico, clássico, etc. (médio 2º ciclo)",
                  "Regular do ensino médio ou do 2º grau",
                  "Educação de jovens e adultos (EJA) ou supletivo do 2º grau")
rot_sup_grad <- c("Superior - graduação")
rot_pos      <- c("Especialização de nível superior","Mestrado","Doutorado")

rot_fund_atual <- c("Regular do ensino fundamental","Educação de jovens e adultos (EJA) do ensino fundamental")
rot_medio_atual<- c("Regular do ensino médio","Educação de jovens e adultos (EJA) do ensino médio")


#  Construir variável de escolaridade concluída (com recuos corrigidos)

df <- df %>%
  mutate(
    escolaridade_cat_concluida = case_when(
      # --- QUEM NÃO ESTUDA ---
      V3002 == "Não" & V3009A %in% rot_infantil & V3014 == "Sim" ~ "Educação Infantil",
      V3002 == "Não" & V3009A %in% rot_fund     & V3014 == "Sim" ~ "Ensino Fundamental",
      V3002 == "Não" & V3009A %in% rot_medio    & V3014 == "Sim" ~ "Ensino Médio",
      V3002 == "Não" & (V3009A %in% c(rot_sup_grad, rot_pos)) & V3014 == "Sim" ~ "Ensino Superior",
      
      # --- NÃO CONCLUÍDOS (RECUOS) ---
      V3002 == "Não" & V3009A %in% rot_medio    & V3014 == "Não" ~ "Ensino Fundamental",
      V3002 == "Não" & V3009A %in% rot_sup_grad & V3014 == "Não" ~ "Ensino Médio",
      V3002 == "Não" & V3009A %in% rot_pos      & V3014 == "Não" ~ "Ensino Superior",  # corrigido
      V3002 == "Não" & V3009A %in% rot_fund     & V3014 == "Não" ~ "Educação Infantil",
      
      # --- QUEM ESTUDA ---
      V3002 == "Sim" & V3003A %in% rot_fund_atual  ~ "Educação Infantil",
      V3002 == "Sim" & V3003A %in% rot_medio_atual ~ "Ensino Fundamental",
      V3002 == "Sim" & V3003A %in% rot_sup_grad    ~ "Ensino Médio",
      V3002 == "Sim" & V3003A %in% rot_pos         ~ "Ensino Superior",
      
      TRUE ~ NA_character_
    )
  )


# Identificar escolaridade do responsável

df_responsavel <- df %>%
  filter(V2005 == "Pessoa responsável pelo domicílio") %>%
  select(id_domicilio, escolaridade_responsavel = escolaridade_cat_concluida)


#  Atribuir escolaridade do responsável a todos do domicílio

df <- df %>%
  left_join(dff_responsavel, by = "id_domicilio")

# Tirar casos em que os próprios alunos são os responsáveis pelos domicílios
df$escolaridade_responsavel[df$V2005 == "Pessoa responsável pelo domicílio"] <- NA

# Gerar escolaridade mais alta do domicílio 

df <- df %>%
  mutate(
    escolaridade_cat_concluida = case_when(
      
      # QUEM NÃO ESTUDA (usa V3009A + V3014)
      
      
      # Educação Infantil concluída
      V3002 == "Não" &
        V3009A %in% c("Classe de alfabetização - CA", "Creche", "Pré-escola", "Alfabetização de jovens e adultos") &
        V3014 == "Sim" ~ "Educação Infantil",
      
      # Ensino Fundamental concluído
      V3002 == "Não" &
        V3009A %in% c("Antigo primário (elementar)", "Antigo ginásio (médio 1º ciclo)",
                      "Regular do ensino fundamental ou do 1º grau",
                      "Educação de jovens e adultos (EJA) ou supletivo do 1º grau") &
        V3014 == "Sim" ~ "Ensino Fundamental",
      
      # Ensino Médio concluído
      V3002 == "Não" &
        V3009A %in% c("Antigo científico, clássico, etc. (médio 2º ciclo)",
                      "Regular do ensino médio ou do 2º grau",
                      "Educação de jovens e adultos (EJA) ou supletivo do 2º grau") &
        V3014 == "Sim" ~ "Ensino Médio",
      
      # Ensino Superior concluído
      V3002 == "Não" &
        V3009A %in% c("Superior - graduação", "Especialização de nível superior",
                      "Mestrado", "Doutorado") &
        V3014 == "Sim" ~ "Ensino Superior",
      
      # Recuos para não concluídos
      V3002 == "Não" &
        V3009A %in% c("Antigo científico, clássico, etc. (médio 2º ciclo)",
                      "Regular do ensino médio ou do 2º grau",
                      "Educação de jovens e adultos (EJA) ou supletivo do 2º grau") &
        V3014 == "Não" ~ "Ensino Fundamental",
      
      V3002 == "Não" &
        V3009A %in% c("Superior - graduação", "Especialização de nível superior",
                      "Mestrado", "Doutorado") &
        V3014 == "Não" ~ "Ensino Médio",
      
      V3002 == "Não" &
        V3009A %in% c("Antigo primário (elementar)", "Antigo ginásio (médio 1º ciclo)",
                      "Regular do ensino fundamental ou do 1º grau",
                      "Educação de jovens e adultos (EJA) ou supletivo do 1º grau") &
        V3014 == "Não" ~ "Educação Infantil",
      
      
      # QUEM ESTUDA (usa V3003A)
      
      
      # Está no Fundamental → já concluiu Educação Infantil
      V3002 == "Sim" &
        V3003A %in% c("Regular do ensino fundamental",
                      "Educação de jovens e adultos (EJA) do ensino fundamental") ~ "Educação Infantil",
      
      # Está no Médio → já concluiu Fundamental
      V3002 == "Sim" &
        V3003A %in% c("Regular do ensino médio",
                      "Educação de jovens e adultos (EJA) do ensino médio") ~ "Ensino Fundamental",
      
      # Está no Superior de graduação → já concluiu Médio
      V3002 == "Sim" &
        V3003A %in% c("Superior - graduação") ~ "Ensino Médio",
      
      # Está em pós-graduação (esp., mestrado, doutorado) → já concluiu Superior
      V3002 == "Sim" &
        V3003A %in% c("Especialização de nível superior", "Mestrado", "Doutorado") ~ "Ensino Superior",
      
      TRUE ~ NA_character_
    )
  )

# Ordenar hierarquia
df <- df %>%
  mutate(
    escolaridade_ord = case_when(
      escolaridade_cat_concluida == "Educação Infantil" ~ 1,
      escolaridade_cat_concluida == "Ensino Fundamental" ~ 2,
      escolaridade_cat_concluida == "Ensino Médio" ~ 3,
      escolaridade_cat_concluida == "Ensino Superior" ~ 4,
      TRUE ~ NA_real_
    )
  )

# Escolaridade mais alta no domicílio
df <- df %>%
  group_by(id_domicilio) %>%
  mutate(
    escolaridade_mais_alta_domicilio = case_when(
      all(is.na(escolaridade_ord)) ~ "Sem Escolaridade",
      max(escolaridade_ord, na.rm = TRUE) == 1 ~ "Educação Infantil",
      max(escolaridade_ord, na.rm = TRUE) == 2 ~ "Ensino Fundamental",
      max(escolaridade_ord, na.rm = TRUE) == 3 ~ "Ensino Médio",
      max(escolaridade_ord, na.rm = TRUE) == 4 ~ "Ensino Superior"
    )
  ) %>%
  ungroup()

# Conferir

table(df$escolaridade_mais_alta_domicilio, useNA = "ifany")

# Gerar renda média por domicílio
df <- df %>%
  group_by(id_domicilio) %>%
  mutate(
    renda_total_domicilio = sum(VDI4046, na.rm = TRUE),
    pessoas_domicilio = n(),
    renda_per_capita = renda_total_domicilio / pessoas_domicilio
  ) %>%
  ungroup()

#Filtrar jovens de 14 a 24 anos
df <- df [df$V2009>= 14 & df$V2009<=24,]
table(df$V2009, useNA = "ifany")

table(df$V3009A, df$V3002, useNA = "ifany")

#Criar variável deixou de frequentar que assume 1 para alunos que abandonaram a escola no Ensino Médio ou concluíram o Ensino Fundamental e não cursaram o médio
# e 0 para os alunos que estão no estudando e no médio
#Exclui da amostra alunos que ainda estão cursando ensino fundamental, ensino superior ou educação infantil

df <- df %>%
  mutate(
    deixou_frequentar = case_when(
      # Está no médio (regular ou EJA) → 0
      V3002 == "Sim" & V3003A %in% c(
        "Regular do ensino médio",
        "Educação de jovens e adultos (EJA) do ensino médio"
      ) ~ 0,
      
      # Não estuda e parou após concluir o fundamental → 1
      V3002 == "Não" & V3009A %in% c(
        "Antigo primário (elementar)",
        "Antigo ginásio (médio 1º ciclo)",
        "Regular do ensino fundamental ou do 1º grau",
        "Educação de jovens e adultos (EJA) ou supletivo do 1º grau"
      ) & V3014 == "Sim" ~ 1,
      
      # Não estuda e já entrou no médio → 1
      V3002 == "Não" & V3009A %in% c(
        "Antigo científico, clássico, etc. (médio 2º ciclo)",
        "Regular do ensino médio ou do 2º grau",
        "Educação de jovens e adultos (EJA) ou supletivo do 2º grau"
      ) ~ 1,
      
      # Todos os demais (creche, pré-escola, CA, infantil, EF em curso, superior) → NA
      TRUE ~ NA_real_
    )
  ) 

table(pnad$deixou_frequentar, useNA = "ifany")
df <- df[!is.na(df$deixou_frequentar), ]


#criar faixa de idade
df <- df %>%
  mutate(faixa_idade = case_when(
    V2009 >= 14 & V2009 <= 18 ~ "14-18",
    V2009 >= 19 & V2009 <= 24 ~ "19-24"
  ))

# Peso amostral para análise populacional
options(survey.lonely.psu = "adjust")
pnad_design <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df,
  nest = TRUE
)

# Estimar proporções ponderadas
svyby(~I(deixou_frequentar == 1), ~faixa_idade, pnad_design, svymean, na.rm = TRUE)


# ==============================================
# ESTATÍSTICAS DESCRITIVAS - DEIXOU DE FREQUENTAR
# ==============================================

#################################################
# Grupo de idade
#################################################
# 1. Função para calcular % deixou de frequentar por faixa etária
calc_por_idade <- function(base, grupo_idade){
  base %>%
    summarise(
      pct_deixou = survey_mean(deixou_frequentar, na.rm = TRUE)
    ) %>%
    mutate(
      pct_deixou = pct_deixou * 100,
      grupo_idade = grupo_idade
    )
}

# 2. Amostra total (14–24)
res_14_24 <- calc_por_idade(pnad_srvyr, "14–24")

# 3. Subamostra 14–18
res_14_18 <- calc_por_idade(subset(pnad_srvyr, V2009 >= 14 & V2009 <= 18), "14–18")

# 4. Subamostra 19–24
res_19_24 <- calc_por_idade(subset(pnad_srvyr, V2009 >= 19 & V2009 <= 24), "19–24")

# 5. Juntar resultados
tabela_idade <- bind_rows(res_14_24, res_14_18, res_19_24)

# 6. Reorganizar colunas
tabela_idade <- tabela_idade %>%
  select(grupo_idade, pct_deixou)

# 7. Exportar para Excel
write.xlsx(tabela_idade, "percent_deixou_frequentar_idade.xlsx", overwrite = TRUE)

# 8. Conferir no R
print(tabela_idade)

#################################################
# Gênero
#################################################
# 1. Configurar o survey para lidar com estratos com uma PSU
options(survey.lonely.psu = "adjust")

# 2. Definir desenho amostral com pesos
pnad_design <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df,
  nest = TRUE
)

pnad_srvyr <- as_survey_design(pnad_design)

# 3. Função para calcular % deixou de frequentar por gênero
calc_por_genero <- function(base, grupo_idade){
  base %>%
    group_by(V2007) %>%
    summarise(
      pct_deixou = survey_mean(deixou_frequentar, na.rm = TRUE)
    ) %>%
    mutate(
      pct_deixou = pct_deixou * 100,
      grupo_idade = grupo_idade
    )
}

# 4. Amostra total (14–24)
res_g_14_24 <- calc_por_genero(pnad_srvyr, "14–24")

# 5. Subamostra 14–18
res_g_14_18 <- calc_por_genero(subset(pnad_srvyr, V2009 >= 14 & V2009 <= 18), "14–18")

# 6. Subamostra 19–24
res_g_19_24 <- calc_por_genero(subset(pnad_srvyr, V2009 >= 19 & V2009 <= 24), "19–24")

# 7. Juntar resultados
tabela_genero_long <- bind_rows(res_g_14_24, res_g_14_18, res_g_19_24)

# 8. Reorganizar em formato wide (faixa etária nas linhas, gênero nas colunas)
tabela_genero_wide <- tabela_genero_long %>%
  select(grupo_idade, V2007, pct_deixou) %>%
  pivot_wider(names_from = V2007, values_from = pct_deixou)

# 9. Exportar para Excel
  write.xlsx(tabela_genero_wide, "percent_deixou_frequentar_genero.xlsx", overwrite = TRUE)

# 10. Conferir no R
print(tabela_genero_wide)


#################################################
# Raça cor
#################################################
# 1. Configurar o survey para lidar com estratos com uma PSU
options(survey.lonely.psu = "adjust")

# 2. Definir desenho amostral com pesos
pnad_design <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df,
  nest = TRUE
)

pnad_srvyr <- as_survey_design(pnad_design)

# 3. Função para calcular % deixou de frequentar por raça/cor dentro do grupo etário
calc_por_raca <- function(base, grupo_idade){
  base %>%
    group_by(V2010) %>%
    summarise(
      pct_deixou = survey_mean(deixou_frequentar, na.rm = TRUE)
    ) %>%
    mutate(
      pct_deixou = pct_deixou * 100,
      grupo_idade = grupo_idade
    )
}

# 4. Calcular resultados por grupo etário
res_14_24 <- calc_por_raca(pnad_srvyr, "14–24")
res_14_18 <- calc_por_raca(subset(pnad_srvyr, V2009 >= 14 & V2009 <= 18), "14–18")
res_19_24 <- calc_por_raca(subset(pnad_srvyr, V2009 >= 19 & V2009 <= 24), "19–24")

# 5. Juntar em uma tabela única (formato longo, fácil de analisar por raça e idade)
tabela_long <- bind_rows(res_14_24, res_14_18, res_19_24)

# 6. Reorganizar em formato wide (idade nas linhas, raças nas colunas)
tabela_wide <- tabela_long %>%
  select(grupo_idade, V2010, pct_deixou) %>%
  pivot_wider(names_from = V2010, values_from = pct_deixou)

# 7. Exportar para Excel
write.xlsx(tabela_wide, "percent_deixou_frequentar_raca.xlsx", overwrite = TRUE)

# 8. Conferir no R
print(tabela_wide)


#################################################
# Domicílio urbano ou rural
#################################################


# Função para calcular % deixou de frequentar por situação do domicílio
calc_por_domicilio <- function(base, grupo_idade){
  base %>%
    group_by(V1022) %>%  # Situação do domicílio (Urbana / Rural)
    summarise(
      pct_deixou = survey_mean(deixou_frequentar, na.rm = TRUE)
    ) %>%
    mutate(
      pct_deixou = pct_deixou * 100,
      grupo_idade = grupo_idade
    )
}

# Amostra total (14–24)
res_dom_14_24 <- calc_por_domicilio(pnad_srvyr, "14–24")

# Subamostra 14–18
res_dom_14_18 <- calc_por_domicilio(subset(pnad_srvyr, V2009 >= 14 & V2009 <= 18), "14–18")

# Subamostra 19–24
res_dom_19_24 <- calc_por_domicilio(subset(pnad_srvyr, V2009 >= 19 & V2009 <= 24), "19–24")

# Juntar
tabela_dom_long <- bind_rows(res_dom_14_24, res_dom_14_18, res_dom_19_24)

# Wide (faixa etária nas linhas, situação do domicílio nas colunas)
tabela_dom_wide <- tabela_dom_long %>%
  select(grupo_idade, V1022, pct_deixou) %>%
  pivot_wider(names_from = V1022, values_from = pct_deixou)

# Exportar para Excel
write.xlsx(tabela_dom_wide, "percent_deixou_frequentar_domicilio.xlsx", overwrite = TRUE)

# Conferir no R
print(tabela_dom_wide)

#################################################
# Beneficiário Bolsa Família?
#################################################
# Recodificar a variável Bolsa Família
df <- df %>%
  mutate(
    bolsa_familia = case_when(
      VI5002A == "Sim" ~ "Sim",
      VI5002A == "Não" ~ "Não",
      TRUE ~ "Não Declarado"
    )
  )

# Atualizar o objeto survey (se já tiver rodado antes, pode pular essa parte)
options(survey.lonely.psu = "adjust")
pnad_design <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df,
  nest = TRUE
)
pnad_srvyr <- as_survey_design(pnad_design)

# Função para calcular % que deixou de frequentar por Bolsa Família
calc_por_bf <- function(base, grupo_idade){
  base %>%
    group_by(bolsa_familia) %>%
    summarise(
      pct_deixou = survey_mean(deixou_frequentar, na.rm = TRUE)
    ) %>%
    mutate(
      pct_deixou = pct_deixou * 100,
      grupo_idade = grupo_idade
    )
}

# Amostra total (14–24)
res_bf_14_24 <- calc_por_bf(pnad_srvyr, "14–24")

# Subamostra 14–18
res_bf_14_18 <- calc_por_bf(subset(pnad_srvyr, V2009 >= 14 & V2009 <= 18), "14–18")

# Subamostra 19–24
res_bf_19_24 <- calc_por_bf(subset(pnad_srvyr, V2009 >= 19 & V2009 <= 24), "19–24")

# Juntar resultados
tabela_bf_long <- bind_rows(res_bf_14_24, res_bf_14_18, res_bf_19_24)

# Wide (faixa etária nas linhas, situação Bolsa Família nas colunas)
tabela_bf_wide <- tabela_bf_long %>%
  select(grupo_idade, bolsa_familia, pct_deixou) %>%
  pivot_wider(names_from = bolsa_familia, values_from = pct_deixou)

# Exportar para Excel
write.xlsx(tabela_bf_wide, "percent_deixou_frequentar_bolsa_familia.xlsx", overwrite = TRUE)

# Conferir no R
print(tabela_bf_wide)

#################################################
# Participação no mercado de trabalho
#################################################
# Função para calcular % deixou de frequentar por condição de trabalho

# 1. Recodificar variável de trabalho
df <- df %>%
  mutate(
    trabalha = case_when(
      V4001 == "Sim" ~ "Sim",
      V4001 == "Não" ~ "Não",
      TRUE ~ "Não aplicável"
    )
  )

# 2. Criar objeto survey atualizado
options(survey.lonely.psu = "adjust")

pnad_design <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df,   # usar df atualizado
  nest = TRUE
)

pnad_srvyr <- as_survey_design(pnad_design)

# 3. Função para calcular % que deixou de frequentar por situação de trabalho
calc_por_trabalho <- function(base, grupo_idade){
  base %>%
    group_by(trabalha) %>%
    summarise(
      pct_deixou = survey_mean(deixou_frequentar, na.rm = TRUE)
    ) %>%
    mutate(
      pct_deixou = pct_deixou * 100,
      grupo_idade = grupo_idade
    )
}

# 4. Calcular resultados por faixa etária
res_trab_14_24 <- calc_por_trabalho(pnad_srvyr, "14–24")
res_trab_14_18 <- calc_por_trabalho(subset(pnad_srvyr, V2009 >= 14 & V2009 <= 18), "14–18")
res_trab_19_24 <- calc_por_trabalho(subset(pnad_srvyr, V2009 >= 19 & V2009 <= 24), "19–24")

# 5. Juntar todos os resultados
tabela_trab_long <- bind_rows(res_trab_14_24, res_trab_14_18, res_trab_19_24)

# 6. Reorganizar para wide (faixa etária nas linhas, condição de trabalho nas colunas)
tabela_trab_wide <- tabela_trab_long %>%
  select(grupo_idade, trabalha, pct_deixou) %>%
  pivot_wider(names_from = trabalha, values_from = pct_deixou)

# 7. Exportar para Excel
write.xlsx(tabela_trab_wide, "percent_deixou_frequentar_trabalho.xlsx", overwrite = TRUE)

# 8. Conferir no R
print(tabela_trab_wide)

#################################################
# Escolaridade do responsável pelo domicilio
#################################################

# Garantir configuração para estratos únicos
options(survey.lonely.psu = "adjust")

# Criar objeto survey atualizado
pnad_design <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df,
  nest = TRUE
)

pnad_srvyr <- as_survey_design(pnad_design)

#  Função para calcular % que deixou de frequentar por escolaridade do responsável
calc_por_escolaridade_resp <- function(base, grupo_idade){
  base %>%
    group_by(escolaridade_responsavel) %>%
    summarise(
      pct_deixou = survey_mean(deixou_frequentar, na.rm = TRUE)
    ) %>%
    mutate(
      pct_deixou = pct_deixou * 100,
      grupo_idade = grupo_idade
    )
}

# Calcular resultados por faixa etária
res_resp_14_24 <- calc_por_escolaridade_resp(pnad_srvyr, "14–24")
res_resp_14_18 <- calc_por_escolaridade_resp(subset(pnad_srvyr, V2009 >= 14 & V2009 <= 18), "14–18")
res_resp_19_24 <- calc_por_escolaridade_resp(subset(pnad_srvyr, V2009 >= 19 & V2009 <= 24), "19–24")

# Juntar todos os resultados
tabela_resp_long <- bind_rows(res_resp_14_24, res_resp_14_18, res_resp_19_24)

# Reorganizar para formato wide (faixa etária nas linhas, escolaridade nas colunas)
tabela_resp_wide <- tabela_resp_long %>%
  select(grupo_idade, escolaridade_responsavel, pct_deixou) %>%
  pivot_wider(names_from = escolaridade_responsavel, values_from = pct_deixou)

# Exportar para Excel
write.xlsx(tabela_resp_wide, "percent_deixou_frequentar_escolaridade_responsavel.xlsx", overwrite = TRUE)

print(tabela_resp_wide)

#################################################
# Faixas de salário mínimo per capita
#################################################

options(survey.lonely.psu = "adjust")

# 1. Definir salário mínimo e faixas
sal_min_2023 <- 1320

df <- df %>%
  mutate(
    faixa_sm_pc = cut(
      renda_per_capita,
      breaks = c(-Inf,
                 0.5 * sal_min_2023,
                 1 * sal_min_2023,
                 2 * sal_min_2023,
                 3 * sal_min_2023,
                 Inf),
      labels = c("≤0,5 SM", "(0,5–1] SM", "(1–2] SM", "(2–3] SM", ">3 SM"),
      include.lowest = TRUE,
      right = TRUE
    )
  )

# 2. Recriar design com pesos e variáveis atualizadas
pnad_design <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df,
  nest = TRUE
)

pnad_srvyr <- as_survey_design(pnad_design)

# 3. Função: % que deixou de frequentar (ponderado)
calc_por_sm <- function(base, grupo_idade){
  base %>%
    group_by(faixa_sm_pc) %>%
    summarise(
      pct_deixou = survey_mean(deixou_frequentar, na.rm = TRUE)
    ) %>%
    mutate(
      pct_deixou = pct_deixou * 100,
      grupo_idade = grupo_idade
    )
}

# 4. Aplicar por faixa etária (14–24, 14–18, 19–24)
res_sm_14_24 <- calc_por_sm(pnad_srvyr, "14–24")
res_sm_14_18 <- calc_por_sm(subset(pnad_srvyr, V2009 >= 14 & V2009 <= 18), "14–18")
res_sm_19_24 <- calc_por_sm(subset(pnad_srvyr, V2009 >= 19 & V2009 <= 24), "19–24")

# 5. Juntar resultados e exportar
tabela_sm_long <- bind_rows(res_sm_14_24, res_sm_14_18, res_sm_19_24)

tabela_sm_wide <- tabela_sm_long %>%
  select(grupo_idade, faixa_sm_pc, pct_deixou) %>%
  tidyr::pivot_wider(names_from = faixa_sm_pc, values_from = pct_deixou)

write.xlsx(tabela_sm_wide, "percent_deixou_frequentar_faixaSM_weighted.xlsx", overwrite = TRUE)

# 6. Conferir
print(tabela_sm_wide)


# ==============================================
# INFORMAÇÕES GERAIS DAS VARIÁVEIS
# ==============================================

table(df$V2010, useNA = "ifany")
table(df$V2007, useNA = "ifany")
table(df$V1022, useNA = "ifany")
table(df$VI5002A, useNA = "ifany")
table(df$V4001, useNA = "ifany")
table(df$escolaridade_responsavel, useNA = "ifany")
table(df$faixa_idade, useNA = "ifany")
table(df$deixou_frequentar, useNA = "ifany")
table(df_motivos$V3034C, df_motivos$V2007, useNA = "ifany")
table(df$deixou_frequentar, df$faixa_idade, useNA = "ifany")
df %>%
  count(faixa_sm_pc)


# =======================================================
# MOTIVOS DECLARADOS PELOS ALUNOS P/ DEIXAR DE FREQUENTAR
# =======================================================

# --- MOTIVOS 14–24 ANOS POR GÊNERO, RAÇA, FAIXA DE SM E TOTAL ---

library(dplyr)
library(survey)
library(srvyr)
library(openxlsx)

options(survey.lonely.psu = "adjust")

# 0) Definir cortes por salário mínimo (2023 = R$ 1320)
sal_min_2023 <- 1320
cuts <- c(-Inf, 0.5*sal_min_2023, 1*sal_min_2023, 2*sal_min_2023, 3*sal_min_2023, Inf)
labs <- c("Até 0,5 SM pc", "Mais de 0,5 a 1 SM pc",
          "Mais de 1 a 2 SM pc", "Mais de 2 a 3 SM pc", "Mais de 3 SM pc")

# 1) Criar variáveis no df
df <- df %>%
  mutate(
    faixa_sm_pc = cut(renda_per_capita, breaks = cuts, labels = labs,
                      include.lowest = TRUE, right = TRUE),
    genero = V2007,  # já rotulado "Homem"/"Mulher"
    raca_simplificada = ifelse(V2010 == "Branca", "Branca", "Não branca")
  )

# 2) Filtrar apenas quem deixou de frequentar
df_motivos <- df %>% filter(deixou_frequentar == 1)

# 3) Atualizar o design
pnad_design <- update(pnad_design,
                      faixa_sm_pc = df$faixa_sm_pc,
                      genero = df$genero,
                      raca_simplificada = df$raca_simplificada)

pnad_design_motivos <- subset(pnad_design, deixou_frequentar == 1)
pnad_srvyr_motivos  <- as_survey_design(pnad_design_motivos)

# 4) Função para gerar tabela de motivos por grupo
gerar_tabela_motivos <- function(design, grupo_var = NULL) {
  if (is.null(grupo_var)) {
    design %>%
      group_by(V3034C) %>%
      summarise(pct = survey_mean()) %>%
      mutate(pct = pct * 100)
  } else {
    design %>%
      group_by(!!rlang::sym(grupo_var), V3034C) %>%
      summarise(pct = survey_mean()) %>%
      mutate(pct = pct * 100)
  }
}

# 5) Tabelas por gênero, raça, faixa de SM e total
tab_genero_14_24 <- gerar_tabela_motivos(pnad_srvyr_motivos, "genero")
tab_raca_14_24   <- gerar_tabela_motivos(pnad_srvyr_motivos, "raca_simplificada")
tab_sal_14_24    <- gerar_tabela_motivos(pnad_srvyr_motivos, "faixa_sm_pc")
tab_total_14_24  <- gerar_tabela_motivos(pnad_srvyr_motivos)  # nova aba total

# 6) Exportar para Excel (4 abas)
wb <- createWorkbook()
addWorksheet(wb, "Total");  writeData(wb, "Total", tab_total_14_24)
addWorksheet(wb, "Gênero"); writeData(wb, "Gênero", tab_genero_14_24)
addWorksheet(wb, "Raça");   writeData(wb, "Raça",   tab_raca_14_24)
addWorksheet(wb, "Faixa SM"); writeData(wb, "Faixa SM", tab_sal_14_24)
saveWorkbook(wb, "motivos_14_24_genero_raca_faixaSM_total.xlsx", overwrite = TRUE)

# 7) Conferir no console
print(tab_total_14_24)
print(tab_genero_14_24)
print(tab_raca_14_24)
print(tab_sal_14_24)

# --- MOTIVOS 14–18 ANOS POR GÊNERO, RAÇA, FAIXA DE SM E TOTAL ---

options(survey.lonely.psu = "adjust")

# 1) Filtrar o design para 14–18 anos
pnad_design_motivos_14_18 <- subset(pnad_design,
                                    deixou_frequentar == 1 &
                                      V2009 >= 14 & V2009 <= 18)
pnad_srvyr_motivos_14_18  <- as_survey_design(pnad_design_motivos_14_18)

# 2) Função para gerar tabela de motivos (mesma lógica do 14–24)
gerar_tabela_motivos <- function(design, grupo_var = NULL) {
  if (is.null(grupo_var)) {
    design %>%
      group_by(V3034C) %>%
      summarise(pct = survey_mean()) %>%
      mutate(pct = pct * 100)
  } else {
    design %>%
      group_by(!!rlang::sym(grupo_var), V3034C) %>%
      summarise(pct = survey_mean()) %>%
      mutate(pct = pct * 100)
  }
}

# 3) Tabelas
tab_total_14_18  <- gerar_tabela_motivos(pnad_srvyr_motivos_14_18)
tab_genero_14_18 <- gerar_tabela_motivos(pnad_srvyr_motivos_14_18, "genero")
tab_raca_14_18   <- gerar_tabela_motivos(pnad_srvyr_motivos_14_18, "raca_simplificada")
tab_sal_14_18    <- gerar_tabela_motivos(pnad_srvyr_motivos_14_18, "faixa_sm_pc")

# 4) Exportar para Excel
wb <- createWorkbook()
addWorksheet(wb, "Total");    writeData(wb, "Total", tab_total_14_18)
addWorksheet(wb, "Gênero");   writeData(wb, "Gênero", tab_genero_14_18)
addWorksheet(wb, "Raça");     writeData(wb, "Raça", tab_raca_14_18)
addWorksheet(wb, "Faixa SM"); writeData(wb, "Faixa SM", tab_sal_14_18)
saveWorkbook(wb, "motivos_14_18_genero_raca_faixaSM_total.xlsx", overwrite = TRUE)

# 5) Conferir no console
print(tab_total_14_18)
print(tab_genero_14_18)
print(tab_raca_14_18)
print(tab_sal_14_18)

# --- MOTIVOS 19–24 ANOS POR GÊNERO, RAÇA, FAIXA DE SM E TOTAL ---

options(survey.lonely.psu = "adjust")

# 1) Filtrar o design para 19–24 anos
pnad_design_motivos_19_24 <- subset(pnad_design,
                                    deixou_frequentar == 1 &
                                      V2009 >= 19 & V2009 <= 24)
pnad_srvyr_motivos_19_24  <- as_survey_design(pnad_design_motivos_19_24)

# 2) Função para gerar tabela (igual à anterior)
gerar_tabela_motivos <- function(design, grupo_var = NULL) {
  if (is.null(grupo_var)) {
    design %>%
      group_by(V3034C) %>%
      summarise(pct = survey_mean()) %>%
      mutate(pct = pct * 100)
  } else {
    design %>%
      group_by(!!rlang::sym(grupo_var), V3034C) %>%
      summarise(pct = survey_mean()) %>%
      mutate(pct = pct * 100)
  }
}

# 3) Tabelas
tab_total_19_24  <- gerar_tabela_motivos(pnad_srvyr_motivos_19_24)
tab_genero_19_24 <- gerar_tabela_motivos(pnad_srvyr_motivos_19_24, "genero")
tab_raca_19_24   <- gerar_tabela_motivos(pnad_srvyr_motivos_19_24, "raca_simplificada")
tab_sal_19_24    <- gerar_tabela_motivos(pnad_srvyr_motivos_19_24, "faixa_sm_pc")

# 4) Exportar para Excel
wb <- createWorkbook()
addWorksheet(wb, "Total");    writeData(wb, "Total", tab_total_19_24)
addWorksheet(wb, "Gênero");   writeData(wb, "Gênero", tab_genero_19_24)
addWorksheet(wb, "Raça");     writeData(wb, "Raça", tab_raca_19_24)
addWorksheet(wb, "Faixa SM"); writeData(wb, "Faixa SM", tab_sal_19_24)
saveWorkbook(wb, "motivos_19_24_genero_raca_faixaSM_total.xlsx", overwrite = TRUE)

# 5) Conferir no console
print(tab_total_19_24)
print(tab_genero_19_24)
print(tab_raca_19_24)
print(tab_sal_19_24)


# ==============================================
# MODELOS DE REGRESSÃO LOGÍSTICA
# ==============================================

options(survey.lonely.psu = "adjust")

# MODELO 1 – Jovens de 14 a 24 anos


# 1. Remover apenas categorias "Ignorado" em raça e Bolsa Família
df <- df %>%
  filter(V2010 != "Ignorado", VI5002A != "Ignorado")

# 2. Redefinir referências e fatores
df <- df %>%
  mutate(
    V2010 = relevel(factor(V2010), ref = "Branca"),               # Raça
    V1022 = relevel(factor(V1022), ref = "Urbana"),               # Domicílio
    V2007 = relevel(factor(V2007), ref = "Mulher"),               # Gênero
    V4001 = relevel(factor(V4001), ref = "Não"),                  # Trabalho
    VI5002A = relevel(factor(VI5002A), ref = "Sim"),              # Bolsa Família
    escolaridade_responsavel = relevel(factor(escolaridade_responsavel), 
                                       ref = "Ensino Fundamental")# Escolaridade
  )

# 3. Definir desenho amostral
pnad_design <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df,
  nest = TRUE
)

# 4. Modelo logístico com interações
modelo_14_24 <- svyglm(
  deixou_frequentar ~ V2010 + V1022 + V2007 * V4001 + 
    VI5002A * log_renda_per_capita + escolaridade_responsavel,
  design = pnad_design,
  family = quasibinomial()
)

summary(modelo_14_24)
exp(coef(modelo_14_24)) # OR


# MODELO 2 – Jovens de 14 a 18 anos

df_14_18 <- df %>% filter(V2009 >= 14 & V2009 <= 18)

pnad_design_14_18 <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df_14_18,
  nest = TRUE
)

modelo_14_18 <- svyglm(
  deixou_frequentar ~ V2010 + V1022 + V2007 * V4001 + 
    VI5002A * log_renda_per_capita + escolaridade_responsavel,
  design = pnad_design_14_18,
  family = quasibinomial()
)

summary(modelo_14_18)
exp(coef(modelo_14_18))


# MODELO 3 – Jovens de 19 a 24 anos


df_19_24 <- df %>% filter(V2009 >= 19 & V2009 <= 24)

pnad_design_19_24 <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df_19_24,
  nest = TRUE
)

modelo_19_24 <- svyglm(
  deixou_frequentar ~ V2010 + V1022 + V2007 * V4001 + 
    VI5002A * log_renda_per_capita + escolaridade_responsavel,
  design = pnad_design_19_24,
  family = quasibinomial()
)

summary(modelo_19_24)
exp(coef(modelo_19_24))


# =======================================================
# RENDIMENTO DO TRABALHO E PARTICIPÇÃO NA RENDA FAMILIAR
# =======================================================

# Ajuste para estratos com 1 PSU
options(survey.lonely.psu = "adjust")

#  Cria as variáveis auxiliares
df <- df %>%
  mutate(
    # Renda total do domicílio
    renda_total_domicilio = renda_per_capita * pessoas_domicilio,
    
    # Peso da renda do jovem na renda domiciliar (%)
    peso_renda_jovem = ifelse(
      !is.na(VD4019) & renda_total_domicilio > 0,
      (VD4019 / renda_total_domicilio) * 100,
      NA
    ),
    
    # Faixa etária
    faixa_etaria = case_when(
      V2009 >= 14 & V2009 <= 18 ~ "14–18 anos",
      V2009 >= 19 & V2009 <= 24 ~ "19–24 anos",
      TRUE ~ NA_character_
    )
  )

#  Define o desenho amostral ponderado
pnad_design <- svydesign(
  id = ~UPA,
  strata = ~Estrato,
  weights = ~V1028,
  data = df,
  nest = TRUE
)

#  Filtra quem trabalha
pnad_trabalha <- subset(pnad_design, V4001 == "Sim" & !is.na(faixa_etaria))

# Função auxiliar para calcular os indicadores por faixa etária
calc_indicadores <- function(design_obj, faixa) {
  sub <- subset(design_obj, faixa_etaria == faixa)
  
  # Renda média ponderada por status escolar
  renda_media <- svyby(
    ~VD4019,
    ~deixou_frequentar,
    sub,
    svymean,
    na.rm = TRUE
  ) %>%
    as.data.frame() %>%
    mutate(
      status = ifelse(deixou_frequentar == 0, "Ainda frequenta", "Deixou de frequentar"),
      faixa_etaria = faixa,
      renda_media = round(VD4019, 2)
    ) %>%
    select(faixa_etaria, status, renda_media)
  
  # Peso da renda média ponderada por status escolar
  peso_media <- svyby(
    ~peso_renda_jovem,
    ~deixou_frequentar,
    sub,
    svymean,
    na.rm = TRUE
  ) %>%
    as.data.frame() %>%
    mutate(
      status = ifelse(deixou_frequentar == 0, "Ainda frequenta", "Deixou de frequentar"),
      faixa_etaria = faixa,
      peso_renda_medio = round(peso_renda_jovem, 2)
    ) %>%
    select(faixa_etaria, status, peso_renda_medio)
  
  # Médias gerais
  renda_geral <- round(coef(svymean(~VD4019, sub, na.rm = TRUE)), 2)
  peso_geral  <- round(coef(svymean(~peso_renda_jovem, sub, na.rm = TRUE)), 2)
  
  total_df <- data.frame(
    faixa_etaria = faixa,
    status = "Total (trabalha)",
    renda_media = renda_geral,
    peso_renda_medio = peso_geral
  )
  
  # Junta resultados
  full_join(renda_media, peso_media, by = c("faixa_etaria", "status")) %>%
    bind_rows(total_df)
}

# Aplica a função às três faixas: 14–18, 19–24 e 14–24
indicadores_14_18 <- calc_indicadores(pnad_trabalha, "14–18 anos")
indicadores_19_24 <- calc_indicadores(pnad_trabalha, "19–24 anos")

# Faixa total 14–24
pnad_14_24 <- subset(pnad_trabalha, V2009 >= 14 & V2009 <= 24)
renda_14_24 <- svyby(~VD4019, ~deixou_frequentar, pnad_14_24, svymean, na.rm = TRUE)
peso_14_24  <- svyby(~peso_renda_jovem, ~deixou_frequentar, pnad_14_24, svymean, na.rm = TRUE)

indicadores_14_24 <- renda_14_24 %>%
  as.data.frame() %>%
  mutate(
    status = ifelse(deixou_frequentar == 0, "Ainda frequenta", "Deixou de frequentar"),
    faixa_etaria = "14–24 anos",
    renda_media = round(VD4019, 2)
  ) %>%
  select(faixa_etaria, status, renda_media) %>%
  full_join(
    peso_14_24 %>%
      as.data.frame() %>%
      mutate(
        status = ifelse(deixou_frequentar == 0, "Ainda frequenta", "Deixou de frequentar"),
        faixa_etaria = "14–24 anos",
        peso_renda_medio = round(peso_renda_jovem, 2)
      ) %>%
      select(faixa_etaria, status, peso_renda_medio),
    by = c("faixa_etaria", "status")
  )

# Junta todas as faixas em uma única tabela
tabela_final <- bind_rows(indicadores_14_18, indicadores_19_24, indicadores_14_24)

tabela_final


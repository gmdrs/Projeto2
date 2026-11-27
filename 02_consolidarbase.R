library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(brpop)
library(arrow)

# 1. Carrega os óbitos individuais e a população
obitos_raw <- readRDS("data_raw/obitos_v40_v49_2000_2024.rds")
pop_raw <- mun_sex_pop(source = "datasus2024")

# 2. Tabela auxiliar de UFs, Regiões e Municípios do RJ
# Extrai códigos e nomes oficiais diretamente dos dados processados
ufs_ref <- tibble::tribble(
  ~cod_uf, ~nome_uf, ~cod_reg, ~nome_reg,
  "11", "Rondônia", "1", "Norte",
  "12", "Acre", "1", "Norte",
  "13", "Amazonas", "1", "Norte",
  "14", "Roraima", "1", "Norte",
  "15", "Pará", "1", "Norte",
  "16", "Amapá", "1", "Norte",
  "17", "Tocantins", "1", "Norte",
  "21", "Maranhão", "2", "Nordeste",
  "22", "Piauí", "2", "Nordeste",
  "23", "Ceará", "2", "Nordeste",
  "24", "Rio Grande do Norte", "2", "Nordeste",
  "25", "Paraíba", "2", "Nordeste",
  "26", "Pernambuco", "2", "Nordeste",
  "27", "Alagoas", "2", "Nordeste",
  "28", "Sergipe", "2", "Nordeste",
  "29", "Bahia", "2", "Nordeste",
  "31", "Minas Gerais", "3", "Sudeste",
  "32", "Espírito Santo", "3", "Sudeste",
  "33", "Rio de Janeiro", "3", "Sudeste",
  "35", "São Paulo", "3", "Sudeste",
  "41", "Paraná", "4", "Sul",
  "42", "Santa Catarina", "4", "Sul",
  "43", "Rio Grande do Sul", "4", "Sul",
  "50", "Mato Grosso do Sul", "5", "Centro-Oeste",
  "51", "Mato Grosso", "5", "Centro-Oeste",
  "52", "Goiás", "5", "Centro-Oeste",
  "53", "Distrito Federal", "5", "Centro-Oeste"
)

# Nomes dos 92 municípios do RJ (código de 6 dígitos)
muns_rj_ref <- obitos_raw %>%
  filter(str_sub(CODMUNRES, 1, 2) == "33", nchar(CODMUNRES) == 6, !is.na(munResNome)) %>%
  distinct(cod_mun = CODMUNRES, nome_mun = munResNome) %>%
  arrange(cod_mun)

# 3. Tratamento individual dos óbitos
faixas_ordenadas <- c(
  "<5 anos", "5 a 9 anos", "10 a 14 anos", "15 a 19 anos",
  "20 a 24 anos", "25 a 29 anos", "30 a 34 anos", "35 a 39 anos",
  "40 a 44 anos", "45 a 49 anos", "50 a 54 anos", "55 a 59 anos",
  "60 a 64 anos", "65 a 69 anos", "70 a 74 anos", "75 a 79 anos",
  "80 anos ou mais", "Total"
)

obitos_limpos <- obitos_raw %>%
  mutate(
    Ano = year(ymd(DTOBITO)),
    cod_mun = as.character(CODMUNRES),
    cod_uf = str_sub(cod_mun, 1, 2),
    cod_reg = str_sub(cod_mun, 1, 1),
    Sexo = case_when(
      SEXO == "M" ~ "Masculino",
      SEXO == "F" ~ "Feminino",
      TRUE ~ "Ignorado"
    ),
    # Converte minutos/horas/dias/meses em 0 anos (< 1 ano)
    idade_num = case_when(
      !is.na(IDADEanos) ~ as.numeric(IDADEanos),
      !is.na(IDADEmeses) | !is.na(IDADEdias) | !is.na(IDADEhoras) | !is.na(IDADEminutos) ~ 0,
      TRUE ~ NA_real_
    ),
    Faixa_etaria = case_when(
      is.na(idade_num) ~ "Ignorada",
      idade_num < 5 ~ "<5 anos",
      idade_num <= 9 ~ "5 a 9 anos",
      idade_num <= 14 ~ "10 a 14 anos",
      idade_num <= 19 ~ "15 a 19 anos",
      idade_num <= 24 ~ "20 a 24 anos",
      idade_num <= 29 ~ "25 a 29 anos",
      idade_num <= 34 ~ "30 a 34 anos",
      idade_num <= 39 ~ "35 a 39 anos",
      idade_num <= 44 ~ "40 a 44 anos",
      idade_num <= 49 ~ "45 a 49 anos",
      idade_num <= 54 ~ "50 a 54 anos",
      idade_num <= 59 ~ "55 a 59 anos",
      idade_num <= 64 ~ "60 a 64 anos",
      idade_num <= 69 ~ "65 a 69 anos",
      idade_num <= 74 ~ "70 a 74 anos",
      idade_num <= 79 ~ "75 a 79 anos",
      idade_num >= 80 ~ "80 anos ou mais"
    )
  ) %>%
  filter(Ano %in% 2000:2024)

# Função auxiliar para agregar óbitos preservando ignorados apenas no "Total"
agregar_obitos <- function(df, col_codigo, incluir_faixas = TRUE) {
  # Duplica linhas para gerar categorias "Total" de Sexo e Faixa_etaria
  df_sex <- bind_rows(
    df %>% filter(Sexo != "Ignorado"),
    df %>% mutate(Sexo = "Total")
  )
  
  if (incluir_faixas) {
    df_full <- bind_rows(
      df_sex %>% filter(Faixa_etaria != "Ignorada"),
      df_sex %>% mutate(Faixa_etaria = "Total")
    )
  } else {
    df_full <- df_sex %>% mutate(Faixa_etaria = "Total")
  }
  
  df_full %>%
    group_by(Ano, Codigo_local = .data[[col_codigo]], Sexo, Faixa_etaria) %>%
    summarise(Obitos = n(), .groups = "drop")
}

# Agrega óbitos para os 4 níveis geográficos
ob_br <- obitos_limpos %>%
  mutate(cod_br = "0") %>%
  agregar_obitos("cod_br", incluir_faixas = TRUE)

ob_reg <- obitos_limpos %>%
  filter(cod_reg %in% as.character(1:5)) %>%
  agregar_obitos("cod_reg", incluir_faixas = TRUE)

ob_uf <- obitos_limpos %>%
  filter(cod_uf %in% ufs_ref$cod_uf) %>%
  agregar_obitos("cod_uf", incluir_faixas = TRUE)

ob_rj <- obitos_limpos %>%
  filter(cod_mun %in% muns_rj_ref$cod_mun) %>%
  agregar_obitos("cod_mun", incluir_faixas = FALSE)

obitos_todos <- bind_rows(ob_br, ob_reg, ob_uf, ob_rj)

# 4. Tratamento e agregação da População (brpop)
pop_limpa <- pop_raw %>%
  filter(year %in% 2000:2024) %>%
  mutate(
    Ano = as.integer(year),
    cod_mun = str_sub(as.character(code_muni), 1, 6),
    cod_uf = str_sub(cod_mun, 1, 2),
    cod_reg = str_sub(cod_mun, 1, 1),
    Sexo = case_when(
      sex == "Male" ~ "Masculino",
      sex == "Female" ~ "Feminino"
    ),
    Faixa_etaria = case_when(
      age_group == "From 0 to 4 years" ~ "<5 anos",
      age_group == "From 5 to 9 years" ~ "5 a 9 anos",
      age_group == "From 10 to 14 years" ~ "10 a 14 anos",
      age_group == "From 15 to 19 years" ~ "15 a 19 anos",
      age_group == "From 20 to 24 years" ~ "20 a 24 anos",
      age_group == "From 25 to 29 years" ~ "25 a 29 anos",
      age_group == "From 30 to 34 years" ~ "30 a 34 anos",
      age_group == "From 35 to 39 years" ~ "35 a 39 anos",
      age_group == "From 40 to 44 years" ~ "40 a 44 anos",
      age_group == "From 45 to 49 years" ~ "45 a 49 anos",
      age_group == "From 50 to 54 years" ~ "50 a 54 anos",
      age_group == "From 55 to 59 years" ~ "55 a 59 anos",
      age_group == "From 60 to 64 years" ~ "60 a 64 anos",
      age_group == "From 65 to 69 years" ~ "65 a 69 anos",
      age_group == "From 70 to 74 years" ~ "70 a 74 anos",
      age_group == "From 75 to 79 years" ~ "75 a 79 anos",
      age_group == "From 80 years or more" ~ "80 anos ou mais",
      age_group == "Total" ~ "Total"
    )
  )

# Gera Sexo = "Total" somando Masculino + Feminino
pop_com_total_sexo <- bind_rows(
  pop_limpa,
  pop_limpa %>%
    group_by(Ano, cod_mun, cod_uf, cod_reg, Faixa_etaria) %>%
    summarise(pop = sum(pop), .groups = "drop") %>%
    mutate(Sexo = "Total")
)

# Agrega população nos 4 níveis geográficos
pop_br <- pop_com_total_sexo %>%
  group_by(Ano, Sexo, Faixa_etaria) %>%
  summarise(Populacao = sum(pop), .groups = "drop") %>%
  mutate(Codigo_local = "0", Nome_local = "Brasil")

pop_reg <- pop_com_total_sexo %>%
  group_by(Ano, Codigo_local = cod_reg, Sexo, Faixa_etaria) %>%
  summarise(Populacao = sum(pop), .groups = "drop") %>%
  left_join(distinct(ufs_ref, cod_reg, Nome_local = nome_reg), by = c("Codigo_local" = "cod_reg"))

pop_uf <- pop_com_total_sexo %>%
  group_by(Ano, Codigo_local = cod_uf, Sexo, Faixa_etaria) %>%
  summarise(Populacao = sum(pop), .groups = "drop") %>%
  left_join(distinct(ufs_ref, cod_uf, Nome_local = nome_uf), by = c("Codigo_local" = "cod_uf"))

pop_rj <- pop_com_total_sexo %>%
  filter(cod_uf == "33", Faixa_etaria == "Total") %>%
  group_by(Ano, Codigo_local = cod_mun, Sexo, Faixa_etaria) %>%
  summarise(Populacao = sum(pop), .groups = "drop") %>%
  left_join(muns_rj_ref, by = c("Codigo_local" = "cod_mun")) %>%
  rename(Nome_local = nome_mun)

pop_todos <- bind_rows(pop_br, pop_reg, pop_uf, pop_rj)

# 5. Cruzamento final, preenchimento de zeros e cálculo da taxa
base_final <- pop_todos %>%
  left_join(obitos_todos, by = c("Ano", "Codigo_local", "Sexo", "Faixa_etaria")) %>%
  mutate(
    Obitos = replace_na(Obitos, 0L),
    Taxa = (Obitos / Populacao) * 100000
  ) %>%
  select(Ano, Codigo_local, Nome_local, Sexo, Faixa_etaria, Obitos, Populacao, Taxa) %>%
  arrange(Ano, nchar(Codigo_local), Codigo_local, Sexo, factor(Faixa_etaria, levels = faixas_ordenadas))

# 6. Salva o arquivo .parquet
dir.create("data", showWarnings = FALSE)
write_parquet(base_final, "data/projeto_II.parquet")
message("Base consolidada salva com sucesso! Linhas: ", nrow(base_final))




# Verificações finais
nrow(base_final) # Esperado: 171.600 linhas [(1 BR + 5 Reg + 27 UF)*3 sexos*18 faixas + 92 mun RJ*3 sexos*1 faixa]*25 anos
anyDuplicated(base_final[, c("Ano", "Codigo_local", "Sexo", "Faixa_etaria")]) # Deve retornar 0
sum(is.na(base_final)) # Deve retornar 0
base_final %>% filter(Ano == 2024, Codigo_local == "0", Sexo == "Total", Faixa_etaria == "Total")



# Lendo a base consolidada

dados <- read_parquet("data/projeto_II.parquet")
 
View(dados)
 
str(dados)
head(dados)

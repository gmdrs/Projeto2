library(microdatasus)
library(dplyr)
library(stringr)
library(brpop)


# Cria pasta temporária para salvar os anos (lembre-se de colocá-la no .gitignore)
dir.create("data_raw", showWarnings = FALSE)

# Códigos CID-10 para Acidentes envolvendo ocupantes de automóvel (V40–V49)
cids_alvo <- paste0("V", 40:49)

# Variáveis exigidas pelo projeto
vars_necessarias <- c("DTOBITO", "IDADE", "SEXO", "CODMUNRES", "CAUSABAS")

# Loop ano a ano (2000 a 2024) para evitar queda de conexão ou estouro de memória
for (ano in 2000:2024) {
  arquivo_ano <- paste0("data_raw/sim_v40_v49_", ano, ".rds")
  
  # Pula se o ano já tiver sido baixado com sucesso antes
  if (file.exists(arquivo_ano)) {
    message("Ano ", ano, " já baixado. Pulando...")
    next
  }
  
  message("Baixando e processando ano: ", ano, "...")
  
  dados_brutos <- fetch_datasus(
    year_start = ano,
    year_end = ano,
    uf = "all",
    vars = vars_necessarias,
    information_system = "SIM-DO",
    stop_on_error = TRUE
  )
  
  # Processa as variáveis (cria IDADEanos, IDADEmeses, etc.) e já filtra V40-V49
  dados_filtrados <- process_sim(dados_brutos) %>%
    filter(str_sub(CAUSABAS, 1, 3) %in% cids_alvo)
  
  # Salva o resultado leve do ano
  saveRDS(dados_filtrados, arquivo_ano)
  
  # Libera memória RAM antes do próximo ano
  rm(dados_brutos, dados_filtrados)
  gc()
}

# Junta todos os 25 anos em um único dataframe consolidado de óbitos individuais
arquivos <- list.files("data_raw", pattern = "\\.rds$", full.names = TRUE)
obitos_individuais <- bind_rows(lapply(arquivos, readRDS))

saveRDS(obitos_individuais, "data_raw/obitos_v40_v49_2000_2024.rds")
message("Concluído! Total de óbitos extraídos (2000-2024): ", nrow(obitos_individuais))



obitos <- readRDS("data_raw/obitos_v40_v49_2000_2024.rds")
pop <- mun_sex_pop(source = "datasus2024")

# 1. Verifica nomes e valores únicos nos óbitos
names(obitos)
table(obitos$SEXO, useNA = "ifany")
head(obitos$CODMUNRES)

# 2. Verifica categorias exatas do brpop
unique(pop$sex)
unique(pop$age_group)
head(pop$code_muni)

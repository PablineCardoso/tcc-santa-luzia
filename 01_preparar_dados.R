# =====================================================================
# 01_preparar_dados.R
# TCC - Qualidade do ar e conforto térmico em residências
# Santa Luzia, Estrutural (DF) - HOBO MX1102
# Delineamento: 4 residências x 3 dias (triplicata)
# =====================================================================

# ---- 1. Pacotes ------------------------------------------------------
# Rode só na primeira vez (tire o #)
# install.packages(c("tidyverse", "readxl"))

library(tidyverse)
library(readxl)

# ---- 2. Localizar todos os arquivos (inclusive em subpastas) --------
arquivos <- list.files("dados", pattern = "\\.xlsx$",
                       recursive = TRUE, full.names = TRUE)
arquivos   # devem aparecer 12 arquivos

# ---- 3. Função de leitura -------------------------------------------
# Lê a aba "Data" e extrai o número da residência do nome do arquivo
ler_medicao <- function(arq) {
  read_excel(arq, sheet = "Data") |>
    select(1:6) |>
    setNames(c("n", "data_hora", "co2", "temperatura",
               "umidade", "orvalho")) |>
    mutate(
      arquivo    = basename(arq),
      residencia = as.integer(str_match(basename(arq),
                                        "(?i)residencia\\s*(\\d+)")[, 2])
    )
}

# ---- 4. Ler e empilhar ----------------------------------------------
dados <- map_dfr(arquivos, ler_medicao)

# ---- 5. Identificar o dia da coleta (triplicata) --------------------
# Usa a data registrada pelo próprio aparelho
dados <- dados |>
  mutate(
    data       = as.Date(data_hora),
    coleta     = dense_rank(data),               # 1, 2 ou 3
    residencia = factor(paste("Residência", residencia)),
    coleta_f   = factor(paste0("Coleta ", coleta, " (",
                               format(data, "%d/%m"), ")"))
  )

# ---- 6. Índice de calor (NOAA / Rothfusz), em °C --------------------
indice_calor <- function(t_c, ur) {
  t_f <- t_c * 9/5 + 32
  hi  <- -42.379 + 2.04901523 * t_f + 10.14333127 * ur -
    0.22475541 * t_f * ur - 0.00683783 * t_f^2 -
    0.05481717 * ur^2 + 0.00122874 * t_f^2 * ur +
    0.00085282 * t_f * ur^2 - 0.00000199 * t_f^2 * ur^2
  (hi - 32) * 5/9
}

# ---- 7. Variáveis de tempo e índice de calor ------------------------
dados <- dados |>
  group_by(residencia, coleta) |>
  mutate(minuto = as.numeric(difftime(data_hora, min(data_hora),
                                      units = "mins"))) |>
  ungroup() |>
  mutate(
    hora = hour(data_hora) + minute(data_hora) / 60,
    ic   = indice_calor(temperatura, umidade)
  )

# ---- 8. Conferências ------------------------------------------------
glimpse(dados)

# Deve dar 12 linhas: 4 residências x 3 coletas
dados |>
  group_by(residencia, coleta_f) |>
  summarise(
    leituras = n(),
    inicio   = format(min(data_hora), "%H:%M"),
    fim      = format(max(data_hora), "%H:%M"),
    .groups  = "drop"
  ) |>
  print(n = Inf)

# Valores faltantes
colSums(is.na(dados))

summary(dados[, c("temperatura", "umidade", "orvalho", "ic", "co2")])

# ---- 9. Salvar ------------------------------------------------------
write_rds(dados, "dados/dados_santa_luzia.rds")
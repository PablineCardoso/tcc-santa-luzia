# =====================================================================
# 02_descritiva.R
# TCC Santa Luzia - Estatística descritiva (Objetivo 2)
# Níveis: medição (casa x dia), residência (triplicata) e geral
# =====================================================================

library(tidyverse)

dados <- read_rds("dados/dados_santa_luzia.rds")
dir.create("figuras", showWarnings = FALSE)

# ---- 1. Variáveis e rótulos -----------------------------------------
vars <- c("temperatura", "umidade", "orvalho", "ic", "co2")
rotulos <- c("Temperatura (°C)", "Umidade relativa (%)",
             "Ponto de orvalho (°C)", "Índice de calor (°C)", "CO2 (ppm)")

dados_long <- dados |>
  pivot_longer(all_of(vars), names_to = "variavel", values_to = "valor") |>
  mutate(variavel = factor(variavel, levels = vars, labels = rotulos))

# ---- 2. Nível 1: por medição (residência x coleta) ------------------
tab_medicao <- dados_long |>
  group_by(variavel, residencia, coleta_f) |>
  summarise(
    n      = n(),
    media  = mean(valor),
    dp     = sd(valor),
    minimo = min(valor),
    maximo = max(valor),
    .groups = "drop"
  )

tab_medicao |>
  mutate(across(media:maximo, \(x) round(x, 1))) |>
  print(n = Inf)

# ---- 3. Nível 2: por residência (média das triplicatas) -------------
# A unidade é a medição: cada casa tem 3 médias (uma por coleta)
tab_residencia <- tab_medicao |>
  group_by(variavel, residencia) |>
  summarise(
    media_trip = mean(media),
    dp_trip    = sd(media),                       # variação entre os 3 dias
    cv_pct     = 100 * dp_trip / media_trip,      # repetibilidade
    ic95_inf   = media_trip - qt(0.975, n() - 1) * dp_trip / sqrt(n()),
    ic95_sup   = media_trip + qt(0.975, n() - 1) * dp_trip / sqrt(n()),
    minimo     = min(minimo),
    maximo     = max(maximo),
    .groups = "drop"
  )

tab_residencia |>
  mutate(across(where(is.numeric), \(x) round(x, 1))) |>
  print(n = Inf)

# ---- 4. Nível 3: geral (12 medições) --------------------------------
tab_geral <- tab_medicao |>
  group_by(variavel) |>
  summarise(
    media    = mean(media),
    dp       = sd(tab_medicao$media[tab_medicao$variavel == cur_group()$variavel]),
    ic95_inf = media - qt(0.975, n() - 1) * dp / sqrt(n()),
    ic95_sup = media + qt(0.975, n() - 1) * dp / sqrt(n()),
    minimo   = min(minimo),
    maximo   = max(maximo),
    .groups = "drop"
  )

tab_geral |>
  mutate(across(where(is.numeric), \(x) round(x, 1))) |>
  print()

# ---- 5. Tabela formatada para o TCC (média ± DP) --------------------
fmt <- function(m, d, dig = 1) {
  paste0(format(round(m, dig), nsmall = dig, decimal.mark = ","), " ± ",
         format(round(d, dig), nsmall = dig, decimal.mark = ","))
}

tab_tcc <- bind_rows(
  tab_residencia |> transmute(variavel, grupo = as.character(residencia),
                              valor = fmt(media_trip, dp_trip)),
  tab_geral |> transmute(variavel, grupo = "Média geral",
                         valor = fmt(media, dp))
) |>
  pivot_wider(names_from = variavel, values_from = valor)

print(tab_tcc, width = Inf)

# ---- 6. Salvar tabelas ----------------------------------------------
write_csv2(tab_medicao,    "figuras/tab_medicao.csv")
write_csv2(tab_residencia, "figuras/tab_residencia.csv")
write_csv2(tab_geral,      "figuras/tab_geral.csv")
write_csv2(tab_tcc,        "figuras/tab_tcc_formatada.csv")

# ---- 7. Figura 1: boxplot por residência e coleta -------------------
fig1 <- ggplot(dados_long, aes(residencia, valor, fill = coleta_f)) +
  geom_boxplot(outlier.size = 0.6, alpha = 0.8) +
  facet_wrap(~ variavel, scales = "free_y", ncol = 2) +
  scale_fill_brewer(palette = "Set2") +
  labs(x = NULL, y = NULL, fill = NULL,
       title = "Parâmetros ambientais por residência e coleta",
       subtitle = "Santa Luzia, Cidade Estrutural (DF)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

fig1
ggsave("figuras/fig1_boxplot_residencias.png", fig1,
       width = 10, height = 10, dpi = 300, bg = "white")

# ---- 8. Figura 2: variação durante o monitoramento ------------------
fig2 <- ggplot(dados_long, aes(minuto, valor, colour = coleta_f)) +
  geom_line(linewidth = 0.6) +
  facet_grid(variavel ~ residencia, scales = "free_y", switch = "y") +
  scale_colour_brewer(palette = "Set2") +
  labs(x = "Minutos desde o início da medição", y = NULL, colour = NULL,
       title = "Variação dos parâmetros durante o monitoramento",
       subtitle = "Santa Luzia, Cidade Estrutural (DF)") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom",
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1))

fig2
ggsave("figuras/fig2_series_monitoramento.png", fig2,
       width = 12, height = 10, dpi = 300, bg = "white")
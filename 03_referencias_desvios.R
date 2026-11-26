# =====================================================================
# 03_referencias_desvios.R
# TCC Santa Luzia - Comparação com referências (Objetivo 3) e
# frequência, duração e magnitude dos desvios (Objetivo 4)
# =====================================================================

library(tidyverse)

dados <- read_rds("dados/dados_santa_luzia.rds")

INTERVALO <- 0.5   # minutos entre leituras (30 s)

# ---- 1. Critérios de referência -------------------------------------
criterios <- tribble(
  ~criterio,                                 ~variavel,     ~tipo,    ~limite, ~referencia,
  "Temperatura > 26 °C",                     "temperatura", "acima",  26,      "ANVISA RE 9/2003; ABNT NBR 17037:2023",
  "Umidade relativa < 40%",                  "umidade",     "abaixo", 40,      "ANVISA RE 9/2003",
  "Umidade relativa < 35%",                  "umidade",     "abaixo", 35,      "ABNT NBR 17037:2023",
  "Umidade relativa > 65%",                  "umidade",     "acima",  65,      "ANVISA RE 9/2003; ABNT NBR 17037:2023",
  "CO2 > 1.000 ppm",                         "co2",         "acima",  1000,    "ANVISA RE 9/2003",
  "Índice de calor > 32 °C (cautela extrema)", "ic",        "acima",  32,      "NOAA",
  "Índice de calor > 41 °C (perigo)",        "ic",          "acima",  41,      "NOAA",
  "Ponto de orvalho > 18 °C (desconforto)",  "orvalho",     "acima",  18,      "NWS (referência complementar)"
)

ordem <- criterios$criterio

# ---- 2. Avaliar cada leitura ----------------------------------------
dados_long <- dados |>
  select(residencia, coleta_f, minuto, temperatura, umidade, co2, ic, orvalho) |>
  pivot_longer(-c(residencia, coleta_f, minuto),
               names_to = "variavel", values_to = "valor")

avaliacao <- criterios |>
  left_join(dados_long, by = "variavel", relationship = "many-to-many") |>
  mutate(
    fora    = if_else(tipo == "acima", valor > limite, valor < limite),
    excesso = if_else(fora, abs(valor - limite), NA_real_),
    criterio = factor(criterio, levels = ordem)
  ) |>
  arrange(criterio, residencia, coleta_f, minuto)

# Maior sequência seguida de leituras fora da referência
maior_seq <- function(x) {
  r <- rle(x)
  if (any(r$values)) max(r$lengths[r$values]) else 0
}

# ---- 3. Desvios por medição (residência x coleta) -------------------
desv_medicao <- avaliacao |>
  group_by(criterio, referencia, residencia, coleta_f) |>
  summarise(
    n               = n(),
    n_fora          = sum(fora),
    pct_fora        = 100 * mean(fora),
    duracao_max_min = maior_seq(fora) * INTERVALO,
    excesso_medio   = if (any(fora)) mean(excesso, na.rm = TRUE) else 0,
    excesso_max     = if (any(fora)) max(excesso, na.rm = TRUE) else 0,
    .groups = "drop"
  )

# ---- 4. Desvios por residência (3 coletas juntas) -------------------
desv_residencia <- desv_medicao |>
  group_by(criterio, referencia, residencia) |>
  summarise(
    medicoes_com_desvio = paste0(sum(n_fora > 0), " de ", n()),
    pct_fora        = 100 * sum(n_fora) / sum(n),
    duracao_max_min = max(duracao_max_min),
    excesso_medio   = if (sum(n_fora) > 0)
      sum(excesso_medio * n_fora) / sum(n_fora) else 0,
    excesso_max     = max(excesso_max),
    .groups = "drop"
  )

# ---- 5. Desvios gerais (12 medições) --------------------------------
desv_geral <- desv_medicao |>
  group_by(criterio, referencia) |>
  summarise(
    medicoes_com_desvio = paste0(sum(n_fora > 0), " de ", n()),
    pct_fora        = 100 * sum(n_fora) / sum(n),
    duracao_max_min = max(duracao_max_min),
    excesso_medio   = if (sum(n_fora) > 0)
      sum(excesso_medio * n_fora) / sum(n_fora) else 0,
    excesso_max     = max(excesso_max),
    .groups = "drop"
  )

arred <- \(df) mutate(df, across(where(is.numeric), \(x) round(x, 1)))

print(arred(desv_geral), width = Inf)
print(arred(desv_residencia), n = Inf, width = Inf)

write_csv2(arred(desv_medicao),    "figuras/desvios_medicao.csv")
write_csv2(arred(desv_residencia), "figuras/desvios_residencia.csv")
write_csv2(arred(desv_geral),      "figuras/desvios_geral.csv")

# ---- 6. Figura 3: % do tempo fora da referência (mapa de calor) -----
fig3 <- ggplot(desv_residencia,
               aes(residencia, fct_rev(criterio), fill = pct_fora)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = paste0(round(pct_fora), "%")), size = 3.8) +
  scale_fill_distiller(palette = "Reds", direction = 1,
                       limits = c(0, 100), name = "% do tempo") +
  labs(x = NULL, y = NULL,
       title = "Percentual do tempo de monitoramento fora da referência",
       subtitle = "Santa Luzia, Cidade Estrutural (DF) | 3 coletas por residência") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())

fig3
ggsave("figuras/fig3_mapa_desvios.png", fig3,
       width = 10, height = 6, dpi = 300, bg = "white")

# ---- 7. Figura 4: índice de calor x faixas da NOAA ------------------
fig4 <- ggplot(dados, aes(residencia, ic, fill = coleta_f)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 32, ymax = 41,
           fill = "orange", alpha = 0.10) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 41, ymax = Inf,
           fill = "red", alpha = 0.10) +
  geom_hline(yintercept = c(32, 41), linetype = "dashed",
             colour = c("darkorange", "firebrick")) +
  geom_boxplot(outlier.size = 0.6, alpha = 0.85) +
  annotate("text", x = 0.5, y = c(32.3, 41.3), hjust = 0, size = 3.5,
           label = c("Cautela extrema (32 °C)", "Perigo (41 °C)"),
           colour = c("darkorange3", "firebrick")) +
  scale_fill_brewer(palette = "Set2") +
  labs(x = NULL, y = "Índice de calor (°C)", fill = NULL,
       title = "Índice de calor por residência e coleta",
       subtitle = "Faixas de alerta da NOAA") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

fig4
ggsave("figuras/fig4_indice_calor.png", fig4,
       width = 10, height = 6, dpi = 300, bg = "white")

# ---- 8. Figura 5: CO2 ao longo do monitoramento ---------------------
fig5 <- ggplot(dados, aes(minuto, co2, colour = coleta_f)) +
  geom_hline(yintercept = 1000, linetype = "dashed", colour = "firebrick") +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ residencia, ncol = 2) +
  scale_colour_brewer(palette = "Set2") +
  labs(x = "Minutos desde o início da medição", y = "CO2 (ppm)", colour = NULL,
       title = "Concentração de CO2 durante o monitoramento",
       subtitle = "Linha tracejada: 1.000 ppm (ANVISA RE 9/2003)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

fig5
ggsave("figuras/fig5_co2_series.png", fig5,
       width = 10, height = 7, dpi = 300, bg = "white")
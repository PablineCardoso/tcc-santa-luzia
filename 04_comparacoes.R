# =====================================================================
# 04_comparacoes.R
# TCC Santa Luzia - Comparação entre residências e entre coletas
# Unidade de análise: média de cada medição (4 casas x 3 coletas = 12)
# =====================================================================

library(tidyverse)

dados <- read_rds("dados/dados_santa_luzia.rds")

vars    <- c("temperatura", "umidade", "orvalho", "ic", "co2")
rotulos <- c("Temperatura (°C)", "Umidade relativa (%)",
             "Ponto de orvalho (°C)", "Índice de calor (°C)", "CO2 (ppm)")

# ---- 1. Médias de cada medição --------------------------------------
med <- dados |>
  group_by(residencia, coleta_f) |>
  summarise(across(all_of(vars), mean), .groups = "drop") |>
  pivot_longer(all_of(vars), names_to = "variavel", values_to = "media") |>
  mutate(variavel = factor(variavel, levels = vars, labels = rotulos))

# ---- 2. Testes por variável -----------------------------------------
testes <- med |>
  group_by(variavel) |>
  group_modify(\(d, ...) {
    # Friedman: casas comparadas, coletas como blocos (N = 3, k = 4)
    fr_casa <- friedman.test(media ~ residencia | coleta_f, data = d)
    # Friedman: coletas comparadas, casas como blocos (N = 4, k = 3)
    fr_dia  <- friedman.test(media ~ coleta_f | residencia, data = d)
    
    # ANOVA de dois fatores (sem interação) para partição da variância
    modelo <- lm(media ~ residencia + coleta_f, data = d)
    a      <- anova(modelo)
    ss     <- a$`Sum Sq`
    
    tibble(
      friedman_casa_chi2 = unname(fr_casa$statistic),
      friedman_casa_p    = fr_casa$p.value,
      kendall_W_casa     = unname(fr_casa$statistic) / (3 * (4 - 1)),
      friedman_dia_chi2  = unname(fr_dia$statistic),
      friedman_dia_p     = fr_dia$p.value,
      kendall_W_dia      = unname(fr_dia$statistic) / (4 * (3 - 1)),
      pct_var_casa       = 100 * ss[1] / sum(ss),
      pct_var_dia        = 100 * ss[2] / sum(ss),
      pct_var_residuo    = 100 * ss[3] / sum(ss),
      anova_casa_p       = a$`Pr(>F)`[1],
      anova_dia_p        = a$`Pr(>F)`[2],
      shapiro_residuos_p = shapiro.test(residuals(modelo))$p.value
    )
  }) |>
  ungroup()

testes |>
  mutate(across(where(is.numeric), \(x) round(x, 3))) |>
  print(width = Inf)

write_csv2(testes, "figuras/testes_comparacoes.csv")

# ---- 3. Figura 6: médias por coleta em cada casa --------------------
# Linhas paralelas = efeito do dia; linhas separadas = efeito da casa
fig6 <- ggplot(med, aes(coleta_f, media, colour = residencia,
                        group = residencia)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  facet_wrap(~ variavel, scales = "free_y", ncol = 2) +
  scale_colour_brewer(palette = "Dark2") +
  labs(x = NULL, y = "Média da medição", colour = NULL,
       title = "Médias por coleta em cada residência",
       subtitle = "Santa Luzia, Cidade Estrutural (DF)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 15, hjust = 1))

fig6
ggsave("figuras/fig6_medias_coletas.png", fig6,
       width = 10, height = 9, dpi = 300, bg = "white")

# ---- 4. Figura 7: partição da variância -----------------------------
fig7 <- testes |>
  select(variavel, Residência = pct_var_casa, Coleta = pct_var_dia,
         Resíduo = pct_var_residuo) |>
  pivot_longer(-variavel, names_to = "fonte", values_to = "pct") |>
  mutate(fonte = factor(fonte, levels = c("Resíduo", "Residência", "Coleta"))) |>
  ggplot(aes(pct, fct_rev(variavel), fill = fonte)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = ifelse(pct >= 5, paste0(round(pct), "%"), "")),
            position = position_stack(vjust = 0.5), size = 3.6) +
  scale_fill_manual(values = c(Coleta = "#E69F00", Residência = "#56B4E9",
                               Resíduo = "grey80")) +
  labs(x = "% da variação total", y = NULL, fill = NULL,
       title = "Quanto da variação vem da residência e quanto vem do dia?") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

fig7
ggsave("figuras/fig7_particao_variancia.png", fig7,
       width = 9, height = 5, dpi = 300, bg = "white")
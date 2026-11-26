# =====================================================================
# 05_horario_sensibilidade.R
# TCC Santa Luzia - Efeito do horário da medição e análise de
# sensibilidade (exclusão dos 5 minutos iniciais de estabilização)
# =====================================================================

library(tidyverse)

dados <- read_rds("dados/dados_santa_luzia.rds")

# ---- 1. Médias de cada medição com o horário médio ------------------
med <- dados |>
  group_by(residencia, coleta_f) |>
  summarise(
    hora_media  = mean(hora),
    temperatura = mean(temperatura),
    ic          = mean(ic),
    .groups = "drop"
  ) |>
  arrange(coleta_f, hora_media)

print(med |> mutate(across(where(is.numeric), \(x) round(x, 2))))

# ---- 2. Correlação geral: temperatura x horário ---------------------
cor.test(med$hora_media, med$temperatura,
         method = "spearman", exact = FALSE)

cor.test(med$hora_media, med$ic,
         method = "spearman", exact = FALSE)

# ---- 3. Correlação dentro de cada dia -------------------------------
# Em cada dia, as casas foram medidas em sequência
por_dia <- med |>
  group_by(coleta_f) |>
  summarise(
    inicio   = min(hora_media),
    fim      = max(hora_media),
    rho_temp = cor(hora_media, temperatura, method = "spearman"),
    amplitude_temp = max(temperatura) - min(temperatura),
    .groups = "drop"
  )

print(por_dia |> mutate(across(where(is.numeric), \(x) round(x, 2))))

# ---- 4. Modelo: horário controlando pelo dia ------------------------
modelo_hora <- lm(temperatura ~ hora_media + coleta_f, data = med)
summary(modelo_hora)

# ---- 5. Análise de sensibilidade: sem os 5 minutos iniciais ---------
sens <- dados |>
  pivot_longer(c(temperatura, umidade, orvalho, ic, co2),
               names_to = "variavel", values_to = "valor") |>
  group_by(variavel, residencia, coleta_f) |>
  summarise(
    media_total = mean(valor),
    media_sem5  = mean(valor[minuto >= 5]),
    .groups = "drop"
  ) |>
  mutate(diferenca = media_sem5 - media_total)

sens_resumo <- sens |>
  group_by(variavel) |>
  summarise(
    dif_media = mean(diferenca),
    dif_min   = min(diferenca),
    dif_max   = max(diferenca),
    .groups = "drop"
  )

print(sens_resumo |> mutate(across(where(is.numeric), \(x) round(x, 2))))

write_csv2(sens, "figuras/sensibilidade_5min.csv")

# ---- 6. Figura 8: temperatura x horário da medição ------------------
fig8 <- ggplot(med, aes(hora_media, temperatura, colour = coleta_f)) +
  geom_hline(yintercept = 26, linetype = "dashed", colour = "seagreen4") +
  geom_line(linewidth = 0.8) +
  geom_point(size = 3) +
  geom_text(aes(label = str_remove(residencia, "Residência ")),
            vjust = -1, size = 3.5, show.legend = FALSE) +
  scale_colour_brewer(palette = "Set2") +
  scale_x_continuous(breaks = 9:16, labels = paste0(9:16, "h")) +
  coord_cartesian(ylim = c(25, 39)) +
  labs(x = "Horário médio da medição", y = "Temperatura média (°C)",
       colour = NULL,
       title = "Temperatura média de cada medição segundo o horário",
       subtitle = "Números: residência | Linha tracejada: 26 °C (ANVISA RE 9/2003)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

fig8
ggsave("figuras/fig8_temperatura_horario.png", fig8,
       width = 9, height = 6, dpi = 300, bg = "white")
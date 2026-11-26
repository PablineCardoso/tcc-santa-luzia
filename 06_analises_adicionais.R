# =====================================================================
# 06_analises_adicionais.R
# TCC Santa Luzia - Análises adicionais
#   A. Pós-teste entre coletas (Tukey e Conover)
#   B. Modelo linear misto com todas as leituras e autocorrelação AR(1)
#   C. Índices de desconforto complementares (Thom e Humidex)
# =====================================================================

library(tidyverse)
library(nlme)

# ---- 0. Dados -------------------------------------------------------
dados <- read_rds("dados/dados_santa_luzia.rds") |>
  arrange(residencia, coleta_f, data_hora) |>
  group_by(residencia, coleta_f) |>
  mutate(ordem = row_number()) |>                      # ordem da leitura
  ungroup() |>
  mutate(medicao = interaction(residencia, coleta_f,   # 12 medições
                               drop = TRUE, sep = " | "))

vars    <- c("temperatura", "umidade", "orvalho", "ic", "co2")
rotulos <- c(temperatura = "Temperatura (°C)",
             umidade     = "Umidade relativa (%)",
             orvalho     = "Ponto de orvalho (°C)",
             ic          = "Índice de calor (°C)",
             co2         = "CO2 (ppm)")

arred <- \(df, d = 3) mutate(df, across(where(is.numeric), \(x) round(x, d)))

# =====================================================================
# PARTE A - PÓS-TESTE ENTRE AS COLETAS
# =====================================================================

med <- dados |>
  group_by(residencia, coleta_f) |>
  summarise(across(all_of(vars), mean), .groups = "drop") |>
  pivot_longer(all_of(vars), names_to = "variavel", values_to = "media")

# ---- A1. Tukey HSD (a partir da ANOVA de dois fatores) --------------
tukey <- med |>
  group_by(variavel) |>
  group_modify(\(d, ...) {
    tk <- TukeyHSD(aov(media ~ residencia + coleta_f, data = d),
                   which = "coleta_f")$coleta_f
    tibble(
      comparacao = rownames(tk),
      diferenca  = tk[, "diff"],
      ic95_inf   = tk[, "lwr"],
      ic95_sup   = tk[, "upr"],
      p_ajustado = tk[, "p adj"]
    )
  }) |>
  ungroup() |>
  mutate(variavel = unname(rotulos[variavel]))

print(arred(tukey), n = Inf, width = Inf)
write_csv2(arred(tukey), "figuras/posteste_tukey.csv")

# ---- A2. Conover (pós-teste não paramétrico do Friedman) ------------
if (requireNamespace("PMCMRplus", quietly = TRUE)) {
  conover <- med |>
    group_by(variavel) |>
    group_modify(\(d, ...) {
      ct <- PMCMRplus::frdAllPairsConoverTest(
        y = d$media, groups = d$coleta_f, blocks = d$residencia,
        p.adjust.method = "holm")
      as.data.frame(as.table(ct$p.value)) |>
        filter(!is.na(Freq)) |>
        transmute(comparacao = paste(Var1, "x", Var2), p_holm = Freq)
    }) |>
    ungroup() |>
    mutate(variavel = unname(rotulos[variavel]))
  
  print(arred(conover), n = Inf, width = Inf)
  write_csv2(arred(conover), "figuras/posteste_conover.csv")
} else {
  message("Instale o pacote PMCMRplus: install.packages('PMCMRplus')")
}

# =====================================================================
# PARTE B - MODELO LINEAR MISTO COM AS 744 LEITURAS
# Efeitos fixos: residência e coleta
# Efeito aleatório: medição (casa x dia)
# Correlação AR(1): leituras seguidas dentro da mesma medição
# =====================================================================

ajustar_misto <- function(v) {
  f <- reformulate(c("residencia", "coleta_f"), response = v)
  
  m <- tryCatch(
    lme(f, random = ~ 1 | medicao,
        correlation = corAR1(form = ~ ordem | medicao),
        data = dados, method = "REML",
        control = lmeControl(opt = "optim", maxIter = 200, msMaxIter = 200)),
    error = function(e) { message("Falha em ", v, ": ", e$message); NULL }
  )
  if (is.null(m)) return(tibble(variavel = rotulos[[v]]))
  
  a   <- anova(m, type = "marginal")
  vc  <- as.numeric(VarCorr(m)[, "Variance"])
  phi <- coef(m$modelStruct$corStruct, unconstrained = FALSE)
  
  # Modelo "ingênuo": trata as 744 leituras como independentes
  ing <- anova(lm(f, data = dados))
  
  tibble(
    variavel        = rotulos[[v]],
    F_casa          = a["residencia", "F-value"],
    p_casa          = a["residencia", "p-value"],
    F_dia           = a["coleta_f", "F-value"],
    p_dia           = a["coleta_f", "p-value"],
    gl_denominador  = a["coleta_f", "denDF"],
    phi_AR1         = unname(phi),          # autocorrelação entre leituras
    icc_medicao     = vc[1] / sum(vc),      # % da variância entre medições
    p_casa_ingenuo  = ing["residencia", "Pr(>F)"],
    p_dia_ingenuo   = ing["coleta_f", "Pr(>F)"]
  )
}

misto <- map_dfr(vars, ajustar_misto)

print(arred(misto, 4), width = Inf)
write_csv2(arred(misto, 4), "figuras/modelo_misto.csv")

# =====================================================================
# PARTE C - ÍNDICES DE DESCONFORTO COMPLEMENTARES
# Thom (IDT) = T - (0,55 - 0,0055 x UR) x (T - 14,5)
# Humidex    = T + 0,5555 x (e - 10), e = pressão de vapor (hPa)
# =====================================================================

dados <- dados |>
  mutate(
    thom    = temperatura - (0.55 - 0.0055 * umidade) * (temperatura - 14.5),
    e_hpa   = 6.11 * exp(5417.7530 * (1 / 273.16 - 1 / (273.15 + orvalho))),
    humidex = temperatura + 0.5555 * (e_hpa - 10),
    
    cat_noaa = cut(ic, c(-Inf, 27, 32, 41, 54, Inf), right = FALSE,
                   labels = c("Sem alerta", "Cautela", "Cautela extrema",
                              "Perigo", "Perigo extremo")),
    cat_thom = cut(thom, c(-Inf, 21, 24, 27, 29, 32, Inf), right = FALSE,
                   labels = c("Sem desconforto",
                              "Menos de 50% com desconforto",
                              "Mais de 50% com desconforto",
                              "Maioria com desconforto",
                              "Desconforto muito forte",
                              "Emergência médica")),
    cat_humidex = cut(humidex, c(-Inf, 30, 40, 46, Inf), right = FALSE,
                      labels = c("Pouco ou nenhum desconforto",
                                 "Algum desconforto",
                                 "Grande desconforto",
                                 "Perigoso"))
  )

# ---- C1. Médias dos índices por residência e geral ------------------
indices_res <- dados |>
  group_by(residencia) |>
  summarise(across(c(ic, thom, humidex),
                   list(media = mean, dp = sd), .names = "{.col}_{.fn}"),
            .groups = "drop")

indices_geral <- dados |>
  summarise(across(c(ic, thom, humidex),
                   list(media = mean, dp = sd), .names = "{.col}_{.fn}")) |>
  mutate(residencia = "Média geral")

indices_tab <- bind_rows(indices_res |> mutate(residencia = as.character(residencia)),
                         indices_geral)
print(arred(indices_tab, 1), width = Inf)

# ---- C2. % do tempo em cada categoria de cada índice ----------------
pct_cat <- function(col, nome) {
  dados |>
    count(categoria = {{ col }}, .drop = FALSE) |>
    mutate(indice = nome, pct = 100 * n / sum(n),
           categoria = as.character(categoria))
}

categorias <- bind_rows(
  pct_cat(cat_noaa,    "NOAA (índice de calor)"),
  pct_cat(cat_thom,    "Thom (IDT)"),
  pct_cat(cat_humidex, "Humidex")
) |>
  select(indice, categoria, n, pct)

print(arred(categorias, 1), n = Inf)
write_csv2(arred(categorias, 1), "figuras/indices_categorias.csv")

# ---- C3. Concordância entre os índices (Spearman) -------------------
cor(dados[, c("ic", "thom", "humidex")], method = "spearman") |> round(3)

# ---- C4. Figura 9: os três índices por residência -------------------
niveis <- c("NOAA - índice de calor (°C)", "Thom - IDT (°C)", "Humidex")

ind_long <- dados |>
  select(residencia, coleta_f, ic, thom, humidex) |>
  pivot_longer(c(ic, thom, humidex), names_to = "indice", values_to = "valor") |>
  mutate(indice = factor(recode(indice,
                                ic      = niveis[1],
                                thom    = niveis[2],
                                humidex = niveis[3]),
                         levels = niveis))

limiares <- tribble(
  ~indice,    ~valor, ~rotulo,
  niveis[1],  32,     "Cautela extrema",
  niveis[1],  41,     "Perigo",
  niveis[2],  27,     "Maioria com desconforto",
  niveis[2],  29,     "Desconforto muito forte",
  niveis[3],  40,     "Grande desconforto",
  niveis[3],  46,     "Perigoso"
) |>
  mutate(indice = factor(indice, levels = niveis))

fig9 <- ggplot(ind_long, aes(residencia, valor, fill = coleta_f)) +
  geom_boxplot(outlier.size = 0.5, alpha = 0.85) +
  geom_hline(data = limiares, aes(yintercept = valor),
             linetype = "dashed", colour = "firebrick") +
  geom_text(data = limiares, aes(x = 0.5, y = valor, label = rotulo),
            inherit.aes = FALSE, hjust = 0, vjust = -0.4,
            size = 3, colour = "firebrick") +
  facet_wrap(~ indice, ncol = 1, scales = "free_y") +
  scale_fill_brewer(palette = "Set2") +
  labs(x = NULL, y = NULL, fill = NULL,
       title = "Índices de desconforto térmico por residência e coleta",
       subtitle = "Linhas tracejadas: limiares de cada índice") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

fig9
ggsave("figuras/fig9_indices_desconforto.png", fig9,
       width = 10, height = 10, dpi = 300, bg = "white")

# ---- Salvar a base com os novos índices -----------------------------
write_rds(dados, "dados/dados_santa_luzia_indices.rds")
# =============================================================
# 03_eda.R — Análise exploratória com atenção ao painel temporal
# =============================================================

source("src/00_setup.r")
base <- readRDS("data/processed/base_analise.rds")

vars_num <- c("DY","ROE_lag1","DIV_LIQ_EBITDA_lag1",
              "MARGEM_LIQ_lag1","TAMANHO_lag1","FCO_AT_lag1")

# 1) Tabela descritiva
tab_desc <- base %>%
  select(all_of(vars_num)) %>%
  summarise(across(everything(),
                   list(media   = ~ mean(.x),
                        mediana = ~ median(.x),
                        dp      = ~ sd(.x),
                        min     = ~ min(.x),
                        q25     = ~ quantile(.x, .25),
                        q75     = ~ quantile(.x, .75),
                        max     = ~ max(.x),
                        assimet = ~ e1071::skewness(.x),
                        curtose = ~ e1071::kurtosis(.x)))) %>%
  pivot_longer(everything(),
               names_to = c("variavel","estatistica"),
               names_sep = "_(?=[^_]+$)") %>%
  pivot_wider(names_from = estatistica, values_from = value)
write_csv(tab_desc, "outputs/tabelas/tabela_descritiva.csv")

# 2) Distribuição da resposta
p_hist <- ggplot(base, aes(x = DY)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 40, fill = "#2c7fb8", color = "white") +
  geom_density(color = "#d7301f", linewidth = 1) +
  labs(title = "Distribuição do Dividend Yield",
       subtitle = "Assimetria positiva típica de variáveis Gamma",
       x = "Dividend Yield", y = "Densidade")

p_box <- ggplot(base, aes(y = DY, x = "")) +
  geom_boxplot(fill = "#a6bddb", outlier.color = "#d7301f") +
  labs(title = "Boxplot do Dividend Yield", x = "", y = "DY")

ggsave("outputs/figuras/dist_dy.png", p_hist / p_box,
       width = 8, height = 8, dpi = 300)

# 3) QQ-plot contra Gamma ajustada
fit_gamma <- MASS::fitdistr(base$DY, "gamma")
p_qq <- ggplot(base, aes(sample = DY)) +
  stat_qq(distribution = stats::qgamma,
          dparams = list(shape = fit_gamma$estimate["shape"],
                         rate  = fit_gamma$estimate["rate"])) +
  stat_qq_line(distribution = stats::qgamma,
               dparams = list(shape = fit_gamma$estimate["shape"],
                              rate  = fit_gamma$estimate["rate"]),
               color = "#d7301f") +
  labs(title = "QQ-plot: DY vs. Gamma ajustada",
       x = "Quantis teóricos (Gamma)", y = "Quantis observados")
ggsave("outputs/figuras/qq_gamma.png", p_qq,
       width = 7, height = 6, dpi = 300)

# 4) Relação Y ~ cada preditora
plots_x <- lapply(vars_num[-1], function(v) {
  ggplot(base, aes(x = .data[[v]], y = DY)) +
    geom_point(alpha = .35, color = "#2c7fb8") +
    geom_smooth(method = "lm", formula = y ~ x,
                color = "#d7301f", se = TRUE) +
    labs(title = glue("DY vs. {v}"), x = v, y = "DY")
})
ggsave("outputs/figuras/dispersao_preditoras.png",
       wrap_plots(plots_x, ncol = 2),
       width = 10, height = 10, dpi = 300)

# 5) DY por nível de governança
p_gov <- ggplot(base, aes(x = GOVERNANCA, y = DY, fill = GOVERNANCA)) +
  geom_boxplot(alpha = .8, outlier.color = "#d7301f") +
  scale_fill_brewer(palette = "Blues") +
  labs(title = "DY por nível de governança", x = "Governança", y = "DY") +
  theme(legend.position = "none")
ggsave("outputs/figuras/dy_governanca.png", p_gov,
       width = 8, height = 5, dpi = 300)

# 6) Matriz de correlação e VIF
mat_cor <- cor(base %>% select(all_of(vars_num)), use = "pairwise.complete.obs")
png("outputs/figuras/matriz_correlacao.png",
    width = 900, height = 800, res = 120)
corrplot(mat_cor, method = "color", type = "upper",
         addCoef.col = "black", number.cex = .8,
         tl.col = "black", tl.srt = 45)
dev.off()

modelo_aux <- lm(log(DY) ~ ROE_lag1 + DIV_LIQ_EBITDA_lag1 + MARGEM_LIQ_lag1 +
                   TAMANHO_lag1 + GOVERNANCA + FCO_AT_lag1, data = base)
vif_vals <- car::vif(modelo_aux)
write.csv(vif_vals, "outputs/tabelas/vif.csv")

# 7) Mapa de ausentes
p_miss <- naniar::gg_miss_var(base %>% select(all_of(vars_num))) +
  labs(title = "Valores ausentes por variável")
ggsave("outputs/figuras/mapa_ausentes.png", p_miss,
       width = 7, height = 5, dpi = 300)

# =============================================================
# 8) ANÁLISE TEMPORAL (nova — exigida pela estrutura de painel)
# =============================================================

# 8a) DY médio por ano (choques macro comuns)
dy_ano <- base %>%
  group_by(ANO) %>%
  summarise(media = mean(DY),
            li = mean(DY) - 1.96 * sd(DY) / sqrt(n()),
            ls = mean(DY) + 1.96 * sd(DY) / sqrt(n())) %>%
  ungroup()
p_dy_ano <- ggplot(dy_ano, aes(x = ANO, y = media)) +
  geom_line(color = "#2c7fb8", linewidth = 1) +
  geom_point(color = "#d7301f", size = 2) +
  geom_ribbon(aes(ymin = li, ymax = ls), alpha = 0.2, fill = "#2c7fb8") +
  labs(title = "DY médio por ano (choques macro)",
       x = "Ano", y = "DY médio") +
  scale_x_continuous(breaks = ANOS_ESTUDO)
ggsave("outputs/figuras/dy_por_ano.png", p_dy_ano,
       width = 8, height = 5, dpi = 300)

# 8b) Trajetórias individuais (persistência de alpha_i)
top_firms <- base %>% count(CNPJ_CIA, sort = TRUE) %>% slice_head(n = 20) %>% pull(CNPJ_CIA)
p_traj <- base %>% filter(CNPJ_CIA %in% top_firms) %>%
  ggplot(aes(x = ANO, y = DY, group = CNPJ_CIA)) +
  geom_line(alpha = 0.35, color = "#2c7fb8") +
  geom_point(alpha = 0.5, size = 1, color = "#d7301f") +
  labs(title = "Trajetórias individuais de DY",
       subtitle = "Persistência da heterogeneidade não observada",
       x = "Ano", y = "DY")
ggsave("outputs/figuras/trajetorias_dy.png", p_traj,
       width = 9, height = 5, dpi = 300)

# 8c) ACF dos resíduos por firma (dependência serial)
fit_glm_aux <- glm(DY ~ ROE_lag1 + DIV_LIQ_EBITDA_lag1 + MARGEM_LIQ_lag1 +
                     TAMANHO_lag1 + GOVERNANCA + FCO_AT_lag1 + factor(ANO),
                   family = Gamma(link = "log"), data = base)
res_df <- base %>% mutate(res = residuals(fit_glm_aux, type = "deviance"))

# ACF agregada: média das ACFs por firma (firmas com >= 4 obs)
acf_por_firma <- res_df %>% group_by(CNPJ_CIA) %>%
  filter(n() >= 4) %>%
  summarise(acf1 = tryCatch(acf(res, plot = FALSE, lag.max = 1)$acf[2],
                            error = function(e) NA_real_)) %>%
  ungroup() %>% summarise(acf1_media = mean(acf1, na.rm = TRUE))
write_csv(acf_por_firma, "outputs/tabelas/acf_residuos.csv")

png("outputs/figuras/acf_residuos.png", width = 800, height = 500, res = 120)
acf(res_df$res, main = "ACF dos resíduos (GLM Gamma(log) com factor(ANO))")
dev.off()

cat("✔ EDA concluída. ACF(1) média por firma:",
    round(acf_por_firma$acf1_media, 3), "\n")
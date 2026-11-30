# =============================================================
# 03_eda.r — Análise exploratória da base REAL (2018–2024)
# =============================================================

source("src/00_setup.r")
base <- readRDS("data/processed/base_analise.rds")

vars_num <- c("DY", "ROE_lag1", "DL_AT_lag1", "MARGEM_lag1", "TAMANHO_lag1", "FCO_AT_lag1")
rotulos  <- c(DY = "DY", ROE_lag1 = "ROE (t-1)", DL_AT_lag1 = "DL/AT (t-1)",
              MARGEM_lag1 = "Margem líq. (t-1)", TAMANHO_lag1 = "ln(Ativo) (t-1)",
              FCO_AT_lag1 = "FCO/AT (t-1)")

# 1) Tabela descritiva -----------------------------------------
tab_desc <- base |>
  select(all_of(vars_num)) |>
  pivot_longer(everything(), names_to = "variavel") |>
  group_by(variavel) |>
  summarise(n = n(), media = mean(value), mediana = median(value), dp = sd(value),
            min = min(value), q25 = quantile(value, .25), q75 = quantile(value, .75),
            max = max(value), assimetria = e1071::skewness(value),
            curtose = e1071::kurtosis(value), .groups = "drop") |>
  mutate(variavel = factor(variavel, levels = vars_num)) |> arrange(variavel)
write_csv(tab_desc, "outputs/tabelas/tabela_descritiva.csv")

tab_cat <- bind_rows(
  base |> count(nivel = as.character(GOVERNANCA)) |> mutate(variavel = "Governança"),
  base |> count(nivel = as.character(SETOR_MACRO)) |> mutate(variavel = "Macro-setor")) |>
  group_by(variavel) |> mutate(pct = 100 * n / sum(n)) |> ungroup()
write_csv(tab_cat, "outputs/tabelas/tabela_categoricas.csv")

dy_grupo <- bind_rows(
  base |> group_by(nivel = as.character(GOVERNANCA)) |>
    summarise(n = n(), media = mean(DY), mediana = median(DY), dp = sd(DY)) |>
    mutate(variavel = "Governança"),
  base |> group_by(nivel = as.character(SETOR_MACRO)) |>
    summarise(n = n(), media = mean(DY), mediana = median(DY), dp = sd(DY)) |>
    mutate(variavel = "Macro-setor"),
  base |> group_by(nivel = as.character(ANO)) |>
    summarise(n = n(), media = mean(DY), mediana = median(DY), dp = sd(DY)) |>
    mutate(variavel = "Ano"))
write_csv(dy_grupo, "outputs/tabelas/dy_por_grupo.csv")

# 2) Distribuição da resposta + QQ contra Gamma ajustada --------
fit_g <- MASS::fitdistr(base$DY, "gamma", lower = c(1e-3, 1e-3))
p_hist <- ggplot(base, aes(DY)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50,
                 fill = COR_PRINCIPAL, color = "white") +
  stat_function(fun = dgamma, args = list(shape = fit_g$estimate["shape"],
                                          rate = fit_g$estimate["rate"]),
                color = COR_DESTAQUE, linewidth = 0.9) +
  scale_x_continuous(labels = percent) +
  labs(title = "(a) Distribuição do DY", subtitle = "Curva: Gamma ajustada por MV (marginal)",
       x = "Dividend yield", y = "Densidade")
p_log <- ggplot(base, aes(log(DY))) +
  geom_histogram(bins = 50, fill = COR_PRINCIPAL, color = "white") +
  labs(title = "(b) Distribuição de log(DY)", x = "log(DY)", y = "Frequência")
p_qq <- ggplot(base, aes(sample = DY)) +
  stat_qq(distribution = qgamma, alpha = .35, color = COR_PRINCIPAL,
          dparams = list(shape = fit_g$estimate["shape"], rate = fit_g$estimate["rate"])) +
  stat_qq_line(distribution = qgamma, color = COR_DESTAQUE,
               dparams = list(shape = fit_g$estimate["shape"], rate = fit_g$estimate["rate"])) +
  labs(title = "(c) QQ-plot marginal vs. Gamma", x = "Quantis teóricos", y = "Quantis observados")
salvar_fig("dist_dy.png", p_hist + p_log + p_qq, w = 12, h = 4)

# 3) Relação média–variância (justificativa da função de variância)
#    Agrupa por (ano x macro-setor x governança) e regride log s^2 em log ybar.
mv <- base |> group_by(ANO, SETOR_MACRO, GOVERNANCA) |>
  filter(n() >= 8) |> summarise(m = mean(DY), v = var(DY), n = n(), .groups = "drop")
fit_mv <- lm(log(v) ~ log(m), data = mv, weights = n)
mv_coef <- tibble(inclinacao = coef(fit_mv)[2],
                  ic_inf = confint(fit_mv)[2, 1], ic_sup = confint(fit_mv)[2, 2],
                  n_grupos = nrow(mv))
write_csv(mv_coef, "outputs/tabelas/media_variancia.csv")
p_mv <- ggplot(mv, aes(log(m), log(v))) +
  geom_point(aes(size = n), alpha = .5, color = COR_PRINCIPAL) +
  geom_smooth(method = "lm", formula = y ~ x, mapping = aes(weight = n),
              color = COR_DESTAQUE, se = TRUE) +
  labs(title = "Relação média–variância do DY",
       subtitle = sprintf("Inclinação = %.2f (IC95%%: %.2f; %.2f). Gaussiana: 0 · Gamma: 2 · Inv. Gaussiana: 3",
                          mv_coef$inclinacao, mv_coef$ic_inf, mv_coef$ic_sup),
       x = "log(média do grupo)", y = "log(variância do grupo)", size = "n")
salvar_fig("media_variancia.png", p_mv, w = 7, h = 5)

# 4) log(DY) vs. preditoras (escala do preditor linear, com LOESS)
plots_x <- lapply(vars_num[-1], function(v) {
  ggplot(base, aes(.data[[v]], log(DY))) +
    geom_point(alpha = .2, size = .8, color = COR_PRINCIPAL) +
    geom_smooth(method = "loess", formula = y ~ x, color = COR_DESTAQUE, se = TRUE, span = .75) +
    labs(x = rotulos[[v]], y = "log(DY)")
})
salvar_fig("dispersao_preditoras.png",
           wrap_plots(plots_x, ncol = 3) +
             plot_annotation(title = "log(DY) versus preditoras defasadas (curva LOESS)"),
           w = 11, h = 6.5)

# 5) DY por governança e por macro-setor (escala log)
p_gov <- ggplot(base, aes(GOVERNANCA, DY)) +
  geom_boxplot(fill = "#a9cce3", outlier.alpha = .3) +
  scale_y_log10(labels = percent) + labs(title = "(a) Governança", x = NULL, y = "DY (escala log)")
p_set <- ggplot(base, aes(reorder(SETOR_MACRO, DY, median), DY)) +
  geom_boxplot(fill = "#a9cce3", outlier.alpha = .3) + coord_flip() +
  scale_y_log10(labels = percent) + labs(title = "(b) Macro-setor", x = NULL, y = "DY (escala log)")
salvar_fig("dy_governanca_setor.png", p_gov + p_set, w = 11, h = 4.5)

# 6) Correlações e VIF ------------------------------------------
mat_cor <- cor(base |> select(all_of(vars_num)) |> mutate(DY = log(DY)) |>
                 rename(`log(DY)` = DY), method = "spearman")
png("outputs/figuras/matriz_correlacao.png", width = 1100, height = 1000, res = 160)
corrplot(mat_cor, method = "color", type = "upper", addCoef.col = "black",
         number.cex = .75, tl.col = "black", tl.srt = 45,
         col = colorRampPalette(c(COR_DESTAQUE, "white", COR_PRINCIPAL))(200))
dev.off()
write.csv(round(mat_cor, 3), "outputs/tabelas/correlacao_spearman.csv")

modelo_aux <- lm(log(DY) ~ ROE_lag1 + DL_AT_lag1 + MARGEM_lag1 + TAMANHO_lag1 +
                   FCO_AT_lag1 + GOVERNANCA + SETOR_MACRO, data = base)
vif_vals <- car::vif(modelo_aux)
write.csv(vif_vals, "outputs/tabelas/vif.csv")

# 7) Dimensão temporal ------------------------------------------
dy_ano <- base |> group_by(ANO) |>
  summarise(mediana = median(DY), q25 = quantile(DY, .25), q75 = quantile(DY, .75), n = n())
p_ano <- ggplot(dy_ano, aes(ANO, mediana)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), fill = COR_PRINCIPAL, alpha = .2) +
  geom_line(color = COR_PRINCIPAL, linewidth = 1) + geom_point(color = COR_DESTAQUE) +
  geom_text(aes(label = paste0("n=", n)), vjust = -1, size = 3, color = COR_NEUTRA) +
  scale_y_continuous(labels = percent) + scale_x_continuous(breaks = ANOS_ESTUDO) +
  labs(title = "(a) DY por ano: mediana e intervalo interquartil", x = NULL, y = "DY")

set.seed(SEED)
firmas_long <- base |> count(CNPJ_CIA) |> filter(n == 7) |> slice_sample(n = 25) |> pull(CNPJ_CIA)
p_traj <- base |> filter(CNPJ_CIA %in% firmas_long) |>
  ggplot(aes(ANO, DY, group = CNPJ_CIA)) +
  geom_line(alpha = .4, color = COR_PRINCIPAL) +
  scale_y_log10(labels = percent) + scale_x_continuous(breaks = ANOS_ESTUDO) +
  labs(title = "(b) Trajetórias de 25 firmas observadas em todos os anos",
       x = NULL, y = "DY (escala log)")
salvar_fig("dy_temporal.png", p_ano + p_traj, w = 12, h = 4.5)

cat("✔ EDA concluída. Inclinação média–variância:", round(mv_coef$inclinacao, 2), "\n")

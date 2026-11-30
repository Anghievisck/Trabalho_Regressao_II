# =============================================================
# 06_avaliacao_preditiva.r — Avaliação fora da amostra (holdout 2024)
# -------------------------------------------------------------
# O holdout é usado UMA única vez, depois de a especificação ter sido
# fixada em 04_modelagem.r. Todos os modelos são reajustados em
# 2018–2023 e preveem 2024 (covariáveis de 2024 conhecidas ao fim de 2023).
# Inclui: métricas, calibração, cobertura de intervalos de predição
# e decomposição viés-variância via bootstrap por firma.
# =============================================================

source("src/00_setup.r")
source("src/funcoes_modelagem.r")
treino  <- readRDS("data/processed/treino.rds")
holdout <- readRDS("data/processed/holdout.rds")
base    <- readRDS("data/processed/base_analise.rds")
esp     <- readRDS("outputs/modelos/especificacao_final.rds")
anos_tr <- sort(unique(treino$ANO))

modelos_teste <- list(
  list(nome = "C0: nulo",                        f = CANDIDATOS[["C0: nulo"]],  fam = "Gamma"),
  list(nome = "C3: estático completo",           f = CANDIDATOS[[ESTATICO]],    fam = "Gamma"),
  list(nome = "T1: transição completo",          f = CANDIDATOS[[TRANSICAO1]],  fam = "Gamma"),
  list(nome = paste0("Final: ", esp$nome),       f = esp$formula,               fam = "Gamma"),
  list(nome = "Final com Normal inversa",        f = esp$formula,               fam = "Normal inversa"),
  list(nome = "Final com Normal",                f = esp$formula,               fam = "Normal"),
  list(nome = "T5: mais complexo",               f = CANDIDATOS[["T5: T1 splines (gl = 6) + setor x contábeis"]], fam = "Gamma")
)

pred_hold <- list()
res_hold <- purrr::map_dfr(modelos_teste, function(m) {
  fam <- FAMILIAS[[m$fam]]
  fit <- ajustar(m$f, fam, treino)
  mu  <- prever(fit, holdout, anos_tr)
  pred_hold[[m$nome]] <<- tibble(nome = m$nome, y = holdout$DY, mu = mu, phi = phi_hat(fit),
                                 familia = m$fam)
  avaliar(holdout$DY, mu, fam, phi_hat(fit)) |>
    mutate(modelo = m$nome, familia = m$fam, p = length(coef(fit)), .before = 1)
})

# Referência ingênua: DY da firma em 2023 (persistência), quando disponível
# DY_ant (calculado em 02) = DY da firma em 2023; o ingênuo exige DY_2023 > 0
h_ing  <- holdout
fin    <- pred_hold[[paste0("Final: ", esp$nome)]]
sub    <- !is.na(h_ing$DY_ant) & h_ing$DY_ant > 0
res_ing <- bind_rows(
  metricas(h_ing$DY[sub], h_ing$DY_ant[sub]) |> mutate(modelo = "Ingênuo: DY da firma em 2023"),
  metricas(h_ing$DY[sub], fin$mu[sub])       |> mutate(modelo = "Final (mesmo subconjunto)"))
write_csv(res_ing, "outputs/tabelas/holdout_vs_ingenuo.csv")

write_csv(res_hold, "outputs/tabelas/holdout_2024.csv")
tabela_tex(res_hold |> transmute(Modelo = modelo, `Família` = familia, p, n,
                                 `RMSE (p.p.)` = 100 * RMSE, `MAE (p.p.)` = 100 * MAE,
                                 `MedAE (p.p.)` = 100 * MedAE, `Desvio médio` = Desvio_med,
                                 `Log-score` = LogScore, `$\\bar y/\\bar{\\hat\\mu}$` = Calib_razao),
           "holdout_2024.tex", digitos = c(0, 0, 0, 0, 2, 2, 2, 3, 3, 3))

# -------------------------------------------------------------
# Calibração do modelo final no holdout
# -------------------------------------------------------------
fin <- fin |> mutate(decil = ntile(mu, 10))
cal_dec <- fin |> group_by(decil) |>
  summarise(prev = mean(mu), obs = mean(y), n = n(),
            li = obs - 1.96 * sd(y) / sqrt(n), ls = obs + 1.96 * sd(y) / sqrt(n))
cal_fit <- glm(y ~ log(mu), family = Gamma(link = "log"), data = fin)
cal_tab <- tibble(intercepto = coef(cal_fit)[1], inclinacao = coef(cal_fit)[2],
                  incl_li = confint.default(cal_fit)[2, 1], incl_ls = confint.default(cal_fit)[2, 2])

# Intervalos de predição Gamma: quantis de Gamma(forma = 1/phi, média = mu)
cob <- purrr::map_dfr(c(.50, .80, .90, .95), function(nv) {
  a <- (1 - nv) / 2
  li <- qgamma(a, shape = 1 / fin$phi, scale = fin$mu * fin$phi)
  ls <- qgamma(1 - a, shape = 1 / fin$phi, scale = fin$mu * fin$phi)
  tibble(nivel_nominal = nv, cobertura = mean(fin$y >= li & fin$y <= ls),
         abaixo = mean(fin$y < li), acima = mean(fin$y > ls))
})
write_csv(cal_tab, "outputs/tabelas/calibracao_holdout.csv")
write_csv(cob, "outputs/tabelas/cobertura_intervalos.csv")

pit <- pgamma(fin$y, shape = 1 / fin$phi, scale = fin$mu * fin$phi)
p_cal <- ggplot(cal_dec, aes(prev, obs)) +
  geom_abline(linetype = "dashed", color = COR_NEUTRA) +
  geom_errorbar(aes(ymin = li, ymax = ls), width = 0, color = COR_PRINCIPAL) +
  geom_point(color = COR_DESTAQUE, size = 2) +
  scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
  labs(title = "(a) Calibração por decis (holdout 2024)",
       subtitle = sprintf("Inclinação de calibração = %.2f (IC95%%: %.2f; %.2f)",
                          cal_tab$inclinacao, cal_tab$incl_li, cal_tab$incl_ls),
       x = "DY médio previsto", y = "DY médio observado")
p_pit <- ggplot(tibble(pit), aes(pit)) +
  geom_histogram(breaks = seq(0, 1, .1), fill = COR_PRINCIPAL, color = "white") +
  geom_hline(yintercept = length(pit) / 10, linetype = "dashed", color = COR_DESTAQUE) +
  labs(title = "(b) Histograma PIT (Gamma preditiva)",
       subtitle = "Uniforme = distribuição preditiva calibrada", x = "PIT", y = "Frequência")
p_sc <- ggplot(fin, aes(mu, y)) +
  geom_point(alpha = .35, color = COR_PRINCIPAL) +
  geom_abline(linetype = "dashed", color = COR_NEUTRA) +
  scale_x_log10(labels = percent) + scale_y_log10(labels = percent) +
  labs(title = "(c) Observado vs. previsto (log-log)", x = "Previsto", y = "Observado")
salvar_fig("calibracao_holdout.png", p_cal + p_pit + p_sc, w = 13, h = 4.5)

# -------------------------------------------------------------
# Viés-variância empírico: bootstrap por firma (B reamostragens)
#   EQM_i = (y_i - média_b mu_ib)^2 + Var_b(mu_ib)
#   O 2º termo mede a variância de estimação do modelo.
# -------------------------------------------------------------
B <- 200
set.seed(SEED)
firmas <- unique(treino$CNPJ_CIA)
idx_firma <- split(seq_len(nrow(treino)), treino$CNPJ_CIA)
boots <- replicate(B, unlist(idx_firma[sample(firmas, replace = TRUE)], use.names = FALSE),
                   simplify = FALSE)
escada_bv <- c(CANDIDATOS[c("C1: contábeis", "C2: C1 + governança", ESTATICO)],
               setNames(list(esp$formula), paste0("Final: ", esp$nome)),
               CANDIDATOS[c(TRANSICAO1, "T4: T1 com splines (gl = 3)",
                            "T5: T1 splines (gl = 6) + setor x contábeis")])
gam <- Gamma(link = "log")
bv <- purrr::imap_dfr(escada_bv, function(f, nome) {
  P <- sapply(boots, function(ix) {
    fit <- ajustar(f, gam, treino[ix, ])
    if (is.null(fit)) return(rep(NA_real_, nrow(holdout)))
    prever(fit, holdout, anos_tr)
  })
  m  <- rowMeans(P, na.rm = TRUE); v <- apply(P, 1, var, na.rm = TRUE)
  fit_full <- ajustar(f, gam, treino)
  tibble(modelo = nome, p = length(coef(fit_full)),
         vies2_ruido = mean((holdout$DY - m)^2),       # viés² + ruído irredutível
         variancia   = mean(v),
         EQM         = mean((holdout$DY - m)^2) + mean(v),
         var_log_rel = mean(apply(log(P), 1, var, na.rm = TRUE)),  # variância relativa
         falhas      = sum(is.na(P[1, ])))
})
write_csv(bv, "outputs/tabelas/vies_variancia_bootstrap.csv")
tabela_tex(bv |> transmute(Modelo = modelo, p,
                           `Viés$^2$+ruído ($\\times10^4$)` = 1e4 * vies2_ruido,
                           `Variância ($\\times10^4$)` = 1e4 * variancia,
                           `EQM ($\\times10^4$)` = 1e4 * EQM,
                           `Var. de $\\log\\hat\\mu$` = var_log_rel),
           "vies_variancia_bootstrap.tex", digitos = c(0, 0, 3, 3, 3, 4))

p_bv <- bv |>
  mutate(rotulo = paste0(sub(":.*", "", modelo), "
(p = ", p, ")"),
         rotulo = fct_reorder(rotulo, p)) |>
  select(rotulo, `Viés² + ruído` = vies2_ruido, `Variância de estimação` = variancia) |>
  pivot_longer(-rotulo) |>
  ggplot(aes(rotulo, value * 1e4, color = name, group = name)) +
  geom_line(linewidth = .8) + geom_point(size = 2.3) +
  scale_y_log10() +
  scale_color_manual(values = c(COR_PRINCIPAL, COR_DESTAQUE)) +
  labs(title = "Decomposição do EQM no holdout 2024 (bootstrap por firma, B = 200)",
       subtitle = "Modelos ordenados por número de parâmetros; escala logarítmica",
       x = NULL, y = expression("Componente do EQM" ~ (x10^4)), color = NULL)
salvar_fig("vies_variancia_bootstrap.png", p_bv, w = 8, h = 5)

saveRDS(bind_rows(pred_hold), "outputs/modelos/predicoes_holdout.rds")
cat("✔ Avaliação preditiva concluída.\n"); print(res_hold, width = 200); print(cob); print(bv)

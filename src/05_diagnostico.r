# =============================================================
# 05_diagnostico.r — Diagnóstico do modelo final (treino 2018–2023)
# -------------------------------------------------------------
# Resíduos quantílicos aleatorizados (Dunn & Smyth, 1996), envelope
# simulado, alavancagem, distância de Cook, teste de ligação,
# dispersão, influência por firma e dependência serial residual.
# =============================================================

source("src/00_setup.r")
source("src/funcoes_modelagem.r")
treino <- readRDS("data/processed/treino.rds")
fit    <- readRDS("outputs/modelos/modelo_final_gamma.rds")
esp    <- readRDS("outputs/modelos/especificacao_final.rds")

n <- nrow(treino); p <- length(coef(fit))
phi <- phi_hat(fit)          # MV (ver funcoes_modelagem.r)
set.seed(SEED)

diag_df <- treino |>
  mutate(mu = fitted(fit), eta = predict(fit, type = "link"),
         rq = statmod::qresiduals(fit, dispersion = phi),
         rd = residuals(fit, "deviance"), rp = residuals(fit, "pearson"),
         h = hatvalues(fit), cook = cooks.distance(fit),
         idx = row_number())

# 1) Envelope simulado para o QQ-plot dos resíduos quantílicos ------
B <- 100
sim_rq <- replicate(B, {
  y_sim <- rgamma(n, shape = 1 / phi, scale = fitted(fit) * phi)
  d <- treino; d$DY <- y_sim
  f <- tryCatch(glm(formula(fit), family = Gamma(link = "log"), data = d,
                    start = coef(fit), control = glm.control(maxit = 100)),
                error = function(e) NULL)
  if (is.null(f)) rep(NA, n) else sort(statmod::qresiduals(f, dispersion = phi_hat(f)))
})
env <- tibble(teo = qnorm(ppoints(n)), obs = sort(diag_df$rq),
              li = apply(sim_rq, 1, quantile, .025, na.rm = TRUE),
              ls = apply(sim_rq, 1, quantile, .975, na.rm = TRUE),
              md = apply(sim_rq, 1, median, na.rm = TRUE))
fora_env <- mean(env$obs < env$li | env$obs > env$ls)

p_qq <- ggplot(env, aes(teo)) +
  geom_ribbon(aes(ymin = li, ymax = ls), fill = COR_PRINCIPAL, alpha = .2) +
  geom_line(aes(y = md), linetype = "dashed", color = COR_NEUTRA) +
  geom_point(aes(y = obs), size = .7, color = COR_PRINCIPAL) +
  labs(title = "(a) QQ-plot com envelope simulado (95%)",
       subtitle = sprintf("%.1f%% dos pontos fora do envelope", 100 * fora_env),
       x = "Quantis N(0,1)", y = "Resíduo quantílico")
p_rf <- ggplot(diag_df, aes(eta, rq)) +
  geom_point(alpha = .3, size = .8, color = COR_PRINCIPAL) +
  geom_smooth(method = "loess", formula = y ~ x, color = COR_DESTAQUE, se = FALSE) +
  geom_hline(yintercept = c(-3, 0, 3), linetype = c("dashed", "solid", "dashed"), color = COR_NEUTRA) +
  labs(title = "(b) Resíduo quantílico vs. preditor linear", x = expression(hat(eta)), y = "Resíduo quantílico")
p_abs <- ggplot(diag_df, aes(eta, abs(rp))) +
  geom_point(alpha = .3, size = .8, color = COR_PRINCIPAL) +
  geom_smooth(method = "loess", formula = y ~ x, color = COR_DESTAQUE, se = FALSE) +
  labs(title = "(c) |Resíduo de Pearson| vs. preditor linear",
       subtitle = "Tendência plana sustenta V(μ) = μ²", x = expression(hat(eta)), y = "|r_P|")

# 2) Alavancagem e Cook --------------------------------------------
lim_h <- 2 * p / n; lim_c <- 4 / n
p_h <- ggplot(diag_df, aes(idx, h)) +
  geom_point(alpha = .4, size = .8, color = COR_PRINCIPAL) +
  geom_hline(yintercept = c(lim_h, 3 * p / n), linetype = c("dashed", "dotted"), color = COR_DESTAQUE) +
  labs(title = "(d) Alavancagem h_ii", subtitle = "Linhas: 2p/n e 3p/n", x = "Índice", y = "h_ii")
top_cook <- diag_df |> slice_max(cook, n = 5)
p_c <- ggplot(diag_df, aes(idx, cook)) +
  geom_segment(aes(xend = idx, yend = 0), color = COR_PRINCIPAL, alpha = .5) +
  geom_hline(yintercept = lim_c, linetype = "dashed", color = COR_DESTAQUE) +
  geom_text(data = top_cook, aes(label = paste(ticker, ANO)), size = 2.6, vjust = -.4, check_overlap = TRUE) +
  labs(title = "(e) Distância de Cook", subtitle = "Linha: 4/n", x = "Índice", y = "D_i")

# 3) Resíduos vs cada preditora (forma funcional) -------------------
res_x <- diag_df |> select(rq, all_of(NUM)) |>
  pivot_longer(-rq) |>
  ggplot(aes(value, rq)) + geom_point(alpha = .15, size = .6, color = COR_PRINCIPAL) +
  geom_smooth(method = "loess", formula = y ~ x, color = COR_DESTAQUE, se = FALSE) +
  facet_wrap(~ name, scales = "free_x", nrow = 1) +
  labs(title = "(f) Resíduos quantílicos vs. preditoras", x = NULL, y = "r_Q")

salvar_fig("diagnosticos_modelo_final.png",
           (p_qq | p_rf | p_abs) / (p_h | p_c) / res_x + plot_layout(heights = c(1, 1, .8)),
           w = 13, h = 12)

# 4) Teste de ligação (Pregibon): incluir eta^2 ----------------------
d_lt <- treino |> mutate(eta2 = diag_df$eta^2)
fit_lt <- glm(update(formula(fit), . ~ . + eta2), family = Gamma(link = "log"),
              data = d_lt, start = c(coef(fit), 0), control = glm.control(maxit = 100))
link_test <- anova(fit, fit_lt, test = "F")

# 5) Dependência temporal — verificação da independência condicional
#    Compara o modelo ESTÁTICO (C3, sem história da resposta) com o modelo
#    final de TRANSIÇÃO. Para cada um: correlação dos resíduos quantílicos
#    em t e t-1 da mesma firma, estatística de Durbin-Watson agrupada
#    (DW = soma (e_t - e_{t-1})^2 / soma e_t^2 nos pares consecutivos;
#    DW ~ 2(1 - rho); Cancho, 2026, MRLM) e fração da variância residual
#    entre firmas (ICC dos resíduos, ANOVA de um fator).
fit_est <- glm(CANDIDATOS[[ESTATICO]], family = Gamma(link = "log"), data = treino,
               control = glm.control(maxit = 100))
dep_temporal <- function(r, nome) {
  d <- treino |> mutate(r = r) |> arrange(CNPJ_CIA, ANO) |> group_by(CNPJ_CIA) |>
    mutate(r_ant = if_else(lag(ANO) == ANO - 1L, lag(r), NA_real_)) |> ungroup()
  pr <- filter(d, !is.na(r_ant))
  ct <- cor.test(pr$r, pr$r_ant)
  a  <- summary(aov(r ~ CNPJ_CIA, data = d))[[1]]
  k  <- nrow(d) / n_distinct(d$CNPJ_CIA)
  list(pares = pr |> mutate(modelo = nome),
       resumo = tibble(modelo = nome, n_pares = nrow(pr), rho = unname(ct$estimate),
                       rho_li = ct$conf.int[1], rho_ls = ct$conf.int[2], p_rho = ct$p.value,
                       DW = sum((pr$r - pr$r_ant)^2) / sum(pr$r^2),
                       icc_residuos = (a$`Mean Sq`[1] - a$`Mean Sq`[2]) /
                         (a$`Mean Sq`[1] + (k - 1) * a$`Mean Sq`[2])))
}
dep_est <- dep_temporal(statmod::qresiduals(fit_est, dispersion = phi_hat(fit_est)), "Estático (C3)")
dep_fin <- dep_temporal(diag_df$rq, paste0("Transição (", sub(":.*", "", esp$nome), ")"))
dep_tab <- bind_rows(dep_est$resumo, dep_fin$resumo)
write_csv(dep_tab, "outputs/tabelas/dependencia_temporal_residuos.csv")
tabela_tex(dep_tab |> transmute(Modelo = modelo, Pares = n_pares,
                                `$\\hat\\rho_1$` = rho, `IC95 inf.` = rho_li, `IC95 sup.` = rho_ls,
                                `p-valor` = p_rho, DW = DW, `ICC resíduos` = icc_residuos),
           "dependencia_temporal_residuos.tex", digitos = c(0, 0, 3, 3, 3, 4, 3, 3))
rho1 <- list(estimate = dep_fin$resumo$rho, conf.int = c(dep_fin$resumo$rho_li, dep_fin$resumo$rho_ls))
icc_res <- dep_fin$resumo$icc_residuos

p_ser <- bind_rows(dep_est$pares, dep_fin$pares) |>
  left_join(dep_tab |> select(modelo, rho), by = "modelo") |>
  mutate(modelo = sprintf("%s: rho = %.2f", modelo, rho)) |>
  ggplot(aes(r_ant, r)) +
  geom_point(alpha = .25, size = .8, color = COR_PRINCIPAL) +
  geom_smooth(method = "lm", formula = y ~ x, color = COR_DESTAQUE) +
  facet_wrap(~ modelo) +
  labs(title = "Resíduo quantílico em t vs. t-1 (mesma firma)",
       subtitle = "A história da resposta remove a dependência serial residual",
       x = expression(r[Q](t-1)), y = expression(r[Q](t)))
p_ano <- bind_rows(treino |> mutate(r = statmod::qresiduals(fit_est, dispersion = phi_hat(fit_est)), modelo = "Estático (C3)"),
                   treino |> mutate(r = diag_df$rq, modelo = "Transição (final)")) |>
  ggplot(aes(factor(ANO), r)) + geom_boxplot(fill = "#a9cce3", outlier.alpha = .3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = COR_DESTAQUE) +
  facet_wrap(~ modelo) +
  labs(title = "Resíduos quantílicos por ano (choques comuns)", x = NULL, y = expression(r[Q]))
salvar_fig("residuos_serial.png", p_ser / p_ano, w = 10, h = 8)

# 6) Influência: retirar observações com D_i > 4/n e cada firma -------
infl <- diag_df |> filter(cook > lim_c)
fit_sem <- glm(formula(fit), family = Gamma(link = "log"),
               data = treino[-infl$idx, ], start = coef(fit), control = glm.control(maxit = 100))
mudanca_cook <- tibble(termo = names(coef(fit)), beta = coef(fit),
                       beta_sem_influentes = coef(fit_sem)[names(coef(fit))]) |>
  mutate(var_RM_pct = 100 * (exp(beta_sem_influentes - beta) - 1))
write_csv(mudanca_cook, "outputs/tabelas/influencia_sem_cook.csv")

# leave-one-firm-out: maior variação % na razão de médias de cada preditora
firmas <- unique(treino$CNPJ_CIA)
lofo <- purrr::map_dfr(firmas, function(f) {
  ft <- tryCatch(glm(formula(fit), family = Gamma(link = "log"),
                     data = treino[treino$CNPJ_CIA != f, ], start = coef(fit),
                     control = glm.control(maxit = 100)), error = function(e) NULL)
  if (is.null(ft)) return(NULL)
  cf <- coef(ft)[names(coef(fit))]
  tibble(CNPJ_CIA = f, termo = names(coef(fit)), delta = cf - coef(fit))
})
lofo_res <- lofo |> filter(termo %in% NUM | grepl("GOVERNANCA|SETOR", termo)) |>
  group_by(termo) |> slice_max(abs(delta), n = 1, with_ties = FALSE) |>
  left_join(distinct(treino, CNPJ_CIA, .keep_all = TRUE) |> select(CNPJ_CIA, DENOM_CIA), by = "CNPJ_CIA") |>
  mutate(var_RM_pct = 100 * (exp(delta) - 1)) |> ungroup()
write_csv(lofo_res, "outputs/tabelas/influencia_lofo.csv")

# 7) Resumo do diagnóstico ---------------------------------------------
resumo_diag <- tibble(
  n = n, p = p, phi_MV = phi, phi_pearson = phi_pearson(fit),
  phi_deviance = deviance(fit) / fit$df.residual,
  pct_fora_envelope = 100 * fora_env,
  pct_rq_abs_maior3 = 100 * mean(abs(diag_df$rq) > 3),
  n_alav_2p_n = sum(diag_df$h > lim_h), n_alav_3p_n = sum(diag_df$h > 3 * p / n),
  n_cook_4n = sum(diag_df$cook > lim_c), max_cook = max(diag_df$cook),
  link_test_F = link_test$F[2], link_test_p = link_test$`Pr(>F)`[2],
  rho_serial = rho1$estimate, rho_serial_li = rho1$conf.int[1],
  rho_serial_ls = rho1$conf.int[2], icc_residuos = icc_res,
  shapiro_rq_p = shapiro.test(sample(diag_df$rq, min(5000, n)))$p.value)
write_csv(resumo_diag, "outputs/tabelas/resumo_diagnostico.csv")
write_csv(top_cook |> select(DENOM_CIA, ticker, ANO, DY, mu, rq, h, cook),
          "outputs/tabelas/top_cook.csv")

cat("✔ Diagnóstico concluído.\n"); print(t(resumo_diag))

# =============================================================
# 04_modelagem.r — Modelos candidatos, seleção e modelo final
# -------------------------------------------------------------
# Usa SOMENTE o treino (2018–2023). O holdout de 2024 não é lido aqui.
#  (A) Componente sistemático: escada C0–C3 (estáticos) e T1–T5
#      (transição), mais stepwise por AIC e BIC a partir de T1.
#      Critérios: AIC, BIC, rolling-origin (testes 2022 e 2023, conforme o
#      plano da Entrega 2;
#      critério PRINCIPAL, por respeitar a ordem temporal) e CV de
#      10 dobras agrupada por firma (critério complementar).
#  (B) Componente aleatório: Gamma x Normal inversa x Normal (ligação log).
#  (C) Modelo final: estimativas, EP do modelo e EP robusto por firma,
#      razões de médias exp(beta) e testes F de deviance.
# Regra de seleção (fixada ANTES de ver os resultados): menor desvio
# Gamma médio no rolling-origin, com a regra de 1 erro-padrão (o modelo
# com menos parâmetros cujo desvio fica a até 1 EP do mínimo).
# =============================================================

source("src/00_setup.r")
source("src/funcoes_modelagem.r")
treino <- readRDS("data/processed/treino.rds")
n <- nrow(treino)
gam <- Gamma(link = "log")

# -------------------------------------------------------------
# (A1) Stepwise a partir de T1 (termos de transição sempre mantidos)
# -------------------------------------------------------------
TERMOS_X <- c(NUM, "GOVERNANCA", "SETOR_MACRO")      # transição (TRANS1) sempre mantida
step_aic <- step_ic(TERMOS_X, TRANS1, TERMOS_X, gam, treino, k = 2)
step_bic <- step_ic(TERMOS_X, TRANS1, TERMOS_X, gam, treino, k = log(n))
CANDIDATOS[["S1: stepwise AIC (de T1)"]] <- step_aic$formula
CANDIDATOS[["S2: stepwise BIC (de T1)"]] <- step_bic$formula
writeLines(c("Stepwise AIC:", deparse(step_aic$formula, width.cutoff = 200),
             capture.output(print(as.data.frame(step_aic$trilha))),
             "", "Stepwise BIC:", deparse(step_bic$formula, width.cutoff = 200),
             capture.output(print(as.data.frame(step_bic$trilha)))),
           "outputs/tabelas/stepwise_formulas.txt")

# -------------------------------------------------------------
# (A2) Comparação dos candidatos (família Gamma)
# -------------------------------------------------------------
comp <- purrr::imap(CANDIDATOS, function(f, nome) {
  fit <- ajustar(f, gam, treino)
  cv  <- resumo_cv(cv_agrupada(f, gam, treino))
  ro  <- resumo_ro(rolling_origin_obs(f, gam, treino, ANOS_ROLLING))
  tibble(modelo = nome, p = length(coef(fit)),
         AIC = AIC(fit), BIC = BIC(fit),
         desvio_treino = mean(desvio_gamma(treino$DY, fitted(fit))),
         ro_desvio = ro$Desvio_med_m, ro_desvio_ep = ro$Desvio_med_ep,
         ro_RMSE = ro$RMSE_m, ro_MAE = ro$MAE_m, ro_logscore = ro$LogScore_m,
         cv_desvio = cv$Desvio_med_m, cv_desvio_ep = cv$Desvio_med_ep,
         cv_MAE = cv$MAE_m, cv_logscore = cv$LogScore_m)
}) |> bind_rows()

# Regra de 1 EP (C0 é apenas referência)
cand <- comp |> filter(modelo != "C0: nulo")
melhor <- cand |> slice_min(ro_desvio, n = 1)
limiar <- melhor$ro_desvio + melhor$ro_desvio_ep
escolhido <- cand |> filter(ro_desvio <= limiar) |> slice_min(p, n = 1, with_ties = FALSE)
comp <- comp |> mutate(selecionado = modelo == escolhido$modelo,
                       menor_ro = modelo == melhor$modelo)
write_csv(comp, "outputs/tabelas/comparacao_candidatos.csv")

tabela_tex(comp |> transmute(Modelo = paste0(modelo, ifelse(selecionado, " $\\star$", "")),
                             p, AIC, BIC,
                             `Desvio treino` = desvio_treino,
                             `RO desvio` = ro_desvio, `(EP)` = ro_desvio_ep,
                             `RO MAE (p.p.)` = 100 * ro_MAE,
                             `CV desvio` = cv_desvio, `CV MAE (p.p.)` = 100 * cv_MAE),
           "comparacao_candidatos.tex", digitos = c(0, 0, 1, 1, 3, 3, 3, 2, 3, 2),
           alinhamento = "lrrrrrrrrr")
tx <- readLines("outputs/tabelas/comparacao_candidatos.tex", encoding = "UTF-8")
writeLines(gsub("\\\\$\\\\star\\\\$", "$\\\\star$", tx, fixed = FALSE),
           "outputs/tabelas/comparacao_candidatos.tex", useBytes = TRUE)

FORM_FINAL <- CANDIDATOS[[escolhido$modelo]]
saveRDS(list(nome = escolhido$modelo, formula = FORM_FINAL),
        "outputs/modelos/especificacao_final.rds")
message("Modelo selecionado (regra 1-EP no rolling-origin): ", escolhido$modelo)

# Escada de complexidade: desvio dentro x fora da amostra (viés-variância)
escada <- comp |> filter(!grepl("^S|^T3", modelo)) |>   # só a escada aninhada
  select(modelo, p, desvio_treino, ro_desvio, ro_desvio_ep, cv_desvio) |>
  pivot_longer(c(desvio_treino, ro_desvio, cv_desvio), names_to = "tipo", values_to = "desvio") |>
  mutate(tipo = recode(tipo, desvio_treino = "Dentro da amostra (treino)",
                       ro_desvio = "Rolling-origin (1 ano à frente)",
                       cv_desvio = "CV agrupada por firma"),
         ep = if_else(tipo == "Rolling-origin (1 ano à frente)", ro_desvio_ep, NA_real_),
         rotulo = sub(":.*", "", modelo))
p_escada <- ggplot(escada, aes(p, desvio, color = tipo)) +
  geom_line(linewidth = .9) + geom_point(size = 2) +
  geom_errorbar(aes(ymin = desvio - ep, ymax = desvio + ep), width = 1.5, na.rm = TRUE) +
  geom_text(data = filter(escada, tipo == "Rolling-origin (1 ano à frente)"),
            aes(label = rotulo), hjust = -0.35, vjust = 1.3, size = 3, color = COR_NEUTRA) +
  scale_color_manual(values = c("#7d5ba6", COR_DESTAQUE, COR_PRINCIPAL)) +
  labs(title = "Trade-off viés-variância na escada de complexidade (Gamma, log)",
       subtitle = "Desvio Gamma médio por observação; barras = ±1 EP (rolling-origin)",
       x = "Número de parâmetros (p)", y = "Desvio médio", color = NULL)
salvar_fig("vies_variancia_escada.png", p_escada, w = 8, h = 5)

# -------------------------------------------------------------
# (B) Componente aleatório com o preditor selecionado
# -------------------------------------------------------------
comp_fam <- purrr::imap(FAMILIAS, function(fam, nome) {
  fit <- ajustar(FORM_FINAL, fam, treino)
  ro  <- resumo_ro(rolling_origin_obs(FORM_FINAL, fam, treino, ANOS_ROLLING))
  cv  <- resumo_cv(cv_agrupada(FORM_FINAL, fam, treino))
  tibble(familia = nome, AIC = AIC(fit), BIC = BIC(fit), phi = phi_hat(fit),
         ro_logscore = ro$LogScore_m, ro_logscore_ep = ro$LogScore_ep,
         ro_MAE = ro$MAE_m, ro_RMSE = ro$RMSE_m, cv_logscore = cv$LogScore_m)
}) |> bind_rows()
write_csv(comp_fam, "outputs/tabelas/comparacao_familias.csv")
tabela_tex(comp_fam |> transmute(`Família (log)` = familia, AIC, BIC, `$\\hat\\phi_P$` = phi,
                                 `RO log-score` = ro_logscore, `(EP)` = ro_logscore_ep,
                                 `RO MAE (p.p.)` = 100 * ro_MAE, `RO RMSE (p.p.)` = 100 * ro_RMSE,
                                 `CV log-score` = cv_logscore),
           "comparacao_familias.tex", digitos = c(0, 1, 1, 3, 3, 3, 2, 2, 3))

# -------------------------------------------------------------
# (C) Modelo final: Gamma(log) com preditor selecionado
# -------------------------------------------------------------
modelo_final <- glm(FORM_FINAL, family = Gamma(link = "log"), data = treino,
                    start = coef(ajustar(FORM_FINAL, gam, treino)))
saveRDS(modelo_final, "outputs/modelos/modelo_final_gamma.rds")

phi_P <- phi_pearson(modelo_final)
phi_MV <- phi_hat(modelo_final)
phi_D <- deviance(modelo_final) / modelo_final$df.residual
V_cl  <- sandwich::vcovCL(modelo_final, cluster = treino$CNPJ_CIA, type = "HC1")
ep_mod <- sqrt(diag(vcov(modelo_final)))
ep_rob <- sqrt(diag(V_cl))
z <- qnorm(.975)

coef_tab <- tibble(termo = names(coef(modelo_final)), beta = coef(modelo_final),
                   ep_modelo = ep_mod, ep_robusto = ep_rob,
                   razao_ep = ep_rob / ep_mod,
                   p_modelo = 2 * pt(-abs(beta / ep_mod), modelo_final$df.residual),
                   p_robusto = 2 * pnorm(-abs(beta / ep_rob)),
                   RM = exp(beta),
                   RM_li = exp(beta - z * ep_mod), RM_ls = exp(beta + z * ep_mod),
                   RM_li_rob = exp(beta - z * ep_rob), RM_ls_rob = exp(beta + z * ep_rob))
write_csv(coef_tab, "outputs/tabelas/coef_modelo_final.csv")

# Efeitos interpretáveis: variação % na média de DY por +1 DP da preditora
vars_dp <- intersect(c(NUM, TEMPO, "LDY_ant", "LDY_ant2"), coef_tab$termo)
dp_x <- sapply(vars_dp, function(v) sd(treino[[v]][treino[[v]] != 0 | !grepl("LDY", v)]))
efeito_dp <- coef_tab |> filter(termo %in% vars_dp) |>
  mutate(dp_x = dp_x[termo],
         var_pct = 100 * (exp(beta * dp_x) - 1),
         var_pct_li = 100 * (exp((beta - z * ep_modelo) * dp_x) - 1),
         var_pct_ls = 100 * (exp((beta + z * ep_modelo) * dp_x) - 1))
write_csv(efeito_dp, "outputs/tabelas/efeito_por_dp.csv")

rotulo_termo <- function(t) t |>
  str_replace("ROE_lag1", "ROE$_{t-1}$") |> str_replace("DL_AT_lag1", "DL/AT$_{t-1}$") |>
  str_replace("MARGEM_lag1", "Margem$_{t-1}$") |> str_replace("TAMANHO_lag1", "ln(Ativo)$_{t-1}$") |>
  str_replace("FCO_AT_lag1", "FCO/AT$_{t-1}$") |> str_replace("GOVERNANCA", "Gov.: ") |>
  str_replace("SETOR_MACRO", "Setor: ") |> str_replace("SELIC_ant", "Selic$_{t-1}$ (p.p.)") |>
  str_replace("LDY_ant2", "log DY$_{t-2}$") |> str_replace("NAO_PAGOU_ant2", "Não pagou em $t-2$") |>
  str_replace("SEM_INFO_ant2", "Sem cotação em $t-2$") |>
  str_replace("LDY_ant", "log DY$_{t-1}$") |> str_replace("NAO_PAGOU_ant", "Não pagou em $t-1$") |>
  str_replace("SEM_INFO_ant", "Sem cotação em $t-1$") |>
  str_replace("\\(Intercept\\)", "Intercepto")
tabela_tex(coef_tab |> transmute(Termo = rotulo_termo(termo), `$\\hat\\beta$` = beta,
                                 `EP` = ep_modelo, `EP rob.` = ep_robusto,
                                 `p` = p_modelo, `$e^{\\hat\\beta}$` = RM,
                                 `IC95 inf.` = RM_li, `IC95 sup.` = RM_ls),
           "coef_modelo_final.tex", digitos = c(0, 3, 3, 3, 3, 3, 3, 3))
tx <- readLines("outputs/tabelas/coef_modelo_final.tex", encoding = "UTF-8")
tx <- gsub("\\\\_\\{t-1\\}", "_{t-1}", tx); tx <- gsub("\\\\_\\{t-2\\}", "_{t-2}", tx)
writeLines(tx, "outputs/tabelas/coef_modelo_final.tex", useBytes = TRUE)

# Testes F de deviance (dispersão estimada) para cada termo
drop_tab <- as_tibble(drop1(modelo_final, test = "F"), rownames = "termo") |>
  filter(termo != "<none>")
write_csv(drop_tab, "outputs/tabelas/drop1_F.csv")
tabela_tex(drop_tab |> transmute(Termo = rotulo_termo(termo), gl = Df, Desvio = Deviance,
                                 F = `F value`, `p-valor` = `Pr(>F)`),
           "drop1_F.tex", digitos = c(0, 0, 3, 2, 4))
tx <- readLines("outputs/tabelas/drop1_F.tex", encoding = "UTF-8")
tx <- gsub("\\\\_\\{t-1\\}", "_{t-1}", tx); tx <- gsub("\\\\_\\{t-2\\}", "_{t-2}", tx)
writeLines(tx, "outputs/tabelas/drop1_F.tex", useBytes = TRUE)

# Testes F aninhados ao longo da escada: estático -> transição
fit_c4 <- ajustar(CANDIDATOS[[ESTATICO]], gam, treino)
fit_t2 <- ajustar(CANDIDATOS[[TRANSICAO2]], gam, treino)
fit_t1 <- ajustar(CANDIDATOS[[TRANSICAO1]], gam, treino)
anova_trans <- anova(fit_c4, fit_t1, fit_t2, test = "F")
capture.output(anova_trans, file = "outputs/tabelas/anova_transicao.txt")
anova_trans_tab <- tibble(comparacao = c("C3 (estático) -> T1 (ordem 1)", "T1 -> T2 (ordem 2)"),
                          gl = anova_trans$Df[2:3], desvio = anova_trans$Deviance[2:3],
                          F = anova_trans$F[2:3], p = anova_trans$`Pr(>F)`[2:3])
write_csv(anova_trans_tab, "outputs/tabelas/anova_transicao.csv")

fit_c0 <- ajustar(CANDIDATOS[["C0: nulo"]], gam, treino)
resumo_final <- tibble(
  modelo = escolhido$modelo, n = n, firmas = n_distinct(treino$CNPJ_CIA),
  p = length(coef(modelo_final)), phi_pearson = phi_P, phi_deviance = phi_D,
  phi_MV = phi_MV, forma_gamma_MV = 1 / phi_MV, cv_gamma = sqrt(phi_MV),
  R2_deviance = 1 - deviance(modelo_final) / deviance(fit_c0),
  R2_deviance_estatico = 1 - deviance(fit_c4) / deviance(fit_c0),
  AIC = AIC(modelo_final), BIC = BIC(modelo_final),
  F_trans = anova_trans$F[2], p_F_trans = anova_trans$`Pr(>F)`[2],
  F_ordem2 = anova_trans$F[3], p_F_ordem2 = anova_trans$`Pr(>F)`[3])
write_csv(resumo_final, "outputs/tabelas/resumo_modelo_final.csv")
sink("outputs/tabelas/sumario_modelo_final.txt"); print(summary(modelo_final)); sink()

# Gráfico de efeitos (razão de médias por +1 DP para numéricas; por nível para fatores)
ef_plot <- bind_rows(
  efeito_dp |> transmute(termo, RM = 1 + var_pct / 100, li = 1 + var_pct_li / 100,
                         ls = 1 + var_pct_ls / 100, tipo = "Numérica (+1 DP)"),
  coef_tab |> filter(grepl("GOVERNANCA|SETOR|NAO_PAGOU|SEM_INFO", termo)) |>
    transmute(termo, RM, li = RM_li, ls = RM_ls, tipo = "Categórica (vs. referência)")) |>
  mutate(rot = rotulo_termo(termo) |> str_remove_all("\\$") |> str_replace_all("_\\{(t-[12])\\}", "(\\1)"))
p_forest <- ggplot(ef_plot, aes(RM, reorder(rot, RM), color = tipo)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = COR_NEUTRA) +
  geom_errorbarh(aes(xmin = li, xmax = ls), height = .2) +
  geom_point(size = 2) + scale_x_log10() +
  scale_color_manual(values = c(COR_DESTAQUE, COR_PRINCIPAL)) +
  labs(title = "Efeitos multiplicativos na média do DY (IC95%)",
       subtitle = paste0("Modelo final: ", escolhido$modelo, " — treino 2018–2023"),
       x = "Razão de médias (escala log)", y = NULL, color = NULL)
salvar_fig("razoes_medias.png", p_forest, w = 8.5, h = 6)

cat("✔ Modelagem concluída. Selecionado:", escolhido$modelo,
    "| phi_P =", round(phi_P, 3), "| R2_dev =", round(resumo_final$R2_deviance, 3), "\n")
print(comp |> select(modelo, p, AIC, BIC, ro_desvio, ro_desvio_ep, cv_desvio), width = 200)
print(comp_fam); print(anova_trans_tab)

# -------------------------------------------------------------
# (D) Modelo COMPLETO de transição (T1): todas as preditoras da proposta.
#     Serve à pergunta explicativa (efeito de cada determinante, com IC),
#     enquanto o modelo selecionado serve à predição.
# -------------------------------------------------------------
F_T1 <- CANDIDATOS[[TRANSICAO1]]
fit_t1_glm <- glm(F_T1, family = Gamma(link = "log"), data = treino,
                  start = coef(ajustar(F_T1, gam, treino)))
saveRDS(fit_t1_glm, "outputs/modelos/modelo_T1_completo.rds")
V1 <- sandwich::vcovCL(fit_t1_glm, cluster = treino$CNPJ_CIA, type = "HC1")
ep1 <- sqrt(diag(vcov(fit_t1_glm))); ep1r <- sqrt(diag(V1))
coef_t1 <- tibble(termo = names(coef(fit_t1_glm)), beta = coef(fit_t1_glm),
                  ep_modelo = ep1, ep_robusto = ep1r,
                  p_modelo = 2 * pt(-abs(beta / ep1), fit_t1_glm$df.residual),
                  RM = exp(beta), RM_li = exp(beta - z * ep1), RM_ls = exp(beta + z * ep1))
write_csv(coef_t1, "outputs/tabelas/coef_T1_completo.csv")
tabela_tex(coef_t1 |> transmute(Termo = rotulo_termo(termo), `$\\hat\\beta$` = beta,
                                EP = ep_modelo, `EP rob.` = ep_robusto, p = p_modelo,
                                `$e^{\\hat\\beta}$` = RM, `IC95 inf.` = RM_li, `IC95 sup.` = RM_ls),
           "coef_T1_completo.tex", digitos = c(0, 3, 3, 3, 3, 3, 3, 3))
tx <- readLines("outputs/tabelas/coef_T1_completo.tex", encoding = "UTF-8")
tx <- gsub("\\_{t-1}", "_{t-1}", tx, fixed = TRUE)
writeLines(tx, "outputs/tabelas/coef_T1_completo.tex", useBytes = TRUE)

# Teste de estresse: dobra 2021 (treino 2018–2020, choque pós-COVID), fora da seleção
estresse <- purrr::imap_dfr(CANDIDATOS[c("C1: contábeis", ESTATICO, TRANSICAO1, escolhido$modelo)],
  function(f, nome) resumo_ro(rolling_origin_obs(f, gam, treino, ANO_ESTRESSE)) |>
    mutate(modelo = nome, .before = 1))
write_csv(estresse, "outputs/tabelas/estresse_2021.csv")
print(estresse)

# =============================================================
# 04_modelo_gamma_inicial.R — GLM Gamma, GEE, GLMM, SEs cluster,
#                             rolling-origin CV e diagnóstico
# =============================================================

source("src/00_setup.r")
base   <- readRDS("data/processed/base_analise.rds")
treino <- readRDS("data/processed/treino.rds")
teste  <- readRDS("data/processed/teste.rds")

form_full <- DY ~ ROE_lag1 + DIV_LIQ_EBITDA_lag1 + MARGEM_LIQ_lag1 +
                  TAMANHO_lag1 + GOVERNANCA + FCO_AT_lag1 + factor(ANO)
form_null <- DY ~ 1
form_cv   <- DY ~ ROE_lag1 + DIV_LIQ_EBITDA_lag1 + MARGEM_LIQ_lag1 +
                  TAMANHO_lag1 + GOVERNANCA + FCO_AT_lag1

# -------------------------------------------------------------
# 1) GLM Gamma(log) — referência
# -------------------------------------------------------------
modelo_gamma <- glm2::glm2(form_full,
                           family = Gamma(link = "log"), data = treino)

# 1a) SEs clusterizados por firma (sandwich)
vcov_cl <- sandwich::vcovCL(modelo_gamma, cluster = ~ CNPJ_CIA, type = "HC1")
coef_cl <- lmtest::coeftest(modelo_gamma, vcov. = vcov_cl)
capture.output(coef_cl, file = "outputs/tabelas/coef_gamma_cluster.txt")

# 1b) Sumário "ingênuo" para comparação didática
sink("outputs/tabelas/sumario_gamma_naive.txt"); print(summary(modelo_gamma)); sink()

# -------------------------------------------------------------
# 2) Comparação de famílias e ligações (mesmo preditor linear)
# -------------------------------------------------------------
comparar_familias <- function() {
  fams <- list(
    "Gaussiana (log)"        = gaussian(link = "log"),
    "Gamma (log)"            = Gamma(link = "log"),
    "Inversa Gaussiana (log)"= inverse.gaussian(link = "log")
  )
  map_dfr(names(fams), function(nome) {
    fit <- tryCatch(glm2::glm2(form_full, family = fams[[nome]], data = treino),
                    error = function(e) NULL)
    if (is.null(fit)) return(tibble(familia = nome, AIC = NA, BIC = NA, Deviance = NA))
    tibble(familia = nome, AIC = AIC(fit), BIC = BIC(fit), Deviance = deviance(fit))
  }) %>% arrange(AIC)
}
tab_fam <- comparar_familias()
write_csv(tab_fam, "outputs/tabelas/comparacao_familias.csv")

# -------------------------------------------------------------
# 3) Análise de deviance (teste da razão de verossimilhança)
# -------------------------------------------------------------
modelo_null <- glm2::glm2(form_null, family = Gamma(link = "log"), data = treino)
anova_dev <- anova(modelo_null, modelo_gamma, test = "Chisq")
capture.output(anova_dev, file = "outputs/tabelas/anova_deviance.txt")

# -------------------------------------------------------------
# 4) GEE Gamma(log) com AR(1) — modelo principal para painel
# -------------------------------------------------------------
# Nota: GEE requer id por firma e ordenação temporal
treino_gee <- treino %>% arrange(CNPJ_CIA, ANO)
modelo_gee <- geepack::geeglm(
  DY ~ ROE_lag1 + DIV_LIQ_EBITDA_lag1 + MARGEM_LIQ_lag1 +
       TAMANHO_lag1 + GOVERNANCA + FCO_AT_lag1 + factor(ANO),
  id      = CNPJ_CIA,
  family  = Gamma(link = "log"),
  corstr  = "ar1",
  data    = treino_gee
)
sink("outputs/tabelas/sumario_gee.txt"); print(summary(modelo_gee)); sink()

# Comparação de estruturas de correlação via QIC
qic_ind <- geepack::QIC(modelo_gee)  # AR(1)
modelo_gee_ind <- update(modelo_gee, corstr = "independence")
modelo_gee_exc <- update(modelo_gee, corstr = "exchangeable")
qic_tab <- tibble(
  estrutura = c("Independência", "Exchangeable", "AR(1)"),
  QIC       = c(geepack::QIC(modelo_gee_ind)["QIC"],
                geepack::QIC(modelo_gee_exc)["QIC"],
                geepack::QIC(modelo_gee)["QIC"])
)
write_csv(qic_tab, "outputs/tabelas/qic_gee.csv")

# -------------------------------------------------------------
# 5) GLMM Gamma(log) com intercepto aleatório por firma
# -------------------------------------------------------------
modelo_glmm <- glmmTMB::glmmTMB(
  DY ~ ROE_lag1 + DIV_LIQ_EBITDA_lag1 + MARGEM_LIQ_lag1 +
       TAMANHO_lag1 + GOVERNANCA + FCO_AT_lag1 + factor(ANO) +
       (1 | CNPJ_CIA),
  family = Gamma(link = "log"),
  data   = treino
)
sink("outputs/tabelas/sumario_glmm.txt"); print(summary(modelo_glmm)); sink()

# ICC aproximado (fórmula padrão para lognormal / Gamma com log link)
vc <- as.numeric(VarCorr(modelo_glmm)$cond$CNPJ_CIA)
sigma2_alpha <- vc[1]
icc <- sigma2_alpha / (sigma2_alpha + pi^2 / 6)
writeLines(sprintf("ICC aproximado = %.4f", icc),
           "outputs/tabelas/icc_glmm.txt")

# -------------------------------------------------------------
# 6) Rolling-origin CV (treino cumulativo, teste 1 ano à frente)
# -------------------------------------------------------------
rolling_origin_metrics <- function(dados, formulas, families,
                                   ano_inicial = 2021,
                                   ano_final   = max(dados$ANO)) {
  resultados <- list()
  for (ano_teste in (ano_inicial + 1):ano_final) {
    tr <- dados %>% filter(ANO <= ano_teste - 1)
    te <- dados %>% filter(ANO == ano_teste)
    if (nrow(te) < 5 || nrow(tr) < 30) next
    for (i in seq_along(formulas)) {
      fit <- tryCatch(
        glm2::glm2(formulas[[i]], family = families[[i]], data = tr),
        error = function(e) NULL)
      if (is.null(fit)) next
      pred <- tryCatch(predict(fit, newdata = te, type = "response"),
                       error = function(e) rep(NA_real_, nrow(te)))
      err  <- te$DY - pred
      resultados[[length(resultados) + 1]] <- tibble(
        ano_teste   = ano_teste,
        familia     = names(families)[i],
        RMSE        = sqrt(mean(err^2, na.rm = TRUE)),
        MAE         = mean(abs(err), na.rm = TRUE),
        MAPE        = mean(abs(err / te$DY), na.rm = TRUE) * 100
      )
    }
  }
  bind_rows(resultados)
}

forms <- list(form_cv, form_cv, form_cv)
fams  <- list("Gamma (log)"            = Gamma(link = "log"),
              "Gaussiana (log)"        = gaussian(link = "log"),
              "Inversa Gaussiana (log)"= inverse.gaussian(link = "log"))

cv_res <- rolling_origin_metrics(base, forms, fams,
                                 ano_inicial = 2021,
                                 ano_final   = max(base$ANO))
write_csv(cv_res, "outputs/tabelas/rolling_origin_metrics.csv")

cv_resumo <- cv_res %>%
  group_by(familia) %>%
  summarise(RMSE = mean(RMSE, na.rm = TRUE),
            MAE  = mean(MAE,  na.rm = TRUE),
            MAPE = mean(MAPE, na.rm = TRUE))
write_csv(cv_resumo, "outputs/tabelas/rolling_origin_resumo.csv")

# -------------------------------------------------------------
# 7) Resíduos quantílicos aleatórios (Dunn & Smyth, 1996)
# -------------------------------------------------------------
res_qr <- statmod::qresiduals(modelo_gamma)
diag_df <- tibble(
  fitted   = fitted(modelo_gamma),
  res_qr   = res_qr,
  res_dev  = residuals(modelo_gamma, type = "deviance"),
  cooks    = cooks.distance(modelo_gamma),
  leverage = hatvalues(modelo_gamma)
)
p_res1 <- ggplot(diag_df, aes(x = fitted, y = res_qr)) +
  geom_point(alpha = .4, color = "#2c7fb8") +
  geom_hline(yintercept = c(-2, 0, 2),
             linetype = c("dashed","solid","dashed"),
             color = c("#d7301f","gray40","#d7301f")) +
  labs(title = "Resíduos quantílicos vs. ajustados",
       x = "Valores ajustados", y = "Resíduo quantílico")
p_res2 <- ggplot(diag_df, aes(sample = res_qr)) +
  stat_qq(alpha = .4, color = "#2c7fb8") + stat_qq_line(color = "#d7301f") +
  labs(title = "QQ-plot dos resíduos quantílicos",
       x = "Quantis teóricos", y = "Quantis observados")
ggsave("outputs/figuras/diagnosticos_gamma.png", (p_res1 | p_res2),
       width = 12, height = 5, dpi = 300)

# -------------------------------------------------------------
# 8) Plano de validação (documentado e versionado)
# -------------------------------------------------------------
plano <- "
PLANO DE VALIDAÇÃO — ETAPA 2 (v2 — painel)
------------------------------------------------------------------
1) Estrutura: painel desbalanceado empresa-ano (2018-2024).
2) Esquema preditivo: rolling-origin (treino cumulativo, teste 1 ano à frente).
3) Dependência intra-firma:
   - Modelo base: GLM Gamma(log) + factor(ANO) + SE clusterizado por CNPJ.
   - Modelo principal: GEE Gamma(log), corstr = 'ar1', id = CNPJ_CIA,
     observacoes ordenadas por ANO.
   - Modelo avançado: GLMM Gamma(log) com intercepto aleatório de firma.
4) Timing causal: preditoras defasadas em 1 ano (X_{t-1} -> DY_t).
5) Diagnóstico: resíduos quantílicos (marginais e condicionais),
   ACF dos resíduos por firma, ICC do GLMM, alavancagem e Cook.
6) Seleção: AIC/BIC (GLM), QIC (GEE), AIC condicional (GLMM) e
   rolling-origin RMSE/MAE/MAPE.
7) Métricas: RMSE, MAE, MAPE e deviance média por observação,
   calculadas na escala original de DY.
------------------------------------------------------------------
"

# Persistência
saveRDS(modelo_gamma, "outputs/modelos/modelo_gamma.rds")
saveRDS(modelo_gee,   "outputs/modelos/modelo_gee.rds")
saveRDS(modelo_glmm,  "outputs/modelos/modelo_glmm.rds")

cat("✔ Modelagem inicial concluída.\n")
cat("  AIC GLM Gamma(log):", round(AIC(modelo_gamma), 2), "\n")
cat("  QIC GEE AR(1):", round(geepack::QIC(modelo_gee)["QIC"], 2), "\n")
cat("  ICC GLMM:", round(icc, 4), "\n")
print(cv_resumo)
# =============================================================
# 08_numeros_latex.r — Números do texto e tabelas auxiliares em LaTeX
# -------------------------------------------------------------
# Lê as tabelas em outputs/tabelas e grava:
#   outputs/tabelas/numeros.tex  (\newcommand para cada número citado)
#   outputs/tabelas/{fluxo_amostra, tabela_descritiva, holdout_vs_ingenuo,
#                    estresse_2021, cobertura_intervalos}.tex
# Assim, todo número do artigo é produzido pelos scripts.
# =============================================================

source("src/00_setup.r")
source("src/funcoes_modelagem.r")
T <- function(f) read_csv(file.path("outputs/tabelas", f), show_col_types = FALSE)

f2 <- function(x, d = 2) formatC(x, digits = d, format = "f")
pct <- function(x, d = 1) formatC(100 * x, digits = d, format = "f")
pv <- function(p) if (p < 1e-4) "< 0.0001" else formatC(p, digits = 4, format = "f")
cmds <- list()
cmd <- function(nome, valor) cmds[[nome]] <<- as.character(valor)

# ---------- Amostra ----------
fluxo <- T("fluxo_amostra.csv"); painel <- T("painel_info.csv")
zeros <- T("pct_dy_zero_por_ano.csv")
base <- readRDS("data/processed/base_analise.rds")
treino <- readRDS("data/processed/treino.rds"); holdout <- readRDS("data/processed/holdout.rds")
cmd("nObs", nrow(base)); cmd("nFirmas", n_distinct(base$CNPJ_CIA))
cmd("nTreino", nrow(treino)); cmd("nFirmasTreino", n_distinct(treino$CNPJ_CIA))
cmd("nHoldout", nrow(holdout))
cmd("anosMedios", f2(painel$anos_medios, 1))
cmd("nBrutoDFP", fluxo$n_obs[1]); cmd("nListadas", fluxo$n_obs[4])
cmd("pctZeroMin", f2(min(zeros$pct_DY_zero), 0)); cmd("pctZeroMax", f2(max(zeros$pct_DY_zero), 0))
cmd("nPapeis", nrow(T("papel_principal_por_firma.csv")))
tabela_tex(fluxo |> transmute(Etapa = etapa, `Obs. (firma-ano)` = n_obs, Firmas = n_firmas),
           "fluxo_amostra.tex", digitos = 0)

# ---------- EDA ----------
desc <- T("tabela_descritiva.csv"); mv <- T("media_variancia.csv")
dy <- filter(desc, variavel == "DY")
cmd("dyMedia", pct(dy$media)); cmd("dyMediana", pct(dy$mediana)); cmd("dyDP", pct(dy$dp))
cmd("dyMax", pct(dy$max)); cmd("dyAssim", f2(dy$assimetria)); cmd("dyCurt", f2(dy$curtose, 1))
cmd("mvSlope", f2(mv$inclinacao)); cmd("mvLi", f2(mv$ic_inf)); cmd("mvLs", f2(mv$ic_sup))
cmd("mvGrupos", mv$n_grupos)
vif <- read.csv("outputs/tabelas/vif.csv"); cmd("vifMax", f2(max(vif[[4]]^2), 2))
rot_var <- c(DY = "DY", ROE_lag1 = "ROE$_{t-1}$", DL_AT_lag1 = "DL/AT$_{t-1}$",
             MARGEM_lag1 = "Margem$_{t-1}$", TAMANHO_lag1 = "ln(Ativo)$_{t-1}$",
             FCO_AT_lag1 = "FCO/AT$_{t-1}$")
tabela_tex(desc |> transmute(`Variável` = rot_var[variavel], Média = media, Mediana = mediana,
                             DP = dp, `Mín.` = min, Q1 = q25, Q3 = q75, `Máx.` = max,
                             Assimetria = assimetria, Curtose = curtose),
           "tabela_descritiva.tex", digitos = c(0, 3, 3, 3, 3, 3, 3, 3, 2, 2))
tx <- readLines("outputs/tabelas/tabela_descritiva.tex", encoding = "UTF-8")
tx <- gsub("\\_{t-1}", "_{t-1}", tx, fixed = TRUE)
writeLines(tx, "outputs/tabelas/tabela_descritiva.tex", useBytes = TRUE)

# ---------- Seleção ----------
comp <- T("comparacao_candidatos.csv"); fam <- T("comparacao_familias.csv")
res <- T("resumo_modelo_final.csv"); anv <- T("anova_transicao.csv")
g <- function(m, col) comp[[col]][startsWith(comp$modelo, m)]
cmd("nomeFinal", sub(":.*", "", res$modelo)); cmd("pFinal", res$p)
cmd("nCandidatos", nrow(comp))
cmd("roFinal", f2(comp$ro_desvio[comp$selecionado], 3)); cmd("roFinalEP", f2(comp$ro_desvio_ep[comp$selecionado], 3))
cmd("roMin", f2(min(comp$ro_desvio[comp$modelo != "C0: nulo"]), 3))
cmd("roMinNome", sub(":.*", "", comp$modelo[comp$menor_ro]))
cmd("roEstatico", f2(g("C3", "ro_desvio"), 3)); cmd("roNulo", f2(g("C0", "ro_desvio"), 3))
cmd("roTcinco", f2(g("T5", "ro_desvio"), 3)); cmd("roTum", f2(g("T1", "ro_desvio"), 3))
cmd("roTtres", f2(g("T3", "ro_desvio"), 3))
cmd("cvFinal", f2(comp$cv_desvio[comp$selecionado], 3)); cmd("cvTcinco", f2(g("T5", "cv_desvio"), 3))
cmd("trTcinco", f2(g("T5", "desvio_treino"), 3)); cmd("trNulo", f2(g("C0", "desvio_treino"), 3))
cmd("bicFinal", f2(res$BIC, 1)); cmd("aicFinal", f2(res$AIC, 1))
cmd("Ftrans", f2(anv$F[1])); cmd("pFtrans", pv(anv$p[1]))
cmd("Fordem", f2(anv$F[2])); cmd("pFordem", pv(anv$p[2]))
cmd("phiMV", f2(res$phi_MV, 3)); cmd("formaMV", f2(res$forma_gamma_MV, 2))
cmd("phiP", f2(res$phi_pearson, 3)); cmd("phiD", f2(res$phi_deviance, 3))
cmd("RdevFinal", pct(res$R2_deviance)); cmd("RdevEst", pct(res$R2_deviance_estatico))
gf <- function(nm, col) fam[[col]][fam$familia == nm]
cmd("lsGamma", f2(gf("Gamma", "ro_logscore"), 2)); cmd("lsIG", f2(gf("Normal inversa", "ro_logscore"), 2))
cmd("lsNormal", f2(gf("Normal", "ro_logscore"), 2))
cmd("aicGamma", f2(gf("Gamma", "AIC"), 1)); cmd("aicIG", f2(gf("Normal inversa", "AIC"), 1))
cmd("aicNormal", f2(gf("Normal", "AIC"), 1))

# ---------- Coeficientes ----------
cf <- T("coef_modelo_final.csv"); ef <- T("efeito_por_dp.csv"); t1 <- T("coef_T1_completo.csv")
co <- function(t, col = "RM", d = 2) f2(cf[[col]][cf$termo == t], d)
cmd("rmMargem", co("MARGEM_lag1")); cmd("rmMargemLi", co("MARGEM_lag1", "RM_li")); cmd("rmMargemLs", co("MARGEM_lag1", "RM_ls"))
cmd("pMargem", f2(cf$p_modelo[cf$termo == "MARGEM_lag1"], 3)); cmd("pMargemRob", f2(cf$p_robusto[cf$termo == "MARGEM_lag1"], 3))
cmd("rmNM", co("GOVERNANCANovo Mercado")); cmd("rmNMLi", co("GOVERNANCANovo Mercado", "RM_li"))
cmd("rmNMLs", co("GOVERNANCANovo Mercado", "RM_ls"))
cmd("pctNM", f2(100 * (1 - cf$RM[cf$termo == "GOVERNANCANovo Mercado"]), 0))
cmd("betaLDY", co("LDY_ant", "beta")); cmd("rmLDYLi", co("LDY_ant", "RM_li")); cmd("rmLDYLs", co("LDY_ant", "RM_ls"))
cmd("betaLDYLi", f2(log(cf$RM_li[cf$termo == "LDY_ant"]), 2)); cmd("betaLDYLs", f2(log(cf$RM_ls[cf$termo == "LDY_ant"]), 2))
cmd("rmNaoPagou", co("NAO_PAGOU_ant")); cmd("rmNaoPagouLi", co("NAO_PAGOU_ant", "RM_li")); cmd("rmNaoPagouLs", co("NAO_PAGOU_ant", "RM_ls"))
cmd("rmSemInfo", co("SEM_INFO_ant")); cmd("rmSemInfoLi", co("SEM_INFO_ant", "RM_li")); cmd("rmSemInfoLs", co("SEM_INFO_ant", "RM_ls"))
cmd("efMargemDP", f2(ef$var_pct[ef$termo == "MARGEM_lag1"], 1))
cmd("efMargemDPLi", f2(ef$var_pct_li[ef$termo == "MARGEM_lag1"], 1)); cmd("efMargemDPLs", f2(ef$var_pct_ls[ef$termo == "MARGEM_lag1"], 1))
cmd("dpMargem", pct(ef$dp_x[ef$termo == "MARGEM_lag1"], 1))
cmd("razaoEPmax", f2(max(cf$razao_ep[cf$termo != "(Intercept)"]), 2))
cmd("razaoEPmin", f2(min(cf$razao_ep[cf$termo != "(Intercept)"]), 2))
c1 <- function(t, col = "RM") f2(t1[[col]][t1$termo == t], 2)
cmd("tumROE", c1("ROE_lag1")); cmd("tumROELi", c1("ROE_lag1", "RM_li")); cmd("tumROELs", c1("ROE_lag1", "RM_ls"))
cmd("tumDL", c1("DL_AT_lag1")); cmd("tumDLLi", c1("DL_AT_lag1", "RM_li")); cmd("tumDLLs", c1("DL_AT_lag1", "RM_ls"))
cmd("tumFCO", c1("FCO_AT_lag1")); cmd("tumFCOLi", c1("FCO_AT_lag1", "RM_li")); cmd("tumFCOLs", c1("FCO_AT_lag1", "RM_ls"))
cmd("tumTAM", c1("TAMANHO_lag1")); cmd("tumTAMLi", c1("TAMANHO_lag1", "RM_li")); cmd("tumTAMLs", c1("TAMANHO_lag1", "RM_ls"))
cmd("tumNM", c1("GOVERNANCANovo Mercado")); cmd("tumLDY", f2(t1$beta[t1$termo == "LDY_ant"], 2))

# Contrastes interpretáveis dos termos de transição: como l = log DY_{t-1},
# a indicadora compara com uma firma de DY_{t-1} = 100% (l = 0). O contraste
# relevante é contra uma pagadora com DY_{t-1} na MEDIANA do treino:
#   log RM = gamma_ind - gamma_1 * log(DY_med)   (IC por método delta)
fit_fin <- readRDS("outputs/modelos/modelo_final_gamma.rds")
dy_med <- median(exp(treino$LDY_ant[treino$LDY_ant != 0]))
contraste <- function(ind) {
  a <- setNames(rep(0, length(coef(fit_fin))), names(coef(fit_fin)))
  a[ind] <- 1; a["LDY_ant"] <- -log(dy_med)
  est <- sum(a * coef(fit_fin)); ep <- sqrt(drop(t(a) %*% vcov(fit_fin) %*% a))
  c(exp(est), exp(est - 1.96 * ep), exp(est + 1.96 * ep))
}
cnp <- contraste("NAO_PAGOU_ant"); csi <- contraste("SEM_INFO_ant")
cmd("dyMedAnt", pct(dy_med, 1))
cmd("rmNPmed", f2(cnp[1])); cmd("rmNPmedLi", f2(cnp[2])); cmd("rmNPmedLs", f2(cnp[3]))
cmd("rmSImed", f2(csi[1])); cmd("rmSImedLi", f2(csi[2])); cmd("rmSImedLs", f2(csi[3]))
gam1 <- coef(fit_fin)["LDY_ant"]
cmd("efDezLDY", f2(100 * (1.1^gam1 - 1), 1))
cmd("efDobroLDY", f2(100 * (2^gam1 - 1), 0))
cmd("cLintner", f2(1 - gam1, 2))
sens <- T("sensibilidade.csv") |> filter(termo == "GOVERNANCANovo Mercado")
cmd("sensNMmin", f2(min(sens$RM))); cmd("sensNMmax", f2(max(sens$RM)))
cmd("nCenarios", n_distinct(T("sensibilidade.csv")$cenario))

# ---------- Diagnóstico ----------
dg <- T("resumo_diagnostico.csv"); dep <- T("dependencia_temporal_residuos.csv")
cmd("envelope", f2(dg$pct_fora_envelope, 0)); cmd("pctRqTres", f2(dg$pct_rq_abs_maior3, 1))
cmd("nAlav", dg$n_alav_2p_n); cmd("nAlavTres", dg$n_alav_3p_n); cmd("nCook", dg$n_cook_4n)
cmd("maxCook", f2(dg$max_cook, 3)); cmd("linkF", f2(dg$link_test_F, 2)); cmd("linkP", f2(dg$link_test_p, 3))
cmd("rhoEst", f2(dep$rho[1])); cmd("rhoEstLi", f2(dep$rho_li[1])); cmd("rhoEstLs", f2(dep$rho_ls[1]))
cmd("dwEst", f2(dep$DW[1])); cmd("pRhoEst", pv(dep$p_rho[1])); cmd("iccEst", f2(dep$icc_residuos[1]))
cmd("rhoFin", f2(dep$rho[2])); cmd("rhoFinLi", f2(dep$rho_li[2])); cmd("rhoFinLs", f2(dep$rho_ls[2]))
cmd("dwFin", f2(dep$DW[2])); cmd("pRhoFin", f2(dep$p_rho[2], 3)); cmd("iccFin", f2(dep$icc_residuos[2]))
cmd("nPares", dep$n_pares[1])
infl <- T("influencia_sem_cook.csv"); lofo <- T("influencia_lofo.csv")
cmd("cookMargem", f2(exp(infl$beta_sem_influentes[infl$termo == "MARGEM_lag1"]), 2))
cmd("cookNM", f2(exp(infl$beta_sem_influentes[infl$termo == "GOVERNANCANovo Mercado"]), 2))
cmd("cookLDY", f2(infl$beta_sem_influentes[infl$termo == "LDY_ant"], 2))
cmd("lofoMax", f2(max(abs(lofo$var_RM_pct)), 0))
top <- T("top_cook.csv")
cmd("topCook", paste0(top$ticker[1], " (", top$ANO[1], ")"))

# ---------- Holdout ----------
ho <- T("holdout_2024.csv"); ing <- T("holdout_vs_ingenuo.csv")
cal <- T("calibracao_holdout.csv"); cob <- T("cobertura_intervalos.csv")
hf <- function(prefixo, col, d = 2, esc = 100) f2(esc * ho[[col]][startsWith(ho$modelo, prefixo)], d)
cmd("hoMAEFinal", hf("Final:", "MAE")); cmd("hoMAENulo", hf("C0", "MAE")); cmd("hoMAEEst", hf("C3", "MAE"))
cmd("hoMAETcinco", hf("T5", "MAE")); cmd("hoMAETum", hf("T1", "MAE"))
cmd("hoRMSEFinal", hf("Final:", "RMSE")); cmd("hoRMSENulo", hf("C0", "RMSE"))
cmd("hoDevFinal", hf("Final:", "Desvio_med", 3, 1)); cmd("hoDevNulo", hf("C0", "Desvio_med", 3, 1))
cmd("hoDevEst", hf("C3", "Desvio_med", 3, 1)); cmd("hoDevTum", hf("T1", "Desvio_med", 3, 1))
cmd("hoDevTcinco", hf("T5", "Desvio_med", 3, 1))
cmd("hoLSFinal", hf("Final:", "LogScore", 2, 1)); cmd("hoCalibRazao", hf("Final:", "Calib_razao", 2, 1))
cmd("ganhoMAE", f2(100 * (1 - ho$MAE[startsWith(ho$modelo, "Final:")] / ho$MAE[startsWith(ho$modelo, "C0")]), 0))
cmd("calSlope", f2(cal$inclinacao)); cmd("calSlopeLi", f2(cal$incl_li)); cmd("calSlopeLs", f2(cal$incl_ls))
cmd("cobCinquenta", pct(cob$cobertura[cob$nivel_nominal == .5], 0))
cmd("cobOitenta", pct(cob$cobertura[cob$nivel_nominal == .8], 0))
cmd("cobNoventa", pct(cob$cobertura[cob$nivel_nominal == .9], 0))
cmd("cobNoventaCinco", pct(cob$cobertura[cob$nivel_nominal == .95], 0))
cmd("ingN", ing$n[1]); cmd("ingRMSE", pct(ing$RMSE[1], 2)); cmd("ingMAE", pct(ing$MAE[1], 2))
cmd("ingRMSEfin", pct(ing$RMSE[2], 2)); cmd("ingMAEfin", pct(ing$MAE[2], 2))
cmd("ingMedAE", pct(ing$MedAE[1], 2)); cmd("ingMedAEfin", pct(ing$MedAE[2], 2))
tabela_tex(ing |> transmute(Previsor = modelo, n, `RMSE (p.p.)` = 100 * RMSE, `MAE (p.p.)` = 100 * MAE,
                            `MedAE (p.p.)` = 100 * MedAE, `Desvio médio` = Desvio_med),
           "holdout_vs_ingenuo.tex", digitos = c(0, 0, 2, 2, 2, 3))
tabela_tex(cob |> transmute(`Nível nominal (%)` = 100 * nivel_nominal,
                            `Cobertura (%)` = 100 * cobertura, `Abaixo do limite inf. (%)` = 100 * abaixo,
                            `Acima do limite sup. (%)` = 100 * acima),
           "cobertura_intervalos.tex", digitos = c(0, 1, 1, 1))

# ---------- Viés-variância e estresse ----------
bv <- T("vies_variancia_bootstrap.csv")
b <- function(prefixo, col) bv[[col]][startsWith(bv$modelo, prefixo)]
cmd("bvVarCum", f2(1e4 * b("C1", "variancia"), 2)); cmd("bvVarFinal", f2(1e4 * b("Final", "variancia"), 2))
cmd("bvVarTum", f2(1e4 * b("T1", "variancia"), 2)); cmd("bvVarTquatro", f2(1e4 * b("T4", "variancia"), 2))
cmd("bvVarTcinco", f2(1e4 * b("T5", "variancia"), 1))
cmd("bvViesFinal", f2(1e4 * b("Final", "vies2_ruido"), 1)); cmd("bvViesTcinco", f2(1e4 * b("T5", "vies2_ruido"), 1))
cmd("bvEQMFinal", f2(1e4 * b("Final", "EQM"), 1)); cmd("bvEQMTcinco", f2(1e4 * b("T5", "EQM"), 1))
cmd("bvRazao", f2(b("T5", "variancia") / b("Final", "variancia"), 0))
es <- T("estresse_2021.csv")
e <- function(prefixo, col, d = 3, esc = 1) f2(esc * es[[col]][startsWith(es$modelo, prefixo)], d)
cmd("esDevCum", e("C1", "Desvio_med_m")); cmd("esDevFinal", e(cmds$nomeFinal, "Desvio_med_m"))
cmd("esMAECum", e("C1", "MAE_m", 2, 100)); cmd("esMAEFinal", e(cmds$nomeFinal, "MAE_m", 2, 100))
tabela_tex(es |> transmute(Modelo = modelo, `Desvio médio` = Desvio_med_m, `(EP)` = Desvio_med_ep,
                           `RMSE (p.p.)` = 100 * RMSE_m, `MAE (p.p.)` = 100 * MAE_m, `Log-score` = LogScore_m),
           "estresse_2021.tex", digitos = c(0, 3, 3, 2, 2, 3))

# ---------- Selic (dados) ----------
sel <- read_csv("data/raw/selic_fim_ano.csv", show_col_types = FALSE)
cmd("selicMin", f2(min(sel$SELIC_FIM[sel$ANO %in% 2017:2023]), 2))
cmd("selicMax", f2(max(sel$SELIC_FIM[sel$ANO %in% 2017:2023]), 2))

# ---------- Grava numeros.tex ----------
linhas <- c("% Gerado automaticamente por src/08_numeros_latex.r — não editar à mão",
            sprintf("\\newcommand{\\%s}{%s\\xspace}", names(cmds), unlist(cmds)))
writeLines(linhas, "outputs/tabelas/numeros.tex", useBytes = TRUE)
cat("✔ numeros.tex:", length(cmds), "macros\n")

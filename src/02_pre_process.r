# =============================================================
# 02_pre_process.r — Limpeza, covariáveis, defasagens e partição
# -------------------------------------------------------------
# Entrada : data/raw/painel_bruto.rds   (01_coleta_dados.r)
# Saídas  : data/processed/base_analise.rds  (2018–2024, DY > 0)
#           data/processed/treino.rds        (2018–2023: seleção)
#           data/processed/holdout.rds       (2024: teste final)
#           data/processed/base_analise.csv  (versão aberta)
#           outputs/tabelas/fluxo_amostra.csv
# =============================================================

source("src/00_setup.r")
bruto <- readRDS("data/raw/painel_bruto.rds")

fluxo <- list()
registrar <- function(df, etapa) {
  fluxo[[length(fluxo) + 1]] <<- tibble(etapa = etapa, n_obs = nrow(df),
                                        n_firmas = n_distinct(df$CNPJ_CIA))
  df
}

# -------------------------------------------------------------
# 1) Setor: preencher lacunas dentro da firma e agrupar em macro-setores
# -------------------------------------------------------------
REGEX_FIN <- paste0("Bancos|Seguradora|Intermedia|Arrendamento|Securiza|",
                    "Factoring|Previd|Bolsa|Crédito|Emp\\. Adm\\. Part\\. - (Bancos|Seguradoras|Intermed)")

# Holdings ("Emp. Adm. Part. - <setor>") são classificadas pelo setor da controlada.
# A ordem importa: commodities antes de utilidades ("Petróleo e Gás").
macro_setor <- function(s) {
  s <- sub("^Emp\\. Adm\\. Part\\. - ", "", s)
  case_when(
    grepl(REGEX_FIN, s)                                                              ~ "Financeiro",
    grepl("Petróleo|Mineral|Mineração|Metalurgia|Siderurgia|Papel|Química|Petroq|Agricultura", s) ~ "Commodities",
    grepl("Energia|Saneamento|Água", s)                                              ~ "Utilidade pública",
    grepl("Comércio|Têxtil|Calçad|Brinquedo|Educação|Hospedagem|Turismo|Alimentos|Bebidas|Fumo|Saúde|médicos|Farmac|Higiene", s) ~ "Consumo",
    grepl("Constru|Const\\.|Imobili|Máq|Equip|Veíc|Transporte|Logística|Embalagens|Material", s) ~ "Indústria e construção",
    TRUE ~ "Serviços e outros")
}

base <- bruto |>
  arrange(CNPJ_CIA, ANO) |>
  group_by(CNPJ_CIA) |>
  tidyr::fill(SETOR, GOVERNANCA, .direction = "downup") |>
  ungroup() |>
  mutate(SETOR_MACRO = macro_setor(coalesce(SETOR, "")))

# -------------------------------------------------------------
# 2) Covariáveis contemporâneas (escala contábil em R$)
# -------------------------------------------------------------
z0 <- function(x) coalesce(x, 0)
base <- base |>
  mutate(
    ROE       = if_else(patrimonio_liq > 0, lucro_liq / patrimonio_liq, NA_real_),
    MARGEM    = if_else(receita_liq > 0, lucro_liq / receita_liq, NA_real_),
    TAMANHO   = if_else(ativo_total > 0, log(ativo_total), NA_real_),
    DIV_LIQ   = if_else(is.na(emprest_cp) & is.na(emprest_lp), NA_real_,
                        z0(emprest_cp) + z0(emprest_lp) - z0(caixa) - z0(aplic_fin)),
    DL_AT     = DIV_LIQ / ativo_total,
    EBITDA    = ebit + abs(z0(deprec_amort)),
    DL_EBITDA = if_else(EBITDA > 0, DIV_LIQ / EBITDA, NA_real_),
    FCO_AT    = fco / ativo_total,
    DY        = if_else(!is.na(preco_fech_ant) & preco_fech_ant > 0,
                        proventos / preco_fech_ant, NA_real_)
  )

# -------------------------------------------------------------
# 3) Defasagens X_{t-1}: exigem que t-1 seja o ano imediatamente anterior
# -------------------------------------------------------------
vars_x <- c("ROE", "MARGEM", "TAMANHO", "DL_AT", "DL_EBITDA", "FCO_AT")
base <- base |>
  arrange(CNPJ_CIA, ANO) |>
  group_by(CNPJ_CIA) |>
  mutate(consec = lag(ANO) == ANO - 1L,
         dias_neg_ant = if_else(consec, lag(dias_neg), NA_integer_),
         across(all_of(vars_x), ~ if_else(consec, lag(.x), NA_real_),
                .names = "{.col}_lag1")) |>
  ungroup() |>
  mutate(GOVERNANCA = factor(GOVERNANCA, levels = c("Tradicional", "Nível 1",
                                                    "Nível 2", "Novo Mercado")),
         SETOR_MACRO = factor(SETOR_MACRO))

# -------------------------------------------------------------
# 3b) Termos de TRANSIÇÃO (modelo de Markov de ordem q; Zeger & Qaqish, 1988)
#     A dependência temporal é tratada dentro do MLG condicionando na
#     história da resposta: DY_{t-1} e DY_{t-2} entram como covariáveis.
#     Calculados ANTES do filtro DY > 0, pois "não pagou em t-1" é informação.
#     Codificação: LDY_ant = log(DY_{t-1}) se DY_{t-1} > 0, senão 0, com
#     indicadoras para "não pagou" (DY_{t-1} = 0) e "sem cotação" (NA).
# -------------------------------------------------------------
base <- base |>
  arrange(CNPJ_CIA, ANO) |>
  group_by(CNPJ_CIA) |>
  mutate(DY_ant  = if_else(lag(ANO) == ANO - 1L, lag(DY), NA_real_),
         DY_ant2 = if_else(lag(ANO, 2) == ANO - 2L, lag(DY, 2), NA_real_)) |>
  ungroup() |>
  mutate(LDY_ant       = if_else(coalesce(DY_ant, 0) > 0, log(DY_ant), 0),
         NAO_PAGOU_ant = as.integer(coalesce(DY_ant == 0, FALSE)),
         SEM_INFO_ant  = as.integer(is.na(DY_ant)),
         LDY_ant2      = if_else(coalesce(DY_ant2, 0) > 0, log(DY_ant2), 0),
         NAO_PAGOU_ant2 = as.integer(coalesce(DY_ant2 == 0, FALSE)),
         SEM_INFO_ant2  = as.integer(is.na(DY_ant2)))

# -------------------------------------------------------------
# 4) Filtros documentados (fluxo da amostra)
# -------------------------------------------------------------
vars_modelo <- c("DY", "ROE_lag1", "DL_AT_lag1", "MARGEM_lag1",
                 "TAMANHO_lag1", "FCO_AT_lag1", "GOVERNANCA")

b <- base |> filter(ANO %in% ANOS_ESTUDO, !is.na(ativo_total)) |>
  registrar("1. Firma-ano com DFP (2018–2024)")
b <- b |> filter(SETOR_MACRO != "Financeiro") |> registrar("2. Exclui setor financeiro")
b <- b |> filter(!is.na(DY)) |> registrar("3. Com cotação em t-1 (listada)")
b <- b |> filter(coalesce(dias_neg_ant, 0L) >= 60) |>
  registrar("4. Liquidez mínima: >= 60 pregões com negócio em t-1")

# taxa de não pagadores (DY = 0) antes do condicionamento em DY > 0
zeros <- b |> group_by(ANO) |> summarise(n = n(), pct_DY_zero = 100 * mean(DY == 0))
write_csv(zeros, "outputs/tabelas/pct_dy_zero_por_ano.csv")

b <- b |> filter(DY > 0) |> registrar("5. Pagadoras de proventos (DY > 0)")
b <- b |> filter(DY <= 1) |> registrar("6. Exclui DY > 100% (erro de cotação/evento)")

# diagnóstico de ausentes (após filtros de população, antes do caso completo)
ausentes <- b |>
  summarise(across(all_of(c(vars_modelo, "DL_EBITDA_lag1", "SETOR_MACRO")),
                   ~ 100 * mean(is.na(.x)))) |>
  pivot_longer(everything(), names_to = "variavel", values_to = "pct_ausente") |>
  arrange(desc(pct_ausente))
write_csv(ausentes, "outputs/tabelas/diagnostico_ausentes.csv")

b <- b |> filter(if_all(all_of(vars_modelo), ~ !is.na(.x))) |>
  registrar("7. Casos completos nas preditoras defasadas")

# -------------------------------------------------------------
# 5) Winsorização 1%/99% das PREDITORAS, com limites estimados no
#    TREINO (2018–2023) e aplicados ao holdout — evita vazamento.
#    A resposta NÃO é winsorizada (mudança em relação à Entrega 2;
#    a versão winsorizada entra só na análise de sensibilidade).
# -------------------------------------------------------------
vars_wins <- c("ROE_lag1", "DL_AT_lag1", "MARGEM_lag1", "FCO_AT_lag1", "DL_EBITDA_lag1")
limites <- b |> filter(ANO %in% ANOS_TREINO) |>
  summarise(across(all_of(vars_wins),
                   ~ list(quantile(.x, c(.01, .99), na.rm = TRUE)))) |>
  as.list() |> lapply(`[[`, 1)
for (v in vars_wins)
  b[[v]] <- pmin(pmax(b[[v]], limites[[v]][1]), limites[[v]][2])

# Termos de transição: winsoriza log DY_{t-q} só entre os pagadores (os zeros
# codificam "não pagou/sem cotação"). Evita que pagamentos simbólicos
# (ex.: PETR4 2020, DY = 0,0015%) gerem log DY_{t-1} ~ -11 e previsões ~0.
for (v in c("LDY_ant", "LDY_ant2")) {
  pag <- b$ANO %in% ANOS_TREINO & b[[v]] != 0
  q <- quantile(b[[v]][pag], c(.01, .99))
  b[[v]] <- if_else(b[[v]] != 0, pmin(pmax(b[[v]], q[1]), q[2]), 0)
  limites[[v]] <- q
}

limites_df <- tibble(variavel = names(limites),
                     p01 = sapply(limites, `[`, 1), p99 = sapply(limites, `[`, 2))
write_csv(limites_df, "outputs/tabelas/limites_winsorizacao.csv")

# DY winsorizado (somente para sensibilidade)
q_dy <- quantile(b$DY[b$ANO %in% ANOS_TREINO], c(.01, .99))
b <- b |> mutate(DY_wins = pmin(pmax(DY, q_dy[1]), q_dy[2]))

# -------------------------------------------------------------
# 6) Painel e partição
# -------------------------------------------------------------
base_analise <- b |>
  select(CNPJ_CIA, DENOM_CIA, ticker, ANO, SETOR, SETOR_MACRO, GOVERNANCA,
         CONTROLE, DY, DY_wins, proventos, preco_fech_ant, dias_neg_ant,
         SELIC_ant, DY_ant, DY_ant2, LDY_ant, NAO_PAGOU_ant, SEM_INFO_ant,
         LDY_ant2, NAO_PAGOU_ant2, SEM_INFO_ant2, ends_with("_lag1")) |>
  arrange(CNPJ_CIA, ANO)

painel_info <- base_analise |> count(CNPJ_CIA, name = "n_anos") |>
  summarise(n_firmas = n(), n_obs = sum(n_anos), anos_medios = mean(n_anos),
            anos_min = min(n_anos), anos_max = max(n_anos),
            pct_firmas_1ano = 100 * mean(n_anos == 1))
write_csv(painel_info, "outputs/tabelas/painel_info.csv")
write_csv(bind_rows(fluxo), "outputs/tabelas/fluxo_amostra.csv")

treino  <- base_analise |> filter(ANO %in% ANOS_TREINO)
holdout <- base_analise |> filter(ANO == ANO_HOLDOUT)

# Dobras da CV agrupada por firma (fixas, reutilizadas por todos os modelos)
firmas <- sort(unique(treino$CNPJ_CIA))
set.seed(SEED)
dobra_firma <- tibble(CNPJ_CIA = firmas,
                      fold = sample(rep_len(seq_len(K_FOLDS), length(firmas))))
treino <- treino |> left_join(dobra_firma, by = "CNPJ_CIA")

saveRDS(base_analise, "data/processed/base_analise.rds")
saveRDS(treino,       "data/processed/treino.rds")
saveRDS(holdout,      "data/processed/holdout.rds")
write_csv(base_analise, "data/processed/base_analise.csv")

print(bind_rows(fluxo))
cat("✔ Base final:", nrow(base_analise), "obs |", n_distinct(base_analise$CNPJ_CIA),
    "firmas | treino:", nrow(treino), "| holdout 2024:", nrow(holdout), "\n")

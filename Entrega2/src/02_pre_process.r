# =============================================================
# 02_pre_process.R — Limpeza, defasagens, winsorização e painel
# =============================================================

source("src/00_setup.r")
base <- readRDS("data/raw/base_bruta.rds")

# 1) padronização e filtros iniciais
base <- base %>%
  mutate(ANO = as.integer(ANO)) %>%
  filter(ANO %in% ANOS_ESTUDO) %>%
  { if ("SETOR" %in% names(.)) filter(., !SETOR %in% c("Financeiro","Bancos","Seguros")) else . }

# 2) construção das covariáveis contemporâneas
base <- base %>%
  mutate(
    ROE            = LUCRO_LIQ / PATRIMONIO_LIQ,
    MARGEM_LIQ     = LUCRO_LIQ / RECEITA_LIQ,
    TAMANHO        = log(ATIVO_TOTAL),
    FCO_AT         = FCO / ATIVO_TOTAL,
    DIVIDA_LIQ     = pmax(ATIVO_TOTAL - PATRIMONIO_LIQ, 0),
    EBITDA_APROX   = pmax(LUCRO_LIQ + 0.1 * RECEITA_LIQ, 1e-6),
    DIV_LIQ_EBITDA = DIVIDA_LIQ / EBITDA_APROX,
    GOVERNANCA     = factor(GOVERNANCA,
                            levels = c("Tradicional","Nível 1",
                                       "Nível 2","Novo Mercado")),
    DY             = DY
  )

# 3) ordenar pelo painel e criar defasagens (X_{t-1})
base <- base %>%
  arrange(CNPJ_CIA, ANO) %>%
  group_by(CNPJ_CIA) %>%
  mutate(
    ROE_lag1            = lag(ROE, 1),
    DIV_LIQ_EBITDA_lag1 = lag(DIV_LIQ_EBITDA, 1),
    MARGEM_LIQ_lag1     = lag(MARGEM_LIQ, 1),
    TAMANHO_lag1        = lag(TAMANHO, 1),
    FCO_AT_lag1         = lag(FCO_AT, 1)
  ) %>% ungroup()

# 4) diagnóstico de ausentes
vars_modelo <- c("DY","ROE_lag1","DIV_LIQ_EBITDA_lag1",
                 "MARGEM_LIQ_lag1","TAMANHO_lag1","GOVERNANCA","FCO_AT_lag1")
missings <- base %>%
  select(all_of(vars_modelo)) %>%
  summarise(across(everything(), ~ mean(is.na(.x)) * 100)) %>%
  pivot_longer(everything(), names_to = "variavel", values_to = "pct_ausente")
write_csv(missings, "outputs/tabelas/diagnostico_ausentes.csv")

# 5) filtros: remover linhas com qualquer ausente após defasagem
base_limpa <- base %>%
  filter(if_all(all_of(vars_modelo), ~ !is.na(.x))) %>%
  filter(DY > 0, is.finite(DY))

# 6) winsorização (1%/99%) para reduzir influência de outliers
winsorizar <- function(x, p = 0.01) {
  q <- quantile(x, probs = c(p, 1 - p), na.rm = TRUE)
  pmin(pmax(x, q[1]), q[2])
}
base_limpa <- base_limpa %>%
  mutate(across(c(DY, ROE_lag1, DIV_LIQ_EBITDA_lag1,
                  MARGEM_LIQ_lag1, FCO_AT_lag1), winsorizar))

# 7) métrica simples de (des)balanceamento do painel
painel_info <- base_limpa %>%
  count(CNPJ_CIA, name = "n_anos") %>%
  summarise(n_firmas = n(), anos_medios = mean(n_anos),
            anos_min = min(n_anos), anos_max = max(n_anos))
write_csv(painel_info, "outputs/tabelas/painel_info.csv")

# 8) separação rolling-origin (ano a ano)
ano_teste <- ANO_TREINO_FIM + 1
treino <- base_limpa %>% filter(ANO <= ANO_TREINO_FIM)
teste  <- base_limpa %>% filter(ANO == ano_teste)

saveRDS(base_limpa, "data/processed/base_analise.rds")
saveRDS(treino,     "data/processed/treino.rds")
saveRDS(teste,      "data/processed/teste.rds")

cat("✔ Base final:", nrow(base_limpa),
    "obs |", n_distinct(base_limpa$CNPJ_CIA), "firmas |",
    "painel médio:", round(painel_info$anos_medios, 2), "anos/firma.\n")
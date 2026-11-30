# =============================================================
# 01_coleta_dados.R — Coleta CVM (DFP, FCA) e B3 (fallback simulado)
# =============================================================

source("src/00_setup.r")

baixar_zip <- function(url, dest) {
  if (file.exists(dest)) return(dest)
  tryCatch({ download.file(url, dest, mode = "wb", quiet = TRUE); dest },
           error = function(e) { message("⚠ ", conditionMessage(e)); NULL })
}
baixar_dfp <- function(ano)
  baixar_zip(glue("https://dados.cvm.gov.br/dados/CIA_ABERTA/DOC/DFP/DADOS/dfp_cia_aberta_{ano}.zip"),
             file.path("data/raw", glue("dfp_cia_aberta_{ano}.zip")))
baixar_fca <- function(ano)
  baixar_zip(glue("https://dados.cvm.gov.br/dados/CIA_ABERTA/DOC/FCA/DADOS/fca_cia_aberta_{ano}.zip"),
             file.path("data/raw", glue("fca_cia_aberta_{ano}.zip")))

ler_dfp <- function(zip_path, ano) {
  if (is.null(zip_path) || !file.exists(zip_path)) return(NULL)
  exdir <- file.path("data/raw", glue("dfp_{ano}"))
  dir.create(exdir, showWarnings = FALSE, recursive = TRUE)
  unzip(zip_path, exdir = exdir, overwrite = TRUE)
  arqs <- list.files(exdir, pattern = "_con_.*\\.csv$", full.names = TRUE)
  nomes <- tools::file_path_sans_ext(basename(arqs))
  lst <- lapply(arqs, function(f)
    data.table::fread(f, encoding = "Latin-1", showProgress = FALSE))
  names(lst) <- nomes
  lst
}

extrair_bpa <- function(df) df %>%
  filter(CD_CONTA == "1", ORDEM_EXERC == "ÚLTIMO") %>%
  transmute(CNPJ_CIA, DT_REFER, DENOM_CIA, ATIVO_TOTAL = VL_CONTA)
extrair_bpp <- function(df) df %>%
  filter(CD_CONTA == "2.03", ORDEM_EXERC == "ÚLTIMO") %>%
  transmute(CNPJ_CIA, DT_REFER, PATRIMONIO_LIQ = VL_CONTA)
extrair_dre <- function(df) df %>%
  filter(ORDEM_EXERC == "ÚLTIMO", CD_CONTA %in% c("3.01","3.11")) %>%
  mutate(VAR = recode(CD_CONTA, "3.01"="RECEITA_LIQ", "3.11"="LUCRO_LIQ")) %>%
  select(CNPJ_CIA, DT_REFER, VAR, VL_CONTA) %>%
  pivot_wider(names_from = VAR, values_from = VL_CONTA)

consolidar_ano <- function(ano) {
  zip <- baixar_dfp(ano); lst <- ler_dfp(zip, ano)
  if (is.null(lst)) return(NULL)
  bpa <- extrair_bpa(lst[[grep("BPA_con", names(lst))[1]]])
  bpp <- extrair_bpp(lst[[grep("BPP_con", names(lst))[1]]])
  dre <- extrair_dre(lst[[grep("DRE_con", names(lst))[1]]])
  bpa %>% left_join(bpp, by = c("CNPJ_CIA","DT_REFER")) %>%
          left_join(dre, by = c("CNPJ_CIA","DT_REFER")) %>% mutate(ANO = ano)
}

ler_governanca <- function(ano) {
  zip <- baixar_fca(ano); if (is.null(zip)) return(NULL)
  exdir <- file.path("data/raw", glue("fca_{ano}"))
  dir.create(exdir, showWarnings = FALSE, recursive = TRUE)
  unzip(zip, exdir = exdir, overwrite = TRUE)
  arq <- list.files(exdir, pattern = "fca_cia_aberta_.*segmento.*\\.csv$",
                    full.names = TRUE, ignore.case = TRUE)
  if (length(arq) == 0) return(NULL)
  data.table::fread(arq[1], encoding = "Latin-1") %>%
    transmute(CNPJ_CIA, ANO = ano, GOVERNANCA = `Segmento de Listagem`)
}

# -------- Fallback: painel simulado com estrutura temporal realista ---------
gerar_dados_simulados <- function(n_empresas = 200, anos = ANOS_ESTUDO, seed = SEED) {
  set.seed(seed)
  firms <- tibble(
    CNPJ_CIA = sprintf("00.%03d.%03d/0001-%02d",
                       1:n_empresas, sample(1:999, n_empresas), sample(10:99, n_empresas, replace = TRUE)),
    DENOM_CIA = paste("Empresa", LETTERS[1:n_empresas]),
    SETOR = sample(c("Indústria","Comércio","Serviços","Energia","Saneamento"),
                   n_empresas, TRUE),
    GOVERNANCA = sample(c("Tradicional","Nível 1","Nível 2","Novo Mercado"),
                        n_empresas, TRUE, prob = c(.35,.15,.15,.35)),
    # efeito fixo de firma (heterogeneidade não observada)
    alpha_i = rnorm(n_empresas, 0, 0.4)
  )
  # choques macro por ano
  macro <- tibble(ANO = anos, delta_t = c(-0.1, 0.0, -0.35, 0.15, 0.1, 0.05, 0.2))

  tidyr::expand_grid(firms, ANO = anos) %>%
    left_join(macro, by = "ANO") %>%
    group_by(CNPJ_CIA) %>% arrange(ANO) %>%
    mutate(
      ATIVO_TOTAL    = rlnorm(n(), 14.5, 1.3) * (1 + 0.05 * row_number()),
      PATRIMONIO_LIQ = ATIVO_TOTAL * runif(n(), .25, .65),
      RECEITA_LIQ    = ATIVO_TOTAL * runif(n(), .4, 1.2),
      LUCRO_LIQ      = RECEITA_LIQ * rnorm(n(), .08, .06),
      FCO            = ATIVO_TOTAL * rnorm(n(), .10, .05),
      DIVIDENDOS     = pmax(LUCRO_LIQ * runif(n(), .1, .8), 0),
      PRECO_ACAO     = pmax(rlnorm(n(), 2.5, .8), .5),
      # DY depende de firm effect + macro effect + ruído Gamma
      eta_base       = 0.5 + alpha_i + delta_t + rnorm(n(), 0, 0.2),
      DY             = pmax(exp(eta_base) * rgamma(n(), 4, 2), 1e-4)
    ) %>% ungroup() %>% select(-alpha_i, -delta_t, -eta_base)
}

message("→ Tentando coleta real CVM/B3...")
base_real <- tryCatch(map_dfr(ANOS_ESTUDO, consolidar_ano), error = function(e) NULL)

if (is.null(base_real) || nrow(base_real) < 100) {
  message("⚠ Usando dados simulados (fallback).")
  base_real <- gerar_dados_simulados()
  gov <- base_real %>% select(CNPJ_CIA, ANO, GOVERNANCA)
} else {
  gov <- map_dfr(ANOS_ESTUDO, ler_governanca)
  base_real <- base_real %>% left_join(gov, by = c("CNPJ_CIA","ANO"))
}

saveRDS(base_real, "data/raw/base_bruta.rds")
cat("✔ Base bruta:", nrow(base_real), "linhas.\n")
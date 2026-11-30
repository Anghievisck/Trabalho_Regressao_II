# =============================================================
# 01_coleta_dados.r — Coleta de dados REAIS (CVM + Yahoo Finance)
# -------------------------------------------------------------
# Substitui o painel sintético da Entrega 2.
#
# Fontes (todas públicas):
#   * Banco Central (SGS, série 432): Selic meta no fim de cada ano
#   * CVM — Dados Abertos (licença: Open Database / Domínio Público)
#       - DFP  (demonstrações financeiras padronizadas, 2017–2024)
#       - FCA  (formulário cadastral: setor, segmento de listagem, tickers)
#   * Yahoo Finance (endpoint público v8/chart): cotações diárias,
#     dividendos e JCP por ex-data, ajustados por desdobramentos.
#
# Saída: data/raw/painel_bruto.rds   (firma-ano, sem filtros)
# Os arquivos brutos ficam em data/raw/cvm e data/raw/yahoo (cache):
# se já existirem, NÃO são baixados novamente.
# =============================================================

source("src/00_setup.r")

URL_DFP <- "https://dados.cvm.gov.br/dados/CIA_ABERTA/DOC/DFP/DADOS/dfp_cia_aberta_{ano}.zip"
URL_FCA <- "https://dados.cvm.gov.br/dados/CIA_ABERTA/DOC/FCA/DADOS/fca_cia_aberta_{ano}.zip"

baixar <- function(url, dest, tentativas = 3) {
  if (file.exists(dest) && file.size(dest) > 0) return(invisible(dest))
  for (k in seq_len(tentativas)) {
    ok <- tryCatch({ curl::curl_download(url, dest, quiet = TRUE); TRUE },
                   error = function(e) { message("  tentativa ", k, ": ", conditionMessage(e)); FALSE })
    if (ok) return(invisible(dest))
    Sys.sleep(2 * k)
  }
  stop("Falha ao baixar ", url)
}

ler_csv_zip <- function(zip, arquivo) {
  if (!arquivo %in% unzip(zip, list = TRUE)$Name) return(NULL)
  tmp <- tempfile(); dir.create(tmp)
  unzip(zip, files = arquivo, exdir = tmp)
  dt <- data.table::fread(file.path(tmp, arquivo), sep = ";", encoding = "Latin-1",
                          colClasses = "character", showProgress = FALSE)
  unlink(tmp, recursive = TRUE)
  dt
}

# -------------------------------------------------------------
# 1) DFP — contas padronizadas (códigos fixos da CVM)
# -------------------------------------------------------------
CONTAS <- list(
  BPA    = c("1" = "ativo_total", "1.01.01" = "caixa", "1.01.02" = "aplic_fin"),
  BPP    = c("2.03" = "patrimonio_liq", "2.01.04" = "emprest_cp",
             "2.02.01" = "emprest_lp"),
  DRE    = c("3.01" = "receita_liq", "3.05" = "ebit", "3.11" = "lucro_liq"),
  DFC_MI = c("6.01" = "fco"),
  DFC_MD = c("6.01" = "fco"),
  DVA    = c("7.04.01" = "deprec_amort")
)

extrair_dfp <- function(ano) {
  zip <- baixar(glue(URL_DFP), file.path("data/raw/cvm", glue("dfp_cia_aberta_{ano}.zip")))
  out <- list()
  for (dem in names(CONTAS)) for (esc in c("con", "ind")) {
    dt <- ler_csv_zip(zip, glue("dfp_cia_aberta_{dem}_{esc}_{ano}.csv"))
    if (is.null(dt)) next
    dt <- dt[ORDEM_EXERC == "ÚLTIMO" & CD_CONTA %in% names(CONTAS[[dem]])]
    dt[, VERSAO := as.integer(VERSAO)]
    dt <- dt[dt[, .I[VERSAO == max(VERSAO)], by = CNPJ_CIA]$V1]   # versão mais recente
    dt[, valor := as.numeric(VL_CONTA) * ifelse(ESCALA_MOEDA == "MIL", 1e3, 1)]
    out[[length(out) + 1]] <- dt[, .(CNPJ_CIA, DENOM_CIA, CD_CVM, ANO = ano,
                                     escopo = esc,
                                     variavel = CONTAS[[dem]][CD_CONTA], valor)]
  }
  dt <- data.table::rbindlist(out)
  # Consolidado tem prioridade; individual só para firmas sem consolidado
  dt[, tem_con := any(escopo == "con"), by = CNPJ_CIA]
  dt <- dt[(tem_con & escopo == "con") | (!tem_con & escopo == "ind")]
  dt <- unique(dt, by = c("CNPJ_CIA", "variavel"))
  data.table::dcast(dt, CNPJ_CIA + DENOM_CIA + CD_CVM + ANO ~ variavel,
                    value.var = "valor")
}

message("→ [CVM] DFP ", min(ANOS_DFP), "–", max(ANOS_DFP))
dfp <- purrr::map(ANOS_DFP, function(a) { message("  DFP ", a); extrair_dfp(a) }) |>
  data.table::rbindlist(fill = TRUE) |> as_tibble()

# -------------------------------------------------------------
# 2) FCA — setor, segmento de listagem e códigos de negociação
# -------------------------------------------------------------
ler_fca <- function(ano) {
  zip <- baixar(glue(URL_FCA), file.path("data/raw/cvm", glue("fca_cia_aberta_{ano}.zip")))
  ultima <- function(dt) {
    dt[, Versao := as.integer(Versao)]
    dt[dt[, .I[Versao == max(Versao)], by = CNPJ_Companhia]$V1]
  }
  geral <- ultima(ler_csv_zip(zip, glue("fca_cia_aberta_geral_{ano}.csv")))
  vm    <- ultima(ler_csv_zip(zip, glue("fca_cia_aberta_valor_mobiliario_{ano}.csv")))
  vm <- vm[Mercado == "Bolsa" & nzchar(Codigo_Negociacao) &
           grepl("^Ações|^Units|^Certificado", Valor_Mobiliario)]
  list(
    geral = as_tibble(geral[, .(CNPJ_CIA = CNPJ_Companhia, ANO = ano,
                                SETOR = Setor_Atividade,
                                CONTROLE = Especie_Controle_Acionario,
                                SITUACAO = Situacao_Registro_CVM)]),
    vm    = as_tibble(vm[, .(CNPJ_CIA = CNPJ_Companhia, ANO = ano,
                             ticker = toupper(trimws(Codigo_Negociacao)),
                             SEGMENTO = Segmento)])
  )
}

message("→ [CVM] FCA ", min(ANOS_ESTUDO), "–", max(ANOS_ESTUDO))
fca <- purrr::map(ANOS_ESTUDO, function(a) { message("  FCA ", a); ler_fca(a) })
fca_geral <- bind_rows(purrr::map(fca, "geral")) |> distinct(CNPJ_CIA, ANO, .keep_all = TRUE)
fca_vm    <- bind_rows(purrr::map(fca, "vm"))

# Segmento de listagem por firma-ano (o mais alto declarado entre os papéis)
ordem_seg <- c("Tradicional", "Nível 1", "Nível 2", "Novo Mercado")
seg_firma <- fca_vm |>
  mutate(GOVERNANCA = case_when(
    grepl("Novo Mercado", SEGMENTO, ignore.case = TRUE) ~ "Novo Mercado",
    grepl("N[íi]vel 2|Bovespa Mais", SEGMENTO, ignore.case = TRUE) ~ "Nível 2",
    grepl("N[íi]vel 1", SEGMENTO, ignore.case = TRUE) ~ "Nível 1",
    TRUE ~ "Tradicional")) |>
  group_by(CNPJ_CIA, ANO) |>
  summarise(GOVERNANCA = ordem_seg[max(match(GOVERNANCA, ordem_seg))], .groups = "drop")

# -------------------------------------------------------------
# 3) Yahoo Finance — preços diários e proventos por ticker
# -------------------------------------------------------------
tickers <- fca_vm |>
  filter(grepl("^[A-Z]{4}[0-9]{1,2}$", ticker)) |>
  distinct(CNPJ_CIA, ticker)

baixar_yahoo <- function(tk) {
  dest <- file.path("data/raw/yahoo", paste0(tk, ".json"))
  if (file.exists(dest)) return(dest)
  url <- glue("https://query1.finance.yahoo.com/v8/finance/chart/{tk}.SA",
              "?period1={as.integer(as.POSIXct('2016-12-01', tz='UTC'))}",
              "&period2={as.integer(as.POSIXct('2025-01-15', tz='UTC'))}",
              "&interval=1d&events=div%2Csplit&includeAdjustedClose=true")
  h <- curl::new_handle(useragent = "Mozilla/5.0 (academic research script)")
  for (k in 1:3) {
    r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
    if (!is.null(r) && r$status_code == 200) {
      writeBin(r$content, dest); Sys.sleep(0.25); return(dest)
    }
    if (!is.null(r) && r$status_code == 404) { writeLines("{}", dest); return(dest) }
    Sys.sleep(3 * k)
  }
  NULL
}

resumir_yahoo <- function(tk) {
  f <- file.path("data/raw/yahoo", paste0(tk, ".json"))
  if (!file.exists(f)) return(NULL)
  j <- tryCatch(jsonlite::fromJSON(f, simplifyVector = TRUE), error = function(e) NULL)
  res <- j$chart$result
  if (is.null(res) || length(res$timestamp[[1]]) == 0) return(NULL)
  q <- res$indicators$quote[[1]]
  px <- tibble(data   = as.Date(as.POSIXct(res$timestamp[[1]], origin = "1970-01-01", tz = "America/Sao_Paulo")),
               close  = q$close[[1]], volume = q$volume[[1]]) |>
    filter(!is.na(close), close > 0) |>
    mutate(ANO = as.integer(format(data, "%Y")))
  anual <- px |> group_by(ANO) |>
    summarise(preco_fech = close[which.max(data)],
              data_fech  = max(data),
              vol_fin    = sum(close * coalesce(volume, 0)),
              dias_neg   = sum(coalesce(volume, 0) > 0), .groups = "drop")
  dv <- res$events$dividends
  if (!is.null(dv) && length(dv) > 0 && !is.null(dv[[1]])) {
    dv <- bind_rows(lapply(dv, function(e) if (is.list(e)) as_tibble(e[c("amount", "date")]) else NULL))
    dv <- dv |> mutate(ANO = as.integer(format(as.POSIXct(date, origin = "1970-01-01", tz = "America/Sao_Paulo"), "%Y"))) |>
      group_by(ANO) |> summarise(proventos = sum(amount), n_eventos = n(), .groups = "drop")
  } else dv <- tibble(ANO = integer(), proventos = numeric(), n_eventos = integer())
  anual |> left_join(dv, by = "ANO") |>
    mutate(proventos = coalesce(proventos, 0), n_eventos = coalesce(n_eventos, 0L),
           ticker = tk)
}

message("→ [Yahoo] ", nrow(distinct(tickers, ticker)), " tickers")
tk_unicos <- unique(tickers$ticker)
for (i in seq_along(tk_unicos)) {
  baixar_yahoo(tk_unicos[i])
  if (i %% 50 == 0) message("  ", i, "/", length(tk_unicos))
}
mercado <- purrr::map(tk_unicos, resumir_yahoo) |> bind_rows()

# Um papel por firma: o de maior volume financeiro acumulado (mais líquido)
papel_principal <- mercado |>
  inner_join(tickers, by = "ticker", relationship = "many-to-many") |>
  group_by(CNPJ_CIA, ticker) |> summarise(vol = sum(vol_fin), .groups = "drop") |>
  group_by(CNPJ_CIA) |> slice_max(vol, n = 1, with_ties = FALSE) |> ungroup()

mercado_firma <- mercado |>
  semi_join(papel_principal, by = "ticker") |>
  left_join(select(papel_principal, CNPJ_CIA, ticker), by = "ticker") |>
  arrange(CNPJ_CIA, ANO) |>
  group_by(CNPJ_CIA) |>
  mutate(preco_fech_ant = if_else(lag(ANO) == ANO - 1L, lag(preco_fech), NA_real_)) |>
  ungroup()

# -------------------------------------------------------------
# 4) Selic meta (BCB/SGS, série 432) — covariável temporal comum
#    Usada como SELIC_{t-1} (taxa vigente no fim do ano anterior),
#    o que permite prever anos futuros (ao contrário de factor(ANO)).
# -------------------------------------------------------------
arq_selic <- "data/raw/selic_fim_ano.csv"
if (!file.exists(arq_selic)) {
  url_selic <- paste0("https://api.bcb.gov.br/dados/serie/bcdata.sgs.432/dados?",
                      "formato=json&dataInicial=01/12/2016&dataFinal=31/12/2024")
  selic_raw <- NULL
  for (k in 1:5) {
    txt <- tryCatch(rawToChar(curl::curl_fetch_memory(url_selic,
             handle = curl::new_handle(useragent = "Mozilla/5.0"))$content), error = function(e) "")
    if (startsWith(trimws(txt), "[")) { selic_raw <- jsonlite::fromJSON(txt); break }
    Sys.sleep(3 * k)
  }
  if (is.null(selic_raw)) stop("Falha ao obter a Selic no BCB/SGS")
  selic <- as_tibble(selic_raw) |>
    mutate(data = as.Date(data, "%d/%m/%Y"), valor = as.numeric(valor),
           ANO = as.integer(format(data, "%Y"))) |>
    group_by(ANO) |> slice_max(data, n = 1) |> ungroup() |>
    transmute(ANO, SELIC_FIM = valor)
  write_csv(selic, arq_selic)
}
selic <- read_csv(arq_selic, show_col_types = FALSE)

# -------------------------------------------------------------
# 5) Painel firma-ano bruto (sem filtros — feitos em 02)
# -------------------------------------------------------------
painel_bruto <- dfp |>
  full_join(mercado_firma, by = c("CNPJ_CIA", "ANO")) |>
  left_join(fca_geral, by = c("CNPJ_CIA", "ANO")) |>
  left_join(seg_firma, by = c("CNPJ_CIA", "ANO")) |>
  left_join(selic |> transmute(ANO = ANO + 1L, SELIC_ant = SELIC_FIM), by = "ANO") |>
  arrange(CNPJ_CIA, ANO)

saveRDS(painel_bruto, "data/raw/painel_bruto.rds")
write_csv(papel_principal, "outputs/tabelas/papel_principal_por_firma.csv")
cat("✔ Painel bruto:", nrow(painel_bruto), "linhas |",
    n_distinct(painel_bruto$CNPJ_CIA), "CNPJs |",
    nrow(papel_principal), "firmas com cotação\n")

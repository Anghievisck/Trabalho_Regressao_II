# =============================================================
# funcoes_modelagem.r — Funções compartilhadas (source() pelos 04–08)
# =============================================================

library(splines)

# ---------- Exportação de tabelas para LaTeX (booktabs) ----------
fmt_num <- function(x, d = 3) {
  ifelse(is.na(x), "--", formatC(x, digits = d, format = "f", big.mark = ""))
}
tabela_tex <- function(df, arquivo, digitos = 3, alinhamento = NULL) {
  df <- as.data.frame(df)
  num <- vapply(df, is.numeric, logical(1))
  if (length(digitos) == 1) digitos <- rep(digitos, ncol(df))
  for (j in which(num)) df[[j]] <- fmt_num(df[[j]], digitos[j])
  esc <- function(s) gsub("([%&_#])", "\\\\\\1", s)
  if (is.null(alinhamento))
    alinhamento <- paste0(ifelse(num, "r", "l"), collapse = "")
  linhas <- c(
    sprintf("\\begin{tabular}{@{}%s@{}}", alinhamento), "\\toprule",
    paste0(paste(esc(names(df)), collapse = " & "), " \\\\"), "\\midrule",
    apply(df, 1, function(r) paste0(paste(esc(r), collapse = " & "), " \\\\")),
    "\\bottomrule", "\\end{tabular}")
  writeLines(linhas, file.path("outputs/tabelas", arquivo), useBytes = TRUE)
  invisible(df)
}

# ---------- Fórmulas candidatas ----------
# Adaptação à estrutura temporal usando SOMENTE MLGs:
#  * efeito temporal comum: SELIC_{t-1} como candidata (conhecida em t,
#    permite prever anos futuros — ao contrário de factor(ANO));
#  * dependência serial via termos de TRANSIÇÃO (história da resposta):
#    dado o passado, as observações são condicionalmente independentes e
#    a verossimilhança usual do MLG é uma verossimilhança parcial válida
#    (Zeger & Qaqish, 1988; Kedem & Fokianos, 2002).
NUM    <- c("ROE_lag1", "DL_AT_lag1", "MARGEM_lag1", "TAMANHO_lag1", "FCO_AT_lag1")
TEMPO  <- "SELIC_ant"
TRANS1 <- c("LDY_ant", "NAO_PAGOU_ant", "SEM_INFO_ant")
TRANS2 <- c("LDY_ant2", "NAO_PAGOU_ant2", "SEM_INFO_ant2")
mk <- function(rhs) as.formula(paste("DY ~", paste(rhs, collapse = " + ")))
ns3 <- paste0("ns(", NUM, ", df = 3)")
ns6 <- paste0("ns(", NUM, ", df = 6)")

CANDIDATOS <- list(
  "C0: nulo"                          = mk("1"),
  "C1: contábeis"                     = mk(NUM),
  "C2: C1 + governança"               = mk(c(NUM, "GOVERNANCA")),
  "C3: C2 + macro-setor (estático)"   = mk(c(NUM, "GOVERNANCA", "SETOR_MACRO")),
  "T1: C3 + transição ordem 1"        = mk(c(NUM, "GOVERNANCA", "SETOR_MACRO", TRANS1)),
  "T2: T1 + transição ordem 2"        = mk(c(NUM, "GOVERNANCA", "SETOR_MACRO", TRANS1, TRANS2)),
  "T3: T1 + Selic(t-1)"               = mk(c(NUM, "GOVERNANCA", "SETOR_MACRO", TRANS1, TEMPO)),
  "T4: T1 com splines (gl = 3)"       = mk(c(ns3, "GOVERNANCA", "SETOR_MACRO", TRANS1)),
  "T5: T1 splines (gl = 6) + setor x contábeis" =
    mk(c(ns6, "GOVERNANCA", TRANS1, paste0("SETOR_MACRO * ", NUM)))
)
ESTATICO <- "C3: C2 + macro-setor (estático)"
TRANSICAO1 <- "T1: C3 + transição ordem 1"
TRANSICAO2 <- "T2: T1 + transição ordem 2"

FAMILIAS <- list(
  "Gamma"             = Gamma(link = "log"),
  "Normal inversa"    = inverse.gaussian(link = "log"),
  "Normal"            = gaussian(link = "log")
)

# ---------- Ajuste robusto (glm2 tem convergência mais estável) ----------
ajustar <- function(formula, familia, dados) {
  ini <- tryCatch(coef(glm(update(formula, log(DY) ~ .), data = dados)), error = function(e) NULL)
  tryCatch(glm2::glm2(formula, family = familia, data = dados, start = ini,
                      control = glm.control(maxit = 200)),
           error = function(e) tryCatch(glm2::glm2(formula, family = familia, data = dados,
                                                   control = glm.control(maxit = 200)),
                                        error = function(e) NULL))
}

# Dispersão por Pearson (estimador usual em MLG; usado como diagnóstico)
phi_pearson <- function(fit) sum(residuals(fit, "pearson")^2) / fit$df.residual

# Dispersão de MÁXIMA VEROSSIMILHANÇA, usada sempre que a densidade completa
# é necessária (resíduos quantílicos, envelope, log-score, intervalos):
#  Gamma -> 1 / forma (MASS::gamma.shape);  Normal e Normal inversa -> D/n.
# É a mesma convenção do AIC() do R. Com caudas pesadas, phi_Pearson é inflado
# por poucos y >> mu e gera resíduos quantílicos com variância < 1.
phi_hat <- function(fit) {
  if (fit$family$family == "Gamma")
    return(tryCatch(1 / MASS::gamma.shape(fit)$alpha, error = function(e) phi_pearson(fit)))
  deviance(fit) / length(fit$y)
}

# Log-densidade preditiva (comparável entre famílias: mesma resposta)
log_score <- function(y, mu, familia, phi) {
  switch(familia$family,
    "Gamma"            = dgamma(y, shape = 1 / phi, scale = mu * phi, log = TRUE),
    "inverse.gaussian" = statmod::dinvgauss(y, mean = mu, dispersion = phi, log = TRUE),
    "gaussian"         = dnorm(y, mu, sqrt(phi), log = TRUE))
}

# Predição com efeito de ano "carregado" (ano não visto => último ano do treino)
prever <- function(fit, novos, anos_treino) {
  nd <- novos
  if (any(grepl("factor\\(ANO\\)", deparse(formula(fit))))) {
    ult <- max(anos_treino)
    nd$ANO <- ifelse(nd$ANO %in% anos_treino, nd$ANO, ult)
  }
  # níveis de fator ausentes no treino => usa o nível de referência
  for (v in c("GOVERNANCA", "SETOR_MACRO")) if (v %in% names(fit$xlevels)) {
    nd[[v]] <- factor(ifelse(as.character(nd[[v]]) %in% fit$xlevels[[v]],
                             as.character(nd[[v]]), fit$xlevels[[v]][1]),
                      levels = fit$xlevels[[v]])
  }
  as.numeric(predict(fit, newdata = nd, type = "response"))
}

avaliar <- function(y, mu, familia, phi) {
  metricas(y, mu) |> mutate(LogScore = mean(log_score(y, mu, familia, phi)))
}

# ---------- Validação cruzada agrupada por firma ----------
cv_agrupada <- function(formula, familia, dados, folds = sort(unique(dados$fold))) {
  out <- lapply(folds, function(k) {
    tr <- dados[dados$fold != k, ]; te <- dados[dados$fold == k, ]
    fit <- ajustar(formula, familia, tr); if (is.null(fit)) return(NULL)
    mu  <- prever(fit, te, unique(tr$ANO))
    avaliar(te$DY, mu, familia, phi_hat(fit)) |> mutate(fold = k)
  })
  bind_rows(out)
}

# ---------- Rolling-origin (treino cumulativo; 1 ano à frente) ----------
# "Séries temporais: treinamento anterior e validação futura" (Cancho, 2026,
# Seleção de modelos em MLGs, p. 53). Devolve as perdas POR OBSERVAÇÃO,
# o que permite um erro-padrão para a regra de 1 EP.
rolling_origin_obs <- function(formula, familia, dados, anos_teste) {
  bind_rows(lapply(anos_teste, function(a) {
    tr <- dados[dados$ANO < a, ]; te <- dados[dados$ANO == a, ]
    fit <- ajustar(formula, familia, tr); if (is.null(fit)) return(NULL)
    mu  <- prever(fit, te, unique(tr$ANO))
    tibble(ano_teste = a, y = te$DY, mu = mu,
           desvio = desvio_gamma(te$DY, mu),
           logscore = log_score(te$DY, mu, familia, phi_hat(fit)))
  }))
}
resumo_ro <- function(o) o |>
  summarise(Desvio_med_m = mean(desvio), Desvio_med_ep = sd(desvio) / sqrt(n()),
            RMSE_m = sqrt(mean((y - mu)^2)), MAE_m = mean(abs(y - mu)),
            LogScore_m = mean(logscore), LogScore_ep = sd(logscore) / sqrt(n()))
rolling_origin <- function(formula, familia, dados, anos_teste)
  rolling_origin_obs(formula, familia, dados, anos_teste) |>
    group_by(ano_teste) |>
    summarise(RMSE = sqrt(mean((y - mu)^2)), MAE = mean(abs(y - mu)),
              Desvio_med = mean(desvio), LogScore = mean(logscore))

resumo_cv <- function(res) res |>
  summarise(across(c(RMSE, MAE, Desvio_med, LogScore),
                   list(m = mean, ep = ~ sd(.x) / sqrt(n()))))

# ---------- Seleção stepwise por AIC/BIC com REAJUSTE de cada submodelo ----------
# MASS::stepAIC avalia os submodelos com a dispersão do modelo corrente, o que
# é inconsistente para famílias com dispersão estimada (Gamma): o critério
# previsto difere do obtido após o reajuste. Aqui cada candidato é reajustado
# e o critério  -2 logLik + k * gl  é calculado exatamente (busca "both").
ic_fit <- function(fit, k) { ll <- logLik(fit); -2 * as.numeric(ll) + k * attr(ll, "df") }
step_ic <- function(termos_ini, termos_fixos, termos_todos, familia, dados, k) {
  atual <- termos_ini
  ic_atual <- ic_fit(ajustar(mk(c(atual, termos_fixos)), familia, dados), k)
  trilha <- tibble(passo = 0, acao = "início", criterio = ic_atual)
  repeat {
    movs <- c(paste0("- ", atual), paste0("+ ", setdiff(termos_todos, atual)))
    if (length(movs) == 0) break
    ics <- sapply(movs, function(m) {
      t <- if (startsWith(m, "- ")) setdiff(atual, substring(m, 3)) else c(atual, substring(m, 3))
      f <- ajustar(mk(c(t, termos_fixos)), familia, dados)
      if (is.null(f)) Inf else ic_fit(f, k)
    })
    if (min(ics) >= ic_atual - 1e-8) break
    m <- names(which.min(ics))
    atual <- if (startsWith(m, "- ")) setdiff(atual, substring(m, 3)) else c(atual, substring(m, 3))
    ic_atual <- min(ics)
    trilha <- add_row(trilha, passo = nrow(trilha), acao = m, criterio = ic_atual)
  }
  list(formula = mk(c(atual, termos_fixos)), trilha = trilha)
}

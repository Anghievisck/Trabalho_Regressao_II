# =============================================================
# 07_sensibilidade.r — Robustez das conclusões do modelo final
# -------------------------------------------------------------
# Reajusta a especificação final (Gamma, log, transição de ordem 1)
# alterando decisões de amostra, de pré-processamento e de tratamento
# do tempo, e compara as razões de médias exp(beta) com IC95%.
# Todos os cenários são MLGs ajustados por glm().
# =============================================================

source("src/00_setup.r")
source("src/funcoes_modelagem.r")
treino <- readRDS("data/processed/treino.rds")
esp    <- readRDS("outputs/modelos/especificacao_final.rds")
fit0   <- readRDS("outputs/modelos/modelo_final_gamma.rds")
gam    <- Gamma(link = "log")
f0     <- esp$formula
cook   <- cooks.distance(fit0)

cenarios <- list(
  "Base (modelo final)"                   = list(f = f0, d = treino),
  "Efeitos fixos de ano, factor(ANO)"     = list(f = update(f0, . ~ . + factor(ANO)), d = treino),
  "Selic(t-1) como covariável"            = list(f = update(f0, . ~ . + SELIC_ant), d = treino),
  "Sem 2020 (choque da COVID-19)"         = list(f = f0, d = filter(treino, ANO != 2020)),
  "Resposta winsorizada (1%/99%)"         = list(f = f0, d = mutate(treino, DY = DY_wins)),
  "Sem obs. com Cook > 4/n"               = list(f = f0, d = treino[cook <= 4 / nrow(treino), ]),
  "Só firmas com >= 4 anos no painel"     = list(f = f0, d = treino |> group_by(CNPJ_CIA) |>
                                                   filter(n() >= 4) |> ungroup()),
  "Só pagadoras em t-1 (sem indicadoras)" = list(f = update(f0, . ~ . - NAO_PAGOU_ant - SEM_INFO_ant),
                                                 d = filter(treino, NAO_PAGOU_ant == 0, SEM_INFO_ant == 0)),
  "Família Normal inversa"                = list(f = f0, d = treino, fam = inverse.gaussian(link = "log"))
)

z <- qnorm(.975)
sens <- purrr::imap_dfr(cenarios, function(c, nome) {
  fam <- if (is.null(c$fam)) gam else c$fam
  d <- c$d
  fit <- ajustar(c$f, fam, d)
  V <- sandwich::vcovCL(fit, cluster = d$CNPJ_CIA, type = "HC1")
  tibble(cenario = nome, n = nrow(d), termo = names(coef(fit)), b = coef(fit),
         ep = sqrt(diag(vcov(fit))), ep_rob = sqrt(diag(V)))
}) |>
  filter(grepl("_lag1|GOVERNANCA|LDY_ant|NAO_PAGOU|SEM_INFO", termo)) |>
  mutate(RM = exp(b), li = exp(b - z * ep), ls = exp(b + z * ep),
         sig = ifelse(li > 1 | ls < 1, "*", ""))
write_csv(sens, "outputs/tabelas/sensibilidade.csv")

rot <- function(t) t |> str_replace("_lag1", "") |> str_replace("GOVERNANCA", "Gov. ") |>
  str_replace("LDY_ant", "log DY(t-1)") |> str_replace("NAO_PAGOU_ant", "Não pagou(t-1)") |>
  str_replace("SEM_INFO_ant", "Sem cotação(t-1)") |> str_replace("MARGEM", "Margem")
larga <- sens |>
  mutate(txt = sprintf("%.2f%s", RM, sig), termo = rot(termo)) |>
  select(cenario, n, termo, txt) |>
  pivot_wider(names_from = termo, values_from = txt)
write_csv(larga, "outputs/tabelas/sensibilidade_larga.csv")
tabela_tex(larga |> rename(`Cenário` = cenario), "sensibilidade.tex", digitos = 0)

p_sens <- sens |> mutate(termo = rot(termo),
                         cenario = fct_rev(factor(cenario, levels = names(cenarios)))) |>
  ggplot(aes(RM, cenario)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = COR_NEUTRA) +
  geom_pointrange(aes(xmin = li, xmax = ls), color = COR_PRINCIPAL, size = .2) +
  facet_wrap(~ termo, scales = "free_x", nrow = 2) +
  labs(title = "Sensibilidade das razões de médias exp(β) (IC95%)",
       x = "exp(β)", y = NULL)
salvar_fig("sensibilidade.png", p_sens, w = 13, h = 7)

cat("✔ Sensibilidade concluída.\n"); print(larga, width = 250)

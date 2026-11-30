# =============================================================
# 00_setup.r — Ambiente, pacotes, diretórios e constantes globais
# -------------------------------------------------------------
# Todos os scripts fazem source() deste arquivo. Execute a partir
# da RAIZ do repositório (ver README.md / src/run_all.r).
# =============================================================

# Biblioteca do usuário primeiro (instalação sem privilégios de admin)
lib_user <- Sys.getenv("R_LIBS_USER")
if (nzchar(lib_user)) {
  dir.create(lib_user, recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(lib_user, .libPaths()))
}

pacotes <- c(
  # manipulação e gráficos
  "tidyverse", "data.table", "glue", "scales", "patchwork", "corrplot",
  # MLG, diagnóstico e inferência robusta
  "MASS", "statmod", "glm2", "car", "sandwich", "lmtest", "e1071",
  # (GEE e GLMM foram retirados: o trabalho usa somente MLGs)
  # coleta de dados
  "jsonlite", "curl",
  # reprodutibilidade
  "sessioninfo"
)

instalar_se_faltar <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE))
    install.packages(pkg, repos = "https://cloud.r-project.org",
                     lib = .libPaths()[1])
}
invisible(lapply(pacotes, instalar_se_faltar))
suppressPackageStartupMessages(
  invisible(lapply(pacotes, library, character.only = TRUE))
)

# Conflitos de nomes (MASS::select x dplyr::select etc.)
select <- dplyr::select
filter <- dplyr::filter
recode <- dplyr::recode
lag    <- dplyr::lag

dirs <- c("data/raw/cvm", "data/raw/yahoo", "data/processed",
          "outputs/figuras", "outputs/tabelas", "outputs/modelos")
invisible(lapply(dirs, dir.create, showWarnings = FALSE, recursive = TRUE))

# -------------------------------------------------------------
# Constantes do desenho do estudo
# -------------------------------------------------------------
ANOS_ESTUDO   <- 2018:2024          # anos da resposta DY_t
ANOS_DFP      <- 2017:2024          # 2017 necessário para X_{t-1} de 2018
ANO_HOLDOUT   <- 2024               # teste final, usado UMA única vez
ANOS_TREINO   <- 2018:2023          # seleção de modelos só usa estes anos
ANOS_ROLLING  <- 2022:2023          # testes do rolling-origin (plano da Entrega 2: treino desde 2018–2021)
ANO_ESTRESSE  <- 2021               # dobra extra (pós-COVID): teste de estresse, fora da seleção
K_FOLDS       <- 10                 # CV agrupada por firma
SEED          <- 2026
set.seed(SEED)

# Tema gráfico único (paleta acessível e consistente)
COR_PRINCIPAL <- "#2a6f97"
COR_DESTAQUE  <- "#c8553d"
COR_NEUTRA    <- "gray45"

tema_projeto <- theme_minimal(base_size = 11) +
  theme(plot.title       = element_text(face = "bold", size = 12),
        plot.subtitle    = element_text(color = "gray35"),
        panel.grid.minor = element_blank(),
        legend.position  = "bottom")
theme_set(tema_projeto)

salvar_fig <- function(nome, p, w = 8, h = 5)
  ggsave(file.path("outputs/figuras", nome), p, width = w, height = h,
         dpi = 200, bg = "white")

# Métricas preditivas na escala original de DY ----------------
desvio_gamma <- function(y, mu) 2 * (-log(y / mu) + (y - mu) / mu)
metricas <- function(y, mu) {
  tibble(
    n          = length(y),
    RMSE       = sqrt(mean((y - mu)^2)),
    MAE        = mean(abs(y - mu)),
    MedAE      = median(abs(y - mu)),
    Desvio_med = mean(desvio_gamma(y, mu)),   # deviance Gamma média
    Calib_razao = mean(y) / mean(mu)          # calibração na média
  )
}

cat("✔ Setup concluído (R", R.version$major, ".", R.version$minor, ")\n", sep = "")

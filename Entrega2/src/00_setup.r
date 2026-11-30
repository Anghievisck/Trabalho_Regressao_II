# =============================================================
# 00_setup.R — Configuração de ambiente, pacotes e diretórios
# =============================================================

pacotes <- c(
  "tidyverse", "data.table", "glue", "scales",
  "corrplot", "car", "MASS", "statmod", "glm2",
  "naniar", "GGally", "patchwork", "e1071",
  # pacotes para painel / dependência temporal
  "geepack", "glmmTMB", "sandwich", "lmtest",
  "rsample", "forecast", "lme4"
)

instalar_se_faltar <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE))
    install.packages(pkg, repos = "https://cloud.r-project.org")
}
invisible(lapply(pacotes, instalar_se_faltar))
invisible(lapply(pacotes, library, character.only = TRUE))

select <- dplyr::select
filter <- dplyr::filter
recode <- dplyr::recode

dirs <- c("data/raw","data/processed",
          "outputs/figuras","outputs/tabelas","outputs/modelos","src")
invisible(lapply(dirs, dir.create, showWarnings = FALSE, recursive = TRUE))

ANOS_ESTUDO    <- 2018:2024
ANO_TREINO_FIM <- 2022
SEED           <- 2026
set.seed(SEED)

tema_projeto <- theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(color = "gray40"),
        panel.grid.minor = element_blank(),
        legend.position  = "bottom")
theme_set(tema_projeto)

cat("✔ Setup concluído.\n")
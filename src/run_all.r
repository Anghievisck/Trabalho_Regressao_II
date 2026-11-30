# =============================================================
# run_all.r — Executa todo o pipeline na ordem correta.
# Uso (na raiz do repositório):  Rscript src/run_all.r
# Tempo aproximado: 1ª execução ~30–40 min (downloads); depois ~10 min.
# =============================================================
etapas <- c("src/01_coleta_dados.r", "src/02_pre_process.r", "src/03_eda.r",
            "src/04_modelagem.r", "src/05_diagnostico.r", "src/06_avaliacao_preditiva.r",
            "src/07_sensibilidade.r", "src/08_numeros_latex.r", "src/99_session_info.r")
for (s in etapas) {
  cat("\n================", s, "================\n")
  t0 <- Sys.time()
  source(s, local = new.env(), echo = FALSE)
  cat(sprintf("  (%.1f s)\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

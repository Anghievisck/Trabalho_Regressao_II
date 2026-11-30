# =============================================================
# 99_session_info.r — Registro da sessão computacional
# =============================================================
source("src/00_setup.r")
sink("outputs/session_info.txt")
cat("Executado em:", format(Sys.time(), "%Y-%m-%d %H:%M %Z"), "\n\n")
print(sessioninfo::session_info(pkgs = "attached"))
sink()
cat("✔ outputs/session_info.txt gravado.\n")

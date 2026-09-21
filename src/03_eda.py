# -*- coding: utf-8 -*-
"""
Script 03 (CORRIGIDO): Diagnóstico Média vs. Desvio-Padrão (dados reais).
"""

import os
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from scipy import stats


def gerar_grafico_diagnostico(df, filepath="docs/figures/diagnostico_gamma.png"):
    """
    Gera o gráfico de diagnóstico média vs. desvio-padrão do DY por setor-ano.
    """
    # Agrupa por setor e ano
    if "setor" not in df.columns:
        raise ValueError("Coluna 'setor' ausente. Adicione-a ao painel.")

    df_grp = (
        df.groupby(["setor", "ano"])["dy"]
        .agg(["mean", "std", "count"])
        .reset_index()
    )
    df_grp = df_grp[df_grp["count"] >= 3].dropna()

    if len(df_grp) < 5:
        raise ValueError("Poucos grupos setor-ano válidos para o diagnóstico.")

    log_mean = np.log(df_grp["mean"])
    log_std = np.log(df_grp["std"])

    slope, intercept, r_value, p_value, std_err = stats.linregress(log_mean, log_std)

    # IC 95% para a inclinação
    ic_low = slope - 1.96 * std_err
    ic_high = slope + 1.96 * std_err

    fig, ax = plt.subplots(figsize=(9, 6))

    ax.scatter(
        log_mean, log_std,
        color="navy", alpha=0.7, edgecolors="k", s=45,
        label=f"Grupos Setor-Ano (n = {len(df_grp)})",
    )

    x_vals = np.linspace(log_mean.min(), log_mean.max(), 100)

    # Reta empírica
    y_emp = intercept + slope * x_vals
    ax.plot(
        x_vals, y_emp, "r--", linewidth=2,
        label=(
            f"Ajuste Empírico: $\\hat{{\\gamma}} = {slope:.2f}$ "
            f"(IC 95%: [{ic_low:.2f}, {ic_high:.2f}], $R^2 = {r_value**2:.2f}$)"
        ),
    )

    # Reta teórica Gamma
    y_teo = intercept + 1.0 * x_vals
    ax.plot(
        x_vals, y_teo, "k:", linewidth=1.5,
        label="Reta Teórica Gamma ($\\gamma = 1{,}0$)",
    )

    # Banda de referência para a Gaussiana Inversa
    y_ig = intercept + 1.5 * x_vals
    ax.plot(
        x_vals, y_ig, "g-.", linewidth=1.2, alpha=0.7,
        label="Reta Teórica Gaussiana Inversa ($\\gamma = 1{,}5$)",
    )

    ax.set_title(
        "Avaliação Empírica da Relação Média–Desvio-Padrão do DY\n"
        "(por setor-ano, escala logarítmica)",
        fontsize=13,
    )
    ax.set_xlabel("Logaritmo da Média do DY ($\\ln(\\overline{Y})$)", fontsize=12)
    ax.set_ylabel("Logaritmo do Desvio-Padrão do DY ($\\ln(S_Y)$)", fontsize=12)
    ax.legend(loc="upper left", frameon=True, fontsize=10)
    ax.grid(alpha=0.3)

    plt.tight_layout()
    os.makedirs(os.path.dirname(filepath), exist_ok=True)
    plt.savefig(filepath, dpi=300)
    plt.close()

    # Diagnóstico textual
    print("\n=== DIAGNÓSTICO MÉDIA–DESVIO-PADRÃO ===")
    print(f"Número de grupos setor-ano: {len(df_grp)}")
    print(f"Inclinação estimada (γ̂): {slope:.4f}")
    print(f"Erro-padrão: {std_err:.4f}")
    print(f"IC 95%: [{ic_low:.4f}, {ic_high:.4f}]")
    print(f"R²: {r_value**2:.4f}")
    print(f"p-valor: {p_value:.4e}")
    print()
    print("Interpretação:")
    if ic_low > 1.0 and ic_high < 1.5:
        print("  → γ̂ está entre 1,0 e 1,5, com IC excluindo ambos.")
        print("  → Sugere superdispersão em relação à Gamma.")
        print("  → A Gaussiana Inversa é candidata.")
    elif ic_low <= 1.0:
        print("  → IC inclui 1,0. Não se rejeita a Gamma.")
    elif ic_high >= 1.5:
        print("  → IC inclui 1,5. Não se rejeita a Gaussiana Inversa.")
    else:
        print("  → IC exclui 1,0 e 1,5. Relação intermediária.")

    return slope, ic_low, ic_high, r_value**2


def main():
    path = "data/processed/painel_limpo.csv"
    if not os.path.exists(path):
        raise FileNotFoundError(f"{path} não encontrado. Rode 02_pre_process.py.")

    df = pd.read_csv(path)
    gerar_grafico_diagnostico(df)


if __name__ == "__main__":
    main()
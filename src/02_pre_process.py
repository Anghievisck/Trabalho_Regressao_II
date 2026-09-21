# -*- coding: utf-8 -*-
"""
Script 02 (CORRIGIDO): Pré-processamento dos dados reais.
"""

import os
import numpy as np
import pandas as pd


def construir_variaveis(df):
    """
    Calcula as variáveis do modelo a partir das contas contábeis.
    """
    df = df.copy()

    # Evita divisão por zero
    df["patrimonio_liquido"] = df["patrimonio_liquido"].replace(0, np.nan)
    df["receita_liquida"] = df["receita_liquida"].replace(0, np.nan)
    df["ativo_total"] = df["ativo_total"].replace(0, np.nan)

    df["roe"] = df["lucro_liquido"] / df["patrimonio_liquido"]
    df["margem_liquida"] = df["lucro_liquido"] / df["receita_liquida"]
    df["fco_ativo"] = df["caixa_operacional"] / df["ativo_total"]
    df["tamanho"] = np.log(df["ativo_total"].where(df["ativo_total"] > 0))

    # Dívida Líquida / EBITDA: aproximação com dívida bruta / EBITDA
    # (você pode refinar com contas específicas de dívida)
    # Aqui usamos uma proxy: (Passivo Circulante + Não Circulante - Caixa) / EBITDA
    # Requer contas adicionais. Vamos deixar como NaN por enquanto.
    df["divida_ebitda"] = np.nan

    return df


def limpar_painel(df, min_obs_por_setor_ano=3):
    """
    Filtra DY > 0, imputa NAs por mediana de setor/ano e winsoriza p1–p99.
    """
    df = df[df["dy"] > 0].copy()

    # Imputação por mediana de setor/ano
    for col in ["roe", "margem_liquida", "fco_ativo"]:
        if col in df.columns:
            med = df.groupby(["setor", "ano"])[col].transform("median")
            df[col] = df[col].fillna(med)
            df[col] = df[col].fillna(df[col].median())

    # Winsorização
    for col in ["roe", "margem_liquida", "fco_ativo", "divida_ebitda"]:
        if col in df.columns and df[col].notna().sum() > 10:
            lo, hi = df[col].quantile([0.01, 0.99])
            df[col] = np.clip(df[col], lo, hi)

    return df


def main():
    raw = "data/raw/painel_bruto.csv"
    if not os.path.exists(raw):
        raise FileNotFoundError(f"{raw} não encontrado. Rode 01_coleta_dados_reais.py.")

    df = pd.read_csv(raw)
    df = construir_variaveis(df)
    df = limpar_painel(df)

    os.makedirs("data/processed", exist_ok=True)
    df.to_csv("data/processed/painel_limpo.csv", index=False, encoding="utf-8")
    print(f"Painel limpo: {len(df)} registros empresa-ano.")


if __name__ == "__main__":
    main()
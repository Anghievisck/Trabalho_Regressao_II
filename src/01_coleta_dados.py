# -*- coding: utf-8 -*-
"""
Script 01 (CORRIGIDO): Coleta de Dados Reais (CVM + B3)
Projeto: Modelagem do Dividend Yield na B3 via MLG Gamma
Autor: Pedro Luís Anghievisc / SME0823 - ICMC USP (2026)

Baixa:
- DFP da CVM (DRE, BPA, DFC) — dados abertos
- Cotações e proventos da B3 via yfinance

Salva: data/raw/painel_bruto.csv
"""

import os
import io
import zipfile
import time
import requests
import numpy as np
import pandas as pd

# ---------------------------------------------------------------------------
# 1. Download e parsing dos dados da CVM
# ---------------------------------------------------------------------------

CVM_BASE = "https://dados.cvm.gov.br/dados/CIA_ABERTA/DOC/DFP/DADOS/"

# Contas padronizadas (CD_CONTA) que vamos extrair
CONTAS = {
    "DRE": {
        "3.01": "receita_liquida",
        "3.11": "lucro_liquido",
    },
    "BPA": {
        "1":    "ativo_total",
        "2.03": "patrimonio_liquido",
    },
    "DFC_MD": {
        "6.01": "caixa_operacional",
    },
}


def _baixar_zip_cvm(ano, tipo):
    """Baixa um arquivo ZIP da CVM e retorna o conteúdo em BytesIO."""
    url = f"{CVM_BASE}dfp_cia_aberta_{ano}.zip"
    r = requests.get(url, timeout=60)
    r.raise_for_status()
    return zipfile.ZipFile(io.BytesIO(r.content))


def _extrair_contas(zipfile_obj, ano, tipo):
    """
    Extrai as contas de interesse de um arquivo DFP.
    tipo ∈ {'DRE', 'BPA', 'DFC_MD'}.
    Retorna DataFrame com CNPJ, DENOM_CIA, DT_FIM_EXERC, CD_CONTA, VL_CONTA.
    """
    sufixo = tipo if tipo != "DFC_MD" else "DFC_MD"
    nome = f"dfp_cia_aberta_{sufixo}_con_{ano}.csv"

    if nome not in zipfile_obj.namelist():
        return pd.DataFrame()

    df = pd.read_csv(
        zipfile_obj.open(nome),
        sep=";",
        encoding="ISO-8859-1",
        dtype={"CD_CONTA": str, "CNPJ_CIA": str},
    )

    # Filtra apenas o exercício mais recente (ÚLTIMO) e contas de interesse
    if "ORDEM_EXERC" in df.columns:
        df = df[df["ORDEM_EXERC"] == "ÚLTIMO"]

    codigos = list(CONTAS[tipo].keys())
    df = df[df["CD_CONTA"].isin(codigos)].copy()

    # Normaliza escala (algumas empresas reportam em milhares)
    if "ESCALA_MOEDA" in df.columns:
        df["VL_CONTA"] = np.where(
            df["ESCALA_MOEDA"].str.upper() == "MIL",
            df["VL_CONTA"] * 1000,
            df["VL_CONTA"],
        )

    df["ANO"] = ano
    df["TIPO"] = tipo

    # Renomeia as contas
    df["VARIAVEL"] = df["CD_CONTA"].map(CONTAS[tipo])

    return df[
        ["CNPJ_CIA", "DENOM_CIA", "DT_FIM_EXERC", "ANO", "TIPO",
         "VARIAVEL", "VL_CONTA"]
    ]


def baixar_dfp_cvm(anos=range(2018, 2025)):
    """
    Baixa e consolida as DFP da CVM para os anos especificados.
    Retorna DataFrame em formato longo: CNPJ, ANO, VARIAVEL, VL_CONTA.
    """
    print("--- [CVM] Baixando DFP (2018-2024) ---")
    registros = []

    for ano in anos:
        try:
            z = _baixar_zip_cvm(ano, "DFP")
        except Exception as e:
            print(f"  Ano {ano}: falha no download ({e}). Pulando.")
            continue

        for tipo in ["DRE", "BPA", "DFC_MD"]:
            df_t = _extrair_contas(z, ano, tipo)
            if not df_t.empty:
                registros.append(df_t)
                print(f"  Ano {ano} | {tipo}: {len(df_t)} registros")

        time.sleep(0.5)  # respeita o servidor

    if not registros:
        raise RuntimeError("Nenhum dado da CVM foi baixado.")

    df = pd.concat(registros, ignore_index=True)

    # Pivot: uma linha por (CNPJ, ANO) com colunas por variável
    df_pivot = (
        df.pivot_table(
            index=["CNPJ_CIA", "DENOM_CIA", "ANO"],
            columns="VARIAVEL",
            values="VL_CONTA",
            aggfunc="first",
        )
        .reset_index()
    )

    return df_pivot


# ---------------------------------------------------------------------------
# 2. Download de cotações e proventos via yfinance
# ---------------------------------------------------------------------------

# Lista de tickers líquidos da B3 (pode ser ampliada)
TICKERS_B3 = [
    "ABEV3", "B3SA3", "BBAS3", "BBDC4", "BBSE3", "BRFS3", "BRKM5",
    "CCRO3", "CIEL3", "CMIG4", "COGN3", "CPLE6", "CSAN3", "CSNA3",
    "CYRE3", "ECOR3", "EGIE3", "ELET3", "ELET6", "EMBR3", "ENBR3",
    "EQTL3", "FLRY3", "GGBR4", "GOLS3", "GOAU4", "HYPE3", "ITSA4",
    "ITUB4", "JBSS3", "KLBN11", "LREN3", "MGLU3", "MRFG3", "MRVE3",
    "MULT3", "NTCO3", "PCAR3", "PETR3", "PETR4", "QUAL3", "RADL3",
    "RAIL3", "RENT3", "SANB11", "SBSP3", "SULA11", "SUZB3", "TAEE11",
    "TIMS3", "TOTS3", "UGPA3", "USIM5", "VALE3", "VIVT3", "WEGE3",
]


def baixar_b3_yfinance(tickers=TICKERS_B3, anos=range(2018, 2025)):
    """
    Coleta cotações de fechamento anual e proventos via yfinance.
    Retorna DataFrame: ticker, ano, proventos_ano, preco_fech_ant, dy.
    """
    import yfinance as yf

    print("--- [B3/yfinance] Coletando cotações e proventos ---")
    registros = []

    for ticker in tickers:
        symbol = f"{ticker}.SA"
        try:
            t = yf.Ticker(symbol)
            divs = t.dividends
            hist = t.history(period="max", auto_adjust=False)

            if divs.empty or hist.empty:
                continue

            if divs.index.tz is not None:
                divs.index = divs.index.tz_localize(None)
            if hist.index.tz is not None:
                hist.index = hist.index.tz_localize(None)

            for ano in anos:
                divs_ano = divs[divs.index.year == ano].sum()
                hist_prev = hist[hist.index.year == (ano - 1)]
                if hist_prev.empty:
                    continue
                preco_fech_ant = hist_prev["Close"].iloc[-1]
                dy = divs_ano / preco_fech_ant if preco_fech_ant > 0 else np.nan

                registros.append({
                    "ticker": ticker,
                    "ano": ano,
                    "proventos_ano": divs_ano,
                    "preco_fech_ant": preco_fech_ant,
                    "dy": dy,
                })
        except Exception as e:
            print(f"  {ticker}: falha ({e}). Pulando.")
            continue

    return pd.DataFrame(registros)


# ---------------------------------------------------------------------------
# 3. Mapeamento ticker → CNPJ
# ---------------------------------------------------------------------------

# Você precisa de um mapeamento confiável. Duas opções:
# (a) Baixar o FCA da CVM (Formulário Cadastral) e extrair CNPJ + nome.
# (b) Usar um CSV auxiliar com a correspondência ticker ↔ CNPJ.
#
# Aqui usamos (b), mas você deve gerar esse CSV manualmente ou via FCA.

def carregar_mapa_ticker_cnpj(caminho="data/raw/mapa_ticker_cnpj.csv"):
    """
    Lê um CSV com colunas: ticker, cnpj.
    Se não existir, retorna None e o merge precisará ser feito por nome.
    """
    if os.path.exists(caminho):
        return pd.read_csv(caminho, dtype={"cnpj": str})
    return None


# ---------------------------------------------------------------------------
# 4. Main
# ---------------------------------------------------------------------------

def main():
    os.makedirs("data/raw", exist_ok=True)

    # 4.1 CVM
    df_cvm = baixar_dfp_cvm()
    df_cvm.to_csv("data/raw/cvm_dfp.csv", index=False, encoding="utf-8")
    print(f"CVM: {len(df_cvm)} registros salvos em data/raw/cvm_dfp.csv")

    # 4.2 B3
    df_b3 = baixar_b3_yfinance()
    df_b3.to_csv("data/raw/b3_mercado.csv", index=False, encoding="utf-8")
    print(f"B3: {len(df_b3)} registros salvos em data/raw/b3_mercado.csv")

    # 4.3 Merge (via mapa ticker ↔ CNPJ)
    mapa = carregar_mapa_ticker_cnpj()
    if mapa is not None:
        df_b3 = df_b3.merge(mapa, on="ticker", how="left")
        df_painel = df_b3.merge(
            df_cvm,
            left_on=["cnpj", "ano"],
            right_on=["CNPJ_CIA", "ANO"],
            how="inner",
        )
        df_painel.to_csv("data/raw/painel_bruto.csv", index=False, encoding="utf-8")
        print(f"Painel: {len(df_painel)} registros empresa-ano.")
    else:
        print("Aviso: mapa_ticker_cnpj.csv não encontrado. "
              "Gere-o a partir do FCA da CVM antes de prosseguir.")


if __name__ == "__main__":
    main()
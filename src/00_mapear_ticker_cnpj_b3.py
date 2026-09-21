# -*- coding: utf-8 -*-
"""
Script: Mapeamento ticker ↔ CNPJ via API de Empresas Listadas da B3.

Consulta a API pública da B3 para obter CNPJ, razão social,
nome de negociação e segmento de listagem de cada ticker.

Salva: data/raw/mapa_ticker_cnpj.csv
"""

import os
import time
import json
import base64
import requests
import pandas as pd


# ---------------------------------------------------------------------------
# Lista de tickers de interesse
# ---------------------------------------------------------------------------

TICKERS_B3 = [
    "ABEV3", "B3SA3", "BBAS3", "BBDC4", "BBSE3", "BRFS3", "BRKM5",
    "CCRO3", "CIEL3", "CMIG4", "COGN3", "CPLE6", "CSAN3", "CSNA3",
    "CYRE3", "ECOR3", "EGIE3", "ELET3", "ELET6", "EMBR3", "ENBR3",
    "EQTL3", "FLRY3", "GGBR4", "GOAU4", "HYPE3", "ITSA4", "ITUB4",
    "JBSS3", "KLBN11", "LREN3", "MGLU3", "MRFG3", "MRVE3", "MULT3",
    "NTCO3", "PCAR3", "PETR3", "PETR4", "QUAL3", "RADL3", "RAIL3",
    "RENT3", "SANB11", "SBSP3", "SUZB3", "TAEE11", "TIMS3", "TOTS3",
    "UGPA3", "USIM5", "VALE3", "VIVT3", "WEGE3",
]


# ---------------------------------------------------------------------------
# Função de consulta à API da B3
# ---------------------------------------------------------------------------

BASE_URL = (
    "https://sistemaswebb3-listados.b3.com.br/"
    "listedCompaniesProxy/CompanyCall/GetInitialCompanies/"
)


def _codificar_parametros(company: str) -> str:
    """
    Codifica os parâmetros de busca em base64.
    O campo 'company' deve ser o código de 4 letras (sem dígito).
    """
    params = {
        "language": "pt-br",
        "pageNumber": 1,
        "pageSize": 20,
        "company": company,
    }
    # Converte para string, depois para bytes, depois base64
    params_str = json.dumps(params, separators=(",", ":"))
    params_b64 = base64.b64encode(params_str.encode("ascii")).decode("ascii")
    return params_b64


def obter_dados_b3(ticker: str, tentativas: int = 3) -> dict | None:
    """
    Consulta a API da B3 para um ticker específico.

    Retorna um dicionário com:
        ticker, issuingCompany, cnpj, companyName, tradingName,
        segment, codeCVM
    ou None em caso de falha.
    """
    # Remove o dígito final (3, 4, 5, 6, 11, etc.)
    issuing = ticker.rstrip("0123456789")

    # Casos especiais: units como SANB11, TAEE11, KLBN11
    # O issuingCompany geralmente é a parte alfabética
    # (ex.: SANB, TAEE, KLBN)

    url = BASE_URL + _codificar_parametros(issuing)

    for tentativa in range(1, tentativas + 1):
        try:
            r = requests.get(url, timeout=30, verify=False)
            r.raise_for_status()
            data = r.json()

            resultados = data.get("results", [])
            if not resultados:
                print(f"  {ticker}: nenhum resultado para '{issuing}'")
                return None

            # Procura o registro cujo issuingCompany corresponde
            for item in resultados:
                if item.get("issuingCompany", "").upper() == issuing.upper():
                    return {
                        "ticker": ticker,
                        "issuingCompany": item.get("issuingCompany"),
                        "cnpj": item.get("cnpj"),
                        "companyName": item.get("companyName"),
                        "tradingName": item.get("tradingName"),
                        "segment": item.get("segment"),
                        "codeCVM": item.get("codeCVM"),
                    }

            # Se não encontrou correspondência exata, retorna o primeiro
            # (com aviso)
            item = resultados[0]
            print(f"  {ticker}: correspondência exata não encontrada; "
                  f"usando '{item.get('issuingCompany')}'")
            return {
                "ticker": ticker,
                "issuingCompany": item.get("issuingCompany"),
                "cnpj": item.get("cnpj"),
                "companyName": item.get("companyName"),
                "tradingName": item.get("tradingName"),
                "segment": item.get("segment"),
                "codeCVM": item.get("codeCVM"),
                "aviso": "correspondencia_aproximada",
            }

        except requests.exceptions.RequestException as e:
            print(f"  {ticker}: tentativa {tentativa}/{tentativas} falhou ({e})")
            time.sleep(1.5)
        except json.JSONDecodeError:
            print(f"  {ticker}: resposta não é JSON válido")
            return None

    return None


# ---------------------------------------------------------------------------
# Pipeline principal
# ---------------------------------------------------------------------------

def main():
    import urllib3
    urllib3.disable_warnings(urllib3.exceptions.InsecureRequestWarning)

    os.makedirs("data/raw", exist_ok=True)

    print("=== Consultando API de Empresas Listadas da B3 ===\n")
    registros = []

    for ticker in TICKERS_B3:
        dados = obter_dados_b3(ticker)
        if dados:
            registros.append(dados)
            print(f"  [OK] {ticker:8s} -> CNPJ {dados['cnpj']} "
                  f"({dados['companyName']})")
        else:
            registros.append({"ticker": ticker, "cnpj": None})
            print(f"  [--] {ticker:8s} -> não encontrado")

        time.sleep(0.5)  # respeita o servidor da B3

    df = pd.DataFrame(registros)

    # Ordena colunas
    colunas = ["ticker", "cnpj", "companyName", "tradingName",
               "segment", "issuingCompany", "codeCVM"]
    for c in colunas:
        if c not in df.columns:
            df[c] = None
    df = df[colunas]

    # Salva
    out = "data/raw/mapa_ticker_cnpj.csv"
    df.to_csv(out, index=False, encoding="utf-8")
    print(f"\nSalvo: {out} ({len(df)} tickers)")

    # Resumo
    n_ok = df["cnpj"].notna().sum()
    print(f"Tickers com CNPJ: {n_ok}/{len(df)}")
    if n_ok < len(df):
        faltantes = df[df["cnpj"].isna()]["ticker"].tolist()
        print(f"Sem CNPJ: {faltantes}")


if __name__ == "__main__":
    main()
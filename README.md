# Determinantes do *Dividend Yield* na B3 — MLG Gamma

Trabalho final de **SME0823 – Modelos de Regressão e Aprendizado Supervisionado II**
(ICMC-USP, 2º semestre de 2026). Autor: Pedro Luís Anghievisck.

Pergunta de pesquisa: *em que medida rentabilidade, endividamento, margem, tamanho,
geração de caixa e segmento de governança explicam a magnitude do dividend yield
(DY) das empresas não financeiras pagadoras de proventos listadas na B3 (2018–2024)?*

Modelo: **MLG Gamma com ligação logarítmica** e preditoras contábeis defasadas em um ano.
Como os dados são um painel temporal (firma-ano), a dependência serial é tratada
**dentro da classe dos MLGs** por um *modelo de transição* (Markov de ordem 1;
Zeger & Qaqish, 1988): o histórico de proventos (log DY_{t-1} e indicadoras de
não pagamento/sem cotação) entra como covariável. Dado o passado, as observações são
condicionalmente independentes e a verossimilhança usual do `glm()` vale como
verossimilhança parcial (Kedem & Fokianos, 2002). A validação respeita a ordem
temporal: treina no passado e valida no futuro.

## Estrutura

O repositório tem uma pasta por entrega (documentos de cada etapa) e, na raiz, o
pipeline atual (`src/`, `data/`, `outputs/`), compartilhado pelas Entregas 3 e 4.

```
├── Entrega1/                      Proposta (31/08)
│   ├── proposta.tex
│   └── proposta.pdf               versão entregue
├── Entrega2/                      Análise exploratória e fundamentação do MLG (30/09)
│   ├── entrega2.tex / .pdf        versão entregue (painel sintético)
│   ├── etapa2_pedro.zip           pacote submetido
│   ├── src/, outputs/             código e resultados congelados da Entrega 2
├── Entrega3/                      Modelagem, diagnóstico e avaliação preditiva
│   └── entrega3.tex / .pdf
├── Entrega4/                      Artigo final e apresentação
│   ├── artigo.tex / .pdf          artigo final
│   └── apresentacao.tex / .pdf    slides (15 min) + slides de apoio para a arguição
├── src/                           pipeline atual (Entregas 3 e 4)
│   ├── 00_setup.r                 pacotes, diretórios, constantes, métricas
│   ├── funcoes_modelagem.r        fórmulas candidatas, CV, rolling-origin, LaTeX
│   ├── 01_coleta_dados.r          download CVM (DFP, FCA), Yahoo Finance e Selic (BCB)
│   ├── 02_pre_process.r           limpeza, covariáveis, defasagens, partição
│   ├── 03_eda.r                   análise exploratória
│   ├── 04_modelagem.r             candidatos, AIC/BIC/CV, seleção, modelo final
│   ├── 05_diagnostico.r           resíduos, envelope, Cook, influência, dependência serial
│   ├── 06_avaliacao_preditiva.r   holdout 2024, calibração, viés-variância
│   ├── 07_sensibilidade.r         robustez das conclusões
│   ├── 08_numeros_latex.r         gera outputs/tabelas/numeros.tex (todo número citado no texto)
│   ├── 99_session_info.r          versões do R e dos pacotes
│   └── run_all.r                  executa tudo, na ordem
├── data/
│   ├── raw/cvm/                   ZIPs da CVM (baixados pelo script 01)
│   ├── raw/yahoo/                 JSON por ticker (baixados pelo script 01)
│   └── processed/                 base_analise.csv/.rds, treino.rds, holdout.rds
└── outputs/
    ├── figuras/                   todas as figuras das Entregas 3 e 4
    ├── tabelas/                   tabelas (.csv e .tex incluídas nos documentos)
    ├── modelos/                   objetos ajustados (.rds)
    └── session_info.txt
```

## Origem e licença dos dados

| Fonte | Conteúdo | Endereço | Licença |
|---|---|---|---|
| CVM – DFP | balanço, DRE, DFC, DVA (2017–2024) | https://dados.cvm.gov.br/dataset/cia_aberta-doc-dfp | Open Database License (dados públicos) |
| CVM – FCA | setor, segmento de listagem, códigos de negociação | https://dados.cvm.gov.br/dataset/cia_aberta-doc-fca | Open Database License (dados públicos) |
| Banco Central – SGS | Selic meta (série 432), fim de ano | https://api.bcb.gov.br/dados/serie/bcdata.sgs.432/dados | dados públicos |
| Yahoo Finance | cotações diárias e proventos (dividendos + JCP) por ex-data | `query1.finance.yahoo.com/v8/finance/chart/<TICKER>.SA` | uso pessoal/acadêmico; os brutos não são redistribuídos, só o script que os obtém |

`data/processed/base_analise.csv` contém a base analítica final (firma-ano),
derivada das fontes acima.

## Como reproduzir

Requisitos: R ≥ 4.3 e acesso à internet na primeira execução. Os pacotes ausentes
são instalados automaticamente por `src/00_setup.r`.

```bash
# na raiz do repositório
Rscript src/run_all.r
```

Ou execute os scripts `01` a `08` e `99` individualmente, nessa ordem, sempre a
partir da raiz. Os downloads ficam em cache em `data/raw/`; rodar de novo não baixa
nada outra vez. Sementes fixas (`SEED = 2026`) tornam determinísticas as dobras de
CV, os envelopes e o bootstrap.

Para compilar os documentos das Entregas 3 e 4 (figuras, tabelas e números são lidos
de `outputs/`, por isso rode o pipeline antes):

```bash
cd Entrega3 && pdflatex entrega3.tex && pdflatex entrega3.tex
cd Entrega4 && pdflatex artigo.tex && pdflatex artigo.tex
cd Entrega4 && pdflatex apresentacao.tex && pdflatex apresentacao.tex
```

As Entregas 1 e 2 estão arquivadas como foram entregues. Os PDFs são os originais,
e o código da Entrega 2 (`Entrega2/src/`) roda a partir de `Entrega2/`, gerando o
painel sintético usado naquela etapa.

## Desenho de validação

* **Treino (seleção de modelos):** 2018–2023. Candidatos comparados por AIC, BIC,
  *rolling-origin* (treina em 2018–2021 e testa 2022; treina em 2018–2022 e testa 2023;
  critério principal) e CV de 10 dobras **agrupada por firma** (critério complementar).
* **Regra de seleção:** menor desvio Gamma médio no rolling-origin, com a regra de
  1 erro-padrão (o modelo mais parcimonioso a até 1 EP do mínimo).
* **Teste de estresse:** a dobra 2021 (treino 2018–2020, choque pós-COVID) é
  reportada à parte e não entra na seleção.
* **Holdout final:** 2024, usado uma única vez, depois de a especificação estar fixada.

## Sessão computacional

Ver `outputs/session_info.txt` (gerado por `src/99_session_info.r`).

## Uso de IA

Ferramentas de inteligência artificial foram usadas como apoio na revisão e na
produção de código e como auxílio ao entendimento teórico geral da matéria. As
decisões metodológicas, os resultados e as interpretações foram revisados
criticamente pelo autor, como declarado no artigo e no relatório da Entrega 3.

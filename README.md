# Entre a promessa e os resultados: êxito, emprego e renda na Educação Profissional e Tecnológica goiana

Código e dados da tese de doutorado de Yury Machado de Moura (Programa de Pós-Graduação em Ciência Política, Instituto de Ciência Política, Universidade de Brasília), orientada pelo Prof. Dr. Frederico Bertholini.

A análise tem três etapas:

1. **Êxito:** determinantes da conclusão com êxito dos cursos (regressões logísticas CM1 a CM6, modelos multinomiais e decomposição de Shapley do pseudo-R²).
2. **Empregabilidade e renda:** ocupação, formalização e renda dos egressos (modelos EM1 a EM4, com correção por IPW para a não resposta, testes de Wald e decomposição de Shapley).
3. **Efetividade:** comparação dos egressos com controles da PNAD Contínua. Inclui o efeito médio sobre os tratados (ATT) por *Coarsened Exact Matching*, limites de Lee, NNT, renda domiciliar, diferença em diferenças da ocupação e o contrafactual com o painel trimestral da PNAD Contínua para a ocupação e a formalização.

## Estrutura

```
Dados/
  dadosSE.csv     base dos ingressantes (55.860 matrículas)
  dadosEG.xlsx    pesquisa com egressos (3.944 entrevistas)
  EG.xlsx         identificação da escola de cada egresso (id_alunos, id_escolas)
  privado/        bases com o id do SIGA (fora do repositório; ver abaixo)
scripts/
  00_config.R            pacotes, pastas, parâmetros e funções comuns
  01_tratamento.R        leitura, ligação e recodificação de todas as bases
  02_exito.R             etapa 1 (capítulo 5)
  03_empregabilidade.R   etapa 2 (capítulo 6)
  04_efetividade.R       etapa 3 (capítulo 7)
  graficos_tese.py       gráficos da tese, a partir das planilhas de resultados
```

## Como reproduzir

Rode a partir da pasta raiz do repositório (ou defina a variável de ambiente `TESE_DIR`). O `01` vem primeiro; depois dele, o `02`, o `03` e o `04` são independentes e podem rodar em qualquer ordem.

```
Rscript scripts/01_tratamento.R
Rscript scripts/02_exito.R
Rscript scripts/03_empregabilidade.R
Rscript scripts/04_efetividade.R
python scripts/graficos_tese.py
```

O `01_tratamento.R` é o único script que lê dados brutos. Ele grava em `Dados/tratados/` as bases usadas nas análises:

- `base_tese.rds`: ingressantes, egressos, concluintes elegíveis à pesquisa com egressos e o fluxo da amostra;
- `pnad_controles.rds`: controles da PNAD Contínua anual (2ª visita, 2022 a 2024), com renda individual e domiciliar;
- `pnad_painel.rds`: pares de entrevistas do painel trimestral da PNAD Contínua (Centro-Oeste, 2022T1 a 2024T4).

Os scripts instalam os pacotes que faltarem (dplyr, tidyr, openxlsx, readxl, lubridate, pscl, sandwich, lmtest, nnet, ggplot2, MatchIt, estimatr, PNADcIBGE, haven). Na primeira execução, o `01` baixa os microdados da PNAD Contínua pelo pacote PNADcIBGE e os guarda em `Dados/pnadc_cache` (demora, sobretudo os 12 trimestres do painel).

As saídas ficam em `Resultados_2026-11-11/`:

- `resultados_tese_2026-11.xlsx`: tabelas dos modelos, uma aba por análise (cada script grava só as suas abas);
- `complemento_graficos_2026-11.xlsx`: tabelas auxiliares usadas pelo script Python;
- `resultados_renda_domiciliar.xlsx`, `resultados_did_ocupacao.xlsx`, `resultados_painel_pnad.xlsx` e `resultados_painel_formal.xlsx`: análises complementares da etapa 3;
- `graficos/`: gráficos gerados em R;
- `sessionInfo.txt`: versões do R e dos pacotes usados.

O script Python requer numpy, pandas, matplotlib e openpyxl, e salva os gráficos em `Resultados_2026-11-11/graficos_python/`. Para usar outra pasta de resultados, passe o caminho como argumento: `python scripts/graficos_tese.py <pasta>`.

## Situação de trabalho no ingresso e dados não publicados

Na base exportada do SIGA, a categoria "Empregado St.Privado" junta empregados com e sem carteira, o que impede saber se o egresso tinha vínculo formal no ingresso. O `01_tratamento.R` recupera a resposta original da pergunta no questionário socioeconômico, a partir de bases que têm o id do SIGA e, por isso, não são publicadas. Para reproduzir esse passo, é preciso colocar em `Dados/privado/`:

- `EG_SIGA.csv`: a mesma exportação da pesquisa com egressos, nas mesmas linhas e na mesma ordem do `dadosEG.xlsx`, com o id do SIGA;
- os arquivos `.dta` do SIGA com as colunas COTECitem_14, COTECitem_439, EFGitem_11 e EFGitem_417.

O acesso a essas bases depende de autorização da Secretaria responsável pela política.

## Anonimização

Os dados publicados foram anonimizados:

- `id_alunos` e `id_escolas` foram substituídos por códigos sequenciais, mantendo a correspondência entre os arquivos;
- a data de nascimento foi removida (a idade continua disponível);
- a coluna de índice de linhas foi removida da base dos ingressantes.

Nenhuma dessas alterações muda os resultados, porque os scripts usam os identificadores apenas para cruzar as bases e agrupar os erros-padrão.

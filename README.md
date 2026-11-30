# Plataforma de dados para Hemodinâmica

Pipeline de dados de ponta a ponta para a agenda de um serviço de hemodinâmica: do export bruto do
sistema hospitalar até um **star schema para o Power BI** e um **Bundle HL7 FHIR R4** validado,
com governança e privacidade desenhadas junto com o código.

> **Dados 100% sintéticos.** Este repositório é a versão pública de um projeto real. Todo dado,
> referência e decisão institucional foi substituído por exemplos fictícios gerados por
> [`scripts/gerar_dados_exemplo.R`](scripts/gerar_dados_exemplo.R).

**Stack:** R · DuckDB · Parquet · Power BI (DAX, Power Query) · HL7 FHIR R4 · TUSS/TISS (ANS) · testthat · Git

## Arquitetura

```mermaid
flowchart LR
    A[Export da agenda<br/>TXT UTF-8 ou CSV UTF-16] --> B[(Bronze<br/>DuckDB por extração<br/>imutável)]
    B --> C[Silver<br/>contrato de 94 campos<br/>+ 17 derivados]
    C --> D[Silver consolidada<br/>várias extrações<br/>sem sobrescrever]
    D --> E[Gold<br/>star schema<br/>Parquet + manifesto]
    E --> F[Power BI]
    E --> G[HL7 FHIR R4<br/>Bundle validado]
    D --> H[Auditoria TUSS<br/>agregada]
    H --> I[Revisão do<br/>faturamento]
    I -- de-para versionado --> E
```

| Camada | Pasta | O que faz |
|---|---|---|
| Ingestão | [`src/01_ingestao`](src/01_ingestao) | Detecta codificação e separador; lê tudo como texto; publica a Bronze em transação, com troca atômica e sem sobrescrita |
| Silver | [`src/02_silver`](src/02_silver) | Seleciona os campos **pelo nome** (o export pode mudar a ordem); padroniza lateralidade, caráter, convênio; extrai e classifica o código TUSS; aplica correções controladas; mapeia o caráter para TUSS-23 |
| Consolidação | [`20_consolidar_extracoes.R`](src/02_silver/20_consolidar_extracoes.R) | A primeira versão de cada agendamento prevalece; só o status pode **avançar** (Agendado → Executada); retrocesso ou troca de colunas homônimas interrompe |
| Gold | [`src/03_gold`](src/03_gold) | 1 fato (grão = agendamento) + 11 dimensões; pseudonimização HMAC; integridade referencial testada; Parquet com manifesto SHA-256 |
| Qualidade | [`src/04_qualidade`](src/04_qualidade) | Auditoria da Bronze contra o export; auditoria TUSS (origem, vigência, concordância, similaridade textual); perfil mascarado |
| FHIR | [`src/05_fhir`](src/05_fhir) | Appointment, Encounter, Procedure, Slot, Patient sem identificação, Practitioner por pseudônimo; validado no validador oficial HL7 com o guia da ANS |

## Destaques técnicos

- **Contratos que interrompem, não que avisam.** Cada etapa da Silver confere que as colunas anteriores
  continuam idênticas e acrescenta só as suas. Campo novo no export, categoria não mapeada, código TUSS
  fora do padrão: o pipeline para.
- **Expectativas por extração.** Uma extração auditada ganha uma "fotografia" de contagens por etapa
  ([exemplo](src/02_silver/expectativas/expectativas_exemplo.R)); qualquer divergência interrompe com o
  indicador e o valor esperado.
- **Integridade das referências.** De-paras e correções têm hash aprovado (`.sha256`); alterar o arquivo
  sem revisar o hash bloqueia a execução.
- **Ingestão incremental segura.** Bronze imutável por extração (id = MD5), consolidação que relata as
  diferenças em vez de aplicá-las e proteção contra troca de colunas homônimas.
- **Terminologia oficial.** Descrição TUSS do catálogo da ANS, não do texto livre; decisões do faturamento
  aplicadas só na Gold, preservando a Silver.
- **Privacidade por design.** Minimização, pseudonimização, lista de colunas proibidas e verificação de
  vazamento de nomes. Ver [governança](docs/governanca/GOVERNANCA.md).
- **Interoperabilidade.** Bundle FHIR R4 validado pelo `validator_cli` oficial com o pacote
  `br.gov.ans.fhir#202309`: **0 erros, 0 avisos** (no projeto original).
- **Testes.** 9 arquivos `testthat`, só com dados sintéticos: configuração, formatos de export, contrato de
  campos, expectativas, cadeia TUSS, consolidação, auditoria, star schema e FHIR.

## Como executar

Requisitos: R ≥ 4.3 e os pacotes `DBI`, `duckdb`, `arrow`, `digest`, `jsonlite`, `testthat` e `withr`.

```r
install.packages(c("DBI", "duckdb", "arrow", "digest", "jsonlite", "testthat", "withr"))
```

1. **Catálogo TUSS-22.** É público (ANS), mas não é versionado. Salve-o como
   `referencias_publicas/tuss-22.json`, numa lista de objetos com `id`, `display_name` e
   `extras.inicio_vigencia` / `extras.fim_vigencia`.
2. **Dados sintéticos e execução ponta a ponta** (na raiz do projeto):

   ```r
   source("scripts/gerar_dados_exemplo.R"); gerar_dados_exemplo()
   source("scripts/executar_exemplo.R");    r <- executar_exemplo()
   ```

   Saída: Bronze das 2 extrações, Silver consolidada (360 agendamentos), auditoria TUSS, Gold em
   `dados_exemplo/gold/powerbi_<data_hora>/` e um Bundle FHIR em `dados_exemplo/fhir/`.
3. **Power BI:** siga o [guia de conexão e medidas DAX](docs/powerbi/GUIA_POWER_BI.md).
4. **Testes:**

   ```r
   testthat::test_dir("tests/testthat")
   ```

Para usar dados próprios fora do repositório, defina a variável de ambiente `HEMO_PASTA_SEGURA`.

## Estrutura

```
src/
  00_ambiente/   configuração central de caminhos
  01_ingestao/   importação do export e publicação da Bronze
  02_silver/     contrato de campos, padronizações, TUSS, consolidação, expectativas
  03_gold/       star schema para o Power BI
  04_qualidade/  auditorias e perfil
  05_fhir/       geração e validação HL7 FHIR R4
scripts/         geração de dados sintéticos e execução ponta a ponta
referencias_publicas/  TUSS-23 (ANS); catálogo TUSS-22 baixado localmente
referencias_exemplo/   de-paras fictícios (convênios e revisão TUSS) com hash aprovado
docs/            guia do Power BI e governança
tests/testthat/  testes automatizados (somente dados sintéticos)
```

## Autor

**Matheus de Oliveira Costa**: dados, BI e arquitetura de dados em saúde.
[LinkedIn](https://www.linkedin.com/in/matheus-de-oliveira-costa-5832567a/)

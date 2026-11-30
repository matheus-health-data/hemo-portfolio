# 03_gold — star schema para o Power BI

Gerado por [`01_construir_star_schema.R`](01_construir_star_schema.R) a partir da Silver (111 colunas).
Conexão e medidas: [`docs/powerbi/GUIA_POWER_BI.md`](../../docs/powerbi/GUIA_POWER_BI.md).

## Princípios

- Grão da fato: **1 linha por agendamento** (não equivale a paciente).
- Dimensões com chave substituta inteira, exceto `dim_procedimento` (chave = código TUSS) e `dim_data` (`AAAAMMDD`).
- Membro "Não informado" em vez de valores nulos nas dimensões.
- Descrição e vigência TUSS vêm do **catálogo oficial TUSS-22**, não do texto do Tasy nem das grafias históricas da Silver.
- Decisões do faturamento ([`referencias_exemplo/depara_tuss_exemplo.csv`](../../referencias_exemplo/depara_tuss_exemplo.csv))
  são aplicadas **somente na Gold**, pelo par procedimento do Tasy + código original. A Silver mantém os códigos
  históricos, preservando a compatibilidade homologada. Na fato, `origem_codigo_tuss = "Revisão faturamento"`.
- Sem dados pessoais diretos; profissionais por pseudônimo HMAC-SHA256 estável.
- Saída em Parquet, pasta nova a cada execução, com manifesto SHA-256.

## Modelo

| Tabela | Conteúdo |
|---|---|
| `fato_agendamento` | Chaves das dimensões; tipo de agenda, material especial, origem do código TUSS; quantidades por status; durações (executada, prevista, bloqueio); antecedência do agendamento |
| `dim_data` | Calendário dos anos com agendamento |
| `dim_hora` | 24 horas, período do dia, horário comercial |
| `dim_procedimento` | Código TUSS-22, descrição ANS, vigência, capítulo |
| `dim_carater` | Eletivo / Urgência / Emergência com código TUSS-23 |
| `dim_convenio` | Convênio padronizado e status do de-para |
| `dim_status_agenda` | Status Tasy → FHIR (`Appointment.status`; bloqueio como `Slot.status`) |
| `dim_lateralidade` | Direito, Esquerdo, Bilateral, Não se aplica |
| `dim_especialidade` | Especialidade do cirurgião registrada na agenda |
| `dim_setor_origem` | Grupo do setor de origem (sem leito) |
| `dim_perfil_demografico` | Sexo × faixa etária |
| `dim_profissional` | Pseudônimo do cirurgião |

## Fora do modelo público

Nome do paciente, prontuário, atendimento, data de nascimento, idade exata, alergias, observações, leito,
`Sequência interna` e nome de profissional. As correspondências necessárias para auditoria ficam em
`<pasta segura>/gold_restrito/`.

## Executar

```r
source("src/03_gold/01_construir_star_schema.R", encoding = "UTF-8")

sal <- readLines(caminhos$sal_pseudonimo, warn = FALSE)
modelo <- construir_star_schema(
  silver, sal, caminhos$catalogo_tuss22,
  arquivo_depara_tuss = caminhos$depara_tuss_revisao
)
rm(sal)

gravacao <- gravar_star_schema(modelo, caminhos)
imprimir_star_schema(modelo, gravacao)
```

**Visão de gestão** (nome abreviado do cirurgião; opcional, acesso restrito): acrescentar
`exibir_nome_profissional = TRUE` em `construir_star_schema()` (somente as iniciais do nome, ex. `M F T`; profissional identificado pelo registro do conselho). A gravação vai para
`<pasta segura>/gold_gestao/`; o nome entra somente em `dim_profissional[profissional]`,
com o pseudônimo mantido em `dim_profissional[pseudonimo]`. O FHIR continua usando o pseudônimo.

Pré-requisitos: objeto `silver` do pipeline 07 (ver README principal) e o segredo
`<pasta segura>/segredos/sal_pseudonimo.txt` (criado por `scripts/gerar_dados_exemplo.R`).

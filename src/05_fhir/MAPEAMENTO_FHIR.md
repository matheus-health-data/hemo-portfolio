# Mapeamento HL7 FHIR R4 — Hemodinâmica

Gerado por [`01_gerar_bundle_fhir.R`](01_gerar_bundle_fhir.R) a partir do **modelo Gold**
([`src/03_gold`](../03_gold)), com a mesma semântica do Power BI: pseudônimos, códigos TUSS revisados,
descrições do catálogo oficial e "Não informado".

- **Versão:** FHIR R4 (4.0.1). Bundle `type = collection`; referências internas por `urn:uuid`
  determinístico (mesmo agendamento → mesmo UUID).
- **Terminologias ANS** (guia `br.gov.ans.fhir#202309`, PQDAS):
  - Procedimentos (Tabela 22): `https://amb.org.br/fhir/CodeSystem/cbhpm`
  - Caráter do atendimento (Tabela 23): `https://fhir.ans.gov.br/CodeSystem/tuss-23`
- **Escopo:** recursos FHIR base R4 com terminologias ANS. Os perfis da ANS (Procedimento, Guia de SPSADT…)
  descrevem o contexto de faturamento TISS e exigem dados de guia que não existem nesta base.

## Recursos

| Situação na agenda | Recursos gerados |
|---|---|
| Executada | `Appointment` (fulfilled) + `Encounter` (finished) + `Procedure` (completed) |
| Agendado | `Appointment` (booked) + `Encounter` (planned) |
| Bloqueada | `Slot` (busy-unavailable) na `Schedule` da sala |
| Compartilhados | `Location` (sala), `Schedule`, `Practitioner` (por pseudônimo), `Organization` (operadora) |
| Por agendamento com convênio | `Coverage` (beneficiário → `Patient`, pagador → `Organization`) |

## Elementos

| Origem (Gold) | Elemento FHIR | Observação |
|---|---|---|
| `id_agendamento` | `Appointment/Encounter/Procedure/Slot.identifier` (`urn:portfolio-hemo:agendamento`) | Sem a chave do sistema de origem |
| `dim_status_agenda.fhir_status` | `Appointment.status`, `Slot.status` | Executada → fulfilled; Agendado → booked; Bloqueada → busy-unavailable |
| `dim_data.data` + `hora_inicio` | `Appointment.start`, `Slot.start`, `Encounter.period.start`, `Procedure.performedPeriod.start` | Fuso `-03:00` |
| `duracao_*_min` | `Appointment.minutesDuration`, `.end` | |
| `dim_procedimento` | `Procedure.code` (CBHPM + display ANS) | Inclui de-para do faturamento |
| `dim_carater.codigo_tuss23` | `Encounter.priority` (TUSS-23) | Omitido quando "Não informado" |
| `dim_setor_origem` | `Encounter.class` (v3-ActCode) | UTI/Internação → IMP; PS → EMER; demais → AMB |
| `dim_perfil_demografico.sexo` | `Patient.gender` | Masculino → male; Feminino → female; outro → unknown |
| `dim_profissional` | `Practitioner.identifier` (`urn:portfolio-hemo:pseudonimo-profissional`) | Pseudônimo, sem nome |
| `dim_convenio` | `Organization.name` + `Coverage.payor` | Tipo `pay` |

## Proteção de dados

- `Patient` **sem** identificador, nome, nascimento ou contato — somente sexo.
- Um `Patient` por agendamento: a base não tem chave de paciente (agendamento ≠ paciente).
- Faixa etária, leito, telefone, prontuário e atendimento **não** entram no FHIR.
- Todo recurso tem narrativa gerada (`text`), só com os mesmos dados não identificáveis.

## Validação

`validator_cli.jar` oficial do HL7, offline (`-tx n/a`), com o guia da ANS carregado
(`caminhos$pacote_fhir_ans`). Os CodeSystems CBHPM e TUSS-23 do guia são completos: **códigos e descrições
são conferidos**.

Bundle sintético: **0 fatais, 0 erros, 0 avisos**; 12 mensagens informativas
(ausência de nomes em português para códigos `v3-ActCode` e TUSS-23).

### Pacote da ANS

| Item | Valor |
|---|---|
| Origem | `https://fhir-hm.ans.gov.br/package.tgz` (baixado em 2026-10-29) |
| Pacote | `br.gov.ans.fhir#202309`, licença CC0-1.0, gerado em 2023-11-24 |
| Original | `<pasta segura>/ferramentas/fhir_pacotes/br.gov.ans.fhir-202309/package.tgz` — SHA-256 `003b8c9321d806aa62cf00689664fe9ef1edcc1e7c8b3b53dc914ffd48f36192` |
| Cópia local usada | `<pasta segura>/ferramentas/fhir_pacotes/br.gov.ans.fhir-202309-local/package.tgz` — SHA-256 `9ed722b2eb25edca03f190eaef4152d5f9d71e7adea55f2c399a946fc7138516` |
| Única alteração | Dependência `rnds#1.0.0` removida do `package.json`: o pacote não existe nos registros públicos (packages.fhir.org, packages2, Simplifier) e impede o carregamento. Os CodeSystems usados não dependem do RNDS |
| Dependências baixadas pelo validador | `hl7.terminology.r4#5.3.0`, `hl7.fhir.uv.extensions.r4#1.0.0`, `fhir.cqf.common#4.0.1`, `hl7.fhir.uv.cpg#1.0.0` (cache `~/.fhir/packages`) |

Com `igs = NULL`, `validar_bundle_fhir()` valida apenas contra o FHIR R4 base.

## Limitações conhecidas

- Lateralidade não representada (`Procedure.bodySite` exigiria sítio anatômico).
- Quantidade por vaso (ex.: angiografia cerebral) não representada.
- Uso com dados reais depende da autorização institucional (fase G0 da
  [governança](../../docs/governanca/GOVERNANCA.md)).

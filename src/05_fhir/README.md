# 05_fhir — HL7 FHIR R4

HL7 FHIR é o **padrão semântico** do projeto. Não há API nem servidor FHIR: os recursos são gerados como
Bundle JSON e validados com o validador oficial do HL7, em ambiente interno.

| Arquivo | Função |
|---|---|
| [`01_gerar_bundle_fhir.R`](01_gerar_bundle_fhir.R) | Gera o Bundle a partir do modelo Gold (`gerar_bundle_fhir()`, `gravar_bundle_fhir()`) |
| [`02_validar_bundle_fhir.R`](02_validar_bundle_fhir.R) | Valida com `validator_cli.jar` (`validar_bundle_fhir()`) |
| [`MAPEAMENTO_FHIR.md`](MAPEAMENTO_FHIR.md) | Mapeamento Gold → FHIR, terminologias ANS, proteção de dados e limitações |

## Executar (somente dados sintéticos até a autorização G0)

O caminho mais curto é `scripts/executar_exemplo.R`, que gera o Bundle a partir da Gold sintética.

```r
fhir <- new.env(parent = globalenv())
sys.source("src/05_fhir/01_gerar_bundle_fhir.R", envir = fhir)
sys.source("src/05_fhir/02_validar_bundle_fhir.R", envir = fhir)

bundle <- fhir$gerar_bundle_fhir(modelo_sintetico, finalidade = "VALIDACAO_SINTETICA")
arquivo <- file.path(caminhos$fhir, paste0("bundle_sintetico_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".json"))
fhir$gravar_bundle_fhir(bundle, arquivo)

validacao <- fhir$validar_bundle_fhir(arquivo, caminhos)
validacao$contagem   # esperado: 0 fatal, 0 error, 0 warning
```

A validação carrega por padrão o guia FHIR da ANS (`caminhos$pacote_fhir_ans`), conferindo os códigos
CBHPM e TUSS-23. Procedência e SHA-256 do pacote em [`MAPEAMENTO_FHIR.md`](MAPEAMENTO_FHIR.md#pacote-da-ans).
Ferramentas públicas: o `validator_cli.jar` vem de https://github.com/hapifhir/org.hl7.fhir.core/releases e o pacote
da ANS de https://fhir-hm.ans.gov.br/package.tgz (remover `rnds#1.0.0` das dependências no `package.json`).

`modelo_sintetico` é um resultado de `construir_star_schema()` sobre uma Silver sintética
(ver `silver_gold()` em `tests/testthat/test-star-schema.R`).

Ferramentas (pasta segura, via `config.R`): `caminhos$java` (JDK 21; variável `HEMO_JAVA`) e `caminhos$validador_fhir`.
Os testes em `tests/testthat/test-fhir.R` cobrem a estrutura do Bundle sem chamar o Java.

# Governança e privacidade

Este projeto trata dados de saúde. A governança foi desenhada junto com o código, não depois dele:
cada camada sabe o que pode conter, e o pipeline **interrompe** quando algo foge do contrato.

> Este repositório contém somente código, documentação e dados **sintéticos**.
> Nenhum dado real, referência privada ou decisão institucional está versionado.

## 1. Princípios

| Princípio | Como está implementado |
|---|---|
| Minimização | A Gold e o FHIR não têm nome, prontuário, atendimento, nascimento, idade exata, leito nem telefone. Campos de contato do export (ex.: `Telefone`) são excluídos já na Silver (`01_contrato_campos_tasy.R`). |
| Pseudonimização | Profissionais por HMAC-SHA256 com segredo local (`PROF-xxxxxxxx`), estável entre execuções. Correspondências ficam só na pasta restrita (`gold_restrito`). |
| Separação de visões | A visão nominal (nome abreviado do profissional) é opcional, grava em pasta separada (`gold_gestao`) e mantém os mesmos ids e pseudônimos da visão pseudonimizada. |
| Lista de bloqueio | `construir_star_schema()` recusa publicar colunas identificáveis e verifica se algum nome completo vazou para qualquer tabela. |
| Dados fora da nuvem pessoal | `config.R` interrompe se a pasta de dados estiver dentro do OneDrive. |
| Imutabilidade | Cada extração gera uma Bronze própria (id = MD5 do export), publicada por troca atômica; não é possível sobrescrever. |
| Integridade | Toda referência controlada (de-paras, ajustes, exceções) tem um hash aprovado (`<arquivo>.sha256`). Mudou o arquivo sem revisar o hash, o pipeline para. Parquet da Gold sai com manifesto SHA-256. |
| Rastreabilidade | Silver preserva os 94 campos originais; toda coluna derivada é acrescentada ao final e as anteriores são conferidas como idênticas a cada etapa. |
| Sem dados individuais em logs | Auditorias e perfis retornam só agregados; o perfil mascara datas e horas (dígitos → 9). |
| Finalidade explícita | Funções sensíveis exigem um parâmetro de finalidade (ex.: FHIR só aceita `VALIDACAO_SINTETICA`). O parâmetro **não** substitui autenticação: é uma trava contra uso acidental. |

## 2. Fases de liberação

Equivalência técnica não é homologação. O projeto separa o que foi **comprovado tecnicamente** do que
depende de **decisão institucional**:

| Fase | Significado | Exemplo de requisito |
|---|---|---|
| BASE | Evidências técnicas | Testes automatizados, contrato de campos, reconciliação com a base histórica, validação FHIR |
| G0 | Autorização para usar dados reais | Finalidade documentada, responsáveis designados, perfis de acesso, ambiente aprovado, política de retenção e descarte |
| G1 | Validação técnica controlada | Execução em ambiente restrito com reconciliação integral, sem expor registros |
| G2 | Homologação formal | Parecer e decisão registrados pelos responsáveis |
| G3 | Operação ou expansão | Aprovação de uso contínuo, exportações e novos identificadores |

Nenhuma fase é liberada pela contagem de requisitos cumpridos: cada uma exige decisão registrada.
No projeto original, uma matriz com 34 requisitos (técnicos, segurança, privacidade, governança e
operação) acompanhava o status de cada um, com evidência e critério de encerramento.

## 3. Camada histórica restrita (fora deste repositório)

O projeto original também reconstrói, sob controle de finalidade, uma camada compatível com uma base
histórica (mesmos 112 campos, mesma ordem e tipos). Ela inclui identificadores legados e nome abreviado
de paciente, por isso:

- seu código e suas referências **não** estão neste repositório;
- nomes abreviados **não** são tratados como anonimização;
- a composição com dados reais depende da fase G0.

A compatibilidade dos demais campos foi comprovada por reconciliação textual campo a campo, sem
divergências, e é mantida pelo contrato de campos da Silver.

## 4. Decisões de terminologia

- **TUSS-22 (procedimentos):** descrição e vigência vêm do catálogo oficial da ANS, não do texto do sistema de origem.
- **Revisão do faturamento:** decisões (`MANTER` / `CORRIGIR`) ficam num de-para versionado com responsável,
  data e justificativa; são aplicadas **somente na Gold**, preservando os códigos originais na Silver.
- **TUSS-23 (caráter):** Eletivo → 1; Urgência e Emergência → 2.
- **FHIR R4:** recursos base com terminologias da ANS; os perfis TISS não são declarados, porque exigem dados de guia que a base não tem.

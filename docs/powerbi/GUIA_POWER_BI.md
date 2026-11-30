# Guia de conexão — Power BI

Modelo gerado por [`src/03_gold/01_construir_star_schema.R`](../../src/03_gold/01_construir_star_schema.R).
Os números de referência abaixo vêm dos **dados sintéticos** (`scripts/gerar_dados_exemplo.R`).

## 1. Onde estão os arquivos

| Pasta | Conteúdo | Usar no Power BI? |
|---|---|---|
| `<pasta segura>\gold\powerbi_<data_hora>\` | `fato_agendamento.parquet`, 11 `dim_*.parquet`, `manifesto.csv` | **Sim** |
| `<pasta segura>\gold_restrito\powerbi_<data_hora>\` | Correspondências pseudônimo → nome e id → Sequência interna | **Nunca** |

Cada execução cria uma pasta nova; nada é sobrescrito. O `manifesto.csv` traz linhas, colunas e SHA-256 de cada arquivo.

### Duas versões do modelo

| Versão | Pasta (`RaizGold`) | Profissional | Uso |
|---|---|---|---|
| Pseudonimizada | `<pasta segura>\gold` | Pseudônimo (`PROF-xxxxxxxx`) | Relatórios de compartilhamento amplo |
| **Gestão** | `<pasta segura>\gold_gestao` | **Nome do cirurgião** em `dim_profissional[profissional]`; pseudônimo em `dim_profissional[pseudonimo]` | Relatório da gestão, **acesso restrito** |

As duas têm as mesmas tabelas, colunas e IDs; muda apenas o conteúdo de `dim_profissional[profissional]`.

Na versão de gestão, o nome é abreviado a partir do nome no sistema de origem:
**somente as iniciais**, sem ponto e sem partículas ("de", "da", "dos"…); nenhum nome aparece
por extenso. Ex.: `MEDICO FICTICIO DE TESTE (CRM 123456)` → `M F T`.
O profissional é identificado pelo **registro do conselho (CRM)**: grafias diferentes do mesmo médico
somam como uma única pessoa. Se dois médicos
diferentes tiverem o mesmo nome abreviado, o registro é acrescentado, ex.: `M E S (CRM 111)`.
Para a versão de gestão, basta apontar o parâmetro `RaizGold` para `gold_gestao`. Publicar somente em
workspace restrito aos gestores autorizados.

## 2. Carregar sempre a versão mais recente (Power Query)

1. **Página Inicial → Transformar dados → Gerenciar parâmetros → Novo parâmetro**
   - Nome: `RaizGold` · Tipo: Texto
   - Valor: `<pasta segura>\gold` (ex.: `C:\projetos\hemo-portfolio\dados_exemplo\gold`)
2. **Nova fonte → Consulta nula**, renomear para `fnParquet`, e colar no **Editor Avançado**
   (localiza a pasta `powerbi_*` mais recente e lê a tabela; uma única consulta evita o erro
   *Formula.Firewall*):

   ```powerquery
   (tabela as text) as table =>
   let
       Pastas = Table.SelectRows(
           Folder.Contents(RaizGold),
           each [Extension] = "" and Text.StartsWith([Name], "powerbi_")
       ),
       Ultima = List.Max(Pastas[Name]),
       Arquivo = File.Contents(RaizGold & "\" & Ultima & "\" & tabela & ".parquet")
   in
       Parquet.Document(Arquivo)
   ```

3. Para cada tabela, uma consulta nula com, na barra de fórmulas, por exemplo `= fnParquet("fato_agendamento")`,
   renomeada com o mesmo nome. Repetir para:
   `dim_data`, `dim_hora`, `dim_procedimento`, `dim_carater`, `dim_convenio`, `dim_status_agenda`,
   `dim_lateralidade`, `dim_especialidade`, `dim_setor_origem`, `dim_perfil_demografico`, `dim_profissional`.
4. Desabilitar o carregamento de `fnParquet` (clique direito → desmarcar **Habilitar carga**).

Ao gerar uma nova Gold, basta **Atualizar** no Power BI.

## 3. Relacionamentos

Todos **muitos-para-um**, da fato para a dimensão, filtro em **direção única**:

| `fato_agendamento` | Dimensão |
|---|---|
| `id_data` | `dim_data[id_data]` |
| `id_hora` | `dim_hora[id_hora]` |
| `id_procedimento` | `dim_procedimento[id_procedimento]` |
| `id_carater` | `dim_carater[id_carater]` |
| `id_convenio` | `dim_convenio[id_convenio]` |
| `id_status_agenda` | `dim_status_agenda[id_status_agenda]` |
| `id_lateralidade` | `dim_lateralidade[id_lateralidade]` |
| `id_especialidade` | `dim_especialidade[id_especialidade]` |
| `id_setor_origem` | `dim_setor_origem[id_setor_origem]` |
| `id_perfil_demografico` | `dim_perfil_demografico[id_perfil_demografico]` |
| `id_profissional` | `dim_profissional[id_profissional]` |

## 4. Ajustes do modelo

- **Marcar como tabela de datas:** `dim_data`, coluna `data`.
- **Segmentação de data:** `dim_data` tem o ano inteiro (exigência das comparações de tempo). Para a
  segmentação mostrar só o período com dados (do primeiro agendamento ao último dia com procedimento
  executado), selecione a segmentação e, em **Filtros → Filtros neste visual**,
  arraste `dim_data[periodo_com_dados]` e marque **Verdadeiro**. A data final avança sozinha a cada atualização.
- **Classificar por coluna:** `dim_data[nome_mes]` por `mes`; `dim_data[nome_dia_semana]` por `dia_semana`;
  `dim_hora[hora]` por `id_hora`; `dim_hora[periodo]` por `ordem_periodo`; `dim_carater[carater]` por `id_carater`;
  `dim_lateralidade[lateralidade]` por `id_lateralidade`; `dim_status_agenda[status_tasy]` por `id_status_agenda`.
- **Hierarquias:** Calendário (`ano` → `trimestre` → `nome_mes` → `dia`); Semana (`ano` → `semana_iso` →
  `nome_dia_semana`); Horário (`periodo` → `hora`); Procedimento (`capitulo_tuss` → `descricao_ans` →
  `id_procedimento`); Caráter (`descricao_tuss23` → `carater`); Status FHIR (`fhir_recurso` → `status_tasy`);
  Perfil (`sexo` → `faixa_etaria`).
- **Ordem dos filtros na página:** Período → Status da agenda → Caráter → Convênio → Setor de origem →
  Especialidade → Procedimento → Profissional; complementares (lateralidade, perfil, tipo de agenda,
  material especial, origem do código TUSS) no painel de filtros.
- **Ocultar** na fato todas as colunas `id_*` e as colunas de quantidade/duração (usar as medidas abaixo).
- **Resumir por: Não resumir** em `id_agendamento`, `dim_data[ano]`, `dim_data[dia]`.

## 5. Medidas DAX

Criar uma tabela de medidas (**Página Inicial → Inserir dados**, tabela vazia chamada `Medidas`) e organizar
as medidas em pastas de exibição (**Propriedades → Pasta de exibição**).

### 5.1 Volume

```dax
Agendamentos = SUM ( fato_agendamento[qtde_agendamentos] )

Executados = SUM ( fato_agendamento[qtde_executados] )

Agendados (futuros) = SUM ( fato_agendamento[qtde_agendados] )

Bloqueios de agenda = SUM ( fato_agendamento[qtde_bloqueios] )

Procedimentos agendados = [Agendamentos] - [Bloqueios de agenda]

Taxa de execução = DIVIDE ( [Executados], [Procedimentos agendados] )
```

### 5.2 Produção por profissional e especialidade

Usar `dim_profissional[profissional]` (pseudônimo; nome abreviado na Gold de gestão) e `dim_especialidade[especialidade]`.

```dax
Profissionais com produção =
CALCULATE (
    DISTINCTCOUNT ( fato_agendamento[id_profissional] ),
    KEEPFILTERS ( fato_agendamento[qtde_executados] = 1 ),
    KEEPFILTERS ( dim_profissional[profissional] <> "Não informado" )
)

Executados por profissional (média) =
DIVIDE ( [Executados], [Profissionais com produção] )

% da produção =
DIVIDE ( [Executados], CALCULATE ( [Executados], ALL ( dim_profissional ) ) )


Ranking do profissional =
IF (
    HASONEVALUE ( dim_profissional[profissional] ),
    RANKX ( ALL ( dim_profissional[profissional] ), [Executados], , DESC, DENSE )
)

% da especialidade =
DIVIDE ( [Executados], CALCULATE ( [Executados], ALL ( dim_especialidade ) ) )

```

### 5.3 Tempos e ocupação da sala

Ocupação depende das horas disponíveis por dia: criar **Modelagem → Novo parâmetro → Intervalo numérico**
`Horas disponíveis` (mínimo 1, máximo 24, incremento 1, padrão 12). O Power BI cria a medida
`Valor de Horas disponíveis`.

```dax
Horas de procedimento =
DIVIDE ( SUM ( fato_agendamento[duracao_procedimento_min] ), 60 )

Duração média (min) =
DIVIDE ( SUM ( fato_agendamento[duracao_procedimento_min] ), [Executados] )

Duração mediana (min) =
MEDIANX (
    FILTER ( fato_agendamento, fato_agendamento[qtde_executados] = 1 ),
    fato_agendamento[duracao_procedimento_min]
)

Horas bloqueadas =
DIVIDE ( SUM ( fato_agendamento[duracao_bloqueio_min] ), 60 )

Horas de sala ocupada = [Horas de procedimento] + [Horas bloqueadas]

Dias úteis no período =
VAR Primeira =
    CALCULATE ( MIN ( dim_data[data] ),
        FILTER ( ALL ( dim_data ), CALCULATE ( COUNTROWS ( fato_agendamento ) ) > 0 ) )
VAR Ultima =
    CALCULATE ( MAX ( dim_data[data] ),
        FILTER ( ALL ( dim_data ), CALCULATE ( COUNTROWS ( fato_agendamento ) ) > 0 ) )
RETURN
    CALCULATE (
        COUNTROWS ( dim_data ),
        KEEPFILTERS ( dim_data[fim_de_semana] = FALSE ),
        KEEPFILTERS ( dim_data[data] >= Primeira ),
        KEEPFILTERS ( dim_data[data] <= Ultima )
    )

Ocupação da sala =
DIVIDE ( [Horas de sala ocupada], [Dias úteis no período] * [Valor de Horas disponíveis] )

```

`Dias úteis no período` considera apenas o intervalo com dados (do primeiro ao último dia com dados), para que os meses
ainda sem registros não reduzam a ocupação.

### 5.4 Caráter, encaixe e antecedência

```dax
Executados urgência/emergência =
CALCULATE ( [Executados], KEEPFILTERS ( dim_carater[codigo_tuss23] = "2" ) )

% Urgência/Emergência =
DIVIDE (
    [Executados urgência/emergência],
    CALCULATE ( [Executados], dim_carater[codigo_tuss23] IN { "1", "2" } )
)

% Caráter informado =
DIVIDE ( CALCULATE ( [Executados], KEEPFILTERS ( dim_carater[codigo_tuss23] IN { "1", "2" } ) ), [Executados] )


% Encaixe =
DIVIDE (
    CALCULATE ( [Agendamentos], KEEPFILTERS ( fato_agendamento[tipo_agenda] = "Encaixe" ) ),
    [Procedimentos agendados]
)

Antecedência média (dias) =
AVERAGE ( fato_agendamento[antecedencia_agendamento_dias] )

Antecedência mediana (dias) =
MEDIAN ( fato_agendamento[antecedencia_agendamento_dias] )
```

### 5.5 Sazonalidade e comparações

Requer `dim_data` marcada como tabela de datas.

**Medidas para visuais com mês no eixo** (gráfico ou tabela por `ano_mes` / hierarquia Calendário).
Sem um mês no contexto, ficam em branco — não mostram o ano inteiro deslocado.

```dax
Executados mês anterior =
IF (
    HASONEVALUE ( dim_data[ano_mes] ),
    CALCULATE ( [Executados], DATEADD ( dim_data[data], -1, MONTH ) )
)

Variação vs mês anterior =
DIVIDE ( [Executados] - [Executados mês anterior], [Executados mês anterior] )


Média móvel 3 meses =
VAR Fim = MIN ( MAX ( dim_data[data] ), [Último dia com dados] )
RETURN
    DIVIDE (
        CALCULATE (
            [Executados],
            DATESBETWEEN ( dim_data[data], EOMONTH ( Fim, -3 ) + 1, EOMONTH ( Fim, 0 ) )
        ),
        3
    )
```

**Medidas para cartões** (sem mês no visual): olham o último mês com dados.

```dax
Último dia com dados =
CALCULATE (
    MAX ( dim_data[data] ),
    FILTER ( ALL ( dim_data ), CALCULATE ( COUNTROWS ( fato_agendamento ) ) > 0 )
)

Último mês com dados = FORMAT ( [Último dia com dados], "mm/yyyy" )

Executados no último mês =
VAR Ultimo = [Último dia com dados]
RETURN
    CALCULATE (
        [Executados],
        DATESBETWEEN ( dim_data[data], EOMONTH ( Ultimo, -1 ) + 1, EOMONTH ( Ultimo, 0 ) )
    )

Executados no mês anterior ao último =
VAR Ultimo = [Último dia com dados]
RETURN
    CALCULATE (
        [Executados],
        DATESBETWEEN ( dim_data[data], EOMONTH ( Ultimo, -2 ) + 1, EOMONTH ( Ultimo, -1 ) )
    )

Variação do último mês =
DIVIDE (
    [Executados no último mês] - [Executados no mês anterior ao último],
    [Executados no mês anterior ao último]
)
```

**Formatos** (Ferramentas de medida → Formato): `Taxa de execução`, `% …`, `Variação …` e `Ocupação da sala`
como **Porcentagem** com 1 casa decimal; durações e médias com 1 casa decimal.


Observações:

- **Agendamento ≠ paciente.** Não há chave de paciente; não criar "pacientes únicos".
- **O último mês pode estar parcial**: a variação contra o mês anterior só é comparável com o mês fechado.
- Bloqueios (`dim_status_agenda[fhir_recurso] = "Slot"`) não entram em execução nem duração de procedimento;
  entram em `Horas bloqueadas` e na ocupação.
- Nome do profissional: somente na Gold de gestão (`RaizGold` = `gold_gestao`), em relatório de acesso restrito.

## 6. Qualidade de dados tratada no modelo

| Ponto | Tratamento no modelo |
|---|---|
| Cadastro posterior à data do procedimento | `antecedencia_agendamento_dias` em branco |
| Sem data de cadastro | `antecedencia_agendamento_dias` em branco |
| Sem idade | Faixa etária "Não informado" |
| Sem caráter | Caráter "Não informado" (sem código TUSS-23) |
| Sem lateralidade | Lateralidade "Não informado" |
| Códigos TUSS revisados pelo faturamento | `origem_codigo_tuss = "Revisão faturamento"`; decisões em `referencias_exemplo/depara_tuss_exemplo.csv` |

## 7. Governança

- Publicar somente em workspace com acesso restrito à equipe autorizada.
- Não exportar dados detalhados (linhas da fato) para fora do Power BI sem autorização.
- Pseudônimos de profissionais são estáveis enquanto o segredo `segredos\sal_pseudonimo.txt` for mantido; a identificação só é possível com a pasta restrita.
- Faixas etárias e grupos de setor existem para reduzir o risco de reidentificação; não substituí-los por idade exata ou leito.

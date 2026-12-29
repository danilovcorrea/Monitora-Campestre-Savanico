# Monitora Campestre Savânico · v3.0.14

Esta versão documenta as 15 categorias de plantas vasculares utilizadas nos indicadores estruturais e permite aplicar decisões de curadoria a registros específicos de trepadeiras nativas vivas. Preserva a forma de vida, a origem e os dados de campo.

## Cálculo dos indicadores

- O componente herbáceo inclui ervas graminoides, ervas não graminoides, ervas bromelioides, orquídeas, cactos, samambaias e velósias.
- O componente lenhoso inclui duas classes de árvores, duas de arbustos, palmeiras, ervas-de-passarinho, bambus ou taquaras e lianas, cipós ou trepadeiras.
- A cobertura usa os pontos de interceptação em que o componente ocorre. Dois componentes podem ocorrer no mesmo ponto. A proporção relativa usa a contagem de registros de cada componente dividida pelo total dos dois, quando positivo. Vegetação seca ou morta e material em decomposição têm indicadores próprios.

A classificação é uma convenção analítica. O hábito pode variar entre espécies ou estágios de desenvolvimento. Os relatórios detalhado e sintético explicitam a regra, as exceções aplicadas e os limites da interpretação.

## Uso habitual

Mantenha `MONITORA_EXCECOES_HL` sem valor para usar a regra padrão. A variável é opcional e vale para o processo R que executa o script. Crie uma pasta de saída própria para cada rodada e use uma sessão R limpa. No Windows, use uma localidade UTF-8 válida para os nomes dos campos e das unidades.

## Exceção documentada

Configure `MONITORA_EXCECOES_HL` com o caminho de um arquivo CSV privado em UTF-8, separado por vírgulas, contendo um lote aprovado para uma única unidade de conservação. Mantenha a evidência, o arquivo e o respectivo SHA-256 sob custódia. Esses insumos não devem ser anexados à distribuição pública.

O cabeçalho requer a ordem abaixo.

```csv
UC,UA,ANO,COLETA,form_veg,ponto,origem,categoria,de,para,fonte,nota,lote,n_lote
```

| Campo | Conteúdo |
|---|---|
| UC, UA, ANO, COLETA, form_veg | Valores exatos da unidade de conservação, unidade amostral, ano, coleta e formação no conjunto analisado. |
| ponto | Índice do ponto de interceptação, de 1 a 101. |
| origem, categoria, de, para | Apenas `nativa,lianas,L,H`. |
| fonte | `observacao_campo` para observação explícita ou `confirmacao_uc` para confirmação documentada pela unidade. |
| nota | Para campo, valor exato da anotação com grafia `Herbacea`, `Herbácio` ou `Herbácea`. Para confirmação pela unidade, use `-`. |
| lote | Identificador único da decisão aprovada, idêntico em todas as linhas. |
| n_lote | Quantidade total de registros aprovados no lote, repetida em cada linha. |

Uma linha corresponde a uma ocorrência elegível. A chave deve apontar univocamente para um ponto com uma ocorrência de liana nativa viva. Divergências interrompem a etapa estatística. O script não extrapola uma decisão para outros pontos, coletas ou anos. Verifique sempre o SHA-256 do arquivo autorizado antes de executar a rodada.

Cada registro transferido soma um ao total herbáceo e subtrai um do lenhoso. O cálculo considera outras formas de vida no ponto. Se houver outro registro lenhoso, inclusive uma trepadeira exótica, a presença do componente lenhoso permanece. A intervenção afeta somente a agregação estrutural.

## Conferência

A saída privada `03_auditorias/estatisticas/aud_excecoes_hl.csv` registra cada transferência e as presenças anterior e posterior dos dois componentes. Confira a integridade do lote, os quatro totais por coleta e a conservação da soma de registros dos dois componentes. Verifique os relatórios e os produtos derivados antes de promover uma rodada. Ao finalizar, retire a variável da sessão para evitar reutilização indevida.

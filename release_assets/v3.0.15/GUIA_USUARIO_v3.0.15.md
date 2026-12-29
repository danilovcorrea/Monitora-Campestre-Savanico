# Guia do usuário — v3.0.15

A versão 3.0.15 acrescenta matrizes PDF vetoriais aos gráficos dos cadernos. Preserva os PNGs usados no Word e no HTML. O utilitário editorial opcional permite compor o PDF diagramado e aplicar compressão seletiva a fotografias e mapas.

Consulte [Matrizes vetoriais](docs/FIGURAS_VETORIAIS_v315.md) e [Composição editorial](docs/COMPOSICAO_PDF_v315.md) para os requisitos, modos de execução e verificações.

A versão 3.0.14 introduziu as 15 categorias de plantas vasculares nos indicadores de herbáceas e lenhosas. Permite aplicar exceções documentadas por ponto de interceptação a trepadeiras nativas vivas. A regra padrão permanece ativa quando não há um lote de exceções.

O [guia dos componentes](docs/COMPONENTES_HL_v314.md) descreve a contagem de presenças e de registros, o formato do arquivo de exceções e as verificações necessárias para sua aplicação.

O arquivo `monitora_campsav_alvo_global_v3.0.15.R` executa a curadoria e gera os
produtos. Os módulos necessários estão incorporados; não execute arquivos de
apoio de desenvolvimento. Na primeira utilização, mantenha conexão à internet
para instalar dependências e consultar as fontes públicas habilitadas.

O manual geral da v3.0.8, em [PDF](manual_usuario/manual_usuario_v3.0.8.pdf) e
[HTML](manual_usuario/manual_usuario_v3.0.8.html), explica
as operações para usuários iniciantes, com percursos de execução, controles do
painel, arquivos de entrada e conferência dos resultados.

## Exportação para atualização e inclusão no SISMonitora

Ative `MONITORA_OPCAO_GERAR_REGISTROS_VALIDADOS_IMPORTACAO_SISMONITORA` para
materializar as planilhas de importação. A opção
`MONITORA_OPCAO_REMOVER_UUID_IMPORTACAO_SISMONITORA` mantém os identificadores
na atualização (N) ou retira os identificadores de origem para inclusão (S).
A finalidade deve corresponder à identidade comprovada no ambiente de destino.

Para uma base mista, informe um CSV com as colunas `coleta` e `politica_uuid`.
Inclua uma linha para cada coleta da base validada, com a decisão
`preservar` ou `remover`. Antes do Source no RStudio, informe o caminho desse
arquivo por meio da variável de ambiente
`MONITORA_ARQUIVO_POLITICA_UUID_IMPORTACAO_SISMONITORA`.
Exemplo de preparação em R, adaptando o caminho à pasta da rodada.

```r
Sys.setenv(MONITORA_ARQUIVO_POLITICA_UUID_IMPORTACAO_SISMONITORA =
             "C:/rodada/politica_uuid.csv")
```

Mantenha os identificadores de produção comprovados para atualização. Para uma
nova inclusão, use a política de remoção e guarde a linhagem de origem em
custódia. O script verifica os identificadores e a completude da política,
separa os XLSX por contexto e finalidade e registra a conferência nos
manifestos. Confira cada planilha, seu SHA-256, sua campanha e a identidade
corrente antes da importação. Quando uma coleta não tiver destino comprovado,
resolva a pendência cadastral ou segrege o lote até a conferência.

## Leitura da apresentação e das notas

A abertura de cada relatório pode receber contexto local documentado por meio
da opção R `monitora.relatorio.apresentacao_local`. Forneça uma lista com
`uc`, `texto` e `fonte` comprovados e confira o conteúdo após a geração.
Em situações de campanha única, a projeção tabular de séries substitui figuras
somente quando as células representadas podem ser reconciliadas. NE indica
resultados não estimáveis, enquanto IND indica indisponibilidade de referência
acumulada. Diferencie ausência de registro, zero observado e falta de dados.

## Linha de base acumulada

Cada UA do contraste precisa ter pelo menos duas campanhas anteriores elegíveis
no mesmo recorte analítico. A referência usa a média dos anos anteriores
disponíveis daquela UA. A regra alcança as comparações por categoria e de
composição conjunta, inclusive nos painéis por ano inicial.

- Uma campanha dá suporte à descrição transversal do estado observado.
- Duas campanhas permitem comparação com a medição anterior quando há pares
  suficientes. A referência acumulada ainda é indisponível.
- Com três ou mais campanhas, examine o suporte de cada UA e o número de pares
  do contraste. Uma UA observada em 2025 e 2026 pode contribuir para o contraste
  2025–2026. Para a linha de base de 2026, ela precisa de outro ano anterior
  elegível além de 2025.

Confira a classe, o efeito, os intervalos de confiança e os valores de q da
nova rodada. As tabelas de auditoria distinguem linhas indisponíveis, pares
insuficientes e resultados inconclusivos. A redução de suporte pode alterar
a família de testes que entra no ajuste FDR e a consistência com o histórico.

## Como ler o esforço amostral

A primeira amostragem marca a entrada da UA na série disponível. A implantação da unidade pode ter ocorrido antes dessa data. Cada painel mostra uma formação e usa a mesma escala vertical. A tabela registra quantas UAs e quantos pontos foram amostrados. O traço na figura indica uma combinação de campanha e formação sem UA amostrada.

O total de UAs de cada barra aparece no topo. Quando a barra reúne vários anos de entrada, as cores separam os grupos. Os segmentos estreitos podem ter um rótulo ao lado. A UA que retorna conserva seu ano de entrada. A formação na figura de esforço é a registrada na campanha. O mapa usa a classificação mais recente da UA.

Em séries com várias campanhas, verde identifica as UAs amostradas em todas. Amarelo identifica as que entraram depois da primeira e permaneceram em todas desde a entrada, com pelo menos duas campanhas. Azul indica pelo menos duas campanhas amostradas e ao menos uma ausência após a entrada. Vermelho identifica uma única presença na série. Na UC com uma única campanha, o verde identifica as UAs daquela campanha e a continuidade ainda depende de nova amostragem. Uma lacuna no calendário de toda a UC fica fora da contagem de ausências individuais.

Na tabela de entradas e retornos, cada transição compara campanhas observadas consecutivas. As UAs mantidas aparecem em ambas. As retomadas reaparecem após ausência. Um total constante pode ocultar mudanças no conjunto de UAs. Para interpretar os resultados, confira o suporte pareado por indicador.

## Quadros de comparação nos gráficos auxiliares

Nos arquivos com rótulos, procure o quadro sob o gráfico. A linha identifica a categoria e cada coluna identifica a formação e o ano ou o período. A comparação com a medição anterior usa símbolos preenchidos para aumentos e reduções. Quando há mudança em relação à linha de base acumulada, aparece também um triângulo vazado. Leia a chave específica de cada gráfico. Células em branco indicam que falta a comparação para o recorte. Consulte a classe registrada na tabela para distinguir pares insuficientes de uma comparação ausente.

Em coberturas, os números destacados começam em 2% e a densidade pode levar à seleção dos maiores valores. Nas proporções relativas, o limite gráfico é 12% quando há uma formação e 20% quando há duas. As barras conservam os valores pequenos e os resultados completos constam das tabelas. Um total de ocorrências igual a zero torna a proporção indefinida. A cobertura medida pode ser zero nesse mesmo ano.

Os títulos refletem as formações observadas. Para preservar a ligação com o índice e com as séries anteriores, os nomes dos arquivos continuam identificando o escopo previsto. A auditoria de símbolos distingue a quantidade de células, os símbolos do quadro e os de composição.

## Como interpretar as comparações temporais

A média anual descreve as UAs disponíveis na campanha. Seu IC95% t de Student considera a variação entre essas UAs. Para avaliar uma mudança, use o contraste calculado dentro das UAs pareadas. A amostragem e a dependência espacial limitam a extrapolação para toda a UC.

O teste compara a magnitude observada com a distribuição obtida por inversão de sinais. Para *m* diferenças escalares não nulas, a menor probabilidade bilateral exata possível é o menor valor entre 1 e 2 elevado a (1 − *m*). Os pares com diferença nula permanecem no total amostral. A validade da inversão depende da simetria das diferenças sob a hipótese nula e da independência entre as unidades que recebem sinais distintos.

As tabelas registram o método, o número de diferenças ativas, a quantidade de sorteios e a precisão. Quando disponível, a certificação por discretização fornece limites conservadores para o p escalar. O ajuste incorpora o limite superior e a estimativa de Monte Carlo fica registrada à parte. Os demais testes simulados usam contagem com correção de uma unidade e limites binomiais. Esses limites descrevem o erro do cálculo.

O IC95% de uma diferença é obtido por reamostragem das UAs pareadas. Próximo de zero ou dos limites da margem, o gerador verifica os quantis escalares por convolução ou reamostragem adicional. Consulte os limites numéricos das pontas do intervalo quando a classificação estiver na fronteira. A equivalência exige que o intervalo inteiro fique dentro da margem operacional. Um contraste inconclusivo não demonstra estabilidade. Uma série constante e um intervalo degenerado exigem interpretação descritiva.

O ajuste de Benjamini–Hochberg considera grupo gráfico e métrica em cada análise. Na tabela por período, cada período também separa as famílias. A comparação anual e a de um período com exatamente os mesmos pares e valores podem apresentar q distintos. Mantenha a identificação da família e o número de testes ao selecionar resultados ou filtrar as tabelas.

## Começar

1. Crie uma pasta local curta, exclusiva para a rodada, fora da sincronização
   ativa do OneDrive. Copie o `.R` para ela e crie `input/`.
2. Para uma primeira rodada, coloque as exportações brutas do SISMONITORA em
   `input/`. Para continuidade, use a base `registros_corrig.csv` da rodada
   conferida e sua linhagem correspondente. Siga o percurso específico do manual.
3. Abra o `.R` no RStudio em UTF-8. Edite somente as opções do bloco operacional.
   O arquivo fica abaixo de 5.000.000 bytes, inclusive com terminações CRLF.
4. Para curadoria, escolha o modo com painel. Revise as abas de registros,
   equipe da coleta, validação espacial e justificativas; registre responsável
   e justificativa nas operações. Não edite diretamente os CSVs gerados.
5. Para atualizar produtos de uma base conferida, escolha
   `registros_corrig_completo`, com abertura do painel em `N`.
6. Clique em **Source** e execute o arquivo inteiro. Ao final, confira a
   auditoria de produtos e o índice do `output/`. Depois copie a rodada
   concluída para o diretório institucional, preservando a rastreabilidade.

Uma justificativa documenta a decisão, mas não elimina uma inconsistência
impeditiva. O script preserva um checkpoint quando a base ainda exige curadoria;
não declare os produtos bloqueados como concluídos.

## Continuidade das justificativas

Para continuar uma base corrigida, copie juntos:

1. `output/01_produtos_dados/registros_corrig.csv` para `input/` da nova rodada;
2. toda a pasta `output/02_painel_correcoes/linhagem/` para `input/linhagem/`.

Não selecione somente os arquivos de linhagem conhecidos das versões anteriores.
A pasta também transporta os eventos de justificativa, seus aliases comprovados
e os manifestos que os vinculam aos dados. Preserve a rodada de origem.

Ocorrências com justificativa vigente ficam disponíveis para consulta e deixam
de ser oferecidas para novo registro. Isso se aplica à ocorrência reconhecida,
e não a todas as ocorrências do mesmo tipo. O diagnóstico continua visível;
justificar não altera a severidade nem resolve uma impeditiva.

As justificativas de não resolução têm histórico próprio. A justificativa de
uma correção semântica explica uma alteração do dado e não substitui esse
histórico. Arquivo declarado corrompido interrompe a recuperação; não equivale
a histórico vazio.

Uma rodada anterior à correção pode não ter transportado suas justificativas.
Sua recuperação exige as fontes correspondentes, o snapshot, os dados e a
revisão da mesma cadeia, em cópia preparada. Não crie novos registros nem
edite manifestos para simular essa recuperação. A ausência de histórico no
input não comprova que nunca tenham existido decisões na rodada anterior.

Use o cache somente com entrada e parâmetros compatíveis. Cache legado sem
prova de integridade ou cache de outra base deve ser regenerado. Se os dados
foram corrigidos depois da geração do cache, prefira o checkpoint corrigido e
sua linhagem; não empreste decisões posteriores a uma base anterior.

## Produtos e análises

| Produto | Configuração e conferência |
|---|---|
| Base validada | Ative a geração de registros validados; confira os impedimentos antes da entrega. |
| Importação SISMONITORA | Ative a opção específica. As planilhas são separadas por UC, ciclo e campanha. Cadastros de coletores podem bloquear o produto; não invente nomes/CPFs. A política de UUID depende da finalidade da importação. |
| Relatório de validação | Confira alterações herdadas/atuais, pendências, exclusões e linhagem. |
| Relatórios analíticos | Confira esforço, datas, comparabilidade, resultados, incerteza e discussão. Use o índice com páginas e links. |
| Fogo | Ative `MONITORA_OPCAO_ANALISE_FOGO`. O próprio R obtém/cacheia a fonte ICMBio. Leia período, modalidade, exposição espacial e condições dos testes. |
| Clima | Ative `MONITORA_OPCAO_ANALISE_CLIMA`. O próprio R consulta/cacheia NASA POWER. UAs na mesma célula compartilham os dados meteorológicos. |
| QField | Geração e importação de camadas têm padrão S. Coloque MBTiles e vetores em `qfield_input/`. Ausência de fontes válidas e bloqueios são informados no console, sem interromper os demais produtos. Confira auditorias e teste o ZIP no celular, inclusive em modo avião. |
| Manual | Ative sua geração; o PDF tem opção própria. O manual fica em `manual_usuario/`, ao lado de `input/` e `output/`. |

**NE** significa que o teste não pôde ser estimado sob o desenho disponível;
não demonstra ausência de efeito. No fogo, D indica diferença detectada;
E5/E10 indicam equivalência demonstrada nas margens exploratórias de ±5/±10
pontos percentuais. Ausência de significância não é equivalência. A ordenação
multivariada exploratória não identifica causas nem substitui o modelo
longitudinal conjunto. Consulte o status de cada análise antes de interpretar.

## Alertas temporais no QField

Referência temporal ambígua ou insuficiente é alerta quando as coordenadas são
utilizáveis. Preserve as observações e confirme os vergalhões em campo, sem
correção artificial nem justificativa obrigatória para a limitação temporal.
As camadas mantêm as alternativas por campanha e os rótulos indicam incerteza.
Divergências, possível troca/inversão, coordenadas inválidas e conflitos continuam
impedindo o projeto integral. Consulte as pendências e alertas do painel antes
da geração; aceitar uma posição para navegação não a torna automaticamente
elegível para análises científicas.

## Preservação e suporte

O contrato XLSForm e a execução por um único arquivo R permanecem preservados.
Guarde a rodada anterior, o arquivo executado, sua versão/build e os logs.
Quando houver falha, registre a etapa e a mensagem integral. Não contorne o
bloqueio alterando o contrato ou eliminando observações sem decisão documentada.

As planilhas, coordenadas, fotografias, nomes de coletores e relatórios locais
podem conter informações institucionais ou pessoais. O pacote público da versão
contém software e documentação; as rodadas das UCs têm entrega institucional
separada.


## Destinos espaciais e nomes QField

A UA de destino acompanha os filtros gerais e espaciais escolhidos. Selecionar
uma coleta para inspeção lateral não reduz a lista de destinos nem substitui o
destino escolhido. Limpar filtros restaura o domínio disponível; seleções que
ficam fora de um filtro deliberado são removidas. Confira coleta, UA e ano no
preview antes de aplicar a operação.

No QField, os extremos anuais aparecem como `verg_ini_YYYY` e `verg_fin_YYYY`.
Os nomes físicos das camadas e a identificação da UC nos dados são preservados.


## Numeração e elementos ausentes nos relatórios

Cada relatório reinicia as sequências de tabelas e figuras. A numeração é
atribuída depois de selecionar e ordenar o conteúdo: tabelas vazias, figuras
não selecionadas e análises inaplicáveis não reservam números. As seções têm
numeração hierárquica, refletida no índice. Consulte a auditoria de numeração
junto aos arquivos do relatório para conhecer os objetos incluídos e omitidos.

As tabelas do Word são editáveis. Nas tabelas com mais de seis colunas, os campos
são apresentados em identificação e resultados/contexto, preservando os valores.
No HTML/PDF, a legenda fica associada à tabela e é conferida antes do fechamento.
Não interprete a ausência de uma análise como evidência de ausência de efeito.


## Apresentação e índice no Word

Os relatórios analíticos em Word usam Arial e a paleta verde nos títulos, índice e links,
acompanhando a apresentação do PDF. Tabelas editáveis, figuras, referências,
código e símbolos são preservados; o ajuste gráfico não recalcula análises.

Quando o Microsoft Word está disponível no ambiente de geração, o programa
apura as páginas dos títulos após a última formatação, grava os números no
índice do DOCX e os confere ao reabrir o arquivo. Se editar o DOCX ou abri-lo
em outro ambiente, confira a paginação navegando pelos links do índice.
Para conferir as páginas do PDF, use o índice do próprio PDF.

## Figuras temporais em partes

Quando o conjunto não cabe com texto legível, o relatório detalhado apresenta
partes numeradas. Cada parte tem legenda e referência próprias; a contagem dos
resultados estatísticos continua pertencendo ao tema completo.

1. Leia a indicação “parte 1 de n” e siga todas as continuações citadas.
2. Confira períodos, formações, indicadores, legendas e referências em cada parte.
3. Preserve a pasta inteira do relatório ao transportar a rodada, incluindo
   figuras, continuações e CSVs de páginas, células e auditoria. Não selecione
   somente a imagem de nome antigo nem renomeie arquivos isoladamente.
4. Se faltar uma parte ou houver erro de integridade, preserve a mensagem e os
   arquivos para diagnóstico; não complete a figura manualmente com dados de
   outra rodada.

O Word e o PDF podem ter quebras de página diferentes. A paginação das figuras
não altera valores, inferências ou o histórico de justificativas. Consulte as
[notas da versão](RELEASE_NOTES_v3.0.15.md) para a cobertura e os limites dos testes.

## Caminhos, conexões e diagnóstico

Os relatórios analíticos ficam em `output/08_analises/u_<hash>/`, com nomes
`analitico_sintetico` e `analitico_detalhado`. Validação fica em `07_validacao`
e auditorias em `03_auditorias`; a identificação da UC permanece nos documentos e
metadados. Dados e linhagem preservam suas pastas canônicas. Use uma pasta de
execução curta e confira o índice antes de compartilhar. Para um destino maior
que a reserva padrão de 120 caracteres, informe o caminho completo em
`MONITORA_DESTINO_COMPARTILHAMENTO` antes de executar o script. O índice considera
210 caracteres para CSV/XLSX, 240 para documentos e 259 para os demais arquivos;
um destino arbitrariamente longo ainda pode ultrapassar esses limites.

Imagens e camadas adicionais entram em `qfield_input/`. A pasta invertida
`input_qfield/` gera aviso e não é importada automaticamente. O console informa
progresso dos recortes, tentativas de conexão, espera, duração e motivo das falhas.
Consulte `log/` para auditorias de consultas de fogo e avisos agrupados. Uma falha
na fonte não significa ausência de fogo; não descarte uma pendência com base nela.
A geração de PDF tem limite de tempo e preserva a causa do erro; um PDF antigo
não é aceito como resultado novo. Confira os produtos ao encerrar a execução.

## Registros históricos e relatórios

A exigência de hábito segue o protocolo do registro. No protocolo de 2023, a ausência de hábito da samambaia não impede a mudança de categoria. Não invente um hábito para contornar a validação. Em lotes mistos, preencha somente o que o protocolo exigir. Confira a prévia e a trilha da operação.

As tabelas de estado indicam a campanha utilizada; figuras temporais podem abranger períodos distintos. Evidências extensas são distribuídas em partes numeradas, em retrato, preservando fonte interna mínima de 7 pontos. Confira todas as partes: uma única imagem pode representar somente uma parcela dos resultados. Tabelas e figuras indisponíveis não reservam números na sequência final.


## Leitura dos relatórios analíticos

PDF e Word apresentam o mesmo conteúdo científico. O Word usa tabelas com bordas, valores e respectivos cabeçalhos centralizados; textos descritivos permanecem à esquerda. Confira as referências de página do índice após edições ou mudanças de ambiente. Todas as páginas permanecem em retrato.

As siglas são explicadas na primeira menção e reunidas no glossário final, por tema e em ordem alfabética dentro de cada bloco. Os títulos informam a métrica e o recorte temporal; presença de espécie exótica, isoladamente, não comprova invasão biológica.

As categorias gerais harmonizadas da base aprovada não são separadas pelo nome histórico do formulário. Formação, posição, continuidade temporal, pareamento e suporte amostral continuam condicionando as análises. O detalhamento de material botânico só é utilizado onde o instrumento de origem permite comprová-lo. A origem histórica é conservada na linhagem dos dados.

## Leitura dos relatórios

As figuras e tabelas recebem numeração conforme os elementos disponíveis para a UC. As sínteses informam o recorte, a formação e os limites dos achados; análise indisponível não demonstra ausência de efeito. Na seção multivariada, associações isoladas e incrementos exclusivos não são parcelas causais nem percentuais que possam ser somados. Consulte também as notas da versão.

No calendário por coleta, o CSV `calendario_modelos_por_coleta.csv` inclui
os campos `UAs_contraste_dentro_ano` e `graus_liberdade`. Campos vazios indicam
que o diagnóstico correspondente ficou indisponível no grupo.

## Alcance da validação desta versão

Confira o escopo e o hash no [recibo público](docs/VALIDACAO_PUBLICACAO_v315.json) e nas [notas da
versão](RELEASE_NOTES_v3.0.15.md). Confira páginas, links e continuações no formato que será
entregue. Em caso de falha, preserve a pasta, o
console, a captura, a versão do script e a versão de R/RStudio.

A tentativa que terminou com alerta fatal em um ambiente R 4.6.2 pertence à
v3.0.8. A causa ficou indeterminada naquele registro. A validação da v3.0.13
é específica aos ambientes e aos modos indicados no recibo.


## Apresentação dos produtos técnicos no relatório analítico

A seção Produtos e rastreabilidade orienta a solicitação ao CBC/ICMBio. O gerador não lista arquivos e caminhos operacionais nessa seção. Os produtos técnicos continuam disponíveis nos diretórios da execução e permanecem sujeitos aos controles de custódia definidos pelo responsável. Nos painéis, LB IND indica linha de base indisponível; PAR identifica pares insuficientes quando a referência é passível de avaliação, conforme os critérios de cada recorte. Consulte a nota de versão antes de comparar resultados entre rodadas.

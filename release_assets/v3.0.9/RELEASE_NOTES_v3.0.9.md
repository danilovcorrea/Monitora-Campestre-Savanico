# v3.0.9 — linha de base acumulada por unidade amostral

Build *v3.0.9-20261209-r04*.

Esta versão aplica a elegibilidade prevista nas seções gerais r04 ao cálculo da
linha de base acumulada e incorpora revisões da equipe do CBC à apresentação
dos relatórios analíticos do Componente Campestre Savânico.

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


## Revisões dos relatórios

- A descrição diferencia cobertura, proporção relativa, ausência de observação
  e zero com denominador válido. Os rótulos usam a evidência de cada recorte.
- A apresentação do esforço distingue a entrada tardia das lacunas de
  acompanhamento. Num recorte com uma campanha e uma linha de esforço, a tabela
  preserva a informação usada na figura redundante do relatório detalhado.
- As legendas identificam os símbolos efetivamente exibidos. Os mapas de
  histórico de fogo nomeiam o símbolo da modalidade representada.
- Quando o Word está disponível na geração, o programa grava as páginas do
  índice após a formatação final e confere os números ao reabrir o DOCX.
- A matriz de interpretação ecológica acompanha a direção dos resultados e registra a incerteza causal.
- Hipóteses de fogo integralmente não estimáveis com motivo comum podem ser
  apresentadas em texto, com as hipóteses, os testes, o motivo e a referência à
  tabela completa de auditoria. A exposição espacial indeterminada permanece
  identificada.

## Continuidade de justificativas

A retomada preserva os vínculos históricos quando uma renomeação cadastral da
UA está comprovada pela linhagem. O programa mantém a validação das chaves de
ocorrência e exige evidência inequívoca para retomar esse histórico.

## Validação e reprodução

A homologação desta compilação cobriu exemplos com uma, duas, três e quatro ou mais campanhas, incluindo uma única formação vegetacional. O [recibo público](docs/VALIDACAO_PUBLICACAO_v309.json) registra o hash e os perfis cobertos. A validação é específica às rodadas e aos modos ensaiados.

A experiência de execução registrada na v3.0.8 mantém seu escopo próprio.
A versão atual tem conferências específicas para os relatórios, a elegibilidade
histórica, o contrato de campos e a paginação. Use o
[guia da v3.0.9](GUIA_USUARIO_v3.0.9.md) para a regra acumulada e os manuais da v3.0.8 para
continuidade, instalação, entradas e operações gerais.

## Proveniência dos resultados

Guarde a saída de cada versão numa rodada própria. Compare os produtos pela
identidade da execução e do recorte, incluindo os arquivos de auditoria e
manifestos. Para continuar uma base corrigida, transporte
`registros_corrig.csv` e a pasta completa de linhagem da mesma saída anterior.
Software e documentação pública compõem o pacote. Dados, resultados e revisões
institucionais seguem na cadeia de guarda da respectiva rodada.

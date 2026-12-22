# v3.0.13 — Comparações pareadas e elegibilidade dos indicadores

Build *v3.0.13-20261222-r14*.

A versão corrige a contagem das configurações tão extremas quanto a observada. Aritmética de ponto flutuante podia excluir empates, gerar valores de p artificialmente baixos e alterar a classificação de uma mudança. O ajuste de múltiplos testes propaga esse efeito a outros resultados da mesma família.

## O que mudou

- O teste bilateral preserva os empates. Na inversão de sinais, cada UA contribui com uma diferença e, na composição, um sinal comum a todas as coordenadas. Os pares com diferença nula continuam no efeito, no esforço e na reamostragem.
- Quando a enumeração ou a distribuição em grade é viável, o teste escalar usa a probabilidade exata. Nos demais casos há simulação reprodutível. A delimitação determinística usa o extremo superior conservador quando aplicável. A estimativa simulada continua disponível para conferência.
- Os intervalos de confiança de 95% das diferenças escalares recebem verificação adicional perto de zero e da margem de equivalência. Se a incerteza numérica impedir a decisão, o resultado permanece inconclusivo.
- Comparações com os mesmos anos, UAs e medições reutilizam a estimativa anual no período. O ajuste de Benjamini–Hochberg respeita a família de cada análise.
- A apresentação dos subtipos de material botânico considera a disponibilidade do instrumento. A coorte do ano inicial exige observação elegível. Um registro válido de zero participa da série.
- O gerador atualiza o tratamento dos produtos auxiliares, as figuras de acompanhamento, os mapas de distribuição das UAs e os textos de método e rastreabilidade.

## Leitura dos gráficos auxiliares

Os gráficos com rótulos trazem as comparações por categoria em um quadro próprio. O ano de referência ou o período identifica cada coluna, por formação. A composição geral aparece à direita das barras quando aplicável. Um rótulo numérico curto pode ficar de fora por falta de espaço, inclusive em um segmento de valor zero. O quadro conserva os símbolos correspondentes. Os intervalos acompanham o centro das barras de cobertura.

O título indica a formação efetivamente exibida, inclusive na cobertura de materiais botânicos. A versão sem rótulos continua descritiva. Quando uma campanha tem amostragem e o grupo não registra ocorrências, a proporção relativa fica indefinida. A legenda explica os anos sem barra nesse caso.

O programa também protege a configuração regional durante a execução e a restaura ao término.

## Esclarecimentos editoriais

A análise de clima identifica o agrupamento por célula e data e a dependência entre observações. A interpretação das trajetórias especifica o alcance dos dois eixos de ordenação. As notas de continuidade distinguem uma formação estável ao longo da série de uma reclassificação observada. As remissões indicam a sequência completa de figuras. Uma lacuna de observação é identificada por ano.

## Continuidade e esforço amostral

Os relatórios detalhado e sintético apresentam uma figura de esforço por formação e campanha. Cada barra informa o total de UAs no topo. Os segmentos agrupam as UAs pela primeira campanha em que aparecem na série. A figura continua disponível quando há uma única campanha ou um único grupo de entrada. A análise de incremento mantém o critério de aumento líquido entre campanhas.

Os mapas e a tabela de continuidade seguem a mesma classificação visual. A legenda distingue a entrada posterior com amostragem contínua da ausência de uma UA após sua entrada. Em uma UC com campanha única, o mapa mostra a distribuição das UAs naquele ano. A nota cartográfica acompanha a disponibilidade do limite oficial e sua representação no mapa.

O texto dos relatórios identifica os resultados locais e apresenta as condições de interpretação junto às figuras e tabelas. Ao consolidar revisões locais, confira as remissões à figura de esforço e a numeração de figuras e tabelas.

## Como atualizar

Preserve os dados e a linhagem da rodada anterior. Use uma pasta de destino nova. Confira as tabelas, os intervalos, os símbolos, a seleção dos resultados e o texto dos relatórios. Uma alteração em q pode decorrer da composição da família, mesmo com efeito idêntico.

Consulte o [guia](GUIA_USUARIO_v3.0.13.md) e o [registro dos ensaios](docs/VALIDACAO_PUBLICACAO_v313.json). O pacote contém o programa e a documentação técnica. As bases de monitoramento e os documentos institucionais ficam sob custódia dos responsáveis.

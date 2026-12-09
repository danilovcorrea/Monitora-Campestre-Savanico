# v3.0.10 — calendário por coleta

Build *v3.0.10-20261209-r01*.

O relatório analítico agora agrega o calendário em unidades com formações de
diferentes condições de estimabilidade. O modelo devolve as mesmas colunas
para todos os grupos. Os campos `UAs_contraste_dentro_ano` e `graus_liberdade`
ficam vazios quando o diagnóstico não se aplica. A seleção de observações e
os cálculos da v3.0.9 são preservados.

A homologação executou cinco rodadas completas, cobrindo uma, duas, três e
cinco campanhas, formação única e um caso com retornos diferentes por
formação. Os cotejos confirmaram os resultados estatísticos, a numeração
e os destinos de índice do Word. As diferenças visuais nos PDFs se limitaram
à identificação da versão, do build ou do horário da execução.

Nos dados usados para conferir o calendário de 22 UCs, os 185 grupos mantiveram
valores, estados e motivos. Em oito UCs, o CSV de diagnóstico passa a incluir
as duas colunas vazias. O [recibo público](docs/VALIDACAO_PUBLICACAO_v310.json)
registra o SHA-256 do script e o escopo ensaiado.

Para continuar uma base corrigida, transporte juntos o arquivo
`registros_corrig.csv` e a pasta de linhagem da mesma rodada. A instalação
e o fluxo operacional estão no [guia da versão](GUIA_USUARIO_v3.0.10.md).

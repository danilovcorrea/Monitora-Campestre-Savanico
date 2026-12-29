# v3.0.15 — Matrizes vetoriais para os relatórios analíticos

A versão 3.0.15 acrescenta matrizes PDF vetoriais aos gráficos dos cadernos. Preserva os PNGs usados no Word e no HTML. O utilitário editorial opcional permite compor o PDF diagramado e aplicar compressão seletiva a fotografias e mapas.

## Uso

Em cada pasta de figuras, procure a subpasta `vetoriais`. O modo padrão gera também o PDF quando os recursos de desenho estão disponíveis. Para exigir as matrizes use `MONITORA_PDF_VETORIAL=obrigatorio`. Para manter apenas os formatos anteriores, use `desligado`. A montagem de um documento completo requer a etapa editorial separada. Mantenha os dados e as rodadas anteriores em diretórios distintos.

As regras de validação dos dados e de cálculo dos indicadores permanecem as da v3.0.14. A distribuição inclui os testes de regressão, o guia, o manual geral da v3.0.8 e as instruções para conferir fontes e símbolos. O utilitário opcional de composição utiliza Python, pikepdf e Pillow.

A documentação do ZIP está em `docs/FIGURAS_VETORIAIS_v315.md` e `docs/COMPOSICAO_PDF_v315.md`. Confira `tests/v315/README.md` para executar os testes.

SHA-256 do script `monitora_campsav_alvo_global_v3.0.15.R`

`63c5aa7add773b59ec1a8228bc4022237e81f3d7dd472140c2b20323ad2f92c6`

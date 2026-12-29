# Matrizes vetoriais dos cadernos analíticos

A versão 3.0.15 gera arquivos PDF ao lado dos gráficos em PNG dos relatórios analíticos. Cada matriz tem uma página. As séries, os contrastes e os painéis de evidência usam os mesmos objetos gráficos que alimentam os relatórios.

## Onde encontrar os arquivos

Em cada pasta de figuras, o subdiretório `vetoriais` recebe os PDFs com o nome dos respectivos PNGs. Por exemplo, `figuras/serie.png` corresponde a `figuras/vetoriais/serie.pdf`. O mesmo vale para as pastas dos painéis iniciados em anos específicos. O gerador de evidências publica a família completa junto com os arquivos de controle e mantém as verificações anteriores de paginação e integridade.

O HTML e o Word continuam utilizando os PNGs. A composição dos gráficos vetoriais no PDF final é uma etapa editorial separada. A ampliação de fotografias ou mosaicos de satélite permanece limitada pela resolução das fontes.

## Configuração

Por padrão, o script tenta gerar ambas as versões. Para escolher um modo, defina `MONITORA_PDF_VETORIAL` antes de executar o script.

| Valor | Comportamento |
|---|---|
| `auto` | Tenta gerar o PDF e emite um aviso se o dispositivo ou as fontes não estiverem disponíveis. Nesses casos, mantém a produção de PNGs na pasta nova. |
| `obrigatorio` | Exige a matriz PDF. Uma falha de desenho interrompe a geração daquela figura ou família e é tratada pelo fluxo de relatórios. Recomendado para conferência editorial. |
| `desligado` | Produz somente os PNGs. |

Exemplo em R para uma rodada destinada à publicação

```r
Sys.setenv(MONITORA_PDF_VETORIAL = "obrigatorio")
source("monitora_campsav_alvo_global_v3.0.15.R", encoding = "UTF-8")
```

Use uma nova pasta de saída por rodada e mantenha os arquivos anteriores. Reserve os subdiretórios `vetoriais` para os PDFs do gerador. Se uma figura ainda tiver uma matriz anterior em seu destino e a nova execução não gerar o PDF correspondente, a publicação do par será bloqueada para evitar a associação de versões diferentes.

## Requisitos e conferência

Use uma instalação do R com suporte a Cairo. Para figuras que empregam símbolos estatísticos, use o pacote `systemfonts` e uma fonte compatível, por exemplo Segoe UI Symbol ou DejaVu Sans. O script verifica os glifos e aplica a fonte complementar aos rótulos afetados. O desenho em PDF restaura o estado do gerador de números aleatórios usado pelas etapas seguintes.

Antes da composição final, confira a presença de uma matriz por gráfico esperado, a paginação das evidências, as fontes incorporadas, os sinais, as escalas e as legendas. Verifique em especial os triângulos ▲, ▼, △ e ▽ e os losangos ◆ e ◇. A largura das letras e o espaçamento podem variar ligeiramente entre dispositivos gráficos. As rotinas de cálculo dos indicadores e o tratamento dos dados originais permanecem as da versão 3.0.14.

Os testes sintéticos da distribuição estão documentados em `tests/v315/README.md`.

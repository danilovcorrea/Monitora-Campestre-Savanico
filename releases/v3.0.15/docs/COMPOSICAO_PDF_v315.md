# Composição editorial e compressão seletiva

A rotina opcional em `tools/v315/compor_figuras_pdf.py` trabalha em uma cópia do PDF já diagramado. O script R funciona sem Python. A etapa editorial usa Python 3.11 ou superior, pikepdf e Pillow. Foi testada com pikepdf 10.18.5. Use entradas locais confiáveis, sem assinaturas digitais.

## Escolha das imagens

Para cada gráfico, confirme qual PNG deu origem à figura no documento revisado. Aceite a matriz PDF correspondente somente depois de verificar os valores, as classes, os sinais e as legendas. O nome do arquivo, isoladamente, é insuficiente. Edições manuais, revisões de ordem de categorias e observações locais podem diferenciar o caderno da saída automática.

Use a opção `vetor` para uma matriz de uma página. Use `foto` apenas para fotografia ou mosaico opaco em PNG RGB previamente revisado para divulgação. O utilitário conserva a largura e a altura em pixels. Ele procura uma configuração JPEG 4:4:4 com pelo menos 40 dB de PSNR e economia de ao menos 10% em relação ao arquivo de origem. Se o limiar não for atingido, mantenha a figura original fora do plano. Diagramas de linhas e textos devem ficar fora da compressão com perdas. Confira também o conteúdo visível e as coordenadas gravadas na própria fotografia. A remoção dos metadados não apaga texto impresso na imagem.

## Exemplo

O inventário abaixo identifica os objetos de imagem de cada página e os hashes dos fluxos originais.

```python
from hashlib import sha256
from pathlib import Path
import pikepdf

base = Path("edicao.pdf")
print(sha256(base.read_bytes()).hexdigest())
with pikepdf.open(base) as doc:
    for n, pg in enumerate(doc.pages, 1):
        for chave, obj in pg.Resources.get("/XObject", {}).items():
            if obj.get("/Subtype") == "/Image":
                print(n, chave, obj.Width, obj.Height, sha256(obj.read_raw_bytes()).hexdigest())
print(sha256(Path("figuras/vetoriais/serie.pdf").read_bytes()).hexdigest())
```

Preencha um arquivo local `plano.json`. A página física começa em 1. O caminho da fonte é relativo à pasta do plano. Neste exemplo substitua os três hashes e o identificador pelos valores efetivos.

```json
{
  "sha256": "HASH_DA_EDICAO",
  "trocas": [
    {
      "pagina": 8,
      "objeto": "/Image12",
      "sha256_fluxo": "HASH_DO_FLUXO",
      "tipo": "vetor",
      "fonte": "figuras/vetoriais/serie.pdf",
      "sha256_fonte": "HASH_DA_MATRIZ"
    }
  ]
}
```

```sh
python tests/v315/teste_pdf.py
python tools/v315/compor_figuras_pdf.py edicao.pdf plano.json edicao_vetorial.pdf
```

Cada chave deve ocorrer uma única vez como imagem direta na página. O utilitário recusa alvos repetidos, arquivos com camadas opcionais e matrizes sem desenho ou texto vetorial direto. Ele descarta recursos sem referência da matriz. Ainda é preciso revisar objetos ocultos, recortes e dados geográficos antes do uso. Os recursos compartilhados pelas outras páginas permanecem separados. O processo exige saída nova e verifica integridade, proporção e sintaxe. A composição não interpreta o mérito científico, não identifica gráficos automaticamente e não transfere comentários armazenados fora do PDF.

Confira a saída em dois leitores. Verifique margens, fontes incorporadas, vetores, cobertura das séries, textos alternativos, links, paginação e legibilidade em ampliação. Preserve o PDF de origem e seus comentários.

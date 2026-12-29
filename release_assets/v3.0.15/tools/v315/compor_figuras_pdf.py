"""Composição opcional dos gráficos Monitora em cópia de um PDF já diagramado.

Entradas locais confiáveis, com identificação explícita por página, XObject e SHA-256.
Uso: python compor_figuras_pdf.py edicao.pdf plano.json nova_edicao.pdf
Dependências: Python 3.11+, Pillow, pikepdf. Não altera o arquivo de entrada.
"""
import argparse
import hashlib
import io
import json
import math
from decimal import Decimal
from pathlib import Path

import pikepdf as pdf
from PIL import Image, ImageChops
from pikepdf import Name


def exigir(condicao, mensagem):
    if not condicao:
        raise ValueError(mensagem)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def conferir_arquivo(path, esperado):
    with Path(path).open("rb") as f:
        exigir(hashlib.file_digest(f, "sha256").hexdigest() == esperado,
               f"SHA-256 divergente em {path}")


def foto(rgb, limite, minimo_db=40.0):
    """Somente material de tom contínuo. Preserva dimensões e usa 4:4:4.

    Devolve None se não obtiver economia ou fidelidade suficientes. A medida
    compara os três canais dos pixels decodificados na resolução original.
    """
    exigir(rgb.mode == "RGB", "É preciso tratar transparência antes da compressão.")
    if limite < 100_000:
        return None
    for qualidade in (93, 96, 98):
        buf = io.BytesIO()
        rgb.save(buf, "JPEG", quality=qualidade, subsampling=0, optimize=True)
        data = buf.getvalue()
        if len(data) >= 0.90 * limite:
            continue
        with Image.open(io.BytesIO(data)) as copia:
            exigir(copia.size == rgb.size and not copia.getexif(), "JPEG inválido")
            hist = ImageChops.difference(rgb, copia).histogram()
        mse = sum((i % 256) ** 2 * n for i, n in enumerate(hist)) / (3 * rgb.width * rgb.height)
        psnr = 10 * math.log10(255**2 / max(1e-12, mse))
        if psnr >= minimo_db:
            return data, {"qualidade": qualidade, "psnr_db": round(psnr, 3),
                          "antes": limite, "depois": len(data)}
    return None


def objeto_jpeg(doc, rgb, data):
    obj = doc.make_stream(b"")
    obj.Type = Name.XObject
    obj.Subtype = Name.Image
    obj.Width, obj.Height = rgb.size
    obj.ColorSpace = Name.DeviceRGB
    obj.BitsPerComponent = 8
    obj.write(data, filter=Name.DCTDecode)
    return obj


def matriz(doc, path, largura, altura):
    """Transforma a página vetorial em recurso com coordenadas normalizadas.

    O operador Do da edição original conserva posição, recorte e ordem.
    As marcações do documento externo permanecem vinculadas à própria página.
    """
    with pdf.open(path) as src:
        exigir(len(src.pages) == 1, f"Matriz multipágina em {path}")
        src.remove_unreferenced_resources()
        page = src.pages[0]
        exigir(not page.obj.get("/Rotate", 0), "Matriz com rotação não suportada")
        form = page.as_form_xobject()
        exigir(form.get("/Matrix") is None, "Transformação prévia não suportada")
        if b"/MCID" in form.read_bytes():
            comandos = []
            for cmd in pdf.parse_content_stream(form):
                if str(cmd.operator) == "BDC" and "/MCID" in cmd.operands[1]:
                    params = cmd.operands[1]
                    del params["/MCID"]
                    args = [cmd.operands[0]]
                    if len(params):
                        args.append(params)
                    cmd = pdf.ContentStreamInstruction(args, pdf.Operator("BDC" if len(params) else "BMC"))
                comandos.append(cmd)
            form.write(pdf.unparse_content_stream(comandos))
        x, y, x1, y1 = map(Decimal, form.BBox)
        w, h = x1 - x, y1 - y
        exigir(w > 0 and h > 0 and abs(float(w / h) / (largura / altura) - 1) < .005,
               f"Proporção incompatível em {path}")
        form.Matrix = pdf.Array([1 / w, 0, 0, 1 / h, -x / w, -y / h])
        return doc.copy_foreign(form)


def compor(entrada, plano, saida):
    config = json.loads(plano.read_text(encoding="utf-8-sig"))
    conferir_arquivo(entrada, config["sha256"])
    exigir(not saida.exists(), "A saída já existe. Escolha um nome novo.")
    exigir(config["trocas"], "Plano sem substituições.")
    with pdf.open(entrada) as doc:
        exigir(not doc.is_encrypted, "Documento criptografado.")
        exigir("/AcroForm" not in doc.Root, "Verifique formulários e assinaturas antes de compor.")
        alvos = set()
        for item in config["trocas"]:
            num = item["pagina"]
            exigir(1 <= num <= len(doc.pages), "Página fora do documento.")
            pg = doc.pages[num - 1]
            chave = item["objeto"]
            exigir((num, chave) not in alvos, "O plano repete um alvo.")
            alvos.add((num, chave))
            n = sum(1 for args, op in pdf.parse_content_stream(pg)
                    if str(op) == "Do" and str(args[0]) == chave)
            exigir(n == 1, f"Esperada uma única ocorrência direta em {num} {chave}")
            antigo = pg.Resources.XObject[chave]
            exigir(antigo.Subtype == Name.Image and "/StructParent" not in antigo,
                   f"Recurso incompatível em {num} {chave}")
            exigir(digest(antigo.read_raw_bytes()) == item["sha256_fluxo"], "Objeto divergente.")
            arquivo = plano.parent / item["fonte"]
            conferir_arquivo(arquivo, item["sha256_fonte"])
            if item["tipo"] == "vetor":
                with pdf.open(arquivo) as src:
                    exigir(len(src.pages) == 1 and "/OCProperties" not in src.Root,
                           "Use uma só página revisada e sem camadas opcionais.")
                    exigir(any(str(op) in {"S", "s", "f", "f*", "B", "B*", "Tj", "TJ"}
                               for _, op in pdf.parse_content_stream(src.pages[0])),
                           "A matriz não contém traços ou texto vetorial direto.")
                novo = matriz(doc, arquivo, antigo.Width, antigo.Height)
            elif item["tipo"] == "foto":
                with Image.open(arquivo) as im:
                    exigir(im.mode == "RGB" and im.format == "PNG" and "transparency" not in im.info
                           and "/SMask" not in antigo and "/Mask" not in antigo,
                           "Esperado PNG RGB opaco, sem máscara na origem.")
                    exigir(abs((im.width / im.height) / (antigo.Width / antigo.Height) - 1) < .005,
                           "Proporção da fotografia divergente.")
                    resultado = foto(im, arquivo.stat().st_size)
                    if not resultado:
                        raise ValueError("Compressão sem vantagem. Preserve a fonte.")
                    novo = objeto_jpeg(doc, im, resultado[0])
            else:
                raise ValueError("Tipo de recurso não suportado.")
            # Dicionários de recursos podem ser compartilhados entre páginas.
            recursos = pdf.Dictionary(pg.Resources)
            objetos = pdf.Dictionary(recursos.XObject)
            objetos[chave] = novo
            recursos.XObject = objetos
            pg.obj.Resources = recursos
        buf = io.BytesIO()
        doc.save(buf, object_stream_mode=pdf.ObjectStreamMode.generate, fix_metadata_version=False)
        buf.seek(0)
        with pdf.open(buf) as prova:
            exigir(len(prova.pages) == len(doc.pages) and not prova.check_pdf_syntax(),
                   "A cópia produzida falhou na verificação estrutural.")
        with saida.open("xb") as fp:
            fp.write(buf.getvalue())


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for argumento in ("entrada", "plano", "saida"):
        parser.add_argument(argumento, type=Path)
    compor(**vars(parser.parse_args()))

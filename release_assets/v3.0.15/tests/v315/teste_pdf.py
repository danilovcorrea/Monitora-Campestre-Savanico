"""Teste local em arquivos sintéticos. Executar a partir da raiz do ZIP."""
from pathlib import Path
import hashlib
import json
import runpy
import tempfile
import pikepdf as pk
from PIL import Image

base = Path(__file__).resolve().parents[2]
tool = runpy.run_path(str(base / "tools/v315/compor_figuras_pdf.py"))


def sha(data):
    return hashlib.sha256(data).hexdigest()


def recusa(fn, erro):
    try:
        fn()
    except erro:
        return
    raise AssertionError("A operação não foi bloqueada")


with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    pdf = root / "base.pdf"
    plan = root / "plano.json"
    out = root / "saida.pdf"
    art = root / "vetor.pdf"
    dec = root / "imagem.png"
    with pk.new() as doc:
        p = doc.add_blank_page(page_size=(72, 72))
        p.obj.Contents = doc.make_stream(b"0 0 1 rg 1 1 68 68 re f")
        doc.save(art)
    img = Image.new("RGB", (512, 512), (23, 80, 64))
    img.save(dec, compress_level=0)
    with pk.new() as doc:
        st = doc.make_stream(img.tobytes())
        st.Type, st.Subtype = pk.Name.XObject, pk.Name.Image
        st.ColorSpace = pk.Name.DeviceRGB
        st.Width, st.Height, st.BitsPerComponent = 512, 512, 8
        resources = doc.make_indirect(pk.Dictionary(XObject=pk.Dictionary(Figura=st)))
        for i in range(3):
            p = doc.add_blank_page(page_size=(72, 72))
            p.obj.Resources = resources
            p.obj.Contents = doc.make_stream(b"q 72 0 0 72 0 0 cm /Figura Do Q")
        doc.save(pdf)
    with pk.open(pdf) as doc:
        stream = sha(doc.pages[0].Resources.XObject.Figura.read_raw_bytes())
    src = sha(pdf.read_bytes())
    cfg = {"sha256": src, "trocas": [
        {"pagina": i, "objeto": "/Figura", "sha256_fluxo": stream,
         "tipo": kind, "fonte": f.name, "sha256_fonte": sha(f.read_bytes())}
        for i, kind, f in [(1, "vetor", art), (2, "foto", dec)]]}

    def gerar():
        plan.write_text(json.dumps(cfg), encoding="utf-8")
        tool["compor"](pdf, plan, out)

    cfg["sha256"] = "invalido"
    recusa(gerar, ValueError)
    cfg["sha256"] = src
    cfg["trocas"][0]["pagina"] = 9
    recusa(gerar, ValueError)
    cfg["trocas"][0]["pagina"] = 1
    cfg["trocas"].append(dict(cfg["trocas"][1]))
    recusa(gerar, ValueError)
    cfg["trocas"].pop()
    cfg["trocas"][0]["objeto"] = "/Ausente"
    recusa(gerar, ValueError)
    cfg["trocas"][0]["objeto"] = "/Figura"
    assert not out.exists()
    gerar()
    recusa(gerar, ValueError)
    assert sha(pdf.read_bytes()) == src
    with pk.open(out) as doc:
        a, b, c = [p.Resources.XObject.Figura for p in doc.pages]
        assert a.Subtype == pk.Name.Form and b.Filter == pk.Name.DCTDecode
        assert c.Subtype == pk.Name.Image and c.read_bytes() == img.tobytes()
        assert not doc.check_pdf_syntax()
print("Composição, isolamento de recursos, compressão e bloqueios de integridade aprovados.")

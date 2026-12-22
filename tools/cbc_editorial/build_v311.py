"""Gera a candidata v3.0.11 a partir do autônomo publicado na v3.0.10."""
import argparse
import base64
from hashlib import sha256
import json
import lzma
from pathlib import Path
import re
import subprocess
import tempfile
import textwrap

from apresentacao import replace_once
from build import MODULE_START, PAYLOAD, ROOT
import v311_layout
import v311_complemento
import v311_narrativa
import v311_uuid
import v311_flexao
import v311_tabela_achados
import v311_nota_ne

BASE = ROOT / "monitora_campsav_alvo_global_v3.0.10.R"
BASE_SHA = "1fd386ff440f5662bea06dd4f15e3f1fd4853492c3b0d1fab11156504d495b7b"
ARTIFACT = ROOT / "monitora_campsav_alvo_global_v3.0.11.R"
BUILD = "v3.0.11-20261221-r05"


def extract_module(text):
    if text.count(MODULE_START) != 1:
        raise ValueError("Módulo de relatórios ausente ou ambíguo.")
    begin = text.index(MODULE_START) + len(MODULE_START)
    payload = PAYLOAD.match(text, begin)
    if payload is None:
        raise ValueError("Codificação do módulo de relatórios não reconhecida.")
    packed = "".join(re.findall(r'"([A-Za-z0-9+/=]+)"', payload.group()))
    return begin, payload.end(), lzma.decompress(base64.b64decode(packed, validate=True)).decode("utf-8")


def candidate(build=BUILD):
    raw = BASE.read_bytes()
    if sha256(raw).hexdigest() != BASE_SHA:
        raise ValueError("A base v3.0.10 diverge do SHA público homologado.")
    text = raw.decode("utf-8")
    # Modificações de exposição têm escopo próprio, e a lógica de UUIDs reside
    # no autônomo. As transformações usam âncoras verificadas na versão-base.
    begin, end, module = extract_module(text)
    edited = v311_complemento.apply(v311_layout.apply_module(v311_narrativa.apply(module)))
    edited = v311_tabela_achados.apply(v311_flexao.apply(edited))
    edited = v311_nota_ne.apply(edited)
    encoded = base64.b64encode(lzma.compress(edited.encode("utf-8"), preset=9)).decode("ascii")
    payload = ",\n".join(f'"{part}"' for part in textwrap.wrap(encoded, 12000)) + "\n"
    result = text[:begin] + payload + text[end:]
    result = v311_uuid.apply(v311_layout.apply_script(result))
    for old, new in (
        ("# Versão 3.0.10 —", "# Versão 3.0.11 —"),
        ('MONITORA_SCRIPT_VERSAO <- "3.0.10"', 'MONITORA_SCRIPT_VERSAO <- "3.0.11"'),
        ('MONITORA_SCRIPT_BUILD_ID <- "v3.0.10-20261209-r01"', f'MONITORA_SCRIPT_BUILD_ID <- "{build}"'),
    ):
        result = replace_once(result, old, new)
    result = result.encode("utf-8")
    size_crlf = len(result) + result.count(b"\n")
    if max(len(result), size_crlf) >= 5_000_000:
        raise ValueError(f"Tamanho em LF/CRLF excede limite de 5 MB: {len(result)} / {size_crlf}.")
    with tempfile.TemporaryDirectory(prefix="v311_parse_") as temp:
        script = Path(temp) / "autonomo.R"
        module_file = Path(temp) / "modulo.R"
        script.write_bytes(result)
        module_file.write_text(edited, encoding="utf-8")
        subprocess.run(
            ["Rscript", "--vanilla", "-e",
             'a <- commandArgs(TRUE); p <- parse(a[1], encoding="UTF-8"); '
             'stopifnot(length(p) == 1L, identical(p[[1]][[1]], quote(base::evalq))); '
             'invisible(parse(a[2], encoding="UTF-8"))',
             str(script), str(module_file)], check=True)
    return result, size_crlf


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=ARTIFACT)
    parser.add_argument("--check", action="store_true", help="Confere reprodução sem gravar.")
    parser.add_argument("--build", default=BUILD)
    args = parser.parse_args()
    result, size_crlf = candidate(args.build)
    if args.check:
        if args.output.read_bytes() != result:
            raise ValueError("O arquivo indicado difere da reconstrução.")
    else:
        with tempfile.TemporaryDirectory(prefix=".v311_build_", dir=args.output.parent) as temp:
            pending = Path(temp) / args.output.name
            pending.write_bytes(result)
            pending.replace(args.output)
    print(json.dumps({
        "build": args.build, "base_sha256": BASE_SHA,
        "candidato_sha256": sha256(result).hexdigest(),
        "bytes_lf": len(result), "bytes_crlf": size_crlf,
    }))


if __name__ == "__main__":
    main()

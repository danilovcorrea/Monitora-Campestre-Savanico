"""Gera o autônomo v3.0.9 a partir da v3.0.8 pública conferida."""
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

import apresentacao
import indice_word
import linha_base
import narrativa
import renomeacao_ua


ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / "monitora_campsav_alvo_global_v3.0.8.R"
BASE_SHA = "0dcbacc8841d9fd58e5b9fcd3c500589bc6f14ce2f2b0d31c3b3d1eeaf820ca1"
ARTIFACT = ROOT / "monitora_campsav_alvo_global_v3.0.9.R"
PUBLIC_BUILD = "v3.0.8-20261113-r01"
BUILD = "v3.0.9-20261209-r04"
MODULE_START = "eval(parse(text=rawToChar(memDecompress(jsonlite::base64_dec(paste0(\n"
PAYLOAD = re.compile(r'(?:"[A-Za-z0-9+/=]+",?\n)+')


def candidate():
    raw = BASE.read_bytes()
    if sha256(raw).hexdigest() != BASE_SHA:
        raise ValueError("O autônomo de referência diverge do SHA público v3.0.8.")
    text = raw.decode("utf-8")
    if text.count(MODULE_START) != 1:
        raise ValueError("Módulo de relatórios ausente ou ambíguo.")
    begin = text.index(MODULE_START) + len(MODULE_START)
    payload = PAYLOAD.match(text, begin)
    if not payload:
        raise ValueError("Codificação do módulo de relatórios não reconhecida.")
    packed = "".join(re.findall(r'"([^"]+)"', payload.group()))
    original = lzma.decompress(base64.b64decode(packed, validate=True)).decode("utf-8")
    edited = indice_word.apply_module(apresentacao.apply(narrativa.apply(original)))
    encoded = base64.b64encode(lzma.compress(edited.encode("utf-8"), preset=9)).decode("ascii")
    block = ",\n".join(f'"{part}"' for part in textwrap.wrap(encoded, 12000)) + "\n"
    result = indice_word.apply_script(linha_base.apply(text[:begin] + block + text[payload.end():]))
    for old, new in (
        ("# Versão 3.0.8 —", "# Versão 3.0.9 —"),
        ('MONITORA_SCRIPT_VERSAO <- "3.0.8"', 'MONITORA_SCRIPT_VERSAO <- "3.0.9"'),
        (f'MONITORA_SCRIPT_BUILD_ID <- "{PUBLIC_BUILD}"', f'MONITORA_SCRIPT_BUILD_ID <- "{BUILD}"'),
    ):
        result = apresentacao.replace_once(result, old, new)
    result, lineage_module = renomeacao_ua.apply(result)
    result = result.encode("utf-8")
    size_crlf = len(result) + result.count(b"\n")
    if max(len(result), size_crlf) >= 5_000_000:
        raise ValueError(f"Tamanho acima do limite estrito em LF/CRLF: {len(result)} / {size_crlf}.")
    # A análise sintática cobre o autônomo e os dois módulos embarcados.
    with tempfile.TemporaryDirectory(prefix="monitora_cbc_parse_") as temp:
        directory = Path(temp)
        script = directory / "autonomo.R"
        module = directory / "modulo.R"
        lineage = directory / "linhagem.R"
        script.write_bytes(result)
        module.write_bytes(edited.encode("utf-8"))
        lineage.write_bytes(lineage_module.encode("utf-8"))
        subprocess.run(["Rscript", "--vanilla", "-e",
                        'a <- commandArgs(TRUE); p <- parse(a[1], encoding="UTF-8"); '
                        'stopifnot(length(p) == 1L, identical(p[[1]][[1]], quote(base::evalq))); '
                        'invisible(parse(a[2], encoding="UTF-8")); invisible(parse(a[3], encoding="UTF-8"))',
                        str(script), str(module), str(lineage)], check=True)
    return result, size_crlf


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=ARTIFACT)
    parser.add_argument("--check", action="store_true", help="Confronta a reprodução com o arquivo produzido.")
    args = parser.parse_args()
    result, size_crlf = candidate()
    if args.check:
        if args.output.read_bytes() != result:
            raise ValueError("O arquivo indicado difere da recompilação.")
    else:
        with tempfile.TemporaryDirectory(prefix=".cbc_build_", dir=args.output.parent) as temp:
            pending = Path(temp) / args.output.name
            pending.write_bytes(result)
            pending.replace(args.output)
    print(json.dumps({
        "build": BUILD,
        "baseline_sha256": BASE_SHA,
        "candidato_sha256": sha256(result).hexdigest(),
        "bytes_lf": len(result),
        "bytes_crlf": size_crlf,
    }))


if __name__ == "__main__":
    main()

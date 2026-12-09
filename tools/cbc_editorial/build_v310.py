"""Gera a v3.0.10 a partir do autônomo publicado na v3.0.9."""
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


BASE = ROOT / "monitora_campsav_alvo_global_v3.0.9.R"
BASE_SHA = "432ffa1436a469a7ced0644a3751f00d14de1c62e485057341f824418cdf2071"
ARTIFACT = ROOT / "monitora_campsav_alvo_global_v3.0.10.R"
BUILD = "v3.0.10-20261209-r01"


def correct_calendar(module):
    init = (
        'status="NE",motivo=dg$motivo,metodo="Modelo por coleta, efeitos fixos de UA e ano, '
        'peso igual por UA/ano; associação descritiva")'
    )
    return replace_once(
        module, init,
        init[:-1] + ",\n    UAs_contraste_dentro_ano=NA_integer_,graus_liberdade=NA_integer_)",
    )


def candidate():
    raw = BASE.read_bytes()
    if sha256(raw).hexdigest() != BASE_SHA:
        raise ValueError("O autônomo de referência diverge do SHA público v3.0.9.")
    text = raw.decode("utf-8")
    if text.count(MODULE_START) != 1:
        raise ValueError("Módulo de relatórios ausente ou ambíguo.")
    start = text.index(MODULE_START) + len(MODULE_START)
    payload = PAYLOAD.match(text, start)
    if payload is None:
        raise ValueError("Codificação do módulo de relatórios não reconhecida.")
    packed = "".join(re.findall(r'"([A-Za-z0-9+/=]+)"', payload.group()))
    module = lzma.decompress(base64.b64decode(packed, validate=True)).decode("utf-8")
    corrected = correct_calendar(module)
    encoded = base64.b64encode(lzma.compress(corrected.encode("utf-8"), preset=9)).decode("ascii")
    block = ",\n".join(f'"{part}"' for part in textwrap.wrap(encoded, 12000)) + "\n"
    result = text[:start] + block + text[payload.end():]
    for old, new in (
        ("# Versão 3.0.9 —", "# Versão 3.0.10 —"),
        ('MONITORA_SCRIPT_VERSAO <- "3.0.9"', 'MONITORA_SCRIPT_VERSAO <- "3.0.10"'),
        ('MONITORA_SCRIPT_BUILD_ID <- "v3.0.9-20261209-r04"', f'MONITORA_SCRIPT_BUILD_ID <- "{BUILD}"'),
    ):
        result = replace_once(result, old, new)
    result = result.encode("utf-8")
    size_crlf = len(result) + result.count(b"\n")
    if max(len(result), size_crlf) >= 5_000_000:
        raise ValueError(f"Tamanho acima do limite estrito em LF/CRLF: {len(result)} / {size_crlf}.")
    with tempfile.TemporaryDirectory(prefix="monitora_v310_parse_") as temp:
        script = Path(temp) / "autonomo.R"
        module = Path(temp) / "modulo.R"
        script.write_bytes(result)
        module.write_bytes(corrected.encode("utf-8"))
        subprocess.run(
            ["Rscript", "--vanilla", "-e",
             'a <- commandArgs(TRUE); p <- parse(a[1], encoding="UTF-8"); '
             'stopifnot(length(p) == 1L, identical(p[[1]][[1]], quote(base::evalq))); '
             'invisible(parse(a[2], encoding="UTF-8"))',
             str(script), str(module)],
            check=True,
        )
    return result, size_crlf


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=ARTIFACT)
    parser.add_argument("--check", action="store_true", help="Confere o arquivo indicado sem gravá-lo.")
    args = parser.parse_args()
    result, size_crlf = candidate()
    if args.check:
        if args.output.read_bytes() != result:
            raise ValueError("O arquivo indicado difere da recompilação.")
    else:
        with tempfile.TemporaryDirectory(prefix=".v310_build_", dir=args.output.parent) as temp:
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

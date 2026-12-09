"""Integra a comprovação de renomeação cadastral no módulo de linhagem."""
import base64
import lzma
from pathlib import Path
import re
import textwrap

from apresentacao import replace_once


MODULE_MARKER = "# MONITORA_V307_MODULO_EMBUTIDO\n"
PAYLOAD = re.compile(r'(?:"[A-Za-z0-9+/=]+",?\n)+')


def apply(script):
    """Retorna o autônomo e o módulo de linhagem editado para análise sintática."""
    if script.count(MODULE_MARKER) != 1:
        raise ValueError("Módulo de linhagem ausente ou ambíguo.")
    marker_end = script.index(MODULE_MARKER) + len(MODULE_MARKER)
    begin = script.index("\n", marker_end) + 1
    payload = PAYLOAD.match(script, begin)
    if payload is None:
        raise ValueError("Codificação do módulo de linhagem não reconhecida.")
    packed = "".join(re.findall(r'"([^"]+)"', payload.group()))
    module = lzma.decompress(base64.b64decode(packed, validate=True)).decode("utf-8")

    proof = """  resumo_ua <- monitora_v309_justificativas_resumo_ua(data.table::as.data.table(registros))
  base$resumo_ua_original <- if (length(ancestrais)) anterior$resumo_ua_original else resumo_ua
  base$uas_renomeadas <- monitora_v309_justificativas_renomeacoes_ua(base$resumo_ua_original, resumo_ua)
"""
    anchor = '  assign("MONITORA_V307_JUSTIFICATIVAS_BASE", base, envir = environment(monitora_v307_justificativas_registrar_base))'
    module = replace_once(module, anchor, proof + anchor)
    module = replace_once(
        module,
        'monitora_v307_justificativas_juntar(list(aliases, attr(historico, "monitora_v307_aliases"), monitora_v307_justificativas_aliases(oc)), aliases = TRUE)',
        'monitora_v309_justificativas_aliases_contextuais(oc, historico, aliases)',
    )
    module = replace_once(
        module,
        'monitora_v307_justificativas_juntar(list(attr(h, "monitora_v307_aliases"), attr(eventos_sessao, "monitora_v307_aliases"), attr(eventos_encerrados_sessao, "monitora_v307_aliases"), monitora_v307_justificativas_aliases(ocorrencias_atuais)), aliases = TRUE)',
        'monitora_v309_justificativas_aliases_contextuais(ocorrencias_atuais, hist,\n'
        '    monitora_v307_justificativas_juntar(list(attr(h, "monitora_v307_aliases"),\n'
        '      attr(eventos_sessao, "monitora_v307_aliases"),\n'
        '      attr(eventos_encerrados_sessao, "monitora_v307_aliases")), aliases = TRUE))',
    )
    module = replace_once(
        module,
        'aa <- monitora_v307_justificativas_juntar(list(attr(eventos_sessao, "monitora_v307_aliases"), attr(novo_lote, "monitora_v307_aliases"), monitora_v307_justificativas_aliases(ocorrencias_atuais)), aliases = TRUE)',
        'h <- monitora_v307_justificativas_ler_historico()\n'
        '    aa <- monitora_v309_justificativas_aliases_contextuais(ocorrencias_atuais, h,\n'
        '      monitora_v307_justificativas_juntar(list(attr(eventos_sessao, "monitora_v307_aliases"),\n'
        '        attr(novo_lote, "monitora_v307_aliases")), aliases = TRUE))',
    )
    module = replace_once(
        module,
        'v <- monitora_v307_justificativas_preflight(candidato, ocorrencias_atuais)',
        'v <- monitora_v307_justificativas_preflight(candidato, ocorrencias_atuais, h)',
    )
    source = Path(__file__).with_name("renomeacao_ua.R").read_text(encoding="utf-8-sig")
    module += "\n" + source.rstrip() + "\n"
    payload_new = base64.b64encode(lzma.compress(module.encode("utf-8"), preset=9)).decode("ascii")
    block = ",\n".join(f'"{part}"' for part in textwrap.wrap(payload_new, 12000)) + "\n"
    script = script[:begin] + block + script[payload.end():]
    script = replace_once(
        script,
        '  validacao <- monitora_pendencias_justificativas_validar_sessao(evento, oc)\n'
        '  if (!isTRUE(validacao$ok)) return(validacao)\n'
        '  attr(validacao$dados,"monitora_v307_aliases") <- monitora_v307_justificativas_aliases(oc)',
        '  h <- monitora_v307_justificativas_ler_historico()\n'
        '  validacao <- monitora_v307_justificativas_preflight(evento, oc, h)\n'
        '  if (!isTRUE(validacao$ok)) return(validacao)\n'
        '  aliases <- monitora_v309_justificativas_aliases_contextuais(oc, h)\n'
        '  ids <- monitora_v307_justificativas_identidade(oc)$ocorrencia_id\n'
        '  attr(validacao$dados,"monitora_v307_aliases") <- aliases[ocorrencia_id_canonico %in% ids]',
    )
    return script, module

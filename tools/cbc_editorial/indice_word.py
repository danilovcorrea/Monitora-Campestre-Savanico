"""Ajusta o índice Word depois da última etapa que altera o layout."""
import json
from pathlib import Path

from apresentacao import replace_once

FILES = Path(__file__).resolve().parent


def apply_module(module):
    inicio = module.index("\n  if(.Platform$OS.type=='windows') {\n    ps<-tempfile(fileext='.ps1')")
    fim = module.index("\n  invisible(resultado)\n}", inicio)
    module = module[:inicio] + module[fim:]
    inicio = module.index("\nmonitora_v305_docx_capa_base <-")
    fim = module.index("\n\nmonitora_v305_figura_trajetoria <-", inicio)
    helper = (FILES / "indice_word.R").read_text(encoding="utf-8")
    ps = (FILES / "indice_word.ps1").read_text(encoding="ascii")
    helper = replace_once(helper, "MONITORA_INDICE_POWERSHELL", json.dumps(ps))
    alias = "monitora_v305_docx_capa_base <- monitora_relatorios_analiticos_docx_adequar_capa\n"
    return module[:inicio] + "\n" + alias + helper + module[fim:]


def apply_script(script):
    ultima_formatacao = "      monitora_v307_docx_estilo_aplicar(docx_candidato)\n"
    chamada = (
        '      monitora_cbc_docx_indice_final(docx_candidato, '
        'file.path(dir_relatorio, paste0("auditoria_capa_docx_", versao_editorial_id, ".csv")))\n'
    )
    return replace_once(script, ultima_formatacao, ultima_formatacao + chamada)

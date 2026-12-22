"""Torna explícita a definição condicional de NE nas notas de elementos."""
from apresentacao import replace_once


def apply(module: str) -> str:
    return replace_once(
        module,
        '          defs<-paste(paste0(unname(siglas[novas])," (",novas,")"),collapse="; ")',
        '''          defs <- paste0(unname(siglas[novas])," (",novas,")")
          defs[novas == "NE"] <- "NE identifica os resultados não estimáveis sob os critérios desta análise, quando indicado"
          defs <- paste(defs,collapse="; ")''',
    )

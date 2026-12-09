"""Aplica ao autônomo a elegibilidade por UA para a linha de base da r04."""

from apresentacao import replace_once


def apply(script_text: str) -> str:
    """Mantenha os estimadores e restrinja os pares ao histórico da mesma UC e UA."""
    changes = (
        (
            "is.na(MONITORA_STAT_BASELINE_MIN_ANOS) || MONITORA_STAT_BASELINE_MIN_ANOS < 1L",
            "is.na(MONITORA_STAT_BASELINE_MIN_ANOS) || MONITORA_STAT_BASELINE_MIN_ANOS < 2L",
        ),
        (
            """        n_anos_linha_base_UA = uniqueN(ANO)
      ), by = .(UC, UA)]""",
            """        n_anos_linha_base_UA = uniqueN(ANO)
      ), by = .(UC, UA)][n_anos_linha_base_UA >= MONITORA_STAT_BASELINE_MIN_ANOS]""",
        ),
        (
            '      base <- wide[ANO < y2, lapply(.SD, mean, na.rm = TRUE), by = .(UC, UA), .SDcols = cats_presentes]',
            """      elegiveis <- wide[ANO < y2, .(n_anos_elegiveis = uniqueN(ANO)), by = .(UC, UA)]
      elegiveis <- elegiveis[n_anos_elegiveis >= MONITORA_STAT_BASELINE_MIN_ANOS, .(UC, UA)]
      base <- wide[ANO < y2, lapply(.SD, mean, na.rm = TRUE), by = .(UC, UA), .SDcols = cats_presentes]
      base <- base[elegiveis, on = .(UC, UA), nomatch = 0L]""",
        ),
        (
            'MONITORA_STAT_BASELINE_MIN_ANOS, " anos de linha de base")',
            'MONITORA_STAT_BASELINE_MIN_ANOS, " anos anteriores elegíveis por UA")',
        ),
        (
            'MONITORA_STAT_BASELINE_MIN_ANOS, " anos de linha de base para composição")',
            'MONITORA_STAT_BASELINE_MIN_ANOS, " anos anteriores elegíveis por UA para composição")',
        ),
        (
            '    "da mesma UC/UA, exigindo pelo menos ", MONITORA_STAT_BASELINE_MIN_ANOS, " anos de referência e ",',
            '    "da mesma UC e UA, com pelo menos ", MONITORA_STAT_BASELINE_MIN_ANOS, " anos anteriores elegíveis por UA e ",',
        ),
    )
    for old, new in changes:
        script_text = replace_once(script_text, old, new)

    # Em chamadas diretas, observações inválidas não podem completar uma campanha.
    for name in (
        "monitora_stat_comparar_linha_base",
        "monitora_stat_comparar_composicao_linha_base",
    ):
        start_marker = f"\n{name} <- function("
        if script_text.count(start_marker) != 1:
            raise ValueError(f"Definição ausente ou ambígua: {name}.")
        start = script_text.index(start_marker)
        end = script_text.index("\n}\n", start) + 3
        before = script_text[start:end]
        after = replace_once(
            before,
            "  long_dt <- data.table::as.data.table(long_dt)\n",
            """  long_dt <- data.table::as.data.table(long_dt)[
    is.finite(valor) & !is.na(ANO) & !is.na(UC) & nzchar(UC) & !is.na(UA) & nzchar(UA)
  ]
""",
        )
        script_text = replace_once(script_text, before, after)
    return script_text

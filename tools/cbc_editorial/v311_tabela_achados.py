"""Rótulos da tabela de achados temporais, sem alterar suas células de dados."""
from apresentacao import replace_once


def apply(module: str) -> str:
    """Ajustar apenas o quadro achados-temporais e sua nota de leitura."""
    old_fields = '''    `Nº de UAs pareadas` = n_UA_pareadas,
    `Diferença (p.p.)` = monitora_relatorios_analiticos_fmt_num(diferenca_pp, 1L),
    `IC95% (p.p.)` = paste0(
      monitora_relatorios_analiticos_fmt_num(ci95_lower_pp, 1L),
      " a ",
      monitora_relatorios_analiticos_fmt_num(ci95_upper_pp, 1L)
    ),
    `Valor de p ajustado` = monitora_relatorios_analiticos_fmt_p(p_ajustado_fdr),
    Interpretação = classe_mudanca_label,
    Consistência = consistencia'''
    new_fields = '''    n = n_UA_pareadas,
    `Efeito (p.p.)` = monitora_relatorios_analiticos_fmt_num(diferenca_pp, 1L),
    `IC95% (p.p.)` = paste0(
      monitora_relatorios_analiticos_fmt_num(ci95_lower_pp, 1L),
      " a ",
      monitora_relatorios_analiticos_fmt_num(ci95_upper_pp, 1L)
    ),
    q = monitora_relatorios_analiticos_fmt_p(p_ajustado_fdr),
    Classe = classe_mudanca_label,
    `Consist.` = consistencia'''
    inicio = "  tabela_achados <- function(n_max) {"
    fim = "  frase_achado_item <- function(r) {"
    if module.count(inicio) != 1 or module.count(fim) != 1:
        raise ValueError("Definição da tabela de achados temporais divergente.")
    a = module.index(inicio)
    b = module.index(fim, a)
    table = module[a:b]
    module = replace_once(module, table, replace_once(table, old_fields, new_fields))
    return replace_once(
        module,
        '    if (isTRUE(tem_serie_temporal)) monitora_relatorios_analiticos_kable(tabela_achados(10L), id="achados-temporais") else "",',
        '''    if (isTRUE(tem_serie_temporal)) {
      achados_documentais <- tabela_achados(10L)
      c(monitora_relatorios_analiticos_kable(achados_documentais, id="achados-temporais"),
        if (nrow(achados_documentais)) paste0(
          "Na [[tabela:achados-temporais]], n significa o número de unidades amostrais pareadas. ",
          "Efeito e intervalo de confiança de 95% são expressos em pontos percentuais. ",
          "q é o valor de p ajustado pelo procedimento de Benjamini–Hochberg (FDR-BH). ",
          "Classe corresponde à classificação estatística do contraste. ",
          "Consist. indica a consistência da evidência, considerando a linha de base acumulada e a ",
          "sensibilidade à composição do painel amostral quando avaliáveis."))
    } else "",''',
    )
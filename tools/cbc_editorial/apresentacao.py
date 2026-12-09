"""Aplicação das revisões de apresentação com âncoras verificadas no módulo v3.0.8."""
from pathlib import Path


def replace_once(text, old, new):
    occurrences = text.count(old)
    if occurrences != 1:
        raise ValueError(f"Âncora editorial {old[:100]!r}: {occurrences} ocorrências.")
    return text.replace(old, new, 1)


def apply(module):
    source = Path(__file__).with_name("apresentacao.R").read_text(encoding="utf-8")
    # O módulo resolve estas funções quando renderiza os relatórios, sem etapas externas.
    module = replace_once(
        module, "\nmonitora_v30_rotulo_mapa <- function(f) {",
        "\n" + source.rstrip() + "\n\nmonitora_v30_rotulo_mapa <- function(f) {"
    )
    old = ('paste0("Histórico cartográfico por UA sobre a base orbital disponível — ",'
           'monitora_v30_rotulo_mapa(f),". Círculo: histórico geral; triângulo: incêndio; '
           'quadrado: prescrita. Cores contam anos distintos, não eventos. Zero significa '
           'sem registro; cinza, modalidade indeterminada. Ano parcial na aquisição '
           'excluído dos totais; modalidades comparáveis a partir de 2020. '
           'A mesma UA pode ter ambas; não somar contagens.")')
    module = replace_once(module, old, "monitora_cbc_legenda_mapa_fogo(f)")
    module = replace_once(
        module,
        'monitora_relatorios_analiticos_kable(monitora_v30_rotulos_fogo(hip), id="fogo-hipoteses")',
        "monitora_cbc_hipoteses_fogo_documento(hip)",
    )

    begin = "  colunas_simbolos_plotados <- intersect("
    end = "  legenda_categorias_cobertura <- paste0("
    start = module.index(begin)
    stop = module.index(end, start)
    old = module[start:stop]
    module = replace_once(module, old, "")
    for name, plot_id in (("cobertura", "categorias_temporal"), ("proporcao", "categorias_proporcao")):
        begin = f"  legenda_categorias_{name} <- paste0("
        start = module.index(begin)
        stop = module.index("\n  )", start)
        old = module[start:stop]
        new = replace_once(
            old, "complemento_legenda_simbolos",
            f'monitora_cbc_legenda_simbolos(auditoria_simbolos_series, "{plot_id}")'
        )
        module = replace_once(module, old, new)

    module = replace_once(
        module,
        '    monitora_relatorios_analiticos_kable(tabela_continuidade, id="continuidade"),',
        '    if (!monitora_cbc_continuidade_resumir(anos, tabela_continuidade, esforco_max)) {\n'
        '      monitora_relatorios_analiticos_kable(tabela_continuidade, id="continuidade")\n'
        '    },',
    )
    module = replace_once(
        module,
        '    fig_det(\n'
        '    file.path("figuras", basename(arq_esforco)),\n'
        '    "Esforço amostral anual por formação vegetacional."\n'
        '    ),',
        '    if (isTRUE(tem_serie_temporal) || nrow(tabela_esforco_formacao) != 1L) {\n'
        '      fig_det(file.path("figuras", basename(arq_esforco)),\n'
        '        "Esforço amostral anual por formação vegetacional.")\n'
        '    },',
    )
    module = replace_once(module, "    c<-ler('continuidade_uas',c('classe_continuidade_label'));if(nrow(c)){a<-c[,.N,by=classe_continuidade_label];t<-c(t,paste0('Continuidade na série disponível: ',paste(paste0(a$N,' UAs — ',a$classe_continuidade_label),collapse='; '),'.'))}",
                          '    c <- ler("continuidade_uas", c("n_anos_amostrados", "primeiro_ano"))\n    if (nrow(c)) {\n      a <- monitora_cbc_tabela_continuidade(c, z$ANO)\n      t <- c(t, paste0("Continuidade na série disponível. ",\n        paste(paste0(a$UAs, " UAs — ", a[["Classe de continuidade"]]), collapse = ", "), "."))\n    }')
    return module

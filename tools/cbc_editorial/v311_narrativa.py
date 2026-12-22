"""Redação documental v3.0.11, aplicada ao módulo analítico da v3.0.10.

As alterações são de exposição: não redefinem a elegibilidade, os denominadores,
os pareamentos, os resultados estatísticos nem a estrutura dos produtos técnicos.
"""
from apresentacao import replace_once


def replace_block(module: str, start: str, end: str, replacement: str) -> str:
    if module.count(start) != 1 or module.count(end) != 1:
        raise ValueError(f"Âncoras de bloco narrativo divergentes: {start!r}, {end!r}.")
    begin = module.index(start)
    stop = module.index(end, begin)
    return replace_once(module, module[begin:stop], replacement.rstrip() + "\n")


def apply(module: str) -> str:
    """Aplique as regras gerais do parecer CBC, sem incorporar fatos locais."""
    module = replace_once(
        module,
        "monitora_v306_series <- function(p,g,metricas) {",
        _HELPERS.rstrip() + "\n\nmonitora_v306_series <- function(p,g,metricas) {",
    )
    for start, end, replacement in (
        ("monitora_v306_series <- function(p,g,metricas) {",
         "monitora_v306_classes <- function", _SERIES),
        ("monitora_v306_evidencias <- function(p,g=NULL) {",
         "monitora_v306_amplo <- function", _EVIDENCIAS),
        ("monitora_v306_epoca <- function(p) {",
         "monitora_cbc_v311_apresentacao <- function", _EPOCA),
    ):
        module = replace_block(module, start, end, replacement)

    for old, new in _REVISIONS:
        module = replace_once(module, old, new)
    for old, new, count in _REVISIONS_REPEATED:
        if module.count(old) != count:
            raise ValueError(f"Âncora narrativa repetida divergente: {old!r}.")
        module = module.replace(old, new)
    return module


_HELPERS = r'''
monitora_cbc_v311_apresentacao <- function(uc, contexto=NULL) {
  base <- paste0("Este caderno apresenta os resultados do monitoramento de plantas herbáceas e lenhosas, nativas e exóticas, na ", uc,
    ", no âmbito do Programa Monitora, Componente Campestre Savânico. O projeto de amostragem da unidade de conservação orienta a interpretação dos resultados e as perguntas de gestão.")
  if (is.null(contexto)) return(c("# Apresentação", "", base, ""))
  if (!is.list(contexto) || !identical(as.character(contexto$uc), as.character(uc)) ||
      !is.character(contexto$texto) || !length(contexto$texto) ||
      anyNA(contexto$texto) || any(!nzchar(trimws(contexto$texto))) ||
      !is.character(contexto$fonte) || !length(contexto$fonte) ||
      anyNA(contexto$fonte) || any(!nzchar(trimws(contexto$fonte)))) {
    stop("Apresentação local exige UC correspondente, parágrafos e fonte identificada.", call.=FALSE)
  }
  if (any(grepl("(^|\n)[[:space:]]*#{1,6}[[:space:]]", contexto$texto, perl=TRUE))) {
    stop("Apresentação local deve conter parágrafos, sem títulos de seção.", call.=FALSE)
  }
  c("# Apresentação", "", monitora_v306_par(contexto$texto),
    paste0("Fonte da contextualização local: ", paste(contexto$fonte, collapse="; "), "."), "")
}
monitora_cbc_v311_formacoes <- function(formacoes) {
  sort(unique(as.character(formacoes[!is.na(formacoes) & nzchar(as.character(formacoes))])))
}
monitora_cbc_v311_prefixo_formacao <- function(formacao, universo, separador=" — ") {
  if (length(monitora_cbc_v311_formacoes(universo)) <= 1L) "" else
    paste0(monitora_v306_form(formacao), separador)
}
monitora_cbc_v311_exoticas <- function(geral, formas, ano_recente) {
  cols <- c("ANO","form_veg","categoria","cobertura_percent")
  if (!all(cols %in% names(geral))) geral <- data.frame(ANO=integer(),
    form_veg=character(),categoria=character(),cobertura_percent=numeric())
  g <- as.data.frame(geral)[!is.na(geral$categoria) & geral$categoria == "exotica", , drop=FALSE]
  g$valor <- suppressWarnings(as.numeric(g$cobertura_percent))
  if(all(c("n","total_points") %in% names(g))) {
    numerador <- suppressWarnings(as.numeric(g$n))
    denominador <- suppressWarnings(as.numeric(g$total_points))
    raw <- 100*numerador/denominador
    recuperaveis <- is.finite(raw) & numerador>=0 & denominador>0
    g$valor[recuperaveis] <- raw[recuperaveis]
    g$valor[is.finite(denominador) & denominador<=0] <- NA_real_
  }
  if("n_UA" %in% names(g)) {
    n_ua <- suppressWarnings(as.numeric(g$n_UA))
    g$valor[is.finite(n_ua) & n_ua<=0] <- NA_real_
  }
  g$ano <- suppressWarnings(as.integer(as.character(g$ANO)))
  valido <- g[is.finite(g$valor) & is.finite(g$ano) &
    !is.na(g$form_veg) & nzchar(as.character(g$form_veg)), , drop=FALSE]
  positivas <- if ("cobertura_percent" %in% names(formas)) {
    any(suppressWarnings(as.numeric(formas$cobertura_percent)) > 0, na.rm=TRUE)
  } else FALSE
  if (!nrow(valido)) return(
    if (positivas) "Há registros positivos de formas de vida exóticas. A cobertura geral do indicador não está disponível para caracterizar todos os recortes."
    else "Não há cobertura geral avaliável de plantas exóticas nos dados disponíveis para esta síntese. A ausência de informação não permite afirmar zero observado."
  )
  positivas_geral <- valido[valido$valor > 0, , drop=FALSE]
  combos <- function(d) paste(vapply(monitora_cbc_v311_formacoes(d$form_veg), function(f) {
    paste0(monitora_v306_form(f), " (", paste(sort(unique(d$ano[d$form_veg == f])), collapse=", "), ")")
  }, character(1L)), collapse="; ")
  zeros <- valido[valido$valor == 0, , drop=FALSE]
  out <- character()
  if (nrow(positivas_geral)) out <- c(out,
    paste0("Foram observados contatos com plantas exóticas nos recortes de ", combos(positivas_geral), "."))
  if (!nrow(positivas_geral) && positivas) out <- c(out,
    "Há registros positivos no detalhamento das formas de vida exóticas. A interpretação deve considerar a disponibilidade da cobertura geral e do detalhamento.")
  if (nrow(zeros)) out <- c(out,
    paste0("A cobertura geral de exóticas foi zero nos recortes avaliáveis de ", combos(zeros),
      ". Zero de cobertura descreve os registros amostrais; a proporção entre formas exóticas não é definida quando o denominador de registros do grupo é zero."))
  recentes <- valido[valido$ano == ano_recente, , drop=FALSE]
  if (!nrow(recentes)) out <- c(out, "Não há cobertura geral de exóticas avaliável no ano mais recente da série.")
  c(out, "A ausência de contatos registrados não comprova ausência de plantas exóticas fora das UAs, em recortes sem dados ou quando a identificação em campo é incompleta.")
}

monitora_cbc_v311_fogo_fonte_vazia <- function(fonte, poligonos) {
  # O objeto fonte provém de snapshot cujo manifesto e cuja cobertura anual
  # já foram conferidos em monitora_fogo_ler_snapshot.
  colunas <- c("ano","n_registros","n_modalidade_ausente","n_data_ausente",
    "n_anomalia_data","n_conflito_modalidade")
  if (poligonos != 0L || !nrow(fonte) || !all(colunas %in% names(fonte))) return(FALSE)
  anos <- sort(as.integer(fonte$ano))
  if (anyNA(anos) || anyDuplicated(anos) || !identical(anos, seq.int(min(anos),max(anos)))) return(FALSE)
  all(vapply(colunas[-1L], function(k) {
    all(is.finite(fonte[[k]]) & fonte[[k]] == 0)
  }, logical(1L)))
}

'''


_SERIES = r'''
monitora_v306_series <- function(p,g,metricas) {
  d <- monitora_v306_dados(p,'series_anuais_relatorios_por_ua',
    c('grupo_grafico','tipo_metrica','form_veg','ANO','categoria','categoria_label','media_percent','n_UA'))
  num <- monitora_v306_num
  if(!nrow(d)) return("Não há médias disponíveis para esta síntese; os produtos técnicos documentam sua disponibilidade.")
  d <- d[grupo_grafico==g & tipo_metrica %in% metricas &
    is.finite(media_percent) & is.finite(ANO) & !is.na(form_veg) & nzchar(form_veg)]
  if(!nrow(d)) return("Não há médias disponíveis para esta síntese; os produtos técnicos documentam sua disponibilidade.")
  temporal <- any(d[,.(n_anos=data.table::uniqueN(ANO)),by=.(form_veg,tipo_metrica,categoria)]$n_anos>1L)
  formacoes <- monitora_cbc_v311_formacoes(d$form_veg)
  out <- c("**Resultados descritivos.**",
    if(length(formacoes)==1L) paste0("Formação avaliada neste recorte: ",monitora_v306_form(formacoes),"."), if(temporal)
    "A síntese destaca até dois componentes por métrica e recorte, priorizando as maiores diferenças absolutas entre as médias inicial e final disponíveis. As médias podem representar conjuntos distintos de UAs." else
    "A síntese destaca até dois componentes com maiores médias observadas por métrica e recorte. Os valores descrevem o estado das UAs amostradas.")
  for(m in metricas) {
    q <- data.table::copy(d[tipo_metrica==m])
    if(!nrow(q)) next
    q[,rot:=monitora_relatorios_analiticos_rotulo_categoria(categoria,categoria_label)]
    ordem <- q[,.(v=max(media_percent)),by=rot][order(-v)]
    q <- q[rot%in%head(ordem$rot,8L)]
    for(f in monitora_cbc_v311_formacoes(q$form_veg)) {
      a <- q[form_veg==f]
      data.table::setorder(a,rot,ANO)
      z <- a[,.(ini=ANO[1L],fim=tail(ANO,1L),v1=media_percent[1L],
        v2=tail(media_percent,1L),n1=n_UA[1L],n2=tail(n_UA,1L)),by=rot]
      z[,delta:=v2-v1]
      z <- if(all(z$ini==z$fim)) z[order(-v1,rot)] else z[order(-abs(delta),rot)]
      z <- head(z,2L)
      nome_metrica <- if(m=="cobertura") "Cobertura vegetal" else "Proporção relativa"
      # Identifica o estrato uma vez por grupo, inclusive quando um indicador
      # de uma UC com duas formações possui somente uma formação avaliável.
      out <- c(out, paste0("**",nome_metrica,
        if(length(formacoes)>1L) paste0(" — ",monitora_v306_form(f)), ".**"))
      for(i in seq_len(nrow(z))) {
        b <- z[i]
        txt <- if(b$ini==b$fim) paste0(b$rot,": ",num(b$v1),"% em ",b$ini,
          " (",b$n1," UAs, único ano com média disponível para o componente)") else
          paste0(b$rot,": ",num(b$v1),"% em ",b$ini," (",b$n1," UAs) para ",num(b$v2),
            "% em ",b$fim," (",b$n2," UAs), diferença descritiva de ",num(b$delta)," p.p.")
        out <- c(out,paste0("- ",txt,"."))
      }
      lac <- monitora_v306_lacunas(a$ANO)
      if(data.table::uniqueN(a$ANO)>1L && nzchar(lac)) out <- c(out,lac)
    }
  }
  if(temporal) c(out,"As diferenças entre médias não constituem necessariamente um contraste pareado ou uma trajetória monotônica. A interpretação temporal usa os resultados pareados e, quando disponível, a referência acumulada, com períodos e populações próprios.") else
    c(out,if(data.table::uniqueN(d$ANO)==1L) "Uma única campanha avaliável não permite caracterizar mudança temporal." else "Os recortes avaliáveis possuem uma única média por componente, o que não permite caracterizar sua mudança temporal.")
}
'''


_EVIDENCIAS = r'''
monitora_v306_evidencias <- function(p,g=NULL) {
  d <- monitora_v306_dados(p,'nar_contrastes',
    c('grupo_grafico','form_veg','tipo_metrica','classe_mudanca','ano_1','ano_2'))
  if(!nrow(d)) return(character())
  if(!is.null(g)) d <- d[grupo_grafico==g]
  if(!nrow(d)) return(character())
  formacoes <- monitora_cbc_v311_formacoes(d$form_veg)
  out <- c("**Síntese dos contrastes entre períodos.** Cada resultado corresponde a um indicador, uma métrica, uma formação e um par de períodos. Os totais referem-se à comparação anterior; a referência acumulada tem resultados próprios.",
    if(length(formacoes)==1L) paste0("Formação avaliada neste recorte: ",monitora_v306_form(formacoes),"."))
  for(f in formacoes) for(m in unique(d$tipo_metrica)) {
    a <- d[form_veg==f & tipo_metrica==m]
    if(!nrow(a)) next
    metrica <- if(m=='cobertura') 'cobertura vegetal' else 'proporção relativa'
    out <- c(out,paste0(if(length(formacoes)>1L) paste0(monitora_v306_form(f)," — "),metrica,": ",
      monitora_v306_classes(a,'classe_mudanca'),"."))
  }
  c(out,"Equivalência depende da margem e dos critérios adotados. Inconclusão e pares insuficientes não sustentam equivalência. Os totais não correspondem a UAs ou eventos independentes.")
}
'''


_EPOCA = r'''
monitora_v306_epoca <- function(p) {
  d <- monitora_v306_dados(p,'calendario_modelos_por_coleta',
    c('form_veg','status','motivo','amplitude_dias'))
  if(!nrow(d))return('Época de amostragem: suporte por coleta indisponível nesta execução.')
  z <- unique(d[,.(form_veg,status,motivo,amplitude_dias)])
  out <- character()
  limite <- getOption("monitora.calendario_amplitude_concentrada_dias",45)
  for(f in monitora_cbc_v311_formacoes(z$form_veg)) {
    q <- z[form_veg==f]
    a <- unique(q$amplitude_dias[is.finite(q$amplitude_dias)])
    m <- unique(q$motivo[!is.na(q$motivo)&nzchar(q$motivo)])
    out <- c(out,paste0(monitora_v306_form(f),": ",
      if(length(a)) paste0("datas distribuídas em faixa(s) de ",
        paste(monitora_v306_num(a,0),collapse=", ")," dias do ciclo anual. ") else "",
      if(all(!is.na(q$status) & q$status=="NE")) paste0("Associação por coleta não estimável: ",paste(m,collapse="; "),".")
      else "Há associações descritivas por coleta, com suporte e diagnóstico próprios de cada indicador."))
  }
  paste0("Época de amostragem — ",paste(out,collapse=" "),
    " O critério exploratório de concentração utilizado na análise é de ",limite,
    " dias no ciclo anual. Sua aplicação não substitui a época prevista no projeto da UC. Uma faixa estreita de datas limita o contraste disponível para avaliar sazonalidade.")
}
'''


_REVISIONS = (
    # AUT-01: abertura opcional e explicitamente vinculada à UC.
    (
        "  cob_material = NULL\n) {",
        '  cob_material = NULL,\n  apresentacao_local = getOption("monitora.relatorio.apresentacao_local", NULL)\n) {',
    ),
    (
        '    capa("sintético"),\n    "# Resumo executivo",',
        '    capa("sintético"),\n    monitora_cbc_v311_apresentacao(uc, apresentacao_local),\n    "# Resumo executivo",',
    ),
    (
        '    capa("detalhado"),\n    "# Resumo executivo",',
        '    capa("detalhado"),\n    monitora_cbc_v311_apresentacao(uc, apresentacao_local),\n    "# Resumo executivo",',
    ),
    # A apresentação recebida por parâmetro conserva sua redação local na
    # normalização de termos das seções produzidas automaticamente.
    (
        "  x<-monitora_v306_termos(x)\n",
        '''  inicio_apres <- which(x=="# Apresentação")
  inicio_resumo <- which(x=="# Resumo executivo")
  preservar <- if(length(inicio_apres)==1L && length(inicio_resumo)==1L && inicio_apres<inicio_resumo)
    seq.int(inicio_apres+1L,inicio_resumo-1L) else integer()
  alterar <- setdiff(seq_along(x),preservar)
  x[alterar] <- monitora_v306_termos(x[alterar])
''',
    ),
    # AUT-02/03/05: declarar o domínio observado e não repetir a métrica por item.
    (
        "  resumo_abertura <- if (length(anos) == 1L) {",
        '''  formacoes_resumo <- monitora_cbc_v311_formacoes(esforco_obj$por_formacao$form_veg)
  contexto_formacoes <- if(length(formacoes_resumo)==1L)
    paste0(" Todas as UAs desta série foram amostradas na formação ",tolower(monitora_v306_form(formacoes_resumo)),".")
  else if(length(formacoes_resumo)>1L)
    paste0(" As UAs amostradas abrangem as formações ",paste(tolower(monitora_v306_form(formacoes_resumo)),collapse=" e "),".")
  else ""
  resumo_abertura <- if (length(anos) == 1L) {''',
    ),
    (
        '    " pontos amostrais válidos**."\n    )\n  } else {\n    paste0(\n    "A série da UC **"',
        '    " pontos amostrais válidos**.", contexto_formacoes\n    )\n  } else {\n    paste0(\n    "A série da UC **"',
    ),
    (
        '    " campanhas anuais** entre ", min(anos), " e ", max(anos),',
        '    " anos com campanhas** entre ", min(anos), " e ", max(anos),',
    ),
    (
        '    " pontos amostrais válidos**. ",\n    if (esforco_min == esforco_max)',
        '    " pontos amostrais válidos**.", contexto_formacoes, " ",\n    if (esforco_min == esforco_max)',
    ),
    (
        '''    d[, grupo_textual := paste(tipo_metrica_label, form_veg_label, sep = "\\034")]''',
        '''    formacoes_achados <- monitora_cbc_v311_formacoes(d$form_veg_label)
    formacoes_uc_achados <- monitora_cbc_v311_formacoes(esforco_obj$por_formacao$form_veg)
    d[, grupo_textual := paste(tipo_metrica_label, form_veg_label, sep = "\\034")]''',
    ),
    (
        '''        "**, formação **", tolower(z$form_veg_label[[1L]]), "**",
        contexto_painel, ":"''',
        '''        "**", if(length(formacoes_achados)>1L || length(formacoes_uc_achados)>1L)
          paste0(", formação **",tolower(z$form_veg_label[[1L]]),"**") else "",
        contexto_painel, ":"''',
    ),
    (
        '      paste0("- **", z$tipo_metrica_label, "** — ", vapply(seq_len(nrow(z)), function(ii) frase_achado_item(z[ii]), character(1L))),',
        '      paste0("- ", vapply(seq_len(nrow(z)), function(ii) frase_achado_item(z[ii]), character(1L))),',
    ),
    # AUT-04: um ano sem inferência e zero observado com escopo.
    (
        '    return("A série ainda não contém comparação temporal interpretável; o relatório apresenta esforço, distribuição espacial e estado descritivo mais recente.")',
        '''    return(if(isTRUE(tem_serie_temporal))
      "A série contém mais de um ano observado, mas não há contraste com resultado interpretável para esta seleção. O esforço, os pares e os motivos de indisponibilidade constam na documentação analítica."
      else "A campanha única é apresentada descritivamente, com esforço, distribuição das UAs e cobertura observada.")''',
    ),
    (
        '    "A base contém uma única campanha. Este documento estabelece a linha de base ",\n        "transversal entre UAs e não classifica aumento, redução, estabilidade ou tendência temporal."',
        '    "A campanha estabelece a referência descritiva entre UAs. ",\n        "Uma nova campanha elegível será necessária para caracterizar mudanças temporais."',
    ),
    (
        '  nota_exotica_unica <- character()',
        '  nota_exotica_estado <- monitora_cbc_v311_exoticas(cob_categ, cob_exot, max(anos))\n  nota_exotica_unica <- character()',
    ),
    (
        '    if (nrow(estado_exoticas)) monitora_relatorios_analiticos_kable(estado_exoticas, id="exoticas") else "O estado mais recente não tem valor analítico para as formas de vida exóticas. Consulte o indicador geral de exóticas e o detalhamento do instrumento para distinguir zero observado de informação indisponível.",',
        '''    nota_exotica_estado,
    if (nrow(estado_exoticas)) monitora_relatorios_analiticos_kable(estado_exoticas, id="exoticas") else
      "O detalhamento das formas de vida exóticas não apresenta valores analíticos disponíveis para seu último recorte.",''',
    ),
    (
        '    "A identificação de espécie, a primeira detecção, a persistência e a ocupação de UAs ajudam a interpretar as ocorrências registradas. A avaliação de invasão considera também estabelecimento, expansão e impactos. O projeto da UC orienta o registro e a investigação em campo.",',
        '''    if (isTRUE(tem_exotica)) "A identificação de espécie, a primeira detecção, a persistência e a ocupação de UAs ajudam a interpretar as ocorrências registradas. A avaliação de invasão considera também estabelecimento, expansão e impactos. O projeto da UC orienta o registro e a investigação em campo." else "",''',
    ),
    # AUT-06/11: clareza da interpretação sem extrapolar causas ou implicações.
    (
        'Para restauração de formações abertas, aumento de árvores não é automaticamente positivo:',
        'Para restauração de formações abertas, por exemplo, o aumento de árvores não é automaticamente positivo:',
    ),
    (
        "Uma coincidência temporal ou espacial orienta a investigação de causas.",
        "Uma coincidência temporal ou espacial orienta a investigação de hipóteses, sem estabelecer relações causais.",
    ),
    (
        '  linhas <- c(linhas,inferencia$linhas)\n  writeLines(linhas,file.path(dir_relatorio,"fogo_secao_analitica.md")',
        '  linhas <- c(linhas,gsub("Este relatório não determina queimar nem escolhe intensidade, intervalo ou janela operacional.", "A decisão sobre realizar queima, sua intensidade, intervalo e janela operacional cabe à avaliação técnica da UC no PMIF.", inferencia$linhas, fixed=TRUE))\n  writeLines(linhas,file.path(dir_relatorio,"fogo_secao_analitica.md")',
    ),
    (
        "Variações de solo exposto, material seco ou morto e material em decomposição respondem ao momento da campanha e a diferentes distúrbios. Fogo, déficit hídrico, inundação, trânsito e manejo são hipóteses, não causas demonstradas.",
        "Variações no contato com solo exposto ou rochas, na vegetação seca ou morta e no material em decomposição podem estar associadas à época da campanha ou a distúrbios. Fogo, disponibilidade hídrica, inundação, trânsito e manejo são hipóteses a investigar com evidências independentes.",
    ),
    (
        "A reorganização de componentes nativos e herbáceos pode representar resposta transitória ou mudança persistente.",
        "O padrão nos componentes nativos e herbáceos pode representar resposta transitória, mudança persistente ou alteração da identificação em campo.",
    ),
    (
        "Ausência de significância não demonstra equivalência. O capítulo apresenta resultados próprios da UC",
        "A equivalência exige suporte dos critérios do teste e da margem adotada. "
        "Uma diferença entre percentagens é expressa em pontos percentuais; a variação percentual relativa usa o valor de referência como denominador, quando positivo. O capítulo apresenta resultados próprios da UC",
    ),
    # AUT-07: página metodológica sem inventar janela oficial e condições.
    (
        "O critério operacional de concentração (45 dias por padrão) é exploratório e não substitui as épocas definidas no projeto da UC. Revisitas permanecem identificadas por coleta.",
        "O critério operacional de concentração utilizado nesta análise é exploratório e não substitui a época prevista no projeto da UC. Revisitas permanecem identificadas por coleta.",
    ),
    (
        '''for(k in names(labs)){q<-a[metrica==k];if(!nrow(q))next;lo<-q[which.min(anomalia_media)];hi<-q[which.max(anomalia_media)];t<-c(t,paste0('Para ',labs[k],', as anomalias médias em relação a 1991–2020 variaram de ',num(lo$anomalia_media),' (',lo$ANO,') a ',num(hi$anomalia_media),' (',hi$ANO,') ',if(k=='ur_pct')'p.p.'else units[k],'. O sinal indica diferença da referência nas janelas observadas.'))}''',
        '''for(k in names(labs)) {
    q <- a[metrica==k];if(!nrow(q))next
    lo <- q[which.min(anomalia_media)];hi <- q[which.max(anomalia_media)]
    unidade <- if(k=='ur_pct') 'p.p.' else units[k]
    valor <- if(nrow(q)==1L) paste0(num(lo$anomalia_media),' ',unidade,' em ',lo$ANO)
      else if(lo$anomalia_media==hi$anomalia_media) paste0(num(lo$anomalia_media),' ',unidade,' nos anos disponíveis')
      else paste0(num(lo$anomalia_media),' (',lo$ANO,') a ',num(hi$anomalia_media),' (',hi$ANO,') ',unidade)
    t <- c(t,paste0('Para ',labs[k],', anomalias médias em relação a 1991–2020: ',valor,
      '. O sinal indica diferença da referência nas janelas observadas.'))
  }''',
    ),
    (
        "As consultas utilizam %d células e %d datas distintas. Esse número de combinações descreve a grade consultada. A proveniência consta nos produtos de auditoria de clima.",
        "A consulta utiliza %d célula(s) climática(s) e %d data(s) distinta(s). Compartilhar célula ou data limita a independência das observações. A proveniência consta nos produtos de auditoria de clima.",
    ),
    # AUT-08/09: simplificação apenas de consulta comprovadamente vazia.
    (
        '  linhas <- c(metodos[1:4], paste0("Foram importados ",nrow(aaf)," polígonos únicos da UC, nas camadas ",min(fonte$cobertura$ano),"–",max(fonte$cobertura$ano),\n    ". A consulta utilizada está registrada em fogo_fonte_snapshot.csv. Das ",nrow(seg$auditoria)," posições de campanha/formação, ",sum(seg$auditoria$elegivel_espacial)," atenderam aos critérios espaciais. Há ",\n    data.table::uniqueN(respostas$UA)," UAs e ",data.table::uniqueN(respostas$COLETA)," coletas na base documental."), "",',
        '''  fonte_vazia_documental <- monitora_cbc_v311_fogo_fonte_vazia(fonte$cobertura,nrow(aaf))
  descricao_fonte <- if(fonte_vazia_documental) paste0(
    "O catálogo cartográfico do ICMBio não apresentou registros de fogo para a ",uc,
    " nas camadas consultadas de ",min(fonte$cobertura$ano)," a ",max(fonte$cobertura$ano),".")
  else paste0("Foram identificados ",nrow(aaf)," polígonos únicos nas camadas consultadas de ",
    min(fonte$cobertura$ano)," a ",max(fonte$cobertura$ano),".")
  descricao_suporte <- paste0(" Das ",nrow(seg$auditoria),
    " posições de UA/coleta/formação, ",sum(seg$auditoria$elegivel_espacial),
    " atenderam aos critérios espaciais. Há ",data.table::uniqueN(respostas$UA)," UAs e ",
    data.table::uniqueN(respostas$COLETA)," coletas na base documental.")
  linhas <- c(metodos[1:4], paste0(descricao_fonte,descricao_suporte,
    " A consulta e seus limites estão documentados nos produtos de rastreabilidade."), "",''',
    ),
    (
        '    "## Qualidade e cobertura da fonte",monitora_relatorios_analiticos_kable(resumo_fonte, id="fogo-fonte"),"",',
        '    if(!fonte_vazia_documental)c("## Qualidade e cobertura da fonte",monitora_relatorios_analiticos_kable(resumo_fonte, id="fogo-fonte"),"") else character(),',
    ),
    (
        '    "## Interseções e trajetórias", "", unlist(lapply(figuras,function(f)c(monitora_relatorios_analiticos_figura(',
        '    if(!fonte_vazia_documental)c("## Interseções e trajetórias", "") else character(),\n    if(!fonte_vazia_documental)unlist(lapply(figuras,function(f)c(monitora_relatorios_analiticos_figura(',
    ),
    (
        'else "Cobertura vegetal e observações anteriores"),""))),\n    "## Cobertura vegetal por modalidade e ano cartográfico",',
        'else "Cobertura vegetal e observações anteriores"),""))) else character(),\n    if(!fonte_vazia_documental)"## Cobertura vegetal por modalidade e ano cartográfico" else character(),',
    ),
    (
        'else "Não foi gerada a tabela de cobertura por modalidade: não há coocorrências elegíveis para os indicadores apresentados.",',
        'else if(!fonte_vazia_documental)"Não há coocorrências elegíveis para os indicadores apresentados." else character(),',
    ),
    (
        '    "Sem coocorrências elegíveis entre ano da campanha e ano da camada; não foi atribuída modalidade por aproximação temporal.", "",',
        '    if(fonte_vazia_documental)"A consulta não permite comparar coberturas por modalidade de fogo. O histórico e a elegibilidade das posições permanecem nos produtos técnicos." else "Não foi atribuída modalidade por aproximação temporal; ano da campanha e ano da camada precisam coincidir.", "",',
    ),
    (
        "posições elegíveis de campanha intersectam registros de fogo.",
        "posições elegíveis de UA/coleta/formação intersectam registros cartográficos de fogo.",
    ),
    (
        "A auditoria completa, inclusive limitações e critérios não impressos, permanece em `auditoria_robustez_inferencial_relatorio.csv`.",
        "A documentação de robustez inferencial conserva todos os critérios e limitações das análises.",
    ),
    (
        "A matriz completa permanece em `matriz_interpretacao_ecologica_e_evidencias.csv`; `auditoria_selecao_hipoteses_relatorio.csv` registra, inclusive para as linhas não exibidas, o critério aplicado.",
        "A documentação de evidências e hipóteses preserva a matriz completa e os critérios de seleção, inclusive das linhas não exibidas.",
    ),
    # AUT-13: concordância e informação do denominador no texto para o leitor.
    (
        "'as matrizes completas, inclusive os zeros, permanecem nos CSVs de estado atual.</div>'",
        "'As tabelas analíticas de estado conservam as matrizes completas, inclusive zeros avaliáveis.</div>'",
    ),
    (
        "Cobertura descreve a frequência absoluta de contatos; proporção relativa descreve o balanço composicional.",
        "Cobertura descreve a frequência de posições com ocorrência; proporção relativa descreve a participação dos registros no grupo com denominador positivo.",
    ),
)

# Sínteses complementares: a forma de apresentação se adapta ao suporte real
# de cada recorte, preservando integralmente os produtos que as alimentam.
_REVISIONS += (
    (
        "  frases_sintese <- achados_agrupados(achados_sintese)",
        '''  frases_sintese <- c(
    if(length(anos)==2L)
      "Nos dois anos observados é possível comparar com a campanha anterior. A referência acumulada exige pelo menos dois anos anteriores elegíveis da própria UA e ainda não está disponível nesta série.",
    achados_agrupados(achados_sintese))''',
    ),
    (
        '''      " resultados de estabilidade/equivalência."
    )
    } else {''',
        '''      " de estabilidade/equivalência, ",
      sum(evid$classe_mudanca == "inconclusivo", na.rm = TRUE), " inconclusivos e ",
      sum(evid$classe_mudanca == "pares_insuficientes", na.rm = TRUE), " com pares insuficientes."
    )
    } else {''',
    ),
    (
        '      "Não há comparação temporal pareada com UAs suficientes disponível para esta série."',
        '      "Não há comparação temporal pareada disponível nesta série; os produtos analíticos informam o motivo e o suporte observado."',
    ),
    (
        "O objetivo é investigar quanto das diferenças observadas na cobertura vegetal está associado à época de amostragem, ao clima e aos registros de fogo, considerando também formação e posição espacial.",
        "O objetivo é investigar associações entre as diferenças observadas de cobertura vegetal, a época de amostragem, o clima, os registros de fogo e a posição espacial. A formação integra o ajuste quando varia entre as UAs elegíveis.",
    ),
    (
        "Contexto representa formação e posição quando variáveis.",
        "Contexto representa a posição e, quando há variação no recorte, a formação.",
    ),
    (
        '''      antes<-c(paste0('A ',monitora_v306_ref_fig('multivariada_trajetoria_eixos_comuns'),' apresenta médias anuais de ',n,' UAs constantes por formação: ',paste(vapply(unique(ct$form_veg),function(f){q<-ct[form_veg==f];paste0(monitora_relatorio_rotulo_formacao(f,TRUE),' — ',q$UAs[1],' UAs, ',min(q$ano_num),'–',max(q$ano_num),' (',nrow(q),' anos observados)')},character(1)),collapse='; '),'.'))''',
        '''      formacoes_traj <- monitora_cbc_v311_formacoes(ct$form_veg)
      descricao_traj <- vapply(formacoes_traj,function(f) {
        q <- ct[form_veg==f]
        paste0(monitora_v306_form(f)," — ",
          if(length(formacoes_traj)>1L) paste0(q$UAs[1L]," UAs, "),
          min(q$ano_num),"–",max(q$ano_num)," (",data.table::uniqueN(q$ano_num)," anos observados)")
      },character(1L))
      antes <- c(paste0("A ",monitora_v306_ref_fig("multivariada_trajetoria_eixos_comuns"),
        " apresenta médias anuais de ",n," UAs constantes: ",paste(descricao_traj,collapse="; "), "."))''',
    ),
    (
        "traj_conclusao<-c(traj_conclusao,paste0(monitora_relatorio_rotulo_formacao(f,TRUE),': maior afastamento",
        "traj_conclusao<-c(traj_conclusao,paste0(monitora_cbc_v311_prefixo_formacao(f,ct$form_veg,': '),'Maior afastamento",
    ),
    (
        "depois<-c(depois,paste0(monitora_relatorio_rotulo_formacao(f,TRUE),': no plano exibido,",
        "depois<-c(depois,paste0(monitora_cbc_v311_prefixo_formacao(f,ct$form_veg,': '),'No plano exibido,",
    ),
    (
        "depois<-c(depois,paste0(monitora_relatorio_rotulo_formacao(f,TRUE),': não há anos consecutivos",
        "depois<-c(depois,paste0(monitora_cbc_v311_prefixo_formacao(f,ct$form_veg,': '),'Não há anos consecutivos",
    ),
    (
        "txt<-paste0(monitora_relatorio_rotulo_formacao(f,TRUE),': o maior deslocamento",
        "txt<-paste0(monitora_cbc_v311_prefixo_formacao(f,ct$form_veg,': '),'O maior deslocamento",
    ),
    (
        '''  if(length(i)&&nrow(z)){a<-z[janela_dias==90 & metrica=='chuva_mm'];t<-character();for(f in unique(a$form_veg)){q<-a[form_veg==f];t<-c(t,paste0(monitora_v306_form(f),' — chuva antecedente: ',paste(paste0(q$indicador_rotulo,': correlação descritiva ',num(q$rho_descritivo,2),'; com anomalia ',num(q$rho_anomalia_descritivo,2)),collapse='; '),'.'))};x<-monitora_v306_apos(x,i,c(t,'As correlações resumem grupos de célula/data e podem compartilhar UAs, anos e janelas. Não isolam uma resposta temporal, não estabelecem efeito e não possuem teste de significância neste módulo.'))}''',
        '''  if(length(i)&&nrow(z)){
    a <- z[janela_dias==90 & metrica=='chuva_mm']
    t <- character()
    for(f in monitora_cbc_v311_formacoes(a$form_veg)){
      q <- a[form_veg==f]
      disponiveis <- q[is.finite(rho_descritivo) | is.finite(rho_anomalia_descritivo)]
      indisponiveis <- q[!is.finite(rho_descritivo) & !is.finite(rho_anomalia_descritivo)]
      t <- c(t,paste0("**Chuva antecedente — ",monitora_v306_form(f),".**"))
      if(nrow(disponiveis)) t <- c(t,paste0(disponiveis$indicador_rotulo,
        ": correlação descritiva ",num(disponiveis$rho_descritivo,2),
        "; com anomalia ",num(disponiveis$rho_anomalia_descritivo,2),"."))
      if(nrow(indisponiveis)) t <- c(t,paste0("Coeficientes não disponíveis para ",
        paste(unique(indisponiveis$indicador_rotulo),collapse=", "),
        "; esse estado não foi convertido em correlação zero."))
    }
    if(length(t))x <- monitora_v306_apos(x,i,c(t,
      "As correlações resumem grupos de célula/data e podem compartilhar UAs, anos e janelas. Não isolam resposta temporal ou causal e não possuem teste de significância neste módulo."))
  }''',
    ),
    (
        '''  if(length(i)&&nrow(z)){t<-character();for(f in unique(z$form_veg)){a<-z[form_veg==f];for(ind in unique(a$indicador_rotulo)){q<-a[indicador_rotulo==ind & is.finite(delta_cobertura_media)];if(!nrow(q))next;t<-c(t,paste0(monitora_v306_form(f),' — ',ind,': nas ',nrow(q),' combinações de célula/transição disponíveis, a diferença média de cobertura variou de ',num(min(q$delta_cobertura_media)),' a ',num(max(q$delta_cobertura_media)),' p.p.; ',sum(q$delta_cobertura_media>1e-8),' positivas, ',sum(q$delta_cobertura_media< -1e-8),' negativas e ',sum(abs(q$delta_cobertura_media)<=1e-8),' nulas.'))}}
    x<-monitora_v306_apos(x,i,c(t,'As contagens descrevem sinais de diferenças, não testes de aumento, redução ou equivalência. Cada transição conserva suas próprias UAs e células; não são réplicas independentes.'))}''',
        '''  if(length(i)&&nrow(z)){
    t <- character()
    for(f in monitora_cbc_v311_formacoes(z$form_veg)){
      a <- z[form_veg==f & is.finite(delta_cobertura_media)]
      if(!nrow(a))next
      t <- c(t,paste0("**Formação ",monitora_v306_form(f),".**"))
      for(ind in unique(a$indicador_rotulo)){
        q <- a[indicador_rotulo==ind]
        if(!nrow(q))next
        v <- q$delta_cobertura_media
        descricao <- if(nrow(q)==1L) paste0("uma combinação de célula/transição, com diferença média de ",num(v[1L])," p.p.")
          else if(all(v==v[1L])) paste0(nrow(q)," combinações de célula/transição com diferença média de ",num(v[1L])," p.p. em cada uma")
          else paste0(nrow(q)," combinações de célula/transição com diferenças médias de ",num(min(v))," a ",num(max(v)),
            " p.p.; ",sum(v>1e-8)," positivas, ",sum(v< -1e-8)," negativas e ",sum(abs(v)<=1e-8)," nulas")
        t <- c(t,paste0(ind,": ",descricao,"."))
      }
    }
    if(length(t))x <- monitora_v306_apos(x,i,c(t,
      "As diferenças e seus sinais são descritivos. Cada transição conserva suas próprias UAs e células; a contagem não equivale a réplicas independentes nem a testes de mudança ou equivalência."))
  }''',
    ),
)

# Os textos analíticos produzidos nos arquivos de cada módulo são conservados.
# Na montagem para publicação, referências operacionais migram para a seção
# de rastreabilidade, mantendo o conteúdo científico e os produtos subjacentes.
_REVISIONS += (
    (
        "monitora_cbc_v311_prefixo_formacao <- function(formacao, universo, separador=",
        r'''monitora_cbc_v311_texto_publico <- function(conteudo, tem_serie_temporal=TRUE) {
  produto <- which(conteudo == "# Produtos e rastreabilidade")
  resumo <- which(conteudo == "# Resumo executivo")
  inicio <- if(length(resumo)) resumo[1L] else 1L
  fim <- if(length(produto)) produto[1L]-1L else length(conteudo)
  indices <- if(fim>=inicio) seq.int(inicio,fim) else integer()
  pares <- c(
    "O quadro completo está em fogo_hipoteses_e_decisoes.csv." =
      "O quadro completo de hipóteses integra a documentação de fogo.",
    "Produtos editáveis: fogo_respostas_campanha.csv, fogo_resumo_descritivo.csv, fogo_diferencas_campanhas_pareadas.csv e fogo_exposicao_segmento_ano_modalidade.csv. Os demais arquivos fogo_* documentam fontes, interseções, denominadores, exclusões e elegibilidade. Nenhum p-valor ou efeito de modalidade foi inventado." =
      "A documentação de fogo conserva as respostas por campanha, diferenças, fontes, interseções, denominadores, exclusões e critérios de elegibilidade.",
    "Métodos e regras de interpretação estão em Escopo e método e nos produtos fogo_metodos_e_limites.md e fogo_hipoteses_e_decisoes.csv." =
      "Os métodos e critérios de interpretação estão descritos em Escopo e método e na documentação de fogo.",
    "A cobertura de avaliação está registrada em clima_validacao_anos.csv; perdas por UAs inéditas ou suporte insuficiente são explícitas, não preenchidas por aproximação." =
      "A avaliação da capacidade preditiva documenta sua cobertura e as perdas por UAs inéditas ou suporte insuficiente.",
    "Produtos auditáveis: clima_painel_inferencia_auditado.csv, clima_suporte_inferencial.csv, clima_diagnosticos_modelo.csv, clima_validacao_anos.csv; testes e previsões são exportados apenas quando calculáveis." =
      "A documentação climática conserva os painéis, o suporte inferencial, os diagnósticos e a validação por ano.",
    "Produtos editáveis: clima_serie_diaria.csv, clima_janelas_antecedentes.csv, clima_respostas_campanha.csv, clima_agregados_celula_data.csv, clima_associacoes_exploratorias.csv e clima_pares_90dias_auditados.csv. Os arquivos clima_fontes.csv, clima_grade.csv e clima_auditoria_posicoes.csv registram proveniência e exclusões." =
      "Os resultados climáticos, a agregação por célula e data, as associações, a proveniência e as exclusões estão documentados nos produtos técnicos.",
    "seus motivos constam em clima_transicoes_consecutivas_auditadas.csv." =
      "seus motivos constam na auditoria das transições climáticas.",
    "Métodos, população, diagnósticos e referências estão em epoca_metodos_e_limites.txt e nos arquivos epoca_associacao_calendario.csv, epoca_sensibilidade_cortes.csv e epoca_decisao_linha_base.csv." =
      "A documentação da época de amostragem registra métodos, populações, diagnósticos, referências e os resultados de sensibilidade.",
    "Os valores completos para cada indicador, métrica, formação e período estão em `decomposicao_descritiva_mudanca_e_composicao_painel.csv`; a entrada, retenção, ausência e retorno constam em `esforco_incremental_entrada_retencao_retorno.csv`." =
      "A documentação do esforço conserva os valores por indicador, métrica, formação e período, bem como as entradas, a manutenção, as ausências e os retornos de UAs.",
    "A inferência principal permanece pareada. O ajuste aditivo UA/ano da seção de época é complementar e não corrige autocorrelação espacial; os limites constam em `auditoria_robustez_inferencial_relatorio.csv` e `epoca_metodos_e_limites.txt`." =
      "As comparações temporais principais usam pares de UAs. O ajuste aditivo UA/ano da seção de época é complementar e não corrige a autocorrelação espacial.",
    "A disponibilidade e o uso do limite oficial da UC estão declarados em `auditoria_limite_uc_oficial.csv`; quando indisponível, nenhum contorno é inferido." =
      "A disponibilidade e o uso do limite oficial da UC estão documentados na auditoria cartográfica. Quando o limite é indisponível, nenhum contorno é inferido.",
    "A janela oficial deve ser consultada no projeto de amostragem da UC. Como ela não está materializada nesta execução, o recorte é apenas uma análise de sensibilidade:" =
      "A janela exploratória deve ser conferida com a época prevista no projeto de amostragem da UC. Trata-se de uma análise de sensibilidade:",
    "Recomendação sobre a linha de base:" = "Sensibilidade da referência temporal:",
    "Linha de base inicial candidata:" = "Referência fixa exploratória:",
    "Referência inicial candidata:" = "Referência inicial exploratória:",
    "Campanha única fornece somente referência transversal." = "Uma única campanha fornece referência descritiva entre UAs."
  )
  if(!isTRUE(tem_serie_temporal)) pares <- c(pares,
    "O calendário observado não formou um bloco recente suficiente para definir referências alternativas sem trocar arbitrariamente os anos." =
      "Há somente um ano observado, que permite caracterizar as datas e o esforço, sem avaliar referências temporais alternativas.",
    "Não houve pares suficientes em todos os cenários para comparar referências sem trocar a população." =
      "A comparação entre referências temporais não se aplica à campanha única.",
    "Não é possível definir um corte. Faltam campanhas ou UAs comparáveis em pelo menos um cenário." =
      "A campanha única fornece referência descritiva. A linha de base acumulada da análise principal requer pelo menos dois anos anteriores elegíveis da mesma UA.")
  for(k in names(pares)) conteudo[indices] <- gsub(k,pares[[k]],conteudo[indices],fixed=TRUE)
  conteudo
}
monitora_cbc_v311_prefixo_formacao <- function(formacao, universo, separador=''',
    ),
    (
        "  conteudo_detalhado <- monitora_v30_referencias(conteudo_detalhado,fontes_v30)",
        '''  conteudo_detalhado <- monitora_cbc_v311_texto_publico(conteudo_detalhado,tem_serie_temporal)
  conteudo_sintetico <- monitora_cbc_v311_texto_publico(conteudo_sintetico,tem_serie_temporal)
  conteudo_detalhado <- monitora_v30_referencias(conteudo_detalhado,fontes_v30)''',
    ),
    (
        '    "- Evidências completas:',
        '    "",\n    "# Produtos e rastreabilidade",\n    "- Evidências completas:',
    ),
    (
        '    "Robustez inferencial", "Secas/mortas — detalhe", "Espacial", "Metadados cartográficos"',
        '    "Robustez inferencial", "Secas/mortas — detalhe", "Espacial", "Metadados cartográficos",\n      "Época de amostragem e sensibilidade", "Calendário por coleta", "Evidências e hipóteses",\n      "Fogo", "Clima", "Análise multivariada"',
    ),
    (
        '''        "metadados_cartograficos_mgb2.csv/json e auditoria_limite_uc_oficial.csv"
      } else {
        "não gerados; mapa orbital desativado nesta execução"
      }
    )
    ), id="rastreabilidade"),''',
        '''        "metadados_cartograficos_mgb2.csv/json e auditoria_limite_uc_oficial.csv"
      } else {
        "Auditoria do limite oficial (auditoria_limite_uc_oficial.csv); mapa orbital desativado nesta execução"
      },
      "epoca_calendario_resumo_relatorio.csv; epoca_populacao_analise.csv; epoca_associacao_calendario.csv; epoca_sensibilidade_cortes.csv; epoca_decisao_linha_base.csv; epoca_metodos_e_limites.txt",
      "calendario_respostas_por_coleta.csv; calendario_modelos_por_coleta.csv; calendario_transicoes_por_coleta.csv",
      "indice_evidencias_relatorio.csv; matriz_interpretacao_ecologica_e_evidencias.csv; auditoria_selecao_hipoteses_relatorio.csv",
      if(identical(fogo_obj$status,"concluído"))
        "fogo_fonte_snapshot.csv; fogo_cobertura_fonte_por_ano.csv; fogo_respostas_campanha.csv; fogo_resumo_descritivo.csv; fogo_diferencas_campanhas_pareadas.csv; fogo_exposicao_segmento_ano_modalidade.csv; fogo_metodos_e_limites.md; fogo_hipoteses_e_decisoes.csv; demais arquivos fogo_*"
      else "Módulo de fogo indisponível ou não solicitado",
      if(identical(clima_obj$status,"concluído"))
        "clima_serie_diaria.csv; clima_janelas_antecedentes.csv; clima_respostas_campanha.csv; clima_agregados_celula_data.csv; clima_associacoes_exploratorias.csv; clima_pares_90dias_auditados.csv; clima_fontes.csv; clima_grade.csv; clima_auditoria_posicoes.csv; clima_painel_inferencia_auditado.csv; clima_suporte_inferencial.csv; clima_diagnosticos_modelo.csv; clima_validacao_anos.csv; clima_transicoes_consecutivas_auditadas.csv; demais arquivos clima_*"
      else "Módulo de clima indisponível ou não solicitado",
      "multivariada_secao_analitica.md; produtos multivariada_* e mv_* gerados quando elegíveis"
    )
    ), id="rastreabilidade"),''',
    ),
    (
        '    paste0("Cobertura observada na campanha única (**", max(anos), "**), apresentada como linha de base transversal entre UAs:")',
        '    paste0("Cobertura observada na campanha única (**", max(anos), "**), apresentada como referência descritiva entre UAs:")',
    ),
    (
        '      "constituem referência transversal; não há comparação anterior, linha de base ",\n      "temporal acumulada nem evidência de estabilidade ou mudança."',
        '      "constituem uma referência descritiva entre UAs. A comparação anterior exige nova campanha elegível; a linha de base acumulada exige pelo menos dois anos anteriores elegíveis da própria UA."',
    ),
    (
        '    "- A inferência principal prioriza UAs pareadas e informa o número de pares.",',
        '    if(isTRUE(tem_serie_temporal)) "- As comparações temporais principais usam UAs pareadas e informam o número de pares." else "- Com apenas uma campanha, os dados descrevem o estado observado entre UAs.",',
    ),
)
_REVISIONS_REPEATED = (
    (
        'if (isTRUE(tem_serie_temporal)) "# Resultados temporais" else "# Linha de base da campanha"',
        'if (isTRUE(tem_serie_temporal)) "# Resultados temporais" else "# Referência descritiva da campanha"',
        2,
    ),
    (
        '"# Época de amostragem e definição da linha de base", "",',
        'if(length(anos)>=3L) "# Época de amostragem e sensibilidade da linha de base acumulada" else "# Época de amostragem e suporte temporal", "",',
        2,
    ),
)

_REVISIONS += (
    (
        "monitora_v30_editorial <- function(linhas,tipo) {",
        "monitora_v30_editorial <- function(linhas,tipo) {\n  if(!length(linhas)) return(character())",
    ),
    (
        "monitora_v306_secao <- function(x,p) {",
        'monitora_v306_secao <- function(x,p) {\n  if(any(startsWith(x,"Uma única campanha anual permite"))) return(x)',
    ),
    (
        '    vapply(integrada_obj$linhas, function(linha) {',
        '    if(isTRUE(tem_serie_temporal)) vapply(integrada_obj$linhas, function(linha) {',
    ),
    (
        '    }, character(1L)),\n    "# Evidências, hipóteses e gestão",',
        '''    }, character(1L)) else c("# Análise multivariada integrada da cobertura vegetal", "",
      "Uma única campanha anual permite a descrição dos indicadores de cobertura. A análise multivariada de mudanças entre extremos e dos anos intermediários requer nova campanha elegível. As associações de clima, fogo e época por coleta podem ser descritas quando os respectivos módulos dispõem de suporte.", ""),
    "# Evidências, hipóteses e gestão",''',
    ),
)

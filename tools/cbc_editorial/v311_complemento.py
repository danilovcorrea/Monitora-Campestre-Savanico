"""Complemento documental r02 sobre o M2 já transformado na r01."""
from apresentacao import replace_once

HELPERS = r'''
monitora_v311_complemento_series_ids <- function() c(
  categorias_temporal = "Cobertura vegetal das categorias gerais — média e IC95% entre UAs",
  categorias_proporcao = "Proporção relativa das categorias gerais — média e IC95% entre UAs",
  herbaceas_lenhosas_cobertura = "Cobertura dos componentes herbáceo e lenhoso vivos — média e IC95% entre UAs",
  herbaceas_lenhosas_proporcao = "Proporção relativa dos componentes herbáceo e lenhoso vivos — média e IC95% entre UAs",
  formas_nativas_cobertura = "Cobertura das formas de vida nativas — média e IC95% entre UAs",
  formas_nativas_proporcao = "Proporção relativa das formas de vida nativas — média e IC95% entre UAs",
  formas_exoticas_temporal = "Cobertura das formas de vida exóticas — média e IC95% entre UAs",
  formas_exoticas_proporcao = "Proporção relativa das formas de vida exóticas — média e IC95% entre UAs",
  formas_secas_mortas_cobertura = "Cobertura das formas de vida secas ou mortas — média e IC95% entre UAs",
  formas_secas_mortas_proporcao = "Proporção relativa das formas de vida secas ou mortas — média e IC95% entre UAs",
  material_botanico_cobertura = "Cobertura de material botânico em decomposição — média e IC95% entre UAs",
  material_botanico_proporcao = "Proporção relativa de material botânico em decomposição — média e IC95% entre UAs")
monitora_v311_complemento_id_tabela <- function(plot_id) paste0("serie-", gsub("_", "-", plot_id, fixed=TRUE))
monitora_v311_complemento_catalogo_base <- monitora_relatorios_analiticos_catalogo_tabelas
monitora_relatorios_analiticos_catalogo_tabelas <- function() {
  titulos <- monitora_v311_complemento_series_ids()
  c(monitora_v311_complemento_catalogo_base(), stats::setNames(unname(titulos),
    monitora_v311_complemento_id_tabela(names(titulos))))
}
monitora_v311_complemento_lb <- function(auditoria, ids) {
  if (!is.data.frame(auditoria) || !all(c("plot_id","classe_linha_base_curta") %in% names(auditoria)))
    return("A referência acumulada possui suporte próprio e é apresentada quando disponível (LB IND indica indisponibilidade).")
  a <- data.table::as.data.table(auditoria)[plot_id %in% ids]
  classes <- as.character(a$classe_linha_base_curta)
  classes[is.na(classes) | !nzchar(classes)] <- "IND"
  if (!length(classes) || all(classes=="IND")) return(paste0(
    "Neste recorte a referência acumulada está indisponível (LB IND). Sua comparação exige pelo menos dois anos anteriores elegíveis da própria UA."))
  if (all(classes %in% c("IND", "PAR"))) return(paste0(
    "A referência acumulada não tem inferência classificável neste recorte (LB IND = indisponível; PAR = pares insuficientes). Sua comparação exige pelo menos dois anos anteriores elegíveis da própria UA e suporte pareado suficiente."))
  paste0("Quando disponível, LB indica a classificação do contraste com a referência acumulada da própria UA; ",
    "LB IND indica indisponibilidade e PAR indica pares insuficientes. Os contrastes entre períodos e a referência acumulada possuem referências e populações próprias.")
}
monitora_v311_complemento_num <- function(x) {
  resultado <- rep("—", length(x))
  ok <- is.finite(x)
  resultado[ok] <- formatC(x[ok], format="f", digits=2L, decimal.mark=",")
  resultado[ok & x>0 & x<.01] <- "<0,01"
  resultado[ok & x<0 & x>-.01] <- ">−0,01"
  resultado
}
monitora_v311_complemento_tabela_serie <- function(relativo, graficos, auditoria, serie, uc) {
  gg <- graficos[arquivo_relatorio == relativo & disponivel %in% TRUE]
  if (nrow(gg)!=1L || !gg$id %in% names(monitora_v311_complemento_series_ids())) return(NULL)
  id <- gg$id[[1L]]
  a <- data.table::as.data.table(auditoria)[plot_id==id]
  ch <- c("grupo_grafico","tipo_metrica","form_veg","categoria","ANO")
  req <- c(ch,"n_UA","media_percent","ci95_lower_percent","ci95_upper_percent",
    "ano_referencia","simbolo_estatistico","simbolo_linha_base","simbolo_composicao_plotado",
    "classe_mudanca","classe_linha_base","classe_composicao")
  if (!all(req %in% names(a)) || !nrow(a) || data.table::uniqueN(a$ANO)!=1L) return(NULL)
  vazio <- function(x) all(is.na(x) | !nzchar(as.character(x)))
  # A tabela só substitui figura realmente descritiva. Se um único ano
  # representado tiver contraste elegível, manter a figura original.
  if (!all(vapply(c("ano_referencia","simbolo_estatistico","simbolo_linha_base","simbolo_composicao_plotado",
      "classe_linha_base","classe_composicao"), function(k) vazio(a[[k]]), logical(1L))) ||
      !all(is.na(a$classe_mudanca) | a$classe_mudanca %in% c("", "primeiro_ano_sem_comparacao", "primeiro_ano_ou_sem_comparacao"))) return(NULL)
  if (as.integer(gg$n_linhas_dados_plot)!=nrow(a) || anyDuplicated(a[, ..ch]) ||
      !all(is.finite(a$media_percent)) || !all(is.finite(a$n_UA)&a$n_UA>0L) ||
      anyNA(a$ANO) || anyNA(a$form_veg) || anyNA(a$categoria)) {
    stop("Tabela de série descritiva sem correspondência integral com figura ",id,call.=FALSE)
  }
  s <- data.table::copy(data.table::as.data.table(serie))
  req_s <- c(ch,"categoria_label","media_percent","ci_lower_percent","ci_upper_percent","n_UA")
  if (!all(req_s %in% names(s)) || anyDuplicated(s[, ..ch])) stop("Série anual sem chaves únicas para cotejo documental.",call.=FALSE)
  z <- merge(a[,c(ch,"media_percent","ci95_lower_percent","ci95_upper_percent","n_UA"),with=FALSE],
    s[,..req_s], by=ch, all.x=TRUE, sort=FALSE, suffixes=c("_figura","_serie"))
  igual <- function(a,b) all((is.na(a)&is.na(b)) | (!is.na(a)&!is.na(b)&abs(a-b)<1e-10))
  if (nrow(z)!=nrow(a) || anyNA(z$categoria_label) || !igual(z$media_percent_figura,z$media_percent_serie) ||
      !igual(z$ci95_lower_percent,z$ci_lower_percent) || !igual(z$ci95_upper_percent,z$ci_upper_percent) ||
      !igual(z$n_UA_figura,z$n_UA_serie)) stop("Tabela não reproduz exatamente a série e os valores da figura ",id,call.=FALSE)
  data.table::setorderv(z,c("form_veg","categoria_label","categoria"))
  n_form <- data.table::uniqueN(z$form_veg)
  z[, `:=`(media_exibida=monitora_v311_complemento_num(media_percent_figura),
    limite_inferior_exibido=monitora_v311_complemento_num(ci95_lower_percent),
    limite_superior_exibido=monitora_v311_complemento_num(ci95_upper_percent))]
  z[, intervalo_exibido := ifelse(is.na(ci95_lower_percent)&is.na(ci95_upper_percent), "—",
    paste0("[",limite_inferior_exibido,"; ",limite_superior_exibido,"]"))]
  quadro <- z[, .(Formação=monitora_relatorio_rotulo_formacao(form_veg,TRUE),
    Indicador=monitora_relatorios_analiticos_rotulo_categoria(categoria,categoria_label),
    `Média (%)`=media_exibida, `IC95% (%)`=intervalo_exibido, `Nº de UAs`=n_UA_figura)]
  recorte <- paste0("Unidade de conservação: ",uc,". Campanha: ",unique(z$ANO),".",
    if(n_form==1L) paste0(" Formação: ",unique(quadro$Formação),".") else "",
    " Médias entre UAs da figura descritiva substituída; IC95% de Student quando disponível. Valores com duas casas decimais; — indica intervalo não disponível. Sem inferência temporal neste recorte.")
  if(n_form==1L) quadro[,Formação:=NULL]
  tabela_id <- monitora_v311_complemento_id_tabela(id)
  bloco <- paste(c(monitora_relatorios_analiticos_kable(quadro,id=tabela_id),"",recorte,""),collapse="\n")
  z[, `:=`(plot_id=id,id_tabela=tabela_id,arquivo_figura=relativo)]
  list(id=id,tabela_id=tabela_id,arquivo=relativo,bloco=bloco,linhas=z)
}
monitora_v311_complemento_verificar_tabelas <- function(substituicoes, detalhe, sintese, dir_relatorio) {
  if (!length(substituicoes)) return(data.table::data.table())
  textos <- list(detalhado=paste(detalhe,collapse="\n"),sintetico=paste(sintese,collapse="\n"))
  contar <- function(txt,needle) {g<-gregexpr(needle,txt,fixed=TRUE)[[1L]];if(g[1L]<0L)0L else length(g)}
  auditoria <- lapply(substituicoes,function(x) {
    marcador <- paste0("<!-- monitora-tabela ",x$tabela_id," incluida -->")
    esperadas <- vapply(textos,contar,integer(1L),needle=marcador)
    if(!any(esperadas==1L) || any(esperadas>1L)) stop("Tabela equivalente sem representação documental única: ",x$id,call.=FALSE)
    esperado <- strsplit(x$bloco,"\n",fixed=TRUE)[[1L]]
    esperado <- esperado[startsWith(esperado,"|")]
    if(length(esperado)!=nrow(x$linhas)+2L) stop("Número de linhas da tabela equivalente divergente: ",x$id,call.=FALSE)
    for (nome in names(textos)[esperadas==1L]) {
      if(contar(textos[[nome]],paste0('src="',x$arquivo,'"'))!=0L) stop("Figura e tabela equivalente duplicadas: ",x$id,call.=FALSE)
      linhas <- strsplit(textos[[nome]],"\n",fixed=TRUE)[[1L]]
      ini <- which(linhas==marcador)
      a <- which(seq_along(linhas)>ini & startsWith(linhas,"|"))[1L]
      if(is.na(a)) stop("Tabela equivalente não localizada: ",x$id,call.=FALSE)
      b<-a;while(b<length(linhas)&&startsWith(linhas[b+1L],"|"))b<-b+1L
      if(!identical(trimws(esperado),trimws(linhas[a:b]))) stop("Conteúdo da tabela equivalente divergiu da figura: ",x$id,call.=FALSE)
    }
    z <- data.table::copy(x$linhas)
    z[, `:=`(ocorrencias_relatorio_detalhado=esperadas[["detalhado"]],ocorrencias_relatorio_sintetico=esperadas[["sintetico"]],representacao="tabela_equivalente",integridade=TRUE)]
    z
  })
  z <- data.table::rbindlist(auditoria,use.names=TRUE)
  data.table::fwrite(z,file.path(dir_relatorio,"auditoria_tabelas_series_documentais.csv"),bom=TRUE,na="")
  z
}
'''


def apply(module: str) -> str:
    module = replace_once(module,
        'g <- as.data.frame(geral)[!is.na(geral$categoria) & geral$categoria == "exotica", , drop=FALSE]',
        'g <- as.data.frame(geral)[!is.na(geral$categoria) & tolower(as.character(geral$categoria)) %in% c("exotica", "exoticas", "sum_presence_exotica"), , drop=FALSE]')
    module = replace_once(module,
        "Os totais referem-se à comparação anterior; a referência acumulada tem resultados próprios.",
        "Os totais descrevem os contrastes entre os períodos indicados; a referência acumulada tem resultados próprios.")
    module = replace_once(module,
        'plantas herbáceas e lenhosas, nativas e exóticas, na ", uc,',
        'plantas herbáceas e lenhosas, nativas e exóticas, para a unidade de conservação ", uc,')
    module = replace_once(module,
        '''  fig_sint <- fig_det <- function(relativo, legenda, largura = "100%") {
    if (is.na(relativo) || !nzchar(relativo)) return("")
    monitora_relatorios_analiticos_figura(relativo, legenda, largura)
  }''',
        '''  substituicoes_series <- list()
  fig_sint <- fig_det <- function(relativo, legenda, largura = "100%") {
    if (is.na(relativo) || !nzchar(relativo)) return("")
    tabela <- monitora_v311_complemento_tabela_serie(relativo,graficos,auditoria_simbolos_series,series_anuais_ua,uc)
    if (!is.null(tabela)) {
      substituicoes_series[[tabela$id]] <<- tabela
      return(tabela$bloco)
    }
    if (!grepl(uc,legenda,fixed=TRUE)) legenda <- paste0(sub("[. ]*$","",legenda),". Unidade de conservação: ",uc,".")
    monitora_relatorios_analiticos_figura(relativo, legenda, largura)
  }''')
    module = replace_once(module,
        '''    function(arq, tema_label, metrica_label) {
      fig_det(''',
        '''    function(arq, tema_label, metrica_label, plot_id) {
      texto_lb <- monitora_v311_complemento_lb(auditoria_estatistica_graficos,plot_id)
      fig_det(''')
    module = replace_once(module,
        '''          ". Cada célula preserva efeito, IC95%, número de UAs pareadas, ",
          "valor de p ajustado e a classificação em relação à medição anterior ",
          "e à linha de base acumulada."''',
        '''          ". Cada célula apresenta estimativa, IC95%, número de UAs pareadas, valor de p ajustado e classificação do contraste entre os períodos indicados ou da composição conjunta, quando estimáveis. ",
          texto_lb''')
    module = replace_once(module,
        '''    x_tema$metrica_label
    ), use.names = FALSE)''',
        '''    x_tema$metrica_label,
    x_tema$id
    ), use.names = FALSE)''')
    module = replace_once(module,
        '''      "médias sem repetir os testes e mantêm separadas a comparação com a medição ",
      "anterior, a linha de base acumulada e a composição conjunta."''',
        '''      "médias sem repetir os testes e distinguem os contrastes entre períodos e a composição conjunta. ",
      monitora_v311_complemento_lb(auditoria_estatistica_graficos,x_tema$id)''')
    module = replace_once(module,
        '''  texto_detalhado_gate <- paste(conteudo_detalhado, collapse = "\\n")
  texto_sintetico_gate <- paste(conteudo_sintetico, collapse = "\\n")''',
        '''  audit_series_tabelas <- monitora_v311_complemento_verificar_tabelas(substituicoes_series,
    conteudo_detalhado,conteudo_sintetico,dir_relatorio)
  if(nrow(audit_series_tabelas)) {
    info_tab <- unique(audit_series_tabelas[,.(plot_id,id_tabela,ocorrencias_relatorio_detalhado,ocorrencias_relatorio_sintetico)])
    graficos[info_tab,on=.(id=plot_id),`:=`(
      status_documental="representada_por_tabela_equivalente",
      tabela_equivalente_id=i.id_tabela,
      ocorrencias_tabela_detalhado=i.ocorrencias_relatorio_detalhado,
      ocorrencias_tabela_sintetico=i.ocorrencias_relatorio_sintetico)]
  }
  texto_detalhado_gate <- paste(conteudo_detalhado, collapse = "\\n")
  texto_sintetico_gate <- paste(conteudo_sintetico, collapse = "\\n")''')
    # Catalogado com os demais produtos técnicos. A nota não promete tabela quando
    # nenhuma figura foi substituída (o produto só é declarado quando existe).
    module = replace_once(module,
        '"indice_selecao_graficos.csv e PNGs editoriais",',
        'paste0("indice_selecao_graficos.csv e PNGs editoriais", if(length(substituicoes_series)) "; auditoria_tabelas_series_documentais.csv (representações equivalentes)" else ""),')
    return module + "\n" + HELPERS + "\n"

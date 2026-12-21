"""Revisões de apresentação da candidata v3.0.11, sem recálculo analítico."""

from apresentacao import replace_once


_HELPERS = r'''
# Projeção documental: preserva todos os dados e chaves dos produtos técnicos.
monitora_v311_faceta_serie <- function(dados, ncol = NULL) {
  n <- dados[, .(n = data.table::uniqueN(ANO)), by = Formação]$n
  escala <- if (any(n == 1L) && any(n > 1L)) "free_x" else "fixed"
  ggplot2::facet_wrap(~Formação, ncol = ncol, scales = escala)
}

monitora_v311_segmentos_serie <- function(dados) {
  d <- data.table::copy(dados)
  data.table::setorder(d, Formação, Categoria, ANO)
  # Uma linha só une observações de anos consecutivos da mesma formação.
  d[, bloco_serie := cumsum(c(TRUE, diff(ANO) != 1L)), by = .(Formação, Categoria)]
  d[, tamanho_bloco := .N, by = .(Formação, Categoria, bloco_serie)]
  d[tamanho_bloco >= 2L]
}

# Os painéis de época inteiramente sem estimativas podem ser representados
# por um quadro textual, com as mesmas combinações, motivos e denominadores.
monitora_v311_resumo_ne_epoca <- function(z) {
  paineis <- z[, .(sem_estimativa = all(!is.finite(estimativa) & !is.finite(inferior) & !is.finite(superior))), by = painel]
  ne <- z[painel %in% paineis[sem_estimativa %in% TRUE, painel]]
  if (!nrow(ne)) return(list(dados = z, linhas = character()))
  ne[, formacao_resumo := ifelse(grepl(" · ", linha, fixed = TRUE), sub(" · .*", "", as.character(linha)), "")]
  ne[, indicador_resumo := sub("^.*? · ", "", as.character(linha), perl = TRUE)]
  r <- ne[, .(itens = paste(indicador_resumo, collapse = "; "), n_itens = .N), by = .(painel, serie, n, motivo, formacao_resumo)]
  stopifnot(sum(r$n_itens) == nrow(ne))
  r[, texto := paste0(serie, ": ", ifelse(nzchar(formacao_resumo), paste0(formacao_resumo, " — "), ""), itens, ". ",
    ifelse(is.na(n) | !nzchar(n), "", paste0("Suporte: ", n, ". ")),
    ifelse(is.na(motivo) | !nzchar(motivo), "NE — referência ou dados insuficientes.", motivo))]
  linhas <- unlist(lapply(unique(r$painel), function(p) c(p, unlist(lapply(r[painel == p, texto], strwrap, width = 100L)))), use.names = FALSE)
  # Para muitas linhas, o painel original ainda é a representação mais clara.
  if (length(linhas) > 14L || (nrow(z) > nrow(ne) && length(linhas) > 8L)) return(list(dados = z, linhas = character()))
  list(dados = z[!painel %in% paineis[sem_estimativa %in% TRUE, painel]], linhas = linhas)
}

monitora_v311_tabelas_compactas <- function(conteudo) {
  linhas <- strsplit(paste(conteudo, collapse = "\n"), "\n", fixed = TRUE)[[1L]]
  ids <- c("esforco-formacao", "estado-atual", "estado-prioritario", "herbaceas-lenhosas",
    "nativas", "exoticas", "secas-mortas", "material", "achados-temporais", "composicao",
    "calendario", "revisitas", "clima-anomalias", "clima-associacoes", "clima-diagnosticos",
    "fogo-cobertura", "fogo-combustivel", "fogo-contrastes")
  marcadores <- grep("^<!-- monitora-tabela [a-z0-9-]+ incluida -->$", linhas)
  for (i in rev(marcadores)) {
    id <- sub("^<!-- monitora-tabela ([a-z0-9-]+) incluida -->$", "\\1", linhas[i])
    if (!id %in% ids) next
    a <- which(seq_along(linhas) > i & startsWith(linhas, "|"))[1L]
    if (is.na(a)) next
    b <- a
    while (b < length(linhas) && startsWith(linhas[b + 1L], "|")) b <- b + 1L
    original <- linhas[a:b]
    # Não reescrever tabelas com barras escapadas ou estrutura ambígua.
    if (length(original) < 3L || any(grepl("\\|", original, fixed = TRUE))) next
    partes <- strsplit(original, "|", fixed = TRUE)
    if (length(unique(lengths(partes))) != 1L || length(partes[[1L]]) < 3L) next
    m <- do.call(rbind, lapply(partes, function(v) v[-1L]))
    cab <- trimws(m[1L, ])
    rem <- integer(); notas <- character()
    for (nome in c("Formação", "Métrica")) {
      col <- which(cab == nome)
      if (length(col) != 1L) next
      v <- unique(trimws(m[-c(1L, 2L), col]))
      aceitos <- if (nome == "Formação") c("Campestre", "Savânica") else c("Cobertura", "Cobertura vegetal", "Proporção relativa")
      if (length(v) != 1L || is.na(v) || !v %in% aceitos) next
      rem <- c(rem, col); notas <- c(notas, paste0(nome, ": ", v))
    }
    if (!length(rem) || ncol(m) <= length(rem)) next
    # Verificação de equivalência: recoloca cada constante em sua coluna e
    # comprova identidade exata dos dados e número de linhas antes da projeção.
    compacta <- m[, -rem, drop = FALSE]
    reconstruida <- m
    reconstruida[, -rem] <- compacta
    for (col in rem) reconstruida[-c(1L, 2L), col] <- m[3L, col]
    if (!identical(trimws(as.vector(reconstruida)), trimws(as.vector(m))))
      stop("Compactação editorial não preservou a tabela ", id, call. = FALSE)
    nova <- apply(compacta, 1L, function(v) paste0("|", paste(v, collapse = "|"), "|"))
    linhas <- append(linhas[-seq.int(a, b)], c(nova, "", paste0("Recorte comum às linhas desta tabela — ", paste(notas, collapse = "; "), "."), ""), after = a - 1L)
  }
  linhas
}
'''


def apply_module(module: str) -> str:
    """Aplica apenas os ajustes de projeção ao módulo efetivo da v3.0.10."""
    for old, new in _MODULE_REVISIONS:
        module = replace_once(module, old, new)
    return module + "\n" + _HELPERS + "\n"


_MODULE_REVISIONS = (
    # Calendário cíclico por dia/mês; eixo vertical mantém o ano real.
    (
        '''  cal[,mes:=factor(format(data_coleta,"%m"),levels=sprintf("%02d",1:12),labels=month.abb)]
  p<-ggplot2::ggplot(cal[!is.na(data_coleta)],ggplot2::aes(x=data_coleta,y=factor(ANO),color=form_veg))+''',
        '''  cal[,data_fase:=as.Date(paste0("2000-",format(data_coleta,"%m-%d")),format="%Y-%m-%d")]
  p<-ggplot2::ggplot(cal[!is.na(data_fase)],ggplot2::aes(x=data_fase,y=factor(ANO),color=form_veg))+''',
    ),
    (
        '''    ggplot2::theme_minimal()+ggplot2::labs(x="Data efetiva das coletas",y="Ano",color="Formação",title="Época de amostragem por coleta",caption="Cada ponto é uma coleta; reamostragens preservadas. Não representa contraste sazonal ou teste de hipótese.")''',
        '''    ggplot2::scale_x_date(date_breaks="1 month",date_labels="%d/%m",limits=as.Date(c("2000-01-01","2000-12-31")))+
    ggplot2::scale_color_discrete(labels=function(x)monitora_relatorio_rotulo_formacao(x,TRUE))+
    ggplot2::theme_minimal()+ggplot2::labs(x="Dia e mês da coleta",y="Ano da campanha",color="Formação",title="Época de amostragem por coleta",caption="Cada ponto é uma coleta; reamostragens preservadas.\nO eixo horizontal representa o ciclo anual; a data completa consta nos produtos analíticos.")''',
    ),
    # Siglas presentes em evidência estatística e respectivos significados.
    (
        "c('LB','AUM','RED','EST','INC','PAR','MUD','EST-C','H','IC'",
        "c('LB','IND','AUM','RED','EST','INC','PAR','MUD','EST-C','H','IC'",
    ),
    (
        ' LB="linha de base acumulada",AUM=',
        ' LB="linha de base acumulada",IND="indisponível (LB IND: linha de base indisponível)",AUM=',
    ),
    (
        'LB = linha de base acumulada; AUM/RED/EST/INC/PAR = aumento/redução/estabilidade/inconclusivo/pares insuficientes; MUD/EST-C = mudança/estabilidade da composição; H = distância de Hellinger.',
        'LB = linha de base acumulada; LB IND = linha de base indisponível; NE = não estimável; NA = valor não disponível. AUM/RED/EST/INC/PAR = aumento/redução/estabilidade/inconclusivo/pares insuficientes; MUD/EST-C = mudança/estabilidade da composição; H = distância de Hellinger.',
    ),
    # A medição física final e o manifesto usam a altura real de cada página.
    # Se a página compacta não couber, conserva-se a página original medida.
    (
        '''  medir <- function(obj) {
    dev <- tempfile(fileext = ".png")
    grDevices::png(dev, width = largura, height = altura_max, units = "in", res = 300, type = "cairo")''',
        '''  medir <- function(obj, altura = altura_max) {
    dev <- tempfile(fileext = ".png")
    grDevices::png(dev, width = largura, height = altura, units = "in", res = 300, type = "cairo")''',
    ),
    (
        'cab_h >= altura_max * 25.4 - 15)',
        'cab_h >= altura * 25.4 - 15)',
    ),
    (
        '''  medidas <- lapply(objetos, medir)
  if (!all(vapply(medidas, function(v) isTRUE(v$fit), logical(1L)))) stop("Uma pagina final nao passou na verificacao fisica.", call. = FALSE)''',
        '''  medidas <- lapply(objetos, medir)
  if (!all(vapply(medidas, function(v) isTRUE(v$fit), logical(1L)))) stop("Uma pagina final nao passou na verificacao fisica.", call. = FALSE)
  alturas <- rep(altura_max, n)
  for (i in seq_len(n)) {
    linhas <- nrow(unique(objetos[[i]]$dados[, .(.form, .ind)]))
    alvo <- min(altura_max, max(3.8, 2.6 + 0.48 * linhas))
    if (alvo >= altura_max) next
    reduzida <- tryCatch(medir(objetos[[i]], altura = alvo), error = function(e) NULL)
    if (!is.null(reduzida) && isTRUE(reduzida$fit)) {
      medidas[[i]] <- reduzida
      alturas[[i]] <- alvo
    }
  }''',
    ),
    (
        'width = largura, height = altura_max, dpi = 300, bg = "white", limitsize = FALSE)',
        'width = largura, height = alturas[[i]], dpi = 300, bg = "white", limitsize = FALSE)',
    ),
    (
        'fonte_pt = fonte_min_pt, largura_pol = largura, altura_pol = altura_max), m))',
        'fonte_pt = fonte_min_pt, largura_pol = largura, altura_pol = alturas[[i]]), m))',
    ),
    # A figura de esforço já contém a UC na função geradora e mantém todas UAs.
    (
        '''    x = factor(ANO),
    y = n_UAs_amostradas,
    fill = formacao_label''',
        '''    x = ANO,
    y = n_UAs_amostradas,
    fill = formacao_label''',
    ),
    (
        '''    title = "Esforço amostral por ano e formação",
    subtitle = "Contagem de UAs com pontos amostrais válidos em registros_corrig"''',
        '''    title = paste(strwrap(paste("Esforço amostral —", uc), width = 60L), collapse = "\\n"),
    subtitle = if (data.table::uniqueN(esforco_plot$formacao_label) == 1L)
      paste0("Formação: ", unique(esforco_plot$formacao_label)) else NULL''',
    ),
    (
        '''  arq_esforco <- monitora_relatorios_analiticos_caminho_figura(''',
        '''  p_esforco <- p_esforco + ggplot2::scale_x_continuous(breaks = seq.int(min(esforco_plot$ANO), max(esforco_plot$ANO)))
  if (data.table::uniqueN(esforco_plot$formacao_label) == 1L)
    p_esforco <- p_esforco + ggplot2::theme(legend.position = "none")
  arq_esforco <- monitora_relatorios_analiticos_caminho_figura(''',
    ),
    (
        '''    cob_material = cob_material
  )
  auditoria_estatistica_graficos''',
        '''    cob_material = cob_material,
    nome_uc = uc
  )
  auditoria_estatistica_graficos''',
    ),
)


def apply_script(script: str) -> str:
    """Ajusta chamadas e séries gráficas no autônomo, sem tocar seu payload."""
    for old, new in _SCRIPT_REVISIONS:
        script = replace_once(script, old, new)
    return script


_SCRIPT_REVISIONS = (
    # Distinção visual mais clara entre material vegetal e solo/rochas.
    ('    solo_nu = "#C49A56",', '    solo_nu = "#52758A",'),
    # Mapas: ampliar símbolos e rótulos dos setores sem recobrir outras UAs.
    (
        '''    cex = 1.35
  )
  if (!is.null(tema) && isTRUE(tema$rotular)) {''',
        '''    cex = if (is.null(tema)) 1.35 else 1.55
  )
  if (!is.null(tema) && isTRUE(tema$rotular)) {''',
    ),
    (
        '''      label<-sub("_.*$","",uas$UA[i]);xx<-xy_meio[i,1]; yy<-xy_meio[i,2]+.015*altura
      ww<-graphics::strwidth(label,cex=.65)*1.12;hh<-graphics::strheight(label,cex=.65)*1.5
      box<-c(xx-ww/2,xx+ww/2,yy-hh/2,yy+hh/2)
      if(any(vapply(boxes,function(z)box[1]<z[2]&&box[2]>z[1]&&box[3]<z[4]&&box[4]>z[3],logical(1))))next
      boxes[[length(boxes)+1L]]<-box
      for (dx in c(-1,1)) for (dy in c(-1,1)) graphics::text(xx+dx*.0007*largura,yy+dy*.0007*altura,label,cex=.65,col="#172b36")
      graphics::text(xx,yy,label,cex=.65,col="white")''',
        '''      label <- sub("_.*$", "", uas$UA[i]); fonte_rotulo <- .82
      ww <- graphics::strwidth(label, cex=fonte_rotulo)*1.12
      hh <- graphics::strheight(label, cex=fonte_rotulo)*1.5
      dx <- max(ww/2 + .008*largura, .018*largura)
      dy <- max(hh/2 + .008*altura, .018*altura)
      candidatos <- cbind(xy_meio[i,1]+c(0,0,dx,-dx), xy_meio[i,2]+c(dy,-dy,0,0))
      for (j in seq_len(nrow(candidatos))) {
        xx <- candidatos[j,1L]; yy <- candidatos[j,2L]
        box <- c(xx-ww/2,xx+ww/2,yy-hh/2,yy+hh/2)
        if (box[1]<=xmin_rgb || box[2]>=xmax_rgb || box[3]<=ymin_rgb || box[4]>=ymax_rgb) next
        if (any(vapply(boxes,function(z)box[1]<z[2]&&box[2]>z[1]&&box[3]<z[4]&&box[4]>z[3],logical(1)))) next
        if (any(xy_meio[,1]>=box[1] & xy_meio[,1]<=box[2] & xy_meio[,2]>=box[3] & xy_meio[,2]<=box[4], na.rm=TRUE)) next
        boxes[[length(boxes)+1L]] <- box
        for (sx in c(-1,1)) for (sy in c(-1,1)) graphics::text(xx+sx*.0007*largura,yy+sy*.0007*altura,label,cex=fonte_rotulo,col="#172b36")
        graphics::text(xx,yy,label,cex=fonte_rotulo,col="white")
        break
      }''',
    ),
    # Redução de painéis da época em que nenhum contraste é estimável.
    (
        'Influência do calendário e sensibilidade da linha de base. O primeiro painel mostra a associação descritiva entre calendário e médias anuais ajustadas para UAs (R² ajustado; valores negativos mantidos). O segundo mostra quanto o contraste do ano-alvo se desloca ao trocar a referência histórica completa pelas referências indicadas, nas mesmas UAs. Barras: IC95% condicionais aos anos observados, não evidência causal. NE: não estimável. Todos os indicadores são de cobertura; valores e métodos completos nos arquivos epoca_*.',
        'Época de amostragem e sensibilidade da linha de base. Quando estimáveis, a associação descritiva entre época e médias anuais ajustadas para UAs (R² ajustado, incluindo valores negativos) e o deslocamento do contraste ao trocar a referência histórica nas mesmas UAs são representados com IC95% condicionais aos anos observados. NE indica análise não estimável; o suporte e o motivo são explicitados. Os indicadores são de cobertura. A interpretação permanece descritiva.',
    ),
    (
        '''    serie = "Associação global", n = paste0(n_anos, " anos; ", n_UAs, " UAs"), motivo = status)]''',
        '''    serie = "Associação global", n = paste0(n_anos, ifelse(n_anos == 1L, " ano; ", " anos; "), n_UAs, ifelse(n_UAs == 1L, " UA", " UAs")), motivo = status)]''',
    ),
    (
        '''    serie = paste0("Referência ", corte, "–", ano_alvo - 1L), n = paste0(n_UAs, " UAs"))]''',
        '''    serie = paste0("Referência ", corte, "–", ano_alvo - 1L), n = paste0(n_UAs, " UAs"), motivo = status)]''',
    ),
    (
        '''  p <- ggplot2::ggplot(z, ggplot2::aes(y = y, colour = serie)) +
    ggplot2::geom_vline(xintercept = 0, colour = "#b4bec2", linewidth = .4)''',
        '''  compacto <- monitora_v311_resumo_ne_epoca(z)
  if (length(compacto$linhas) && !nrow(compacto$dados)) {
    texto <- paste(compacto$linhas, collapse = "\\n")
    p <- ggplot2::ggplot() + ggplot2::annotate("text", x=0, y=1, label=texto, hjust=0, vjust=1, size=3.9, lineheight=1.15) +
      ggplot2::coord_cartesian(xlim=c(0,1),ylim=c(0,1),clip="off") +
      ggplot2::labs(title="Época de amostragem e linha de base — suporte das análises", caption="NE = não estimável. As médias observadas e seus denominadores permanecem nos produtos analíticos.") +
      ggplot2::theme_void(base_size=12) + ggplot2::theme(plot.margin=ggplot2::margin(10,10,10,10),plot.title=ggplot2::element_text(face="bold",colour="#174B3B"),plot.caption=ggplot2::element_text(hjust=0))
    ggplot2::ggsave(arquivo, plot=p, width=10, height=max(2.8,1.3+.22*length(compacto$linhas)), dpi=160, bg="white")
    return(invisible(z))
  }
  p <- ggplot2::ggplot(compacto$dados, ggplot2::aes(y = y, colour = serie)) +
    ggplot2::geom_vline(xintercept = 0, colour = "#b4bec2", linewidth = .4)''',
    ),
    (
        '''  ggplot2::ggsave(arquivo, plot = p, width = 10, height = 7.6, dpi = 160, bg = "white")
  invisible(z)''',
        '''  altura_epoca <- if (length(compacto$linhas)) min(7.6, max(4.7, 3 + .28*nrow(unique(compacto$dados[, .(linha,painel)])) + .16*length(compacto$linhas))) else 7.6
  ggplot2::ggsave(arquivo, plot = p, width = 10, height = altura_epoca, dpi = 160, bg = "white")
  invisible(z)''',
    ),
    (
        '''    caption = "Associação não é causa. ICs condicionais às campanhas observadas; não representam anos futuros.\\nContribuição específica da época: consultar diagnóstico de sobreposição, não inferir do R² global.") +''',
        '''    caption = paste(c(compacto$linhas, "Associação não é causa. ICs condicionais às campanhas observadas; não representam anos futuros.",
      "Contribuição específica da época: consultar diagnóstico de sobreposição, não inferir do R² global."), collapse="\\n")) +''',
    ),
    (
        '''  gerar_paineis_inferenciais = TRUE
) {
  dir.create(dir_figuras, recursive = TRUE, showWarnings = FALSE)''',
        '''  gerar_paineis_inferenciais = TRUE,
  nome_uc = NULL
) {
  dir.create(dir_figuras, recursive = TRUE, showWarnings = FALSE)''',
    ),
    (
        '''    gerar_paineis_inferenciais = FALSE
    )''',
        '''    gerar_paineis_inferenciais = FALSE,
    nome_uc = unique(as.character(serie_ano$UC))
    )''',
    ),
    (
        '''      quebrar_legenda("Linha de base transversal; sem símbolo ou inferência temporal."),''',
        '''      quebrar_legenda("Estado observado em uma campanha; sem símbolo ou inferência temporal."),''',
    ),
    (
        '''      "Na segunda posição, △/▽ indicam mudança em relação à linha de base e só são exibidos quando aplicáveis."''',
        '''      "Na segunda posição, △/▽ indicam mudança em relação à linha de base e só são exibidos quando aplicáveis. LB IND = linha de base indisponível; NE = não estimável."''',
    ),
    # Título do dispositivo identifica a UC. Uma formação não precisa de
    # etiqueta de faceta repetida, desde que seu nome fique no subtítulo.
    (
        '''    subtitulo_atual <- p$labels$subtitle
    if (!is.null(titulo_atual)''',
        '''    subtitulo_atual <- p$labels$subtitle
    if (length(nome_uc) == 1L && !is.na(nome_uc) && nzchar(nome_uc))
      subtitulo_atual <- paste(c(nome_uc, subtitulo_atual), collapse = " — ")
    formas_visiveis <- unique(as.character(p$data$Formação))
    formas_visiveis <- formas_visiveis[!is.na(formas_visiveis) & nzchar(formas_visiveis)]
    uma_formacao <- length(formas_visiveis) == 1L && inherits(p$facet, "FacetWrap")
    if (uma_formacao)
      subtitulo_atual <- paste(c(paste0("Formação: ", formas_visiveis), subtitulo_atual), collapse = " — ")
    if (!is.null(titulo_atual)''',
    ),
    (
        '      strip.text = ggplot2::element_text(face = "bold"),\n      plot.margin = ggplot2::margin(t = 10, r = 12, b = 10, l = 12)',
        '      strip.text = if (uma_formacao) ggplot2::element_blank() else ggplot2::element_text(face = "bold"),\n      plot.margin = ggplot2::margin(t = 10, r = 12, b = 10, l = 12)',
    ),
    # Não conectar observações por linha através de anos não amostrados.
    (
        '''    p_categ <- p_categ + ggplot2::geom_line(
      linewidth = 0.75,
      alpha = 0.9
    )''',
        '''    p_categ <- p_categ + ggplot2::geom_line(
      data = monitora_v311_segmentos_serie(categ),
      ggplot2::aes(group = interaction(Categoria, bloco_serie)),
      linewidth = 0.75,
      alpha = 0.9
    )''',
    ),
    (
        '''    ggplot2::facet_wrap(~Formação, ncol = 1L) +
    ggplot2::scale_x_continuous(
      breaks = sort(unique(categ$ANO)),''',
        '''    monitora_v311_faceta_serie(categ, ncol = 1L) +
    ggplot2::scale_x_continuous(
      breaks = seq.int(min(categ$ANO), max(categ$ANO)),''',
    ),
    (
        '''        "Cobertura vegetal das categorias gerais na linha de base"''',
        '''        "Cobertura vegetal das categorias gerais na campanha observada"''',
    ),
    (
        '''    p_exot <- p_exot + ggplot2::geom_line(linewidth = 0.75)''',
        '''    p_exot <- p_exot + ggplot2::geom_line(data = monitora_v311_segmentos_serie(exot),
      ggplot2::aes(group = interaction(Categoria, bloco_serie)), linewidth = 0.75)''',
    ),
    (
        '''    ggplot2::facet_wrap(~Formação) +
    ggplot2::scale_x_continuous(
      breaks = sort(unique(exot$ANO)),''',
        '''    monitora_v311_faceta_serie(exot) +
    ggplot2::scale_x_continuous(
      breaks = seq.int(min(exot$ANO), max(exot$ANO)),''',
    ),
    (
        '''        "Linha de base: média e IC95% entre UAs; somente categorias com ocorrência"''',
        '''        "Campanha observada: média e IC95% entre UAs; somente categorias com ocorrência"''',
    ),
    (
        '''    if (data.table::uniqueN(x$ANO) > 1L) p <- p + ggplot2::geom_line(linewidth = 0.72, alpha = 0.9)''',
        '''    if (data.table::uniqueN(x$ANO) > 1L) p <- p + ggplot2::geom_line(
      data = monitora_v311_segmentos_serie(x), ggplot2::aes(group = interaction(Categoria, bloco_serie)),
      linewidth = 0.72, alpha = 0.9)''',
    ),
    (
        '''      ggplot2::facet_wrap(~Formação) +
      ggplot2::scale_x_continuous(
        breaks = sort(unique(x$ANO)),''',
        '''      monitora_v311_faceta_serie(x) +
      ggplot2::scale_x_continuous(
        breaks = seq.int(min(x$ANO), max(x$ANO)),''',
    ),
    (
        '''  conteudo <- monitora_v306_notas_finais(conteudo)
  editorial <- monitora_relatorios_analiticos_numerar(conteudo, dir_relatorio)''',
        '''  conteudo <- monitora_v306_notas_finais(conteudo)
  conteudo <- monitora_v311_tabelas_compactas(conteudo)
  editorial <- monitora_relatorios_analiticos_numerar(conteudo, dir_relatorio)''',
    ),
)

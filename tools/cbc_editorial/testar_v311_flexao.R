# Teste focal da transformação de flexão textual do M2.
# Uso: Rscript testar_v311_flexao.R <M2 r03> <M2 transformado>
#      <autônomo r03> <diretório APAI> <diretório PNE> <recibo txt>
args <- commandArgs(TRUE)
stopifnot(length(args) == 6L)
suppressPackageStartupMessages(library(data.table))
old <- parse(args[[1L]], keep.source=FALSE, encoding="UTF-8")
new <- parse(args[[2L]], keep.source=FALSE, encoding="UTF-8")
is_function_assignment <- function(z) {
  is.call(z) && length(z) == 3L && identical(z[[1L]], as.name("<-")) &&
    is.symbol(z[[2L]]) && is.call(z[[3L]]) && identical(z[[3L]][[1L]], as.name("function"))
}
assignment_name <- function(z) if (is_function_assignment(z)) as.character(z[[2L]]) else ""
new_names <- vapply(new, assignment_name, "")
helper_index <- which(new_names == "monitora_v311_flexao_quantidade")
stopifnot(length(helper_index) == 1L, length(new) == length(old) + 1L)
new_without_helper <- new[-helper_index]
changed <- which(!vapply(seq_along(old), function(i) identical(old[[i]], new_without_helper[[i]]), logical(1)))
changed_names <- vapply(old[changed], assignment_name, "")
wrapped <- changed[changed_names==""]
stopifnot(length(wrapped)==1L,
  identical(old[[wrapped]][[2L]], as.name("MONITORA_V308_DEFINICAO_RELATORIO")),
  identical(new_without_helper[[wrapped]][[2L]], old[[wrapped]][[2L]]))
old_wrapped <- as.list(old[[wrapped]][[3L]][[2L]])[-1L]
new_wrapped <- as.list(new_without_helper[[wrapped]][[3L]][[2L]])[-1L]
stopifnot(length(old_wrapped)==length(new_wrapped))
changed_wrapped <- which(!vapply(seq_along(old_wrapped),
  function(i) identical(old_wrapped[[i]], new_wrapped[[i]]), logical(1L)))
stopifnot(length(changed_wrapped)==1L,
  identical(assignment_name(old_wrapped[[changed_wrapped]]),"monitora_relatorios_analiticos_gerar"))
changed_names[changed_names==""] <- "monitora_relatorios_analiticos_gerar"
stopifnot(identical(sort(changed_names), sort(c("monitora_v306_classes", "monitora_v306_series",
  "monitora_v306_amplo", "monitora_relatorios_analiticos_gerar"))))
# Carrega somente atribuições de funções. Nenhum fluxo do autônomo é executado.
outer <- parse(args[[3L]], keep.source=FALSE, encoding="UTF-8")
stopifnot(length(outer) == 1L)
outer_functions <- c("monitora_relatorio_rotulo_formacao", "monitora_relatorios_analiticos_rotulo_categoria", "monitora_relatorios_analiticos_inicial_maiuscula")
localizar <- function(x, alvo) {
  if (!is.call(x) && !is.expression(x) && !is.pairlist(x)) return(list())
  if (is_function_assignment(x) && assignment_name(x) %in% alvo) return(list(x))
  if(is.pairlist(x)) return(list())
  unlist(lapply(as.list(x), function(v) if(identical(v,quote(expr=))) list() else localizar(v,alvo)), recursive=FALSE)
}
externas <- localizar(outer, outer_functions)
stopifnot(identical(sort(unname(vapply(externas,assignment_name,""))),sort(outer_functions)))
env_from <- function(expressions) {
  e <- new.env(parent=globalenv())
  for (f in externas) eval(f,e)
  for (f in expressions) if (is_function_assignment(f)) eval(f, e)
  definicao <- if (identical(expressions,old)) old_wrapped else new_wrapped
  for(f in definicao) if(is_function_assignment(f)) eval(f,e)
  e
}
a <- env_from(old)
b <- env_from(new)

stopifnot(identical(b$monitora_v311_flexao_quantidade(c(0L,1L,2L), "UA", "UAs"),
  c("0 UAs", "1 UA", "2 UAs")))
empty <- data.frame(classe=character())
stopifnot(identical(a$monitora_v306_classes(empty,"classe"), b$monitora_v306_classes(empty,"classe")))
classes <- c("aumento", "reducao", "inconclusivo","pares_insuficientes",
  "estabilidade_equivalente","mudanca_composicao","estabilidade_composicional",NA_character_)
singular <- b$monitora_v306_classes(data.frame(classe=classes),"classe")
plural <- b$monitora_v306_classes(data.frame(classe=rep(classes,each=2L)),"classe")
stopifnot(all(vapply(c("1 aumento","1 redução","1 resultado inconclusivo","1 resultado com pares insuficientes",
  "1 resultado de estabilidade/equivalência","1 mudança de composição","1 resultado de estabilidade composicional",
  "1 resultado sem classificação"), grepl, logical(1L), x=singular, fixed=TRUE)))
stopifnot(all(vapply(c("2 aumentos","2 reduções","2 resultados inconclusivos","2 resultados com pares insuficientes",
  "2 resultados de estabilidade/equivalência","2 mudanças de composição","2 resultados de estabilidade composicional",
  "2 resultados sem classificação"), grepl, logical(1L), x=plural, fixed=TRUE)))

# Executa a expressão verdadeira do resumo executivo de cada AST, sem rodar
# o gerador de dados. As contagens devem ser idênticas e só os termos flexionam.
resumo_expressao <- function(e) {
  buscar <- function(x) {
    if(!is.call(x)) return(list())
    if(length(x)==3L && identical(x[[1L]],as.name("<-")) &&
        identical(x[[2L]],as.name("resumo_exec"))) return(list(x))
    unlist(lapply(as.list(x),function(v) if(identical(v,quote(expr=))) list() else buscar(v)),
      recursive=FALSE)
  }
  alvo <- Filter(function(x) "resumo_abertura" %in% all.names(x[[3L]]), buscar(body(e$monitora_relatorios_analiticos_gerar)))
  stopifnot(length(alvo)==1L)
  alvo[[1L]][[3L]]
}
resumo <- function(e,d) {
  f <- new.env(parent=e)
  f$resumo_abertura <- "Abertura"
  f$evid <- d
  f$tem_serie_temporal <- nrow(d)>0L
  eval(resumo_expressao(e), f)[[2L]]
}
classes_resumo <- c("aumento","reducao","estabilidade_equivalente","inconclusivo","pares_insuficientes")
for (n in 0:2) {
  d <- data.frame(classe_mudanca=if(n==0L) NA_character_ else rep(classes_resumo,n))
  gera <- resumo(b,d)
  stopifnot(length(regmatches(gera,gregexpr(paste0("(?<![0-9])",n," "),gera,perl=TRUE))[[1L]])==5L)
  if(n==1L) stopifnot(grepl("1 aumento, 1 redução, 1 resultado de estabilidade/equivalência, 1 resultado inconclusivo e 1 resultado com pares insuficientes",gera,fixed=TRUE))
  if(n==2L) stopifnot(grepl("2 aumentos, 2 reduções, 2 resultados de estabilidade/equivalência, 2 resultados inconclusivos e 2 resultados com pares insuficientes",gera,fixed=TRUE))
}
stopifnot(identical(resumo(a,data.frame(classe_mudanca=character())),resumo(b,data.frame(classe_mudanca=character()))))

# Extrai apenas figuras relevantes dos documentos já gerados. São as entradas
# reais da função de narrativa, com os CSVs originais preservados.
amostra <- function(e,p) {
  md <- readLines(file.path(p,"analitico_detalhado.md"),encoding="UTF-8",warn=FALSE)
  figuras <- grep('^<figure.*(esforco_amostral_temporal[.]png|esforco_incremental_grupos_ano_entrada[.]png|evidencia_estatistica_formas_vida_nativas_|cobertura_formas_vida_exoticas_serie_temporal[.]png|proporcao_formas_exoticas_serie_temporal[.]png|queimas prescritas[.]|Cobertura vegetal e observações anteriores)',md,value=TRUE)
  stopifnot(length(figuras)>=1L)
  e$monitora_v306_amplo(figuras,p)
}
amostras <- list()
for (i in 4:5) {
  p <- args[[i]]
  before <- amostra(a,p)
  after <- amostra(b,p)
  stopifnot(length(before)==length(after))
  dif <- which(before!=after)
  stopifnot(length(dif)>0L)
  # Os próprios títulos, caminhos de figuras e a marca de revisão não mudam.
  stopifnot(identical(grep("^<figure",before,value=TRUE),grep("^<figure",after,value=TRUE)),
    identical(tail(before,1L),tail(after,1L)))
  tag <- if(i==4L) "APAI" else "PNE"
  if (tag=="APAI") {
    stopifnot(any(grepl("1 UAs — Amostrada em uma campanha",before,fixed=TRUE)),
      any(grepl("1 UA — Amostrada em uma campanha",after,fixed=TRUE)),
      any(grepl("2026: 1 UAs",before,fixed=TRUE)),
      any(grepl("2026: 1 UA.",after,fixed=TRUE)),
      any(grepl("1 aumentos",before,fixed=TRUE)),
      any(grepl("1 aumento;",after,fixed=TRUE)),
      any(grepl("39 a 40",after,fixed=TRUE)))
  } else {
    stopifnot(any(grepl("1 anos: 2026",before,fixed=TRUE)),
      any(grepl("uma única campanha (2026), com 26 UAs amostradas",after,fixed=TRUE)),
      !any(grepl("26 a 26",after,fixed=TRUE)))
  }
  evid <- fread(file.path(p,"nar_contrastes.csv"))
  if(nrow(evid)){
    stopifnot("classe_mudanca" %in% names(evid))
    contar <- function(t) regmatches(t,gregexpr("[0-9]+",t))[[1L]]
    stopifnot(identical(contar(resumo(a,evid)),contar(resumo(b,evid))))
  }
  amostras[[tag]] <- c(tag, unlist(lapply(dif,function(j)c(paste0("ANTES: ",before[[j]]),paste0("DEPOIS: ",after[[j]])))),
    if(nrow(evid)) c(paste0("RESUMO ANTES: ",resumo(a,evid)),paste0("RESUMO DEPOIS: ",resumo(b,evid))) else character())
}

# Prova de campanha única com uma única UA, isolada em dados temporários.
tmp <- tempfile("flexao_")
dir.create(tmp)
fwrite(data.table(ANO=2026L,n_UAs_amostradas=1L), file.path(tmp,"esforco_amostral_por_uc_ano.csv"))
fwrite(data.table(n_anos_amostrados=1L,primeiro_ano=2026L), file.path(tmp,"continuidade_uas.csv"))
fwrite(data.table(ANO=2026L,n_UAs_entrantes=1L,n_UAs_retidas_do_ano_anterior=0L,
  n_UAs_ausentes_desde_ano_anterior=0L,n_UAs_retornantes=0L), file.path(tmp,"esforco_incremental_entrada_retencao_retorno.csv"))
fixture <- c('<figure><img src="figuras/esforco_amostral_temporal.png"></figure>',
  '<figure><img src="figuras/esforco_incremental_grupos_ano_entrada.png"></figure>')
out <- b$monitora_v306_amplo(fixture,tmp)
stopifnot(any(grepl("uma única campanha (2026), com 1 UA amostrada.",out,fixed=TRUE)),
  any(grepl("1 UA — Amostrada em todas as campanhas",out,fixed=TRUE)),
  any(grepl("1 UA aparece no primeiro ano observado",out,fixed=TRUE)))
unlink(tmp,recursive=TRUE)
writeLines(c("PASS AST: 1 novo helper, 4 funções textuais alteradas; demais expressões idênticas.",
  paste("Funções:",paste(changed_names,collapse=", ")),
  "PASS contagens/flexões 0, 1, 2; classes conhecidas e sem classificação; resumo geral; campanha única com uma UA.",
  unlist(amostras,use.names=FALSE)),args[[6L]],useBytes=TRUE)
cat("PASS: AST, funções de classe, resumo e narrativa APAI/PNE, campanha única com uma UA.\n")

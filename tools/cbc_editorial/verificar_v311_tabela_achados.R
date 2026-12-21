# Verifica a mudança focal dos rótulos com dados e tabela Markdown EEP r03.
# Rscript --vanilla verificar_v311_tabela_achados.R M2_original M2_transformado script_autonomo indice.csv relatorio.md
args <- commandArgs(TRUE)
stopifnot(length(args)==5L)
carregar <- function(p) {
  expr <- parse(p,encoding="UTF-8")
  idx <- which(vapply(expr,function(e)is.call(e) && identical(e[[1L]],as.name("<-")) &&
    identical(e[[2L]],as.name("MONITORA_V308_DEFINICAO_RELATORIO")),logical(1L)))
  stopifnot(length(idx)==1L)
  env <- new.env(parent=globalenv())
  eval(expr[[idx]],env)
  eval(env$MONITORA_V308_DEFINICAO_RELATORIO,env)
  list(expr=expr,idx=idx,corpo=as.list(body(env$monitora_relatorios_analiticos_gerar)))
}
definicao <- function(corpo,nome,chamada=NULL) {
  idx <- which(vapply(corpo,function(e)is.call(e) &&
    identical(e[[1L]],as.name("<-")) && identical(e[[2L]],as.name(nome)) &&
    (is.null(chamada) || (is.call(e[[3L]]) && identical(e[[3L]][[1L]],as.name(chamada)))),logical(1L)))
  stopifnot(length(idx)==1L)
  idx
}
a <- carregar(args[1L]);b <- carregar(args[2L])
stopifnot(a$idx==b$idx,identical(a$expr[-a$idx],b$expr[-b$idx]))
ia <- definicao(a$corpo,"tabela_achados")
ib <- definicao(b$corpo,"tabela_achados")
ic <- definicao(a$corpo,"conteudo_detalhado","c")
stopifnot(ia==ib,ic==definicao(b$corpo,"conteudo_detalhado","c"),
          identical(a$corpo[-c(ia,ic)],b$corpo[-c(ib,ic)]))
# Demonstra que as expressões das células, seleção e ordem em R são idênticas.
env <- new.env(parent=globalenv())
eval(a$corpo[[ia]],env);anterior <- env$tabela_achados
eval(b$corpo[[ib]],env);novo <- env$tabela_achados
ba <- as.list(body(anterior));bb <- as.list(body(novo))
stopifnot(identical(formals(anterior),formals(novo)),length(ba)==length(bb),
          identical(head(ba,-1L),head(bb,-1L)))
campos_a <- as.list(tail(ba,1L)[[1L]][[4L]])
campos_b <- as.list(tail(bb,1L)[[1L]][[4L]])
stopifnot(identical(unname(campos_a),unname(campos_b)))
# Usa os formatadores originais da candidata, sem avaliar o autônomo.
linhas <- readLines(args[3L],encoding="UTF-8",warn=FALSE)
for(nome in c("monitora_relatorios_analiticos_fmt_num","monitora_relatorios_analiticos_fmt_p")) {
  inicio <- grep(paste0("^",nome," <- function"),linhas)
  fim <- which(seq_along(linhas)>inicio & linhas=="}")[1L]
  stopifnot(length(inicio)==1L,is.finite(fim))
  eval(parse(text=linhas[inicio:fim]),env)
}
d <- data.table::fread(args[4L],encoding="UTF-8")
d[,categoria_label_relatorio:=categoria_label]
d[,prioridade_classe:=data.table::fcase(
  sensibilidade_esforco_incremental=="sensivel_a_composicao_painel",4L,
  classe_mudanca %in% c("aumento","reducao") & consistencia=="Convergente com a linha de base",1L,
  classe_mudanca %in% c("aumento","reducao"),2L,
  classe_mudanca=="estabilidade_equivalente",3L,
  classe_mudanca=="inconclusivo",4L,default=5L)]
env$evid_selecao <- d
table_a <- anterior(10L);table_b <- novo(10L)
nomes_antigos <- c("Formação","Métrica","Indicador","Período","Nº de UAs pareadas","Diferença (p.p.)",
  "IC95% (p.p.)","Valor de p ajustado","Interpretação","Consistência")
nomes_novos <- c("Formação","Métrica","Indicador","Período","n","Efeito (p.p.)",
  "IC95% (p.p.)","q","Classe","Consist.")
stopifnot(identical(names(table_a),nomes_antigos),identical(names(table_b),nomes_novos),
  nrow(table_a)==10L,ncol(table_a)==10L,identical(unname(as.list(table_a)),unname(as.list(table_b))))
# Compara as 100 células ao artefato EEP efetivamente emitido pela r03.
md <- readLines(args[5L],encoding="UTF-8",warn=FALSE)
pos <- grep("^Table: Tabela 11 — Seleção de resultados temporais e consistência da evidência",md)
stopifnot(length(pos)==1L)
inicio <- which(seq_along(md)>pos & startsWith(md,"|"))[1L]
fim <- inicio
while(fim<length(md) && startsWith(md[fim+1L],"|")) fim <- fim+1L
ler <- function(s)trimws(strsplit(s,"|",fixed=TRUE)[[1L]][-1L])
stopifnot(identical(ler(md[inicio]),nomes_antigos))
publicado <- do.call(rbind,lapply(md[(inicio+2L):fim],ler))
# Markdown remove espaços de alinhamento das células numéricas.
visivel <- function(t) matrix(trimws(as.matrix(t)),nrow=nrow(t),ncol=ncol(t))
stopifnot(identical(visivel(table_a),unname(publicado)),
          identical(visivel(table_b),unname(publicado)))
# Verifica diferença focal de montagem e nota: o restante da sequência do
# conteúdo detalhado permanece idêntico, e a nota só é emitida com linhas.
ca <- as.list(a$corpo[[ic]][[3L]])
cb <- as.list(b$corpo[[ic]][[3L]])
identificar <- function(v) which(vapply(v,function(e)
  any(grepl('id = "achados-temporais"',deparse(e),fixed=TRUE)),logical(1L)))
ta <- identificar(ca);tb <- identificar(cb)
stopifnot(length(ta)==1L,ta==tb,identical(ca[-ta],cb[-tb]))
env$tabela_achados <- novo
env$monitora_relatorios_analiticos_kable <- function(x,id)paste0(id,":",nrow(x))
env$tem_serie_temporal <- TRUE
texto <- eval(cb[[tb]],env)
stopifnot(length(texto)==2L,texto[1L]=="achados-temporais:10",
  grepl("n significa o número de unidades amostrais pareadas",texto[2L],fixed=TRUE),
  grepl("pontos percentuais",texto[2L],fixed=TRUE),
  grepl("q é o valor de p ajustado",texto[2L],fixed=TRUE),
  grepl("Classe corresponde à classificação estatística",texto[2L],fixed=TRUE),
  grepl("Consist. indica a consistência da evidência",texto[2L],fixed=TRUE),
  grepl("[[tabela:achados-temporais]]",texto[2L],fixed=TRUE))
env$evid_selecao <- d[0L]
stopifnot(length(eval(cb[[tb]],env))==1L)
env$tem_serie_temporal <- FALSE
stopifnot(identical(eval(cb[[tb]],env),""))
cat("OK: AST localizado, expressões e seleção idênticas, 100/100 células EEP r03 na ordem original, cabeçalhos reduzidos e nota completa condicional.\n")
# Prova focal das notas editoriais de NE, sem executar análise científica.
# Args: M2 r04 original, M2 transformado, pasta do relatório PNB, recibo.
args <- commandArgs(TRUE)
stopifnot(length(args)==4L)
old <- parse(args[[1L]], encoding="UTF-8", keep.source=FALSE)
new <- parse(args[[2L]], encoding="UTF-8", keep.source=FALSE)
stopifnot(length(old)==length(new))
changed <- which(!vapply(seq_along(old),function(i) identical(old[[i]],new[[i]]),logical(1L)))
stopifnot(length(changed)==1L,
  identical(old[[changed]][[2L]],as.name("monitora_v305_editorial")),
  identical(new[[changed]][[2L]],old[[changed]][[2L]]))
get_environment <- function(expressions) {
  e <- new.env(parent=globalenv())
  for(x in expressions) {
    if(is.call(x) && length(x)==3L && identical(x[[1L]],as.name("<-")) &&
        is.symbol(x[[2L]]) && is.call(x[[3L]]) && identical(x[[3L]][[1L]],as.name("function"))) eval(x,e)
  }
  # Captura o conteúdo das tabelas do glossário, sem escrever DOCX/PDF.
  e$monitora_relatorios_analiticos_kable <- function(x,id,...) {
    paste0("GLOSSÁRIO ",id,": ",paste(apply(x,1L,paste,collapse=" = "),collapse="; "))
  }
  e
}
a <- get_environment(old)
b <- get_environment(new)
stopifnot(identical(a$monitora_v305_siglas(),b$monitora_v305_siglas()),
  identical(unname(b$monitora_v305_siglas()["NE"]),"não estimável sob os critérios desta análise"))

real <- args[[3L]]
pn <- readLines(file.path(real,"analitico_detalhado.md"),encoding="UTF-8",warn=FALSE)
fig <- grep('^<figure.*src="figuras/epoca_linha_base_sintese[.]png"',pn,value=TRUE)
stopifnot(length(fig)==1L,grepl("NE indica análise não estimável",fig,fixed=TRUE))
tmp <- tempfile("nota_ne_")
dir.create(tmp)
dir.create(file.path(tmp,"figuras"))
stopifnot(file.copy(file.path(real,"figuras","epoca_linha_base_sintese.png"),
  file.path(tmp,"figuras","epoca_linha_base_sintese.png")))
inv <- file.path(real,"siglas_figuras.csv")
if(file.exists(inv)) stopifnot(file.copy(inv,file.path(tmp,"siglas_figuras.csv")))
prefix <- c("# Época","UAs e IC95% são descritos anteriormente.")
cases <- list(
  PNB_real=c(prefix,fig),
  recorte_NE=c("# Diagnóstico",'<figure><img src="figuras/sem_suporte.png"><figcaption>NE.</figcaption></figure>'),
  misto=c("# Diagnóstico",'<figure><img src="figuras/misto.png"><figcaption>NE e NA; IC95%; LB.</figcaption></figure>'),
  outras_siglas=c("# Diagnóstico",'<figure><img src="figuras/estimado.png"><figcaption>IC95% e LB.</figcaption></figure>'),
  tabela_NE=c("# Diagnóstico","<!-- monitora-tabela suporte -->","Table: Diagnóstico","| Situação | Valor |","|----------|-------|","| NE | NA |","","Fim da tabela."),
  NE_definida_prosa=c("# Diagnóstico","NE indica indisponibilidade.",'<figure><img src="figuras/misto.png"><figcaption>NE.</figcaption></figure>')
)
termo_original <- "não estimável sob os critérios desta análise (NE)"
termo_novo <- "NE identifica os resultados não estimáveis sob os critérios desta análise, quando indicado"
recibo <- c("PASS AST: 1 única função alterada, monitora_v305_editorial.",
  "Glossário de siglas inalterado; teste executa somente a função de geração editorial.")
for(nome in names(cases)) {
  x <- cases[[nome]]
  before <- a$monitora_v305_editorial(x,tmp,paste0(nome,"_antes"))
  after <- b$monitora_v305_editorial(x,tmp,paste0(nome,"_depois"))
  stopifnot(length(before)==length(after))
  notas <- grepl("<!-- monitora-nota-automatica -->",before,fixed=TRUE)
  alteraveis <- notas & grepl(termo_original,before,fixed=TRUE)
  esperado <- before
  esperado[alteraveis] <- gsub(termo_original,termo_novo,esperado[alteraveis],fixed=TRUE)
  stopifnot(identical(esperado,after))
  deve_alterar <- nome %in% c("PNB_real","recorte_NE","misto","tabela_NE")
  cat(nome, sum(alteraveis), "\n"); stopifnot(any(alteraveis)==deve_alterar)
  # As tabelas do glossário, todas as demais linhas e o CSV da auditoria
  # preservam significado, ordem, primeira ocorrência e contagem.
  fa <- file.path(tmp,paste0("siglas_",nome,"_antes.csv"))
  fb <- file.path(tmp,paste0("siglas_",nome,"_depois.csv"))
  stopifnot(identical(unname(tools::md5sum(fa)),unname(tools::md5sum(fb))))
  recibo <- c(recibo,paste0(nome,": PASS; notas modificadas=",sum(alteraveis)),
    paste0("ANTES: ",before[alteraveis]),paste0("DEPOIS: ",after[alteraveis]))
}
writeLines(recibo,args[[4L]],useBytes=TRUE)
unlink(tmp,recursive=TRUE)
cat("PASS: AST, figura PNB real, recortes NE/misto, demais siglas, tabela, NE definida no texto e auditorias idênticas.\n")

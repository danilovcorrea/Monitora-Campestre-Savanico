#!/usr/bin/env Rscript
suppressPackageStartupMessages({library(data.table); library(openxlsx); library(digest)})
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args)==3L)
candidato <- args[1L]; fixture <- args[2L]; destino <- args[3L]
stopifnot(file.exists(candidato), dir.exists(fixture), !dir.exists(destino))
linhas <- readLines(candidato, warn=FALSE, encoding="UTF-8")
amb <- new.env(parent=.GlobalEnv)
amb$MONITORA_GERAR_REGISTROS_VALIDADOS_IMPORTACAO_SISMONITORA <- TRUE
amb$MONITORA_SCRIPT_VERSAO <- "v3.0.11-candidata-uuid-qa"
amb$MONITORA_REGISTROS_VALIDADOS_GERADO <- TRUE
block <- function(inicio,fim,antes=0L) {
  a <- grep(paste0("^",inicio),linhas)-antes; b <- grep(paste0("^",fim),linhas)-1L
  stopifnot(length(a)==1L,length(b)==1L,a<b)
  eval(parse(text=linhas[a:b]),envir=amb)
}
block("monitora_validados_aliases_xlsform_historico <-","monitora_validados_derive_datetime <-")
block("monitora_importacao_sismonitora_modelo_sha256 <-","monitora_registros_validados_exportar <-",1L)
assert_error <- function(expr,pattern) {
  e <- tryCatch({force(expr);""},error=conditionMessage)
  if (!grepl(pattern,e,ignore.case=TRUE)) stop("Erro esperado não observado: ",e)
}
# Casos sintéticos mínimos: cabeçalho UUID raiz versus UUID ponto; conflito,
# raiz coincidente com coleta, UUID maiúsculo com campo uuid faltante, inclusão.
makeuuid <- function(i) sprintf("00000000-0000-4000-8000-%012d",i)
mini <- data.table(COLETA=rep(c("1","2","3"),each=101),
  `uuid (amostragem/registro)`=makeuuid(seq_len(303)),
  coleta_uuid=rep(makeuuid(9001:9003),each=101),
  UUID=c(rep(makeuuid(8001),101),makeuuid(102:202),rep(makeuuid(8003),101)),
  uuid=c(rep("",101),rep(makeuuid(8002),101),rep(makeuuid(8004),101)))
res <- amb$monitora_validados_uuid_raiz_original(mini)
stopifnot(all(res$valor[1:101]==makeuuid(8001)),all(res$valor[102:202]==makeuuid(8002)),all(!nzchar(res$valor[203:303])))
colisao <- copy(mini[1:101]); colisao[, UUID:=coleta_uuid]
stopifnot(all(!nzchar(amb$monitora_validados_uuid_raiz_original(colisao)$valor)))
trn <- copy(mini[1:101]); trn[, c("UUID","uuid","coleta_uuid","uuid (amostragem/registro)"):=list("","","","")]
stopifnot(all(amb$monitora_validados_uuid_valido(amb$monitora_validados_uuid_por_coleta_ou_sintetico(trn,"uuid")$valor)))
cat("OK: raiz genérica somente comum, aliases de ponto ignorados, colisão/conflito sem raiz, TRN permite fallback interno.\n")
# Fixture real PNM, preparada em área privada a partir das duas extrações de
# 2026 e duas fontes históricas para 5840. Rematerializa exclusivamente UUID
# de formulário no produto v310, mantendo pontos/coleta e toda a biologia.
source <- fread(file.path(fixture,"input","registros_corrig.csv"),colClasses="character",check.names=FALSE,encoding="UTF-8",showProgress=FALSE)
val <- fread(file.path(fixture,"fixture","registros_validados_v310.csv"),colClasses="character",check.names=FALSE,encoding="UTF-8",showProgress=FALSE)
policy_path <- file.path(fixture,"politica_uuid.csv")
policy <- fread(policy_path,colClasses="character")
stopifnot(nrow(source)==31209L,nrow(val)==31209L,nrow(policy)==309L,
  sum(policy$politica_uuid=="remover")==88L,sum(policy$politica_uuid=="preservar")==221L)
prior <- copy(val)
orig <- amb$monitora_validados_uuid_raiz_original(source)
mapa <- unique(data.table(coleta=source$COLETA,raiz=orig$valor))
stopifnot(nrow(mapa)==309L)
upd <- policy[politica_uuid=="preservar",coleta]
stopifnot(all(nzchar(mapa[coleta %in% upd,raiz])),all(!nzchar(mapa[!coleta %in% upd,raiz])))
# 42 coletas PNM 2022 recebem raiz comprovada. Verificar mapeamento real do
# ramo de produção, não somente a função de prova.
idx <- source$COLETA %in% upd
recovered <- amb$monitora_validados_uuid_por_coleta_ou_sintetico(source[idx],"uuid")
stopifnot(identical(recovered$valor,orig$valor[idx]))
val[coleta %in% upd,uuid:=mapa$raiz[match(coleta,mapa$coleta)]]
stopifnot(identical(val$coleta_uuid,prior$coleta_uuid),identical(val[["amostragem/registro/uuid"]],prior[["amostragem/registro/uuid"]]),
  identical(val[,setdiff(names(val),"uuid"),with=FALSE],prior[,setdiff(names(prior),"uuid"),with=FALSE]))
changed <- unique(val[uuid!=prior$uuid & coleta %in% upd,coleta]);stopifnot(length(changed)==221L)
actual <- val[coleta %in% upd]
amb$monitora_importacao_sismonitora_validar_identidades(actual)
amb$monitora_importacao_sismonitora_validar_fonte_uuid(actual,source)
# Um UUID sintético tem a mesma sintaxe; mesmo presente em 101 linhas, deve falhar.
wrong <- copy(actual[coleta==actual$coleta[1L]])
wrong[,uuid:=amb$monitora_validados_uuid_deterministico(paste0("coleta=",coleta[1L]),"uuid_deterministico")]
assert_error(amb$monitora_importacao_sismonitora_validar_fonte_uuid(wrong,source),"bloqueada")
assert_error(amb$monitora_importacao_sismonitora_validar_fonte_uuid(actual,NULL),"fonte")
# Não é permitido declarar todo o universo misto como atualização sem limpar IDs.
assert_error(amb$monitora_importacao_sismonitora_validar_fonte_uuid(val,source),"bloqueada")
cat("OK: 221 raízes PNM recuperadas (42 históricas de 2022), 22.321 pontos PRD preservados, 88 inclusões sem raiz comprovada.\n")
dir.create(file.path(destino,"01_produtos_dados"),recursive=TRUE)
dir.create(file.path(destino,"logs"))
canon <- file.path(destino,"01_produtos_dados","registros_validados.csv")
fwrite(val,canon,na="",bom=TRUE)
res_export <- amb$monitora_planilha_importacao_sismonitora_gerar(registros_validados=val,
  registros_corrig=source,output_dir=destino,log_dir=file.path(destino,"logs"),exec_id="uuid_v311_pnm_qa",
  schema=data.table(atributo=names(val)),fonte_csv=canon,remover_uuid=FALSE,caminho_politica=policy_path)
manifesto <- res_export$manifesto; aud <- res_export$auditoria
stopifnot(sum(manifesto$n_coletas)==309L,sum(manifesto$n_linhas_dados)==31209L,
  all(manifesto$sha256_manifesto_politica_uuid==digest(file=policy_path,algo="sha256")),
  setequal(aud$coleta,policy$coleta),nrow(aud)==309L,
  sum(manifesto[politica_uuid_aplicada=="remover",n_coletas])==88L,
  sum(manifesto[politica_uuid_aplicada=="preservar",n_coletas])==221L)
normalize <- function(x) {x<-as.character(x);x[is.na(x)]<-"";x}
for (i in seq_len(nrow(manifesto))) {
  m <- manifesto[i]; arq <- file.path(destino,"01_produtos_dados",m$produto)
  stopifnot(file.exists(arq),length(getSheetNames(arq))==3L)
  x <- read.xlsx(arq,sheet="Preenchimento",colNames=FALSE,skipEmptyRows=FALSE,skipEmptyCols=FALSE)
  headers<-unlist(x[1L,],use.names=FALSE)
  col_root <- which(headers=="uuid");col_point <- which(headers=="amostragem/registro/uuid")
  stopifnot(length(col_root)==1L,length(col_point)==1L,nrow(x)==m$n_linhas_dados+2L)
  root <- normalize(x[3:nrow(x),col_root]); point <- normalize(x[3:nrow(x),col_point]); group <- aud[produto==m$produto]
  if (m$politica_uuid_aplicada=="remover") {
    stopifnot(!any(nzchar(root)),!any(nzchar(point)),all(group$coleta %in% policy[politica_uuid=="remover",coleta]))
  } else {
    ex_root <- unlist(lapply(group$coleta,function(k)c(val[coleta==k,uuid][1L],rep("",100L))),use.names=FALSE)
    ex_point <- unlist(lapply(group$coleta,function(k){z<-val[coleta==k]; z[order(as.integer(get("amostragem/registro/ponto_amostral"))),get("amostragem/registro/uuid")]}),use.names=FALSE)
    stopifnot(identical(root,ex_root),identical(point,ex_point),all(group$coleta %in% upd))
  }
}
cat("OK: ",nrow(manifesto)," XLSX mistos particionados, 88 inclusões sem UUID, 221 PRD com raiz e pontos originais.\n",sep="")

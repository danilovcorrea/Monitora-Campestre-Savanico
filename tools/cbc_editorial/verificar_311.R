#!/usr/bin/env Rscript
# Verificação estrutural da candidata sem executar coleta/painel.
args <- commandArgs(TRUE)
stopifnot(length(args) == 3L)
origem <- normalizePath(args[1L], mustWork=TRUE)
candidata <- normalizePath(args[2L], mustWork=TRUE)
destino <- args[3L]
dir.create(destino,recursive=TRUE,showWarnings=FALSE)
suppressPackageStartupMessages(library(data.table))
source("tools/v308/carregar.R")
a <- monitora_v308_carregar(origem)
b <- monitora_v308_carregar(candidata)
sha <- function(p) digest::digest(file=p, algo="sha256", serialize=FALSE)
base_sha <- "1fd386ff440f5662bea06dd4f15e3f1fd4853492c3b0d1fab11156504d495b7b"
stopifnot(identical(sha(origem),base_sha))
funcoes <- function(e) {
 n <- ls(e,all.names=TRUE); n[vapply(n,function(k)is.function(e[[k]]),logical(1))]
}
fa <- funcoes(a); fb <- funcoes(b)
stopifnot(all(fa %in% fb))
igual <- function(k) identical(formals(a[[k]]),formals(b[[k]])) && identical(body(a[[k]]),body(b[[k]]))
alteradas <- fa[!vapply(fa,igual,logical(1))]
analiticas <- unique(c(grep("^monitora_stat_",fa,value=TRUE),
  intersect(fa,c("monitora_fogo_inferencia","monitora_clima_inferencia",
    "monitora_v30_calendario_diagnostico","monitora_v30_modelo_visitas",
    "monitora_painel_ano_inicial_filtrar_series","monitora_stat_comparar_linha_base",
    "monitora_stat_comparar_composicao_linha_base"))))
cat("Funções analíticas alteradas:", paste(analiticas[!vapply(analiticas,igual,logical(1))], collapse=", "), "\n")
cat("Funções alteradas:", paste(alteradas, collapse=", "), "\n")
stopifnot(all(vapply(analiticas,igual,logical(1))))
stopifnot(identical(a$monitora_validados_schema_embutido(),b$monitora_validados_schema_embutido()))
raw<-readBin(candidata,"raw",n=file.info(candidata)$size)
stopifnot(length(raw)<5000000L,length(raw)+sum(raw==as.raw(10))<5000000L)
recibo<-list(status="PASS",sha_base=sha(origem),sha_candidata=sha(candidata),funcoes_a=length(fa),funcoes_b=length(fb),
  funcoes_analiticas_inalteradas=length(analiticas),funcoes_alteradas=alteradas,funcoes_novas=setdiff(fb,fa),
  contrato_schema_inalterado=TRUE,funcoes_removidas=FALSE)
jsonlite::write_json(recibo,file.path(destino,"ESTRUTURA_CANDIDATA.json"),auto_unbox=TRUE,pretty=TRUE)
cat("PASS estrutura, ",length(analiticas)," funções analíticas idênticas; ",length(alteradas)," funções alteradas; ",length(setdiff(fb,fa))," novas.\n",sep="")
cat(paste(alteradas,collapse="\n"),"\n")

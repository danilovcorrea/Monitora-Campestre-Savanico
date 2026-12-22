#!/usr/bin/env Rscript
suppressPackageStartupMessages({library(data.table);library(openxlsx)})
args<-commandArgs(trailingOnly=TRUE);stopifnot(length(args)==3L)
linhas<-readLines(args[1],warn=FALSE,encoding="UTF-8")
amb<-new.env(parent=.GlobalEnv);amb$MONITORA_GERAR_REGISTROS_VALIDADOS_IMPORTACAO_SISMONITORA<-TRUE
amb$MONITORA_SCRIPT_VERSAO<-"v3.0.11-candidata-uuid-qa";amb$MONITORA_REGISTROS_VALIDADOS_GERADO<-TRUE
block<-function(a,b,antes=0L){i<-grep(paste0("^",a),linhas)-antes;j<-grep(paste0("^",b),linhas)-1L;stopifnot(length(i)==1L,length(j)==1L,i<j);eval(parse(text=linhas[i:j]),envir=amb)}
block("monitora_validados_aliases_xlsform_historico <-","monitora_validados_derive_datetime <-")
block("monitora_importacao_sismonitora_modelo_sha256 <-","monitora_registros_validados_exportar <-",1L)
casos<-list(FNB=list(ids=c("7585","7627"),campanha="Campanha-2023_VgCS"),RVSVOB=list(ids=c("10788","10789","10790"),campanha="Campanha-01-2023_VgCS"))
for(uc in names(casos)){
  c<-casos[[uc]];stage<-file.path(args[2],uc);dest<-file.path(args[3],uc);stopifnot(!dir.exists(dest))
  fonte<-fread(file.path(stage,"input","registros_corrig.csv"),colClasses="character",check.names=FALSE,encoding="UTF-8",showProgress=FALSE)[COLETA %in% c$ids]
  val<-fread(file.path(stage,"output","01_produtos_dados","registros_validados.csv"),colClasses="character",check.names=FALSE,encoding="UTF-8",showProgress=FALSE)[coleta %in% c$ids]
  stopifnot(nrow(fonte)==length(c$ids)*101L,nrow(val)==nrow(fonte),setequal(val$coleta,c$ids))
  fonte[,`:=`(CICLO="Ciclo-2023_VgCS",CAMPANHA=c$campanha)]
  val[,`:=`(ciclo="Ciclo-2023_VgCS",campanha=c$campanha)]
  old<-copy(val)
  root<-amb$monitora_validados_uuid_por_coleta_ou_sintetico(fonte,"uuid")$valor
  mapa<-unique(data.table(coleta=fonte$COLETA,raiz=root))
  stopifnot(nrow(mapa)==length(c$ids),all(nzchar(mapa$raiz)))
  val[,uuid:=mapa$raiz[match(coleta,mapa$coleta)]]
  stopifnot(identical(val[,setdiff(names(val),"uuid"),with=FALSE],old[,setdiff(names(old),"uuid"),with=FALSE]))
  # Injeção de registro de sintético na auditoria da sessão bloqueia o lote,
  # mesmo quando formato e correspondência coincidirem.
  amb$MONITORA_AUDITORIA_UUID_REGISTRO_SESSAO<-data.table(status="sintetizado_deterministicamente",valor_final=val[["amostragem/registro/uuid"]][1L])
  e<-tryCatch({amb$monitora_importacao_sismonitora_validar_fonte_uuid(val,fonte);""},error=conditionMessage)
  stopifnot(grepl("sintetizado",e));rm("MONITORA_AUDITORIA_UUID_REGISTRO_SESSAO",envir=amb)
  dir.create(file.path(dest,"01_produtos_dados"),recursive=TRUE);dir.create(file.path(dest,"logs"))
  canon<-file.path(dest,"01_produtos_dados","registros_validados.csv");fwrite(val,canon,na="",bom=TRUE)
  res<-amb$monitora_planilha_importacao_sismonitora_gerar(val,output_dir=dest,log_dir=file.path(dest,"logs"),exec_id=paste0("uuid_v311_",uc),schema=data.table(atributo=names(val)),fonte_csv=canon,remover_uuid=FALSE,registros_corrig=fonte,caminho_politica="")
  m<-res$manifesto;stopifnot(nrow(m)==1L,m$n_coletas==length(c$ids),m$n_linhas_dados==nrow(val),m$campanha==c$campanha,m$ciclo=="Ciclo-2023_VgCS",m$uuid_raiz_preenchidos_na_planilha==length(c$ids),m$uuid_registros_preenchidos_na_planilha==nrow(val))
  x<-read.xlsx(res$produto,sheet="Preenchimento",colNames=FALSE,skipEmptyRows=FALSE,skipEmptyCols=FALSE)
  h<-unlist(x[1L,],use.names=FALSE);r<-which(h=="uuid");p<-which(h=="amostragem/registro/uuid");stopifnot(nrow(x)==nrow(val)+2L)
  readcol<-function(i){z<-as.character(x[3:nrow(x),i]);z[is.na(z)]<-"";z}
  exp_root<-unlist(lapply(res$auditoria$coleta,function(k)c(val[coleta==k,uuid][1L],rep("",100L))),use.names=FALSE)
  exp_point<-unlist(lapply(res$auditoria$coleta,function(k){z<-val[coleta==k];z[order(as.integer(get("amostragem/registro/ponto_amostral"))),get("amostragem/registro/uuid")]}),use.names=FALSE)
  stopifnot(identical(readcol(r),exp_root),identical(readcol(p),exp_point))
  cat("OK: ",uc," ",length(c$ids)," coletas, ",nrow(val)," pontos, contexto 2023 e UUID originais preservados.\n",sep="")
}

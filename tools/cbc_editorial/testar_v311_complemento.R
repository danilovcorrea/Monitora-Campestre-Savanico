# Prova focal do complemento, dados já materializados e somente leitura.
suppressPackageStartupMessages(library(data.table))
args<-commandArgs(TRUE);stopifnot(length(args)==3L)
source("tools/v308/carregar.R")
e<-monitora_v308_carregar(args[1L])
p<-file.path(args[2L],"PNE/output/08_analises/u_132c70fd89")
a<-fread(file.path(p,"aud_simbolos_anuais_relatorio.csv"));s<-fread(file.path(p,"series_anuais_relatorios_por_ua.csv"));g<-fread(file.path(p,"indice_selecao_graficos.csv"))
x<-lapply(g[disponivel==TRUE,arquivo_relatorio],function(f)e$monitora_v311_complemento_tabela_serie(f,g,a,s,"Parque Nacional das Emas"));x<-Filter(Negate(is.null),x)
stopifnot(length(x)==12L,sum(vapply(x,function(z)nrow(z$linhas),integer(1L)))==73L)
# Mudar uma média ou n do produto técnico deve bloquear a projeção.
ruim <- copy(s);ruim[1L,media_percent:=media_percent+1]
err<-tryCatch({e$monitora_v311_complemento_tabela_serie(g[id=="categorias_temporal",arquivo_relatorio],g,a,ruim,"Parque Nacional das Emas");""},error=conditionMessage)
stopifnot(grepl("não reproduz",err,fixed=TRUE))
# Acrescentar um ano ou símbolo inferencial obriga manter o gráfico.
com_simbolo<-copy(a);com_simbolo[,simbolo_estatistico:=as.character(simbolo_estatistico)];com_simbolo[plot_id=="categorias_temporal",simbolo_estatistico:="▲"]
stopifnot(is.null(e$monitora_v311_complemento_tabela_serie(g[id=="categorias_temporal",arquivo_relatorio],g,com_simbolo,s,"Parque Nacional das Emas")))
cat("OK: 12 projeções, 73 linhas, identidade numérica, inferência não substituída.\n")
q<-file.path(args[2L],"PNCA/output/08_analises/u_35e3613639")
stat<-fread(file.path(q,"auditoria_integracao_estatistica_graficos_relatorio.csv")); txt<-e$monitora_v311_complemento_lb(stat,unique(stat$plot_id))
stopifnot(grepl("indisponível",txt),grepl("dois anos anteriores",txt))
stat[1L,classe_linha_base_curta:="RED"]
stopifnot(grepl("Quando disponível",e$monitora_v311_complemento_lb(stat,unique(stat$plot_id))))
cat("OK: legendas LB indisponível e mista distinguem os contrastes.\n")
for(u in c("PNE","APAI","PNCA")){
  base<-file.path(args[3L],u,"output/05_estatisticas");gc<-fread(file.path(base,"cob_veg_categ.csv"));ex_path<-file.path(base,"cob_veg_form_vida_exot.csv");ex<-if(file.exists(ex_path))fread(ex_path)else data.table()
  txt<-paste(e$monitora_cbc_v311_exoticas(gc,ex,max(as.integer(gc$ANO))),collapse=" ")
  if(u=="PNCA")stopifnot(grepl("foi zero",txt)) else stopifnot(grepl("Foram observados contatos",txt))
  stopifnot(!grepl("não está disponível para caracterizar",txt,fixed=TRUE))
  cat(u,": ",txt,"\n",sep="")
}

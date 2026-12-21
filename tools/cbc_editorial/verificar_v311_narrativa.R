# Testes focais das funções de narrativa v3.0.11 em dados mínimos de exemplo.
# Uso: Rscript --vanilla verificar_v311_narrativa.R modulo_M2_extraido.R
args <- commandArgs(TRUE)
stopifnot(length(args)==1L)
expr <- parse(args[1L], encoding="UTF-8")
amb <- new.env(parent=globalenv())
nomes <- c(
  "monitora_cbc_v311_apresentacao","monitora_cbc_v311_formacoes",
  "monitora_cbc_v311_prefixo_formacao","monitora_cbc_v311_exoticas","monitora_cbc_v311_texto_publico",
  "monitora_cbc_v311_fogo_fonte_vazia","monitora_v306_ler",
  "monitora_v306_num","monitora_v306_dados","monitora_v306_par",
  "monitora_v306_form","monitora_v306_anos","monitora_v306_lacunas",
  "monitora_v311_flexao_quantidade","monitora_v306_series","monitora_v306_classes","monitora_v306_evidencias",
  "monitora_v306_epoca","monitora_v306_clima","monitora_v306_apos",
  "monitora_v306_fig_pos","monitora_v306_ref","monitora_v306_termos",
  "monitora_v306_amplo","monitora_relatorios_analiticos_gerar"
)
for(e in expr) {
  if(is.call(e) && identical(e[[1L]],quote(`<-`)) &&
     is.symbol(e[[2L]]) && as.character(e[[2L]]) %in% nomes) eval(e,amb)
}
definicao <- Filter(function(e) is.call(e) && identical(e[[1L]],as.name("<-")) &&
  identical(e[[2L]],as.name("MONITORA_V308_DEFINICAO_RELATORIO")), as.list(expr))
stopifnot(length(definicao)==1L)
eval(definicao[[1L]],amb)
eval(amb$MONITORA_V308_DEFINICAO_RELATORIO,amb)
faltam <- nomes[!vapply(nomes,exists,logical(1L),envir=amb,inherits=FALSE)]
if(length(faltam)) stop(paste(faltam,collapse=", "))
amb$monitora_relatorio_rotulo_formacao <- function(x,...) {
  c(campestre="Campestre",savanica="Savânica")[as.character(x)]
}
amb$monitora_relatorios_analiticos_rotulo_categoria <- function(categoria,rotulo) rotulo
amb$monitora_v306_tabela <- function(...) data.table::data.table()
amb$monitora_v306_fogo <- function(...) "Diagnóstico presente."
contar <- function(texto,padrao) sum(grepl(padrao,texto,fixed=TRUE))
tem <- function(texto,padrao) any(grepl(padrao,texto,fixed=TRUE))
ap <- amb$monitora_cbc_v311_apresentacao("UC de exemplo")
stopifnot(ap[1L]=="# Apresentação",tem(ap,"UC de exemplo"))
local <- list(uc="UC de exemplo",texto=c("Contexto original.", "História local."),fonte="Fonte da UC")
a <- amb$monitora_cbc_v311_apresentacao("UC de exemplo",local)
stopifnot(all(local$texto %in% a),tem(a,local$fonte))
stopifnot(inherits(try(amb$monitora_cbc_v311_apresentacao("Outra UC",local),silent=TRUE),"try-error"))
stopifnot("apresentacao_local" %in% names(formals(amb$monitora_relatorios_analiticos_gerar)))

g <- data.table::data.table(ANO=c(2024,2025,2026,2026),form_veg=c("campestre","campestre","campestre","savanica"),
  categoria="exotica",cobertura_percent=c(0,NA,0,3))
formas <- data.table::data.table(cobertura_percent=3)
orig <- data.table::copy(g)
t <- amb$monitora_cbc_v311_exoticas(g,formas,2026)
stopifnot(tem(t,"Savânica (2026)"),tem(t,"Campestre (2024, 2026)"),
          !tem(t,"Campestre (2024, 2025, 2026)"),identical(orig,g))
t <- amb$monitora_cbc_v311_exoticas(g[1L],data.table::data.table(),2026)
stopifnot(tem(t,"foi zero"),tem(t,"Não há cobertura geral de exóticas avaliável no ano mais recente"))
t <- amb$monitora_cbc_v311_exoticas(g[2L],data.table::data.table(),2026)
stopifnot(tem(t,"ausência de informação não permite afirmar zero"))
stopifnot(tem(amb$monitora_cbc_v311_exoticas(data.table::data.table(),
  data.table::data.table(),2026),"ausência de informação não permite afirmar zero"))
stopifnot(tem(amb$monitora_cbc_v311_exoticas(data.table::data.table(),
  formas,2026),"Há registros positivos"))

g_arredondado <- data.table::data.table(ANO=2026,form_veg="campestre",categoria="exotica",
  cobertura_percent=0,n=1L,total_points=100000L,n_UA=1000L)
t <- amb$monitora_cbc_v311_exoticas(g_arredondado,formas,2026)
stopifnot(tem(t,"Foram observados contatos"),!tem(t,"foi zero"))
g_arredondado[,total_points:=0L]
t <- amb$monitora_cbc_v311_exoticas(g_arredondado,data.table::data.table(),2026)
stopifnot(tem(t,"ausência de informação não permite afirmar zero"))

f <- data.table::data.table(ano=2010:2026,n_registros=0L,n_modalidade_ausente=0L,
  n_data_ausente=0L,n_anomalia_data=0L,n_conflito_modalidade=0L)
stopifnot(amb$monitora_cbc_v311_fogo_fonte_vazia(f,0L),
  !amb$monitora_cbc_v311_fogo_fonte_vazia(f,1L),
  !amb$monitora_cbc_v311_fogo_fonte_vazia(f[-2L],0L),
  !amb$monitora_cbc_v311_fogo_fonte_vazia(f[0L],0L))
f[ano==2026,n_registros:=1L]
stopifnot(!amb$monitora_cbc_v311_fogo_fonte_vazia(f,0L))

p <- tempfile("cbc_narrativa_")
dir.create(p)
gravar <- function(nome,x) data.table::fwrite(x,file.path(p,paste0(nome,".csv")),na="")
stopifnot(tem(amb$monitora_v306_series(p,"categorias_gerais","cobertura"),"Não há médias disponíveis"))
stopifnot(length(amb$monitora_v306_evidencias(p))==0L)
s <- data.table::data.table(grupo_grafico="formas_vida_nativas",tipo_metrica="cobertura",form_veg="campestre",
  ANO=2026L,categoria=c("a","b"),categoria_label=c("Arbusto","Erva graminoide"),
  media_percent=c(1,32),n_UA=5L)
gravar("series_anuais_relatorios_por_ua",s)
hash_s <- tools::md5sum(file.path(p,"series_anuais_relatorios_por_ua.csv"))
t <- amb$monitora_v306_series(p,"formas_vida_nativas","cobertura")
stopifnot(tem(t,"Formação avaliada neste recorte: Campestre"),contar(t,"Campestre")==1L,
          tem(t,"Erva graminoide: 32,0%"),tem(t,"Uma única campanha avaliável"),
          !tem(t,"diferença descritiva de"),identical(hash_s,tools::md5sum(file.path(p,"series_anuais_relatorios_por_ua.csv"))))
s <- data.table::rbindlist(list(s,data.table::copy(s)[, `:=`(ANO=2025L,media_percent=c(2,24))],
  data.table::copy(s)[, form_veg:="savanica"]))
gravar("series_anuais_relatorios_por_ua",s)
t <- amb$monitora_v306_series(p,"formas_vida_nativas","cobertura")
stopifnot(tem(t,"Campestre"),tem(t,"Savânica"),tem(t,"8,0 p.p."),tem(t,"único ano com média disponível"))
ev <- data.table::data.table(grupo_grafico="formas_vida_nativas",form_veg="campestre",
  tipo_metrica=c("cobertura","proporcao_relativa"),classe_mudanca=c("pares_insuficientes","inconclusivo"),ano_1=2025L,ano_2=2026L)
gravar("nar_contrastes",ev)
t <- amb$monitora_v306_evidencias(p,"formas_vida_nativas")
stopifnot(contar(t,"Campestre")==1L,tem(t,"1 resultado com pares insuficientes"),
  tem(t,"1 resultado inconclusivo"),tem(t,"referência acumulada tem resultados próprios"))

mod <- data.table::data.table(form_veg="campestre",status="NE",motivo="suporte insuficiente",amplitude_dias=10)
gravar("calendario_modelos_por_coleta",mod)
options(monitora.calendario_amplitude_concentrada_dias=30)
stopifnot(tem(amb$monitora_v306_epoca(p),"30 dias no ciclo anual"),
  tem(amb$monitora_v306_epoca(p),"suporte insuficiente"))
clima <- data.table::data.table(ANO=2026L,metrica="chuva_mm",media=120,anomalia_media=20,n_completas=1L)
gravar("clima_resumo_90dias",clima)
t <- amb$monitora_v306_clima(p)
stopifnot(tem(t,"20,0 mm em 2026"),!tem(t,"variaram de"))

cor <- data.table::data.table(janela_dias=90L,metrica="chuva_mm",form_veg="campestre",
  indicador_rotulo=c("Nativas","Exóticas"),rho_descritivo=c(.5,NA),rho_anomalia_descritivo=c(.4,NA))
trans <- data.table::data.table(form_veg="campestre",indicador_rotulo=c("Nativas","Exóticas"),
  ANO_anterior=2025L,ANO=2026L,delta_cobertura_media=c(3,0),celula="A")
gravar("clima_associacoes_exploratorias",cor)
gravar("clima_transicoes_por_celula",trans)
x <- c("# Apresentação","","Calendário de campo descrito pela equipe.","","# Resumo executivo","",
  "## Associações exploratórias com a cobertura vegetal","",
  '<figure><img src="figuras/clima_cobertura_chuva.png"/><figcaption>Chuva</figcaption></figure>',"",
  '<figure><img src="figuras/clima_transicoes_celulas.png"/><figcaption>Transições</figcaption></figure>',"")
t <- amb$monitora_v306_amplo(x,p)
stopifnot(tem(t,"Calendário de campo descrito pela equipe."),
  tem(t,"Nativas: correlação descritiva 0,50"),tem(t,"Coeficientes não disponíveis para Exóticas"),
  tem(t,"uma combinação de célula/transição, com diferença média de 0,0 p.p."))
ref <- "Métodos, população, diagnósticos e referências estão em epoca_metodos_e_limites.txt e nos arquivos epoca_associacao_calendario.csv, epoca_sensibilidade_cortes.csv e epoca_decisao_linha_base.csv."
x <- c("# Apresentação",ref,"# Resumo executivo",ref,"# Produtos e rastreabilidade",ref)
t <- amb$monitora_cbc_v311_texto_publico(x,FALSE)
stopifnot(identical(x[2L],t[2L]),!tem(t[4L],"epoca_metodos_e_limites.txt"),
  tem(t[4L],"documentação da época de amostragem"),identical(x[6L],t[6L]))
unlink(p,recursive=TRUE)
cat("OK: apresentação, escopo de formação, zero/informação indisponível, fogo sem registro, séries, contrastes, épocas, clima e preservação dos produtos.\n")
source("carregar.R")
carregar(commandArgs(TRUE)[1])
escalar <- monitora_stat_calcular_p_permutacao_pareada
vetorial <- monitora_stat_calcular_p_permutacao_multivariada_pareada
bruto <- function(d) {
  d <- as.matrix(d)
  g <- as.matrix(expand.grid(rep(list(c(-1,1)), nrow(d))))
  mean(sqrt(rowSums((g %*% d)^2)) >= sqrt(sum(colSums(d)^2))-1e-12)
}
stopifnot(is.na(escalar(numeric(0))), is.na(escalar(c(Inf,NA))), escalar(c(0,0))==1,
          escalar(c(.1,-.1))==1, escalar(c(.3,.1,.2,-.3))==bruto(c(.3,.1,.2,-.3)),
          escalar(c(1,.2,NA,Inf,0))==.5, escalar(c(1,rep(0,12),1,-1))==1)
for(n in c(4L,5L,16L,17L,34L,35L,140L)) {
  d <- rep(.1,n)
  stopifnot(escalar(d)==2^(1-n), escalar(c(d,rep(0,15)))==2^(1-n))
}
set.seed(2718)
for(n in c(1L,4L,5L,10L,15L,16L,17L,18L)) {
  d <- sample(-5:9,n,TRUE)/101
  y <- runif(n,-1,1)
  for(x in list(d,y)) {
    z <- escalar(x)
    stopifnot(z==bruto(x),z==escalar(rev(-x)),z==escalar(c(x,0,0)))
  }
  if(n<=16L) {
    a <- cbind(d,y,d-2*y)
    stopifnot(vetorial(a)==bruto(a),vetorial(a)==vetorial(-a[rev(seq_len(n)),,drop=FALSE]))
  }
}
for(n in c(17L,33L,34L,35L,42L,87L,140L)) {
  d <- rep(c(-1,1),length.out=n)
  d[seq_len(n%/%3)] <- 1
  p0 <- 2 * pbinom(sum(d<0),n,.5)
  g <- escalar(d/101,detalhes=TRUE)
  h <- escalar(d/606,detalhes=TRUE)
  stopifnot(abs(g$p-p0)<1e-13,abs(h$p-p0)<1e-13)
  if (n<=34L) stopifnot(abs(escalar(d*sqrt(.2))-p0)<1e-13)
  for (s in 1:3) {
    w <- sample(1:40,n,replace=TRUE)
    ww <- w * sample(c(-1,1),n,replace=TRUE)
    L <- abs(sum(ww))
    pr <- 1
    for(u in w) pr <- (c(pr,numeric(u))+c(numeric(u),pr))/2
    p0 <- sum(pr[abs(2*(seq_along(pr)-1)-sum(w))>=L])
    stopifnot(abs(escalar(ww/101)-p0)<1e-13)
  }
}
u <- rep(c(1,-1,-1,1,-1),7L) / 101
u[3L] <- u[3L] + 1e-9
stopifnot(is.na(escalar(u,detalhes=TRUE)$grade))
d <- runif(65,-.9,1)
a <- matrix(runif(80,-.8,1),ncol=4)
ord <- sample(1:20)
RNGkind("L'Ecuyer-CMRG")
set.seed(12)
antes <- .Random.seed
m <- escalar(d,detalhes=TRUE)
r <- vetorial(a,detalhes=TRUE)
stopifnot(identical(m,escalar(-rev(d),detalhes=TRUE)),
          identical(r,vetorial(-a[ord,],detalhes=TRUE)),
          identical(antes,.Random.seed),m$B>=999999,r$B>=199999,
          m$li<=m$mc,m$ls>=m$mc,m$cs==m$p,m$ci<=m$cs,r$li<=r$p,r$ls>=r$p,
          m$mc==(1+m$extremos)/(m$B+1),r$p==(1+r$extremos)/(r$B+1))
RNGkind("Mersenne-Twister")
rm(.Random.seed,envir=.GlobalEnv)
invisible(escalar(d))
stopifnot(!exists(".Random.seed",envir=.GlobalEnv, inherits=FALSE))
# A linha com p exato .04 depende do segundo teste no ajuste de BH.
z <- monitora_stat_perm_bh(c(.04,.043),c(.04,.08))
stopifnot(all(z[[3]]))
cat("OK escalar, vetorial, MC, RNG, propagacao BH\n")
set.seed(61222)
x <- CJ(UC="UC1",UA=sprintf("T%03d",1:8),ANO=2021:2023,categoria=c("a","b","c"))
x[, `:=`(grupo_grafico="teste",tipo_metrica="cobertura",form_veg="campestre",categoria_label=categoria,valor=runif(.N))]
x <- x[!(categoria=="b" & UA>"T004")]
x <- x[sample(.N)]
reg <- new.env(parent=emptyenv())
an <- monitora_stat_comparar_anos_consecutivos(x,reg)
bl <- monitora_stat_comparar_linha_base(x)
cp <- monitora_stat_comparar_composicao_anos_consecutivos(x)
cb <- monitora_stat_comparar_composicao_linha_base(x)
antes <- .Random.seed
ep <- monitora_editorial_testar_pareado_periodo_categoria(x[.N:1],reg)
stopifnot(identical(antes,.Random.seed),nrow(an)==6,nrow(ep)==9,nrow(cp)==2,
          nrow(cb)>0,nrow(bl)>0,all(an[categoria=="b",motivo_inelegibilidade]=="pares_insuficientes"),
          all(an[categoria!="b",motivo_inelegibilidade]=="elegivel"),
          all(ep[ano_2-ano_1==1,contraste_anual_reutilizado]),
          !any(ep[ano_2-ano_1==2,contraste_anual_reutilizado]))
k <- c("grupo_grafico","tipo_metrica","form_veg","categoria","ano_1","ano_2")
ep0 <- ep[an,on=k]
for(col in c("ci95_lower","ci95_upper","diferenca_pp","p_valor_perm_pareado","n_diferencas_ativas"))
  stopifnot(identical(an[[col]],ep0[[col]]))
y <- copy(x)
y[UA=="T001" & ANO==2021L,valor:=valor+.01]
ep2 <- monitora_editorial_testar_pareado_periodo_categoria(y,reg)
stopifnot(!any(ep2[ano_1==2021,contraste_anual_reutilizado]))
y <- copy(x)
y[UA=="T001",UA:="T999"]
ep3 <- monitora_editorial_testar_pareado_periodo_categoria(y,reg)
stopifnot(!any(ep3$contraste_anual_reutilizado))
cal <- monitora_relatorios_analiticos_epoca_familia_comum(an,an)
cal0 <- monitora_relatorios_analiticos_epoca_familia_comum(an,data.table())
stopifnot(all(cal[familia_comum==TRUE,classe_familia_comum_A==classe_mudanca_A]),
          !any(cal0$familia_comum),all(is.na(cal0$q_familia_comum_A)))
u <- data.table(ci95_lower=.01,ci95_upper=.04,diferenca=.025,n_UA_pareadas=10L,
                p_ajustado_fdr=.01,incerteza_mc=TRUE,n_diferencas_ativas=5L)
u <- monitora_stat_classificar_mudanca_categoria(u)
stopifnot(u$classe_mudanca=="inconclusivo",u$menor_p_bilateral_teorico==.0625)
# Material botanico com duas medicoes, em ordem de UA diferente entre tabelas.
x <- x[ANO!=2022L]
x[,grupo_grafico:="material_botanico"]
registros_stat_material_elegivel <- unique(x[,.(UC,UA,ANO,form_veg)])
reg <- new.env(parent=emptyenv())
a <- monitora_stat_comparar_anos_consecutivos(x,reg)
b <- monitora_editorial_testar_pareado_periodo_categoria(x[.N:1],reg)
stopifnot(all(b$contraste_anual_reutilizado),identical(a$p_ajustado_fdr,b$p_ajustado_fdr),
          identical(a$ci95_lower,b$ci95_lower),identical(a$classe_mudanca,b$classe_mudanca))
cat("OK 05 anual, linha de base, composicao, 06 periodo, igualdade por UA, material e 08 calendario\n")


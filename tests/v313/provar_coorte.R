#!/usr/bin/env Rscript
# Testa os estimadores produtivos sem iniciar uma rodada de curadoria.
suppressPackageStartupMessages(library(data.table))
source("tools/v308/carregar.R")

args <- commandArgs(TRUE)
script <- if (length(args)) args[[1L]] else "monitora_campsav_alvo_global_v3.0.13.R"
baseline <- "monitora_campsav_alvo_global_v3.0.8.R"
configure <- function(path) {
  e <- monitora_v308_carregar(path)
  list2env(list(
    MONITORA_STAT_BASELINE_ATIVO = TRUE,
    MONITORA_STAT_BASELINE_MODO = "acumulada_anterior",
    MONITORA_STAT_BASELINE_MIN_ANOS = 2L,
    MONITORA_STAT_MIN_PARES = 2L,
    MONITORA_STAT_MARGEM_PP = 5,
    MONITORA_STAT_MIN_EFEITO_PP = 2,
    MONITORA_STAT_ALPHA = .05,
    MONITORA_STAT_COMP_MIN_DIST = .1,
    MONITORA_STAT_COMP_MARGEM_DIST = .05,
    MONITORA_STAT_BOOT = 63L,
    MONITORA_STAT_PERM = 63L,
    MONITORA_STAT_PERM_CHUNK = 63L,
    monitora_progresso_loop_configurar = function(...) NULL,
    monitora_progresso_loop_avancar = function(...) NULL,
    monitora_stat_simbolo_editorial = function(classe, ...) rep(".", length(classe)),
    monitora_stat_ativar_semente = function(...) set.seed(3181),
    monitora_stat_definir_iteracoes_efetivas = function(n, ...) n
  ), e)
  e
}
old <- configure(baseline)
new <- configure(script)

# Duas UAs com histórico elegível mesmo com lacunas. Duas observações inválidas
# de uma UA e uma entrada recente não podem completar o mínimo.
visits <- rbindlist(list(
  data.table(UC = "A", UA = "T1", ANO = c(2019L, 2022L, 2023L), a = c(.2, .4, .5)),
  data.table(UC = "A", UA = "T2", ANO = c(2020L, 2022L, 2023L), a = c(.3, .5, .7)),
  data.table(UC = "A", UA = "T3", ANO = c(2019L, 2020L, 2022L, 2023L), a = c(.9, NA, Inf, .2)),
  data.table(UC = "A", UA = "T4", ANO = 2023L, a = .8),
  # A mesma sigla em outra UC não fornece histórico à UA de A.
  data.table(UC = "B", UA = "T3", ANO = 2022L, a = .8)
))
dt <- visits[, .(
  categoria = c("C1", "C2"),
  valor = c(a, 1 - a)
), by = .(UC, UA, ANO)]
dt[, categoria_label := categoria]
dt[, form_veg := "Campestre"]
dt[, tipo_metrica := "proporcao_relativa"]
dt[, grupo_grafico := "material_botanico"]

cat_old <- old$monitora_stat_comparar_linha_base(dt[is.finite(valor)])
cat_new <- new$monitora_stat_comparar_linha_base(dt)
comp_old <- old$monitora_stat_comparar_composicao_linha_base(dt[is.finite(valor)])
comp_new <- new$monitora_stat_comparar_composicao_linha_base(dt)
assert_close <- function(actual, expected) stopifnot(isTRUE(all.equal(actual, expected, tolerance = 1e-12)))

stopifnot(all(names(cat_old) %in% names(cat_new)),all(names(comp_old) %in% names(comp_new)), all(c("p_limite_inf","p_limite_sup","metodo_ic") %in% names(cat_new)))
stopifnot(
  identical(cat_old[ano_2 == 2023L & categoria == "C1", n_UA_pareadas], 3L),
  identical(cat_new[ano_2 == 2023L & categoria == "C1", n_UA_pareadas], 2L),
  identical(comp_old[ano_2 == 2023L, n_UA_pareadas], 3L),
  identical(comp_new[ano_2 == 2023L, n_UA_pareadas], 2L)
)
assert_close(cat_new[ano_2 == 2023L & categoria == "C1", diferenca], .25)
history <- rbind(c(.3, .7), c(.4, .6))
current <- rbind(c(.5, .5), c(.7, .3))
hellinger <- sqrt(sum(colMeans(sqrt(current) - sqrt(history))^2))
assert_close(comp_new[ano_2 == 2023L, distancia_centroide_hellinger], hellinger)

# A ausência total de pares retém classe explícita, estimativas vazias e esquema.
sem_pares <- dt[!UA %in% c("T1", "T2") & ANO != 2020L]
sem_pares <- rbind(sem_pares, dt[UA == "T2" & ANO == 2020L])
ncat <- new$monitora_stat_comparar_linha_base(sem_pares)[ano_2 == 2023L]
ncomp <- new$monitora_stat_comparar_composicao_linha_base(sem_pares)[ano_2 == 2023L]
stopifnot(
  nrow(ncat) == 2L, nrow(ncomp) == 1L,
  all(ncat$n_UA_pareadas == 0L), ncomp$n_UA_pareadas == 0L,
  all(ncat$classe_mudanca == "pares_insuficientes"),
  ncomp$classe_mudanca_composicao_linha_base == "pares_insuficientes",
  all(is.na(ncat$diferenca)), is.na(ncomp$distancia_centroide_hellinger),
  all(is.na(ncat$p_ajustado_fdr_linha_base)), is.na(ncomp$p_ajustado_fdr_composicao_linha_base)
)

# Campanhas repetidas no mesmo ano e formações diferentes não se somam na base.
restrito <- copy(dt)
restrito[UA == "T1" & ANO == 2019L, form_veg := "Savânica"]
restrito <- rbind(restrito, restrito[UA == "T1" & ANO == 2022L])
cat_restrito <- new$monitora_stat_comparar_linha_base(restrito)[ano_2 == 2023L]
comp_restrito <- new$monitora_stat_comparar_composicao_linha_base(restrito)[ano_2 == 2023L]
stopifnot(
  all(cat_restrito$n_UA_pareadas == 1L), comp_restrito$n_UA_pareadas == 1L,
  all(cat_restrito$classe_mudanca == "pares_insuficientes"),
  comp_restrito$classe_mudanca_composicao_linha_base == "pares_insuficientes"
)
verificar <- function(novo, anterior) {
  stopifnot(identical(class(novo),class(anterior)))
  campos <- names(anterior)
  pos <- match(campos,names(novo))
  stopifnot(!anyNA(pos), !anyDuplicated(names(novo)))
  print(list(n_colunas_originais=length(campos), extras=ncol(novo)-length(campos), ordem_identica=!is.unsorted(pos), identidade_completa=identical(novo[,campos,with=FALSE],anterior)))
  stopifnot(identical(names(novo)[pos],campos),all(vapply(campos,function(k) identical(novo[[k]],anterior[[k]]),logical(1))))
  TRUE
}
for (observados in list(2023L, c(2022L, 2023L))) {
  curta <- dt[ANO %in% observados & is.finite(valor)]
  cat_curto <- new$monitora_stat_comparar_linha_base(curta)
  comp_curto <- new$monitora_stat_comparar_composicao_linha_base(curta)
  stopifnot(nrow(cat_curto) == 0L, nrow(comp_curto) == 0L,
            verificar(cat_curto, old$monitora_stat_comparar_linha_base(curta)),
            verificar(comp_curto, old$monitora_stat_comparar_composicao_linha_base(curta)))
}
new$MONITORA_STAT_BASELINE_MIN_ANOS <- 3L
stopifnot(
  all(new$monitora_stat_comparar_linha_base(dt)[ano_2 == 2023L, n_UA_pareadas] == 0L),
  identical(new$monitora_stat_comparar_composicao_linha_base(dt)[ano_2 == 2023L, n_UA_pareadas], 0L)
)
for (e in list(old,new)) {
 e$monitora_progresso_loop_configurar <- e$monitora_progresso_loop_avancar <- function(...) NULL
}
x <- CJ(UC="U",UA=c("A","B"),ANO=2021:2023,form_veg="Savânica",grupo_grafico=c("categorias_gerais","material_botanico"),tipo_metrica="cobertura")
x[, valor := 0]
u <- unique(x[, .(UC,UA,ANO,form_veg)])
# A teve instrumento habilitado no primeiro ano e zero observado. B ingressou apenas no segundo ano.
x <- x[!(grupo_grafico=="material_botanico" & ANO==2021L & UA=="B")]
nova <- new$monitora_painel_ano_inicial_filtrar_series(x,u)
antiga <- old$monitora_painel_ano_inicial_filtrar_series(x,u)
stopifnot(identical(nova[grupo_grafico=="categorias_gerais"], antiga[grupo_grafico=="categorias_gerais"]),
 nrow(nova[grupo_grafico=="material_botanico" & ano_inicial_painel==2021L & UA=="A"])==3L,
 nrow(nova[grupo_grafico=="material_botanico" & ano_inicial_painel==2021L & UA=="B"])==0L,
 nrow(nova[grupo_grafico=="material_botanico" & ano_inicial_painel==2022L & UA=="B"])==2L,
 nrow(antiga[grupo_grafico=="material_botanico" & ano_inicial_painel==2021L & UA=="B"])==2L)
cat("PASS coortes, linha de base, categorias, composição e campanhas.\n")

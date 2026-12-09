#!/usr/bin/env Rscript
# Regressão do calendário com retornos heterogêneos entre formações.
suppressPackageStartupMessages(library(data.table))
source("tools/v308/carregar.R")

args <- commandArgs(trailingOnly = TRUE)
candidata <- if (length(args)) args[[1L]] else "monitora_campsav_alvo_global_v3.0.10.R"
anterior <- monitora_v308_carregar("monitora_campsav_alvo_global_v3.0.9.R")
atual <- monitora_v308_carregar(candidata)
stopifnot(
  identical(atual$MONITORA_SCRIPT_VERSAO, "3.0.10"),
  identical(atual$MONITORA_SCRIPT_BUILD_ID, "v3.0.10-20261209-r01"),
  identical(anterior$monitora_validados_schema_embutido(), atual$monitora_validados_schema_embutido())
)
nomes_funcoes <- function(env) {
  nomes <- ls(env, all.names = TRUE)
  nomes[vapply(nomes, function(nome) is.function(env[[nome]]), logical(1L))]
}
funcoes <- nomes_funcoes(anterior)
stopifnot(identical(funcoes, nomes_funcoes(atual)))
mudaram <- funcoes[!vapply(funcoes, function(nome) {
  identical(formals(anterior[[nome]]), formals(atual[[nome]])) &&
    identical(body(anterior[[nome]]), body(atual[[nome]]))
}, logical(1L))]
stopifnot(identical(mudaram, "monitora_v30_modelo_visitas"))

campestre <- CJ(UA = paste0("UA", 1:6), ANO = c(2022L, 2023L),
               dia = c(0L, 57L, 95L))
campestre[, `:=`(
  form_veg = "campestre",
  data_coleta = as.Date(paste0(ANO, "-03-01")) + dia,
  motivo = "elegível",
  valor_pp = 12 + as.integer(factor(UA)) * (1 + .02 * dia) + .13 * dia + (ANO - 2022)
)]
campestre[, fase := anterior$monitora_v30_fase(data_coleta)]
savanica <- copy(campestre[ANO == 2022L & dia == 0L])
savanica[, form_veg := "savanica"]
dados <- rbind(campestre, savanica)
modelo_antigo <- anterior$monitora_v30_modelo_visitas
modelo_atual <- atual$monitora_v30_modelo_visitas
por_formacao <- function(dados, modelo) {
  dados[, modelo(.SD), by = form_veg]
}
falha <- tryCatch(por_formacao(dados, modelo_antigo), error = identity)
stopifnot(inherits(falha, "error"), grepl("same number of columns", conditionMessage(falha), fixed = TRUE))

diagnosticos <- c("UAs_contraste_dentro_ano", "graus_liberdade")
aprofundar <- modelo_antigo(campestre)
interromper <- modelo_antigo(savanica)
stopifnot(
  identical(aprofundar$status, "associação descritiva estimada"),
  identical(interromper$status, "NE"),
  identical(setdiff(names(aprofundar), names(interromper)), diagnosticos)
)
# A forma mista funciona nas duas ordens, inclusive quando o primeiro grupo é NE.
ajuste <- por_formacao(dados, modelo_atual)
inverso <- por_formacao(rbind(savanica, campestre), modelo_atual)
stopifnot(
  identical(as.list(ajuste[order(form_veg)]), as.list(inverso[order(form_veg)])),
  all(vapply(ajuste[, ..diagnosticos], is.integer, logical(1L))),
  all(is.na(ajuste[form_veg == "savanica", ..diagnosticos])),
  identical(as.list(ajuste[form_veg == "campestre", names(aprofundar), with = FALSE]),
            as.list(aprofundar)),
  identical(as.list(ajuste[form_veg == "savanica", names(interromper), with = FALSE]),
            as.list(interromper))
)

# Os atalhos de elegibilidade e duplicidade usam o mesmo esquema do ajuste.
inelegiveis <- copy(campestre)
inelegiveis[, motivo := "sem dados elegíveis"]
duplicados <- rbind(campestre, campestre[1L])
for (grupo in list(savanica, inelegiveis, duplicados, campestre[UA %in% c("UA1", "UA2")])) {
  esperado <- modelo_antigo(grupo)
  obtido <- modelo_atual(grupo)
  stopifnot(
    identical(names(obtido), names(aprofundar)),
    identical(as.list(obtido[, names(esperado), with = FALSE]), as.list(esperado)),
    all(vapply(obtido[, ..diagnosticos], function(x) is.integer(x) && all(is.na(x)), logical(1L)))
  )
}
cat("PASS: contrato de campos, alteração produtiva isolada e calendário misto com diagnóstico tipado.\n")

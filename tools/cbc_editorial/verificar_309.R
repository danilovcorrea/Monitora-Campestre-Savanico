#!/usr/bin/env Rscript
# Contrato estrutural da v3.0.9 em definições carregadas.
args <- commandArgs(TRUE)
stopifnot(length(args) >= 3L)
origem <- normalizePath(args[[1L]], mustWork = TRUE)
candidata <- normalizePath(args[[2L]], mustWork = TRUE)
destino <- args[[3L]]
dir.create(destino, recursive = TRUE, showWarnings = FALSE)
destino <- normalizePath(destino, mustWork = TRUE)
origem_esperada <- "0dcbacc8841d9fd58e5b9fcd3c500589bc6f14ce2f2b0d31c3b3d1eeaf820ca1"
sha256 <- function(p) digest::digest(file = p, algo = "sha256", serialize = FALSE)
deve <- function(valor, descricao) {
  if (!isTRUE(valor)) stop(descricao, call. = FALSE)
  cat("OK", descricao, "\n")
}
deve(identical(sha256(origem), origem_esperada), "Identidade da base pública")
suppressPackageStartupMessages(library(data.table))
source("tools/v308/carregar.R")
antigo <- monitora_v308_carregar(origem)
novo <- monitora_v308_carregar(candidata)
deve(identical(antigo$monitora_validados_schema_embutido(), novo$monitora_validados_schema_embutido()),
  "Contrato XLSForm (129 campos) idêntico ao da v3.0.8")

modos_publicos <- function(codigo) {
  arvore <- parse(codigo, encoding = "UTF-8", keep.source = FALSE)
  deve(length(arvore) == 1L && identical(arvore[[1L]][[1L]], quote(base::evalq)),
    "Uma expressão externa base::evalq")

  resultados <- new.env(parent = baseenv())
  alvos <- c("MONITORA_MODOS_REGISTROS_CORRIG_DESTINO",
    "MONITORA_MODOS_PAINEL_INCREMENTAL_DESTINO", "MONITORA_MODOS_PAINEL_INCREMENTAL",
    "MONITORA_MODOS_REGISTROS_CORRIG_ENTRADA", "MONITORA_MODOS_EXECUCAO_VALIDOS")
  comandos <- list()
  visit <- function(x) {
    if (!is.call(x)) return(invisible(NULL))
    if (identical(x[[1L]], as.name("<-")) && is.symbol(x[[2L]]) &&
        as.character(x[[2L]]) %in% alvos) {
      comandos[[length(comandos) + 1L]] <<- x
      return(invisible(NULL))
    }
    if (identical(x[[1L]], as.name("quote"))) return(invisible(NULL))
    y <- as.list(x)
    for (i in seq_along(y)) {
      if (i > 1L && !identical(y[i], list(quote(expr = )))) visit(y[[i]])
    }
    invisible(NULL)
  }
  visit(arvore[[1L]])
  stopifnot(length(comandos) == length(alvos))

  for (x in comandos) {
    if (!is.call(x) || !identical(x[[1L]], as.name("<-")) || !is.symbol(x[[2L]]) ||
        !as.character(x[[2L]]) %in% alvos) next
    validar <- function(y) {
      if (is.atomic(y) || is.null(y)) return(TRUE)
      if (is.symbol(y)) return(as.character(y) %in% alvos)
      is.call(y) && identical(y[[1L]], as.name("c")) &&
        all(vapply(as.list(y)[-1L], validar, logical(1L)))
    }
    stopifnot(validar(x[[3L]]))
    eval(x, resultados)
  }
  resultados$MONITORA_MODOS_EXECUCAO_VALIDOS
}
m <- modos_publicos(origem)
deve(length(m) == 13L && identical(m, modos_publicos(candidata)), "Treze modos públicos na mesma ordem")
raw <- readBin(candidata, "raw", n = file.info(candidata)$size)
crlf <- length(raw) + sum(raw == as.raw(10L))
deve(length(raw) < 5000000L && crlf < 5000000L, "Tamanho estritamente menor que 5 MB LF e CRLF")
lista_funcoes <- function(e) {
  n <- ls(e, all.names = TRUE)
  n[vapply(n, function(k) is.function(e[[k]]), logical(1L))]
}
fa <- lista_funcoes(antigo)
fn <- lista_funcoes(novo)
deve(all(fa %in% fn), "Nenhuma função produtiva removida")
alteradas <- fa[!vapply(fa, function(k) identical(formals(antigo[[k]]), formals(novo[[k]])) &&
    identical(body(antigo[[k]]), body(novo[[k]])), logical(1L))]
cat("FUNÇÕES ALTERADAS:", paste(alteradas, collapse = ", "), "\n")
cat("FUNÇÕES NOVAS:", paste(setdiff(fn, fa), collapse = ", "), "\n")

alteradas_previstas <- c("monitora_clima_gerar", "monitora_fogo_gerar",
  "monitora_fogo_inferencia", "monitora_relatorios_analiticos_gerar", "monitora_v30_escopo",
  "monitora_v30_metodos", "monitora_v306_amplo", "monitora_stat_comparar_linha_base",
  "monitora_stat_comparar_composicao_linha_base",
  "monitora_stat_classificar_mudanca_categoria", "monitora_relatorio_gerar_textual_estatistico",
  "monitora_relatorios_analiticos_docx_adequar_capa", "monitora_relatorios_analiticos_renderizar",
  "monitora_v305_docx_capa_base", "monitora_v30_calendario_diagnostico", "monitora_v306_termos",
  "monitora_pendencias_justificativas_criar_lote", "monitora_v307_justificativas_adicionar_lote_atomico",
  "monitora_v307_justificativas_preparar", "monitora_v307_justificativas_projetar",
  "monitora_v307_justificativas_registrar_base")
novas_previstas <- c("monitora_cbc_continuidade_resumir", "monitora_cbc_hipoteses_fogo_documento",
  "monitora_cbc_legenda_mapa_fogo", "monitora_cbc_legenda_simbolos", "monitora_cbc_tabela_continuidade",
  "monitora_cbc_docx_indice_final", "monitora_v309_justificativas_aliases_contextuais",
  "monitora_v309_justificativas_renomeacoes_ua", "monitora_v309_justificativas_resumo_ua")
deve(setequal(alteradas, alteradas_previstas), "Alterações limitadas à linha de base, à apresentação e à retomada de justificativas após renomeação")
deve(setequal(setdiff(fn, fa), novas_previstas), "Apenas auxiliares previstos foram acrescentados")
deve(all(vapply(alteradas, function(k) identical(formals(antigo[[k]]), formals(novo[[k]])), logical(1L))),
  "Assinaturas das funções revisadas preservadas")
deve(identical(novo$MONITORA_SCRIPT_VERSAO, "3.0.9") &&
    identical(novo$MONITORA_SCRIPT_BUILD_ID, "v3.0.9-20261209-r04"),
  "Versão e build publicados são os mesmos homologados")
somente_texto <- function(x, revisado, original) {
  if (identical(x, revisado)) return(original)
  if (!is.call(x)) return(x)
  z <- as.list(x)
  for (i in seq_along(z)) {
    if (!identical(z[i], list(quote(expr = )))) z[i] <- list(somente_texto(z[[i]], revisado, original))
  }
  as.call(z)
}
deve(identical(somente_texto(body(novo$monitora_stat_classificar_mudanca_categoria),
      " anos anteriores elegíveis por UA", " anos de linha de base"),
    body(antigo$monitora_stat_classificar_mudanca_categoria)),
  "A classificação categórica mudou exclusivamente na legenda do motivo")
rel_texto <- somente_texto(body(novo$monitora_relatorio_gerar_textual_estatistico),
  "da mesma UC e UA, com pelo menos ", "da mesma UC/UA, exigindo pelo menos ")
rel_texto <- somente_texto(rel_texto, " anos anteriores elegíveis por UA e ", " anos de referência e ")
deve(identical(rel_texto, body(antigo$monitora_relatorio_gerar_textual_estatistico)),
  "A função do relatório estatístico mudou exclusivamente na redação da referência")
if ("monitora_fogo_inferencia" %in% alteradas) {
  atual <- quote(monitora_cbc_hipoteses_fogo_documento(hip))
  original <- quote(monitora_relatorios_analiticos_kable(monitora_v30_rotulos_fogo(hip), id = "fogo-hipoteses"))
  n <- 0L
  repor <- function(x) {
    if (identical(x, atual)) {
      n <<- n + 1L
      return(original)
    }
    if (!is.call(x)) return(x)
    y <- as.list(x)
    for (i in seq_along(y)) if (!identical(y[i], list(quote(expr = )))) y[i] <- list(repor(y[[i]]))
    as.call(y)
  }
  canon <- repor(body(novo$monitora_fogo_inferencia))
  deve(n == 1L && identical(canon, body(antigo$monitora_fogo_inferencia)),
    "A única mudança na função fogo_inferencia é a seleção editorial do quadro de hipóteses")
}
jsonlite::write_json(list(baseline = sha256(origem), candidata = sha256(candidata),
  lf = length(raw), crlf = crlf, funcoes_base = length(fa), modificadas = alteradas,
  novas = setdiff(fn, fa)), file.path(destino, "qa_contrato_309.json"), auto_unbox = TRUE, pretty = TRUE)

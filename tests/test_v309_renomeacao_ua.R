#!/usr/bin/env Rscript
# Justificativas sintéticas para a renomeação cadastral de uma COLETA.
suppressPackageStartupMessages(library(data.table))
args <- commandArgs(trailingOnly = TRUE)
repo <- normalizePath(if (length(args)) args[1L] else ".", mustWork = TRUE)
autonomo <- if (length(args) > 1L) args[2L] else
  file.path(repo, "monitora_campsav_alvo_global_v3.0.9.R")
carregar <- function() {
  env <- new.env(parent = globalenv())
  sys.source(file.path(repo, "tools/v307/justificativas.R"), envir = env)
  sys.source(file.path(repo, "tools/cbc_editorial/renomeacao_ua.R"), envir = env)
  env
}
env <- carregar()

registros <- data.table(
  COLETA = c("C1", "C1", "C2"),
  UC = "UC Teste", EA = "EA1", UA = c("UA1", "UA1", "UA2"),
  ANO = "2026", CICLO = "01", CAMPANHA = "Campanha-2026",
  monitora_row_id = c("row-1", "row-2", "row-3")
)
ocorrencias <- copy(registros[c(1L, 3L)])
ocorrencias[, ':='(
  tipo_ocorrencia = "seca_morta_em_revisao",
  ocorrencia_categoria = "seca_morta",
  ocorrencia_token = "gramin\u00f3ide",
  ocorrencia_atributo = "forma_vida_seca_morta"
)]
id_ocorrencias <- function(x) env$monitora_v307_justificativas_identidade(x)
ocorrencias[, ocorrencia_id := id_ocorrencias(.SD)$alias_utf8]
renomeados <- copy(registros)
renomeados[COLETA == "C1", UA := "UA1-R"]
diagnostico <- copy(ocorrencias)
diagnostico[COLETA == "C1", UA := "UA1-R"]

id_antes <- id_ocorrencias(ocorrencias)
id_depois <- id_ocorrencias(diagnostico)
antigo <- id_antes$ocorrencia_id[[1L]]
novo <- id_depois$ocorrencia_id[[1L]]
independente <- id_antes$ocorrencia_id[[2L]]
aliases_antigos <- unique(c(id_antes$alias_utf8[[1L]], id_antes$alias_unknown[[1L]]))
stopifnot(antigo != novo, identical(id_depois$ocorrencia_id[[2L]], independente),
          identical(id_antes$alias_utf8, id_depois$alias_utf8),
          identical(id_antes$alias_unknown, id_depois$alias_unknown))

historico <- env$monitora_v307_justificativas_template()
herdados <- env$monitora_v307_justificativas_aliases(ocorrencias)
attr(historico, "monitora_v307_aliases") <- herdados
sha_eventos <- env$monitora_v307_justificativas_memoria_sha256(historico)

definir_prova <- function(antes, depois) {
  env$MONITORA_V307_JUSTIFICATIVAS_BASE <- list(
    uas_renomeadas = env$monitora_v309_justificativas_renomeacoes_ua(
      env$monitora_v309_justificativas_resumo_ua(antes),
      env$monitora_v309_justificativas_resumo_ua(depois)
    )
  )
}
resolver <- function(atual = diagnostico, hist = historico, aliases = NULL) {
  env$monitora_v309_justificativas_aliases_contextuais(atual, hist, aliases)
}
esperar_bloqueio <- function(expr, caso) {
  erro <- tryCatch({ force(expr); NULL }, error = conditionMessage)
  if (is.null(erro) || !grepl("amb\u00edgu", erro, ignore.case = TRUE)) {
    stop(sprintf("%s: esperava rejei\u00e7\u00e3o por ambiguidade, recebi %s",
                 caso, if (is.null(erro)) "sucesso" else erro), call. = FALSE)
  }
}

esperar_bloqueio(resolver(), "Sem prova da transi\u00e7\u00e3o")
parcial <- copy(registros)
parcial[monitora_row_id == "row-1", UA := "UA1-R"]
definir_prova(registros, parcial)
esperar_bloqueio(resolver(), "Somente parte da COLETA mudou de UA")
alvos_diferentes <- copy(renomeados)
alvos_diferentes[monitora_row_id == "row-2", monitora_row_id := "row-4"]
definir_prova(registros, alvos_diferentes)
esperar_bloqueio(resolver(), "Identidades de linha divergentes")

definir_prova(registros, renomeados[c(3L, 2L, 1L)])
aprovados <- resolver()
destinos <- setNames(aprovados$ocorrencia_id_canonico, aprovados$alias_ocorrencia_id)
stopifnot(
  all(destinos[aliases_antigos] == antigo),
  identical(unname(destinos[c(antigo, novo, independente)]), c(antigo, novo, independente)),
  aprovados[alias_ocorrencia_id == novo, origem_alias] == "diagnostico_ua_renomeada:ocorrencia_id",
  identical(aprovados[alias_ocorrencia_id == novo, assinatura_sha256], id_depois$assinatura_sha256[[1L]]),
  identical(nrow(aprovados), nrow(herdados) + 1L),
  identical(sha_eventos, env$monitora_v307_justificativas_memoria_sha256(historico)),
  identical(herdados, attr(historico, "monitora_v307_aliases", exact = TRUE))
)

outra_campanha <- copy(diagnostico)
outra_campanha[COLETA == "C1", CAMPANHA := "Outra"]
esperar_bloqueio(resolver(outra_campanha), "A renomea\u00e7\u00e3o n\u00e3o cobre mudan\u00e7a de campanha")
outro_contexto <- copy(registros)
outro_contexto[COLETA == "C1", ':='(UA = "UA1-R", EA = "Outra EA")]
definir_prova(registros, outro_contexto)
esperar_bloqueio(resolver(), "A base efetiva mudou al\u00e9m da UA")
definir_prova(registros, renomeados)

colisao_atual <- rbind(diagnostico, ocorrencias[COLETA == "C1"])
esperar_bloqueio(resolver(colisao_atual), "Duas identidades atuais possuem o mesmo alias legado")
colisao_herdada <- copy(historico)
attr(colisao_herdada, "monitora_v307_aliases") <- rbind(
  herdados, env$monitora_v307_justificativas_aliases(diagnostico)
)
esperar_bloqueio(resolver(hist = colisao_herdada), "Aliases persistidos contradit\u00f3rios")


for (familia in c("pendencia_espacial__possivel_ua_trocada",
                  "alerta_espacial__alerta_raio_rigoroso",
                  "uas_duplicadas_mesmo_ano")) {
  antes_familia <- copy(ocorrencias[1L])
  antes_familia[, tipo_ocorrencia := familia]
  antes_familia[, ocorrencia_id := id_ocorrencias(.SD)$alias_utf8]
  depois_familia <- copy(antes_familia)
  depois_familia[, UA := "UA1-R"]
  hist_familia <- env$monitora_v307_justificativas_template()
  attr(hist_familia, "monitora_v307_aliases") <- env$monitora_v307_justificativas_aliases(antes_familia)
  esperar_bloqueio(resolver(depois_familia, hist_familia), familia)
}
evento <- function(id, ocorrencia) {
  data.table(
    evento_justificativa_id = "evento-teste-1", evento_lote_id = "lote-teste-1",
    ordem_no_lote = "1", n_ocorrencias_lote = "1", ocorrencia_id = id,
    status_evento = "vigente", timestamp_evento = "2026-11-30 09:00:00",
    exec_id = "exec-teste-1", script_versao = "3.0.8", responsavel = "Pessoa teste",
    tipo_justificativa = "pendencia_legitima",
    justificativa = "A pend\u00eancia foi documentada para futura revis\u00e3o.",
    tipo_ocorrencia = ocorrencia$tipo_ocorrencia, COLETA = ocorrencia$COLETA,
    UC = ocorrencia$UC, EA = ocorrencia$EA, UA = ocorrencia$UA, ANO = ocorrencia$ANO,
    evento_origem_id = ""
  )
}
for (id in c(antigo, aliases_antigos)) {
  com_evento <- evento(id, ocorrencias[1L])
  attr(com_evento, "monitora_v307_aliases") <- herdados
  esperar_bloqueio(resolver(hist = com_evento), "Evento hist\u00f3rico para a identidade anterior")
}
outro_evento <- evento(independente, ocorrencias[2L])
attr(outro_evento, "monitora_v307_aliases") <- herdados
stopifnot(identical(as.list(resolver(hist = outro_evento)), as.list(aprovados)))

# O self-alias com origem explícita sobrevive ao contrato CSV e a outro ambiente.
reabertura <- carregar()
local({
  arq <- tempfile("test_v309_aliases_", fileext = ".csv")
  on.exit(unlink(arq))
  env$monitora_v307_justificativas_csv_escrever(aprovados, arq)
  aliases_reabertos <- reabertura$monitora_v307_justificativas_aliases_validar(
    reabertura$monitora_v307_justificativas_csv_ler(arq)
  )
  hist_reaberto <- evento(novo, diagnostico[1L])
  attr(hist_reaberto, "monitora_v307_aliases") <- aliases_reabertos
  stopifnot(identical(
    as.list(reabertura$monitora_v309_justificativas_aliases_contextuais(diagnostico, hist_reaberto)),
    as.list(aliases_reabertos)
  ))
  esperar_bloqueio(
    reabertura$monitora_v309_justificativas_aliases_contextuais(outra_campanha, hist_reaberto),
    "Marca persistida n\u00e3o autoriza outro can\u00f4nico"
  )
})

cat("OK v3.0.9: renomeacao UA comprovada, bloqueios e reabertura de aliases.\n")

local({
  s <- readLines(autonomo, warn = FALSE, encoding = "UTF-8")
  k <- grep("^# MONITORA_V307_MODULO_EMBUTIDO$", s) + 1L
  tail <- s[(k+1L):length(s)]
  pat <- '^\\s*"([A-Za-z0-9+/=]+)"[,\\s]*$'
  n <- which(!grepl(pat,tail,perl=TRUE))[1L]-1L
  txt <- rawToChar(memDecompress(jsonlite::base64_dec(paste0(sub(pat,'\\1',head(tail,n),perl=TRUE),collapse="")),type="xz"))
  Encoding(txt) <- "UTF-8"
  for (e in parse(text=txt)) if(is.call(e) && identical(e[[1]],as.name("<-")) && is.symbol(e[[2]]) &&
      as.character(e[[2]]) %in% c("monitora_v307_justificativas_projetar","monitora_v307_justificativas_adicionar_lote_atomico"))
    eval(e,env)
  k <- grep("^monitora_pendencias_justificativas_criar_lote <- function",s)
  end <- which(s=="}" & seq_along(s)>k)[1L]
  eval(parse(text=s[k:end],encoding="UTF-8"),env)
  env$monitora_v307_justificativas_ler_historico <- function(...) {
      hist <- data.table::copy(historico)
      attr(hist,"monitora_v307_aliases") <- aprovados
      hist
  }
  env$MONITORA_EXEC_ID <- "teste-regressao"
  env$MONITORA_SCRIPT_VERSAO <- "3.0.9"
  env$monitora_correcao_hash_texto <- env$monitora_v307_justificativas_hash
  env$monitora_pendencias_justificativas_template <- env$monitora_v307_justificativas_template
  env$monitora_pendencias_ocorrencia_id <- env$monitora_v307_justificativas_ocorrencia_id
  atuais <- data.table::copy(diagnostico)
  atuais[, ocorrencia_id := id_depois$ocorrencia_id]
  lote <- env$monitora_pendencias_justificativas_criar_lote(atuais[1L],"Pessoa teste","pendencia_legitima",
   "Ocorrencia revisada no teste do script empacotado.","2026-11-30 13:00:00")
  stopifnot(isTRUE(lote$ok))
  a <- env$monitora_v307_justificativas_adicionar_lote_atomico(historico[0L],lote$dados,atuais)
  if (!isTRUE(a$ok)) stop(a$erro)
  verified <- env$monitora_v307_justificativas_projetar(atuais,a$dados)
  stopifnot(verified$pendencias_remanescentes[COLETA=="C1", status_justificativa] == "vigente")
  cat("PASS integração do R empacotado: criar, inserir e projetar lote após troca já registrada.\n")
})

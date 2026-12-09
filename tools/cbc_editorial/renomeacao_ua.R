# Aceita uma nova identidade de UA sem sobrescrever aliases históricos.
monitora_v309_justificativas_chaves_ua <- c("UC", "EA", "COLETA", "ANO", "CICLO", "CAMPANHA")

monitora_v309_justificativas_resumo_ua <- function(registros) {
  chaves <- monitora_v309_justificativas_chaves_ua
  ids <- intersect(c("MONITORA_ROW_ID", "monitora_row_id"), names(registros))
  if (!length(ids) || !all(c(chaves, "UA") %in% names(registros))) return(NULL)
  colunas <- c(chaves, "UA", ids[1L])
  x <- data.table::as.data.table(lapply(registros[, ..colunas], function(z) enc2utf8(trimws(as.character(z)))))
  data.table::setnames(x, ids[1L], "row_id")
  x <- x[, .(
    codigo = if (data.table::uniqueN(UA) == 1L) UA[1L] else NA_character_,
    valido = all(!is.na(row_id) & nzchar(row_id)) && !anyDuplicated(row_id),
    pontos = list(sort(row_id, method = "radix"))
  ), by = chaves]
  x <- x[!duplicated(x, by = c("UC", "COLETA")) & !duplicated(x, by = c("UC", "COLETA"), fromLast = TRUE)]
  x[valido & !is.na(codigo) & nzchar(codigo)]
}

monitora_v309_justificativas_renomeacoes_ua <- function(antes, depois) {
  if (is.null(antes) || is.null(depois) || !nrow(antes) || !nrow(depois)) return(NULL)
  chaves <- monitora_v309_justificativas_chaves_ua
  pares <- merge(antes, depois, by = chaves, suffixes = c("_antes", "_depois"))
  pares <- pares[codigo_antes != codigo_depois]
  if (!nrow(pares)) return(NULL)
  pares[mapply(identical, pontos_antes, pontos_depois), c(chaves, "codigo_antes", "codigo_depois", "pontos_depois"), with = FALSE]
}

monitora_v309_justificativas_aliases_contextuais <- function(ocorrencias, historico, aliases = NULL) {
  historicos <- monitora_v307_justificativas_juntar(
    list(aliases, attr(historico, "monitora_v307_aliases", exact = TRUE)), aliases = TRUE
  )
  atuais <- monitora_v307_justificativas_aliases(ocorrencias)
  indice_h <- match(atuais$alias_ocorrencia_id, historicos$alias_ocorrencia_id)
  conflitos <- which(!is.na(indice_h) &
    atuais$assinatura_sha256 != historicos$assinatura_sha256[indice_h])
  if (!length(conflitos)) return(monitora_v307_justificativas_juntar(list(historicos, atuais), aliases = TRUE))

  pos_h <- indice_h[conflitos]
  candidatos <- atuais[conflitos]
  legados <- grepl("^occ_[a-f0-9]{24}$", candidatos$alias_ocorrencia_id)
  eventos_ids <- historico$ocorrencia_id
  protegidos <- unique(c(eventos_ids,
    historicos$ocorrencia_id_canonico[match(eventos_ids, historicos$alias_ocorrencia_id)]))
  sem_vinculo <- !historicos$ocorrencia_id_canonico[pos_h] %in% protegidos

  marca <- "diagnostico_ua_renomeada:ocorrencia_id"
  selos <- historicos[origem_alias == marca & alias_ocorrencia_id == ocorrencia_id_canonico]
  selado <- candidatos$assinatura_sha256 %in% selos$assinatura_sha256
  comprovado <- rep(FALSE, length(conflitos))
  base <- get0("MONITORA_V307_JUSTIFICATIVAS_BASE", ifnotfound = NULL, inherits = TRUE)
  trocas <- base$uas_renomeadas
  if (!is.null(trocas) && nrow(trocas)) {
    chaves <- monitora_v309_justificativas_chaves_ua
    oc <- data.table::copy(data.table::as.data.table(ocorrencias))
    oc[, assinatura_atual := monitora_v307_justificativas_identidade(oc)$assinatura_sha256]
    alvos <- oc[match(candidatos$assinatura_sha256, assinatura_atual)]
    for (chave in chaves) data.table::set(alvos, j = chave, value = enc2utf8(trimws(as.character(alvos[[chave]]))))
    for (i in which(legados & sem_vinculo & !selado)) {
      alvo <- alvos[i]
      if (!all(c(chaves, "UA", "monitora_row_id") %in% names(alvo)) ||
          is.na(alvo$monitora_row_id) || !nzchar(trimws(as.character(alvo$monitora_row_id))) ||
          grepl("^(pendencia_espacial|alerta_espacial|espacial|formacao|mudanca_formacao|uas_duplicadas)", alvo$tipo_ocorrencia)) next
      candidata <- trocas[alvo, on = chaves, nomatch = 0L]
      if (nrow(candidata) != 1L ||
          !identical(candidata$codigo_depois, as.character(alvo$UA)) ||
          !as.character(alvo$monitora_row_id) %in% candidata$pontos_depois[[1L]]) next
      alvo[, UA := candidata$codigo_antes]
      anterior <- monitora_v307_justificativas_identidade(alvo)
      comprovado[i] <- identical(unname(anterior$assinatura_sha256),
        historicos$assinatura_sha256[pos_h[i]])
    }
  }
  aceitos <- legados & sem_vinculo & (selado | comprovado)
  if (!any(aceitos)) return(monitora_v307_justificativas_juntar(list(historicos, atuais), aliases = TRUE))
  destinos <- candidatos$ocorrencia_id_canonico[aceitos]
  atuais <- atuais[-conflitos[aceitos]]
  atuais[alias_ocorrencia_id == ocorrencia_id_canonico & ocorrencia_id_canonico %in% destinos,
    origem_alias := marca]
  monitora_v307_justificativas_juntar(list(historicos, atuais), aliases = TRUE)
}

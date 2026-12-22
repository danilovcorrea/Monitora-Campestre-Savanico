"""Patch local da v3.0.10: procedência da raiz e política de UUID na exportação XLSX."""

ROOT_RESOLVER = r'''monitora_validados_uuid_raiz_original <- function(dt) {
  dt <- data.table::as.data.table(dt)
  n <- nrow(dt)
  coleta <- monitora_validados_limpar_ausencia_saida(
    monitora_validados_pegar(dt, c("COLETA", "coleta"), n)$valor
  )
  chave <- monitora_validados_chave_coleta(dt)
  chave[nzchar(coleta)] <- paste0("coleta=", coleta[nzchar(coleta)])
  raiz_nomes <- names(dt)[tolower(names(dt)) %in% c(
    "uuid", "uuid_coleta_formulario", "uuid_formulario")]
  coleta_nomes <- names(dt)[tolower(names(dt)) %in% c("coleta_uuid", "uuid_coleta")]
  ponto_nomes <- names(dt)[tolower(names(dt)) %in% c(
    "monitora_uuid_registro_canonico", "monitora_row_uuid",
    "amostragem/registro/uuid", "uuid (amostragem/registro)", "uuid_registro")]
  res <- list(valor = rep("", n), origem = rep("", n), estado = rep("ausente", n))
  if (!n || !length(raiz_nomes)) return(res)
  valores <- lapply(dt[, unique(c(raiz_nomes, coleta_nomes, ponto_nomes)), with = FALSE],
    monitora_validados_limpar_ausencia_saida)
  grupos <- split(seq_len(n), chave)
  for (idx in grupos) {
    pontos <- unique(tolower(unlist(lapply(valores[ponto_nomes], `[`, idx), use.names = FALSE)))
    pontos <- pontos[monitora_validados_uuid_valido(pontos)]
    ids_coleta <- unique(tolower(unlist(lapply(valores[coleta_nomes], `[`, idx), use.names = FALSE)))
    ids_coleta <- ids_coleta[monitora_validados_uuid_valido(ids_coleta)]
    origens <- character()
    raizes <- character()
    conflito <- FALSE
    for (nm in raiz_nomes) {
      v <- unique(valores[[nm]][idx])
      v <- v[nzchar(v)]
      if (!length(v)) next
      v_chave <- unique(tolower(v))
      generico <- identical(tolower(nm), "uuid")
      # Aliases históricos "UUID" podem identificar cada ponto. Só tratar
      # como raiz quando há uma identidade única, distinta dos UUID de ponto
      # e de coleta. Uma coluna explicitamente de formulário não é alias de ponto.
      if (generico && all(v_chave %in% pontos)) next
      if (!all(monitora_validados_uuid_valido(v)) || length(v_chave) != 1L ||
          any(v_chave %in% c(pontos, ids_coleta))) {
        conflito <- TRUE
        next
      }
      if (generico && !length(pontos)) next
      origens <- c(origens, nm)
      raizes <- c(raizes, v[1L])
    }
    if (conflito || length(unique(tolower(raizes))) > 1L) {
      res$estado[idx] <- "conflito_ou_colisao"
    } else if (length(raizes)) {
      res$valor[idx] <- raizes[1L]
      res$origem[idx] <- paste(origens, collapse = ";")
      res$estado[idx] <- "raiz_comum_distinta"
    }
  }
  res
}
'''

ROOT_BRANCH = r'''  if (identical(alvo, "uuid")) {
    raiz <- monitora_validados_uuid_raiz_original(dt)
    v <- raiz$valor
    idx_sint <- which(!monitora_validados_uuid_valido(v))
    if (length(idx_sint)) v[idx_sint] <- uuid_sintetico_indices(idx_sint)
    origens <- unique(raiz$origem[nzchar(raiz$origem)])
    return(list(valor = v,
      coluna = if (length(origens) == 1L) origens[1L] else NA_character_,
      estrategia = if (!length(idx_sint)) "raiz_original_comum_distinta_dos_pontos_e_coleta" else
        "raiz_original_com_fallback_deterministico_interno_sem_prova_de_atualizacao"))
  }
  candidatos <- c("coleta_uuid", "COLETA_UUID", "uuid_coleta", "UUID_COLETA")
  col <- monitora_validados_primeira_coluna(dt, candidatos)
'''

# Este teste usa a fonte canônica da mesma execução. O CSV registros_validados
# continua tendo o contrato fixo inclusive para inclusão com IDs internos.
PROOF = r'''# Reconhece as assinaturas determinísticas de ponto conhecidas quando a chave,
# identidade de linha e posição de origem ainda permitem reconstruir a semente.
# Ausência de correspondência não prova origem PRD: esse cotejo é independente.
monitora_importacao_sismonitora_ponto_sintetico_fonte <- function(fontes, indices, pontos) {
  n <- nrow(fontes)
  if (!n) return(logical())
  chave <- monitora_validados_chave_registro(fontes)
  chave[is.na(chave)] <- ""
  col_normalizador <- get0("MONITORA_COL_ROW_ID", ifnotfound = "MONITORA_ROW_ID", inherits = TRUE)
  id_normalizado <- if (col_normalizador %in% names(fontes)) as.character(fontes[[col_normalizador]]) else rep("", n)
  id_normalizado[is.na(id_normalizado)] <- ""
  col_validado <- intersect(c("MONITORA_ROW_ID", ".id"), names(fontes))[1L]
  id_validado <- if (!is.na(col_validado)) monitora_validados_limpar_ausencia_saida(fontes[[col_validado]]) else rep("", n)
  sementes <- list(
    recuperacao = paste0(chave, "|row_id=", id_normalizado, "|linha=", indices),
    validado = paste0(chave, "|row_id=", id_validado, "|linha=", indices))
  niveis <- list(recuperacao = c("uuid_registro_recuperacao_r24e19", "uuid_registro_colisao_r24e19"),
    validado = c("uuid_registro_deterministico_por_linha", "uuid_registro_colisao_validado"))
  if (identical(sementes$recuperacao, sementes$validado)) {
    sementes <- sementes["recuperacao"]
    niveis$recuperacao <- c(niveis$recuperacao, niveis$validado)
  }
  # O primeiro bloco hexadecimal permite eliminar quase todos os candidatos
  # rapidamente. Calcula-se o hash inicial pelo algoritmo original; atualizar
  # os bytes da semente em vetores conserva exatamente a aritmética histórica.
  # Um prefixo coincidente é sempre confirmado pelo UUID completo original.
  hex_num <- function(x) strtoi(substr(x, 1L, 4L), 16L) * 65536 + strtoi(substr(x, 5L, 8L), 16L)
  prefixo_esperado <- hex_num(substr(tolower(pontos), 1L, 8L))
  resultado <- rep(FALSE, n)
  for (fam in names(sementes)) {
    seed <- sementes[[fam]]
    for (ini in seq.int(1L, n, by = 4096L)) {
      idx <- seq.int(ini, min(n, ini + 4095L))
      bytes <- lapply(enc2utf8(seed[idx]), function(v) as.integer(charToRaw(v)))
      tamanhos <- lengths(bytes)
      matriz <- matrix(NA_integer_, nrow = length(idx), ncol = max(tamanhos))
      for (j in seq_along(bytes)) matriz[j, seq_len(tamanhos[j])] <- bytes[[j]]
      for (nivel in niveis[[fam]]) {
        h <- rep(hex_num(monitora_validados_hash32("", paste0(nivel, "_1"))), length(idx))
        for (j in seq_len(ncol(matriz))) {
          pos <- which(!is.na(matriz[, j]))
          h[pos] <- (as.numeric(bitwXor(as.integer(h[pos] %% 2147483647), matriz[pos, j])) * 16777619) %% 4294967296
        }
        candidatos <- idx[which(!is.na(prefixo_esperado[idx]) & h == prefixo_esperado[idx])]
        if (length(candidatos)) {
          iguais <- tolower(pontos[candidatos]) == monitora_validados_uuid_deterministico(seed[candidatos], nivel)
          resultado[candidatos[which(iguais)]] <- TRUE
        }
      }
    }
  }
  resultado
}

monitora_importacao_sismonitora_validar_fonte_uuid <- function(registros, registros_corrig) {
  if (!nrow(registros)) return(invisible(TRUE))
  if (is.null(registros_corrig)) {
    stop("Atualização por UUID exige a fonte registros_corrig que originou registros_validados.", call. = FALSE)
  }
  fontes <- data.table::as.data.table(registros_corrig)
  n <- nrow(fontes)
  ids <- monitora_validados_limpar_ausencia_saida(
    monitora_validados_pegar(fontes, c("COLETA", "coleta"), n)$valor)
  indices_fonte <- which(ids %in% registros$coleta)
  fontes <- fontes[indices_fonte]
  n <- nrow(fontes)
  ids <- monitora_validados_limpar_ausencia_saida(
    monitora_validados_pegar(fontes, c("COLETA", "coleta"), n)$valor)
  raiz <- monitora_validados_uuid_raiz_original(fontes)$valor
  col_ponto <- monitora_validados_primeira_coluna(fontes, c(
    "ponto_amostral (amostragem/registro)", "amostragem/registro/ponto_amostral"))
  if (is.na(col_ponto)) stop("Fonte sem ponto amostral para provar os UUID de registro.", call. = FALSE)
  pos <- suppressWarnings(as.integer(fontes[[col_ponto]]))
  coleta_nomes <- names(fontes)[tolower(names(fontes)) %in% c("coleta_uuid", "uuid_coleta")]
  ponto_nomes <- names(fontes)[tolower(names(fontes)) %in% c(
    "monitora_uuid_registro_canonico", "amostragem/registro/uuid",
    "uuid (amostragem/registro)", "uuid_registro", "monitora_row_uuid")]
  pontos <- rep("", n)
  for (nm in ponto_nomes) {
    v <- monitora_validados_limpar_ausencia_saida(fontes[[nm]])
    validos <- monitora_validados_uuid_valido(v)
    conflito_ponto <- nzchar(pontos) & validos & tolower(pontos) != tolower(v)
    if (any(conflito_ponto)) {
      stop("Atualização por UUID bloqueada: aliases válidos do UUID de ponto divergem na mesma linha da fonte.", call. = FALSE)
    }
    ok <- !nzchar(pontos) & monitora_validados_uuid_valido(v)
    pontos[ok] <- v[ok]
  }
  if (any(monitora_importacao_sismonitora_ponto_sintetico_fonte(fontes, indices_fonte, pontos))) {
    stop("Atualização por UUID bloqueada: UUID de ponto coincide com assinatura determinística conhecida reconstruída da fonte.", call. = FALSE)
  }
  coleta_uuid <- rep("", n)
  for (idx in split(seq_len(n), ids)) {
    vv <- unlist(lapply(coleta_nomes, function(nm) fontes[[nm]][idx]), use.names = FALSE)
    vv <- monitora_validados_limpar_ausencia_saida(vv)
    vv <- vv[nzchar(vv)]
    if (length(vv) && all(monitora_validados_uuid_valido(vv)) &&
        length(unique(tolower(vv))) == 1L) coleta_uuid[idx] <- vv[1L]
  }
  prova <- data.table::data.table(coleta = ids, ponto = pos, raiz = raiz,
    uuid_coleta = coleta_uuid, uuid_ponto = pontos)
  validado <- data.table::data.table(coleta = as.character(registros$coleta),
    ponto = suppressWarnings(as.integer(registros[["amostragem/registro/ponto_amostral"]])),
    raiz_val = as.character(registros$uuid), coleta_val = as.character(registros$coleta_uuid),
    ponto_val = as.character(registros[["amostragem/registro/uuid"]]))
  if (anyDuplicated(prova[, .(coleta, ponto)]) || anyDuplicated(validado[, .(coleta, ponto)]) ||
      anyNA(prova$ponto) || anyNA(validado$ponto)) {
    stop("Atualização por UUID: fonte ou validação com chave coleta/ponto inválida ou duplicada.", call. = FALSE)
  }
  cotejo <- merge(validado, prova, by = c("coleta", "ponto"), all.x = TRUE, sort = FALSE)
  ok <- with(cotejo, monitora_validados_uuid_valido(raiz) &
    monitora_validados_uuid_valido(uuid_coleta) & monitora_validados_uuid_valido(uuid_ponto) &
    tolower(raiz) == tolower(raiz_val) & tolower(uuid_coleta) == tolower(coleta_val) &
    tolower(uuid_ponto) == tolower(ponto_val))
  # Rejeitar também os IDs determinísticos internos historicamente materializados
  # como se fossem IDs originais. Não se usa a sintaxe hexadecimal como prova.
  seed <- paste0("coleta=", cotejo$coleta)
  chaves <- unique(seed)
  idx <- match(seed, chaves)
  sinteticos <- tolower(cotejo$raiz_val) == monitora_validados_uuid_deterministico(chaves, "uuid_deterministico")[idx] |
    tolower(cotejo$coleta_val) == monitora_validados_uuid_deterministico(chaves, "coleta_uuid_deterministico")[idx]
  aud_pontos <- get0("MONITORA_AUDITORIA_UUID_REGISTRO_SESSAO", ifnotfound = NULL, inherits = TRUE)
  if (!is.null(aud_pontos) && all(c("status", "valor_final") %in% names(aud_pontos))) {
    ids_sint <- tolower(as.character(aud_pontos$valor_final[grepl("sintetizado", aud_pontos$status)]))
    if (any(tolower(cotejo$ponto_val) %in% ids_sint)) {
      stop("Atualização por UUID bloqueada: auditoria desta execução identifica UUID de ponto sintetizado.", call. = FALSE)
    }
    if ("motivo" %in% names(aud_pontos)) {
      ids_conflito <- tolower(as.character(aud_pontos$valor_final[grepl("fontes_uuid_divergentes", aud_pontos$motivo)]))
      if (any(tolower(cotejo$ponto_val) %in% ids_conflito)) {
        stop("Atualização por UUID bloqueada: auditoria desta execução registrou aliases válidos de ponto divergentes antes da normalização.", call. = FALSE)
      }
    }
  }
  if (nrow(cotejo) != nrow(validado) || anyNA(ok) || !all(ok) || anyNA(sinteticos) || any(sinteticos)) {
    stop("Atualização por UUID bloqueada: raiz de formulário, coleta ou ponto sem correspondência original comprovada ou com UUID sintético.", call. = FALSE)
  }
  invisible(TRUE)
}

monitora_importacao_sismonitora_validar_identidades <- function(registros) {
  valido <- function(x) !is.na(x) & grepl("^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$", x)
  dt <- data.table::as.data.table(registros)[, .(
    coleta = as.character(coleta), raiz = tolower(trimws(as.character(uuid))),
    id_coleta = tolower(trimws(as.character(coleta_uuid))),
    id_ponto = tolower(trimws(as.character(get("amostragem/registro/uuid")))))]
  if (!nrow(dt) || any(!valido(dt$raiz)) || any(!valido(dt$id_coleta)) ||
      any(!valido(dt$id_ponto)) || anyDuplicated(dt$id_ponto)) {
    stop("Atualização por UUID: raiz/coleta/pontos inválidos ou UUID de ponto duplicado.", call. = FALSE)
  }
  por_coleta <- dt[, .(n = .N, raiz = unique(raiz)[1L], id_coleta = unique(id_coleta)[1L],
    n_raizes = data.table::uniqueN(raiz), n_ids_coleta = data.table::uniqueN(id_coleta)), by = coleta]
  if (any(por_coleta$n != 101L | por_coleta$n_raizes != 1L | por_coleta$n_ids_coleta != 1L) ||
      anyDuplicated(por_coleta$raiz) || anyDuplicated(por_coleta$id_coleta) ||
      length(intersect(por_coleta$raiz, por_coleta$id_coleta)) ||
      length(intersect(c(por_coleta$raiz, por_coleta$id_coleta), dt$id_ponto))) {
    stop("Atualização por UUID: cardinalidade ou colisão entre UUID de formulário, coleta e registro.", call. = FALSE)
  }
  invisible(TRUE)
}
'''

POLICY = r'''monitora_importacao_sismonitora_politicas <- function(registros, remover_uuid, caminho_politica) {
  ids <- as.character(registros$coleta)
  if (!nzchar(caminho_politica)) {
    return(rep(if (isTRUE(remover_uuid)) "remover" else "preservar", length(ids)))
  }
  if (!file.exists(caminho_politica)) stop("Manifesto de política UUID não encontrado.", call. = FALSE)
  politica <- data.table::fread(caminho_politica, colClasses = "character", encoding = "UTF-8",
    check.names = FALSE, showProgress = FALSE)
  if (!identical(names(politica), c("coleta", "politica_uuid")) || !nrow(politica) ||
      anyNA(politica$coleta) || anyNA(politica$politica_uuid) ||
      any(!nzchar(politica$coleta)) || anyDuplicated(politica$coleta) ||
      !all(politica$politica_uuid %in% c("remover", "preservar")) ||
      !setequal(politica$coleta, unique(ids))) {
    stop("Manifesto de política UUID deve conter exatamente uma linha por coleta desta execução, com coleta,politica_uuid (remover ou preservar).", call. = FALSE)
  }
  politica$politica_uuid[match(ids, politica$coleta)]
}

monitora_importacao_sismonitora_contextos_politicas <- function(registros, politica, manifesto_explicito) {
  if (!isTRUE(manifesto_explicito)) {
    contexto <- monitora_importacao_sismonitora_contextos(registros)
    contexto[, politica_uuid := politica[1L]]
    return(contexto)
  }
  grupos <- split(seq_len(nrow(registros)), politica)
  contexto <- data.table::rbindlist(lapply(names(grupos), function(pol) {
    indices <- grupos[[pol]]
    x <- monitora_importacao_sismonitora_contextos(registros[indices])
    x[, `:=`(linhas = lapply(linhas, function(i) indices[i]), politica_uuid = pol)]
    x[, contexto_hash := vapply(contexto_hash, function(h) substr(
      digest::digest(paste(h, pol, sep = "|"), algo = "sha256", serialize = FALSE), 1L, 10L), character(1L))]
    x[, nome_arquivo := sub("\\.xlsx$", paste0("__", pol, ".xlsx"), nome_arquivo)]
    x
  }), use.names = TRUE)
  data.table::setorder(contexto, uc, ciclo, campanha, politica_uuid)
  contexto[, contexto_ordem := seq_len(.N)]
  contexto[, contexto_id := paste0("ctx-", sprintf("%03d", contexto_ordem), "-", contexto_hash)]
  if (anyDuplicated(contexto$contexto_hash) || anyDuplicated(contexto$nome_arquivo)) {
    stop("Colisão inesperada entre lotes de políticas UUID.", call. = FALSE)
  }
  contexto
}
'''


def _one(script, old, new):
    if script.count(old) != 1:
        raise ValueError(f"Âncora UUID não singular: {old[:100]!r} (n={script.count(old)})")
    return script.replace(old, new, 1)


def apply(script: str) -> str:
    # Entrada e saída devem ser textos, preservando todo conteúdo fora das âncoras.
    script = _one(script, 'monitora_validados_uuid_por_coleta_ou_sintetico <- function(dt, alvo = c("coleta_uuid", "uuid")) {',
        ROOT_RESOLVER + '\nmonitora_validados_uuid_por_coleta_ou_sintetico <- function(dt, alvo = c("coleta_uuid", "uuid")) {')
    begin = '  candidatos <- if (identical(alvo, "coleta_uuid")) {'
    end = '  if (!is.na(col) && col %in% names(dt)) {\n    v <- monitora_validados_limpar_ausencia_saida(dt[[col]])\n    ok_uuid <- nzchar(v) & monitora_validados_uuid_valido(v)'
    if script.count(begin) != 1: raise ValueError('Âncora original de seleção UUID não singular.')
    i = script.index(begin); j = script.index(end, i)
    script = script[:i] + ROOT_BRANCH + script[j:]
    marker = 'monitora_importacao_sismonitora_preparar <- function('
    script = _one(script, marker, PROOF + '\n' + POLICY + '\n' + marker)
    # Verificação estrutural mesmo em chamadas diretas do preparador (sem origem não comprova PRD).
    script = _one(script, '  dt <- dt[, lapply(.SD, as.character)]\n  chaves_contexto <- c("uc", "ciclo", "campanha")',
        '  dt <- dt[, lapply(.SD, as.character)]\n  if (!isTRUE(remover_uuid)) monitora_importacao_sismonitora_validar_identidades(dt)\n  chaves_contexto <- c("uc", "ciclo", "campanha")')
    script = _one(script, '    fonte_csv,\n    remover_uuid = get0(\n    "MONITORA_REMOVER_UUID_IMPORTACAO_SISMONITORA",\n    ifnotfound = TRUE,\n    inherits = TRUE\n    )) {',
        '    fonte_csv,\n    remover_uuid = get0(\n    "MONITORA_REMOVER_UUID_IMPORTACAO_SISMONITORA",\n    ifnotfound = TRUE,\n    inherits = TRUE\n    ),\n    registros_corrig = NULL,\n    caminho_politica = Sys.getenv("MONITORA_ARQUIVO_POLITICA_UUID_IMPORTACAO_SISMONITORA", unset = "")) {')
    script = _one(script, '  contextos <- monitora_importacao_sismonitora_contextos(registros_dt)\n  n_contextos <- nrow(contextos)',
        '''  politica <- monitora_importacao_sismonitora_politicas(registros_dt, remover_uuid, caminho_politica)
  atualizacao <- registros_dt[politica == "preservar"]
  if (nrow(atualizacao)) {
    monitora_importacao_sismonitora_validar_identidades(atualizacao)
    monitora_importacao_sismonitora_validar_fonte_uuid(atualizacao, registros_corrig)
  }
  contextos <- monitora_importacao_sismonitora_contextos_politicas(registros_dt, politica, nzchar(caminho_politica))
  sha256_politica <- if (nzchar(caminho_politica)) digest::digest(file = caminho_politica, algo = "sha256") else ""
  n_contextos <- nrow(contextos)''')
    script = _one(script, '    registros_dt[contextos$linhas[[ii]]],\n    schema,\n    remover_uuid = remover_uuid',
        '    registros_dt[contextos$linhas[[ii]]],\n    schema,\n    remover_uuid = identical(contextos$politica_uuid[ii], "remover")')
    # O manifesto usa a política efetiva de cada lote; o resto da execução
    # conserva a opção global como padrão quando não há manifesto explícito.
    script = _one(script, '    preparado <- preparados[[ii]]\n    caminho_relativo <- paste0(',
        '    preparado <- preparados[[ii]]\n    remover_uuid_contexto <- identical(contextos$politica_uuid[ii], "remover")\n    caminho_relativo <- paste0(')
    a = script.index('    manifestos[[ii]] <- data.table::data.table(')
    b = script.index('\n  auditoria <- data.table::rbindlist(', a)
    part = script[a:b]
    if part.count('isTRUE(remover_uuid)') != 5: raise ValueError('Estrutura de política no manifesto mudou.')
    part = part.replace('isTRUE(remover_uuid)', 'isTRUE(remover_uuid_contexto)')
    part = part.replace('    sha256_fonte = sha256_fonte,', '    sha256_fonte = sha256_fonte,\n    exec_id = as.character(exec_id)[1L],\n    sha256_manifesto_politica_uuid = sha256_politica,')
    script = script[:a] + part + script[b:]
    script = _one(script, '      "; política UUID=", if (isTRUE(remover_uuid)) "remover" else "preservar",',
        '      "; política UUID=", paste(sort(unique(politica)), collapse = "+"),')
    script = _one(script, '      if (isTRUE(remover_uuid)) "removidos somente do XLSX para inclusão" else "preservados no XLSX para eventual atualização, dependente de homologação funcional",',
        '      "removidos no XLSX de inclusão e preservados nos lotes de atualização após cotejo com a fonte, sujeitos à homologação funcional",')
    for prefix, indent in [('out_cache', '      '), ('out', '    ')]:
        old = f'{indent}registros_validados = {prefix},\n{indent}output_dir = output_dir,'
        new = f'{indent}registros_validados = {prefix},\n{indent}registros_corrig = registros_corrig,\n{indent}output_dir = output_dir,'
        script = _one(script, old, new)
    return script

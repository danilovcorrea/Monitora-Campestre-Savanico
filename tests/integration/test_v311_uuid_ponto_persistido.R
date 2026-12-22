#!/usr/bin/env Rscript
# Regressão focal: um UUID plausível não comprova origem de produção.
suppressPackageStartupMessages(library(data.table))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, file.exists(args[[1L]]))
linhas <- readLines(args[[1L]], warn = FALSE, encoding = "UTF-8")
amb <- new.env(parent = globalenv())
amb$MONITORA_GERAR_REGISTROS_VALIDADOS_IMPORTACAO_SISMONITORA <- TRUE
amb$MONITORA_COL_ROW_ID <- "MONITORA_ROW_ID"
bloco <- function(inicio, fim, antes = 0L) {
  a <- grep(paste0("^", inicio), linhas) - antes
  b <- grep(paste0("^", fim), linhas) - 1L
  stopifnot(length(a) == 1L, length(b) == 1L, a < b)
  eval(parse(text = linhas[a:b]), envir = amb)
}
bloco("monitora_validados_aliases_xlsform_historico <-", "monitora_validados_derive_datetime <-")
bloco("monitora_importacao_sismonitora_modelo_sha256 <-", "monitora_registros_validados_exportar <-", 1L)
uuid <- function(i) sprintf("00000000-0000-4000-8000-%012d", i)
erro <- function(expr, padrao) {
  msg <- tryCatch({ force(expr); "" }, error = conditionMessage)
  stopifnot(grepl(padrao, msg, fixed = TRUE))
}
fonte <- data.table(COLETA = rep(c("TRN", "PRD"), each = 101L), PROTOCOLO = "Básico",
  UC = "Unidade de Conservação", CICLO = "Ciclo", CAMPANHA = "Campanha", EA = "EA1", UA = "UA1",
  `ponto_amostral (amostragem/registro)` = rep(1:101, 2L),
  `ponto_metro (amostragem/registro)` = rep(seq(0, 50, .5), 2L),
  coleta_uuid = rep(uuid(9001:9002), each = 101L), UUID = rep(uuid(8001:8002), each = 101L),
  `uuid (amostragem/registro)` = uuid(1:202), MONITORA_UUID_REGISTRO_CANONICO = uuid(1:202),
  MONITORA_ROW_ID = paste0("linha-", seq_len(202L)))
validado <- fonte[COLETA == "PRD", .(coleta = COLETA, uuid = UUID, coleta_uuid,
  `amostragem/registro/ponto_amostral` = `ponto_amostral (amostragem/registro)`,
  `amostragem/registro/uuid` = MONITORA_UUID_REGISTRO_CANONICO)]
stopifnot(amb$monitora_importacao_sismonitora_validar_identidades(validado),
  amb$monitora_importacao_sismonitora_validar_fonte_uuid(validado, fonte))

# Um alias divergente não pode ser resolvido por mera precedência de coluna.
div <- copy(fonte)
div[102L, `uuid (amostragem/registro)` := uuid(9999)]
erro(amb$monitora_importacao_sismonitora_validar_fonte_uuid(validado, div), "aliases válidos")
# Caixa diferente e aliases iguais continuam compatíveis.
igual <- copy(fonte)
igual[102L, `uuid (amostragem/registro)` := toupper(`uuid (amostragem/registro)`)]
stopifnot(amb$monitora_importacao_sismonitora_validar_fonte_uuid(validado, igual))
# O fluxo normal pode normalizar os dois aliases antes da exportação. A
# divergência válida observada anteriormente deve continuar bloqueante.
amb$MONITORA_AUDITORIA_UUID_REGISTRO_SESSAO <- data.table(
  status = "recuperado_automaticamente", motivo = "fontes_uuid_divergentes_canonica_priorizada",
  valor_final = validado[["amostragem/registro/uuid"]][1L])
erro(amb$monitora_importacao_sismonitora_validar_fonte_uuid(validado, fonte), "antes da normalização")
rm("MONITORA_AUDITORIA_UUID_REGISTRO_SESSAO", envir = amb)

# A posição é a da fonte integral, inclusive o lote TRN anterior, e não a do
# subconjunto PRD. Testar explicitamente cada nível determinístico conhecido.
seed <- paste0(amb$monitora_validados_chave_registro(fonte), "|row_id=", fonte$MONITORA_ROW_ID,
  "|linha=", seq_len(nrow(fonte)))
niveis <- c("uuid_registro_recuperacao_r24e19", "uuid_registro_colisao_r24e19",
  "uuid_registro_deterministico_por_linha", "uuid_registro_colisao_validado")
for (nivel in niveis) {
  f <- copy(fonte); v <- copy(validado)
  sintetico <- amb$monitora_validados_uuid_deterministico(seed[102L], nivel)
  f[102L, `:=`(`uuid (amostragem/registro)` = sintetico, MONITORA_UUID_REGISTRO_CANONICO = sintetico)]
  v[1L, `amostragem/registro/uuid` := sintetico]
  stopifnot(amb$monitora_importacao_sismonitora_validar_identidades(v))
  erro(amb$monitora_importacao_sismonitora_validar_fonte_uuid(v, f), "assinatura determinística")
}

# Um sintético legítimo no lote de inclusão não bloqueia a prova do lote PRD.
f <- copy(fonte)
sint_trn <- amb$monitora_validados_uuid_deterministico(seed[1L], niveis[1L])
f[1L, `:=`(`uuid (amostragem/registro)` = sint_trn, MONITORA_UUID_REGISTRO_CANONICO = sint_trn)]
stopifnot(amb$monitora_importacao_sismonitora_validar_fonte_uuid(validado, f))
stopifnot(all(amb$monitora_importacao_sismonitora_politicas(validado, TRUE, "") == "remover"),
  all(amb$monitora_importacao_sismonitora_politicas(validado, FALSE, "") == "preservar"))
cat("PASS UUID r02: quatro sintéticos persistidos, aliases conflitantes, PRD preservado e inclusão legítima.\n")

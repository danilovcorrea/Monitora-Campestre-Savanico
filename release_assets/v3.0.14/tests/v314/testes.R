#!/usr/bin/env Rscript
# Ensaio com dados fictícios. Carrega somente definições e o trecho de cálculo.
suppressPackageStartupMessages(library(data.table))
setDTthreads(1L)
args <- commandArgs(trailingOnly = TRUE)
script <- if (length(args)) args[[1L]] else "monitora_campsav_alvo_global_v3.0.14.R"
source("tools/v308/carregar.R")
e <- monitora_v308_carregar(script)
stopifnot(identical(e$MONITORA_SCRIPT_VERSAO, "3.0.14"),
          identical(e$MONITORA_SCRIPT_BUILD_ID, "v3.0.14-20261228-r31"))
linhas <- readLines(script, encoding = "UTF-8")
trecho <- function(de, ate) {
  a <- which(startsWith(linhas, de))
  b <- which(startsWith(linhas, ate))
  stopifnot(length(a) == 1L, length(b) == 1L, b > a)
  parse(text = linhas[a:b], encoding = "UTF-8")
}
calculo <- trecho("herb_pattern <- paste(", "rm(monitora_ex_hl)")
resumo <- trecho("monitora_chaves_presenca <-", "rm(herb_presence, lenh_presence)")
ponto <- "ponto_amostral (amostragem/registro)"
formacao <- "Qual a formação vegetacional onde está situado o transecto?"
nota <- "Espécie ou nome popular (Lianas) (amostragem/registro)"
vivas <- c(nativa = "nativa", exotica = "exotica")
chaves <- c("UC", "UA", "ANO", "COLETA")
# Os cinco primeiros pontos têm o mesmo registro elegível. Há uma ocorrência
# idêntica fora da lista e outra no mesmo ponto de uma campanha posterior.
base <- data.table(
  UC = "Unidade fictícia", UA = "A", COLETA = c(rep(1L, 6L), 2L),
  ANO = c(rep(2090L, 6L), 2091L), form_veg = "campestre", ponto = c(1:6, 1L),
  nativa = c("lianas", "graminoide lianas", "arvore_acima lianas",
             "lianas", "lianas", "lianas", "lianas"),
  exotica = c(NA, NA, NA, "lianas", "graminoide", NA, NA),
  seca_morta = "palmeira", nota = "Herbácea"
)
estat <- unique(base[, .(UC, UA, COLETA, ANO, form_veg)])
estat[, ':='(nativa_lianas = c(6L, 1L), sum_herbacea = c(2L, 0L), sum_lenhosa = c(8L, 1L))]
manifesto <- base[1:5, .(UC, UA, ANO, COLETA, form_veg, ponto, origem = "nativa",
  categoria = "lianas", de = "L", para = "H", fonte = "observacao_campo",
  nota, lote = "exemplo", n_lote = "5")]
setnames(base, c("ponto", "form_veg", "nota"), c(ponto, formacao, nota))
simular <- function(m = NULL, dt = base, tab = estat, ausente = FALSE) {
  pasta <- tempfile("estrutura_viva_")
  dir.create(pasta)
  arq <- file.path(pasta, "manifesto.csv")
  if (!is.null(m) && !ausente) fwrite(m, arq)
  anterior <- Sys.getenv("MONITORA_EXCECOES_HL", unset = NA_character_)
  on.exit({
    if (is.na(anterior)) Sys.unsetenv("MONITORA_EXCECOES_HL")
    else Sys.setenv(MONITORA_EXCECOES_HL = anterior)
  }, add = TRUE)
  Sys.setenv(MONITORA_EXCECOES_HL = if (is.null(m)) "" else arq)
  ctx <- new.env(parent = e)
  ctx$MONITORA_OUTPUT_DIR <- pasta
  ctx$MONITORA_COLUNAS_FORMA_VIDA_STAT <- vivas
  ctx$monitora_chaves_stat_basicas <- chaves
  ctx$monitora_recurso_gc <- function(...) invisible(NULL)
  ctx$registros_corrig <- copy(dt)
  ctx$registros_corrig_stat <- copy(tab)
  eval(calculo, envir = ctx)
  eval(resumo, envir = ctx)
  stopifnot(identical(dt, ctx$registros_corrig),
            identical(tab$nativa_lianas, ctx$registros_corrig_stat$nativa_lianas))
  aud <- file.path(pasta, "03_auditorias", "estatisticas", "aud_excecoes_hl.csv")
  if (is.null(m)) stopifnot(is.null(ctx$MONITORA_V314_AUD_HL), !file.exists(aud))
  else {
    z <- fread(aud, encoding = "UTF-8")
    stopifnot(nrow(z) == nrow(m), identical(z$ponto, m$ponto),
              all(z$presenca_l_antes), all(z$presenca_h_depois),
              identical(z$presenca_h_antes, c(FALSE, TRUE, FALSE, FALSE, TRUE)),
              identical(z$presenca_l_depois, c(FALSE, FALSE, TRUE, TRUE, FALSE)))
  }
  out <- merge(ctx$herb_summary, ctx$lenh_summary, by = chaves)
  merge(out, ctx$registros_corrig_stat, by = chaves)[order(COLETA)]
}
controle <- simular()
novo <- simular(manifesto)
confirmado <- simular(copy(manifesto)[, ':='(fonte = "confirmacao_uc", nota = "-")])
stopifnot(
  identical(controle$sum_herbacea, c(2L, 0L)), identical(controle$sum_lenhosa, c(8L, 1L)),
  identical(controle$sum_presence_herb, c(2L, 0L)), identical(controle$sum_presence_lenh, c(6L, 1L)),
  identical(novo$sum_herbacea, c(7L, 0L)), identical(novo$sum_lenhosa, c(3L, 1L)),
  identical(novo$sum_presence_herb, c(5L, 0L)), identical(novo$sum_presence_lenh, c(3L, 1L)),
  all(novo$sum_herbacea + novo$sum_lenhosa == controle$sum_herbacea + controle$sum_lenhosa),
  identical(novo, confirmado)
)
cat("OK para contagem, presença, coexistência, origem, persistência da forma e campanha fora do lote.\n")

rejeitar <- function(m = manifesto, dt = base, tab = estat, ausente = FALSE) {
  msg <- tryCatch({simular(m, dt, tab, ausente); ""}, error = conditionMessage)
  stopifnot(startsWith(msg, "Exceções herbáceas/lenhosas:"))
}
rejeitar(ausente = TRUE)
rejeitar(manifesto[-1L])
rejeitar(copy(manifesto)[1, ANO := 2099L])
rejeitar(copy(manifesto)[1, ponto := 102L])
rejeitar(copy(manifesto)[1, ponto := 2L])
rejeitar(copy(manifesto)[1, origem := "exotica"])
rejeitar(copy(manifesto)[1, categoria := "arvore_acima"])
rejeitar(copy(manifesto)[1, para := "L"])
rejeitar(copy(manifesto)[1, fonte := "hipotese"])
rejeitar(copy(manifesto)[1, nota := "Herbácea | lenhosa"])
rejeitar(copy(manifesto)[1, lote := "outro"])
rejeitar(copy(manifesto)[, n_lote := NULL])
rejeitar(dt = copy(base)[1, nativa := "lianas lianas"])
rejeitar(dt = copy(base)[1, nativa := "arvore_abaixo"])
rejeitar(dt = copy(base)[1, (nota) := "Herbácea | lenhosa"])
rejeitar(dt = rbind(base, base[1]))
rejeitar(tab = rbind(estat, estat[1]))
rejeitar(tab = copy(estat)[1, nativa_lianas := 2L])
cat("OK para 18 condições impeditivas.\n")
# Verifica os 15 grupos, as definições editoriais e o contrato de presença.
perfil <- new.env(parent = e)
eval(trecho("herb_pattern <- paste(", "# Somente as listas de vegetação viva"), perfil)
classes_h <- c("graminoide", "erva_nao_graminoide", "bromelioide", "orquidea",
               "cactacea", "samambaia", "canela_de_ema")
classes_l <- c("arvore_abaixo", "arvore_acima", "arbusto_abaixo", "arbusto_acima",
               "palmeira", "ervas_de_passarinho", "bambu", "lianas")
stopifnot(all(grepl(perfil$herb_pattern, classes_h)),
          all(grepl(perfil$lenh_pattern, classes_l)),
          !any(grepl(perfil$herb_pattern, c(classes_l, "desconhecida"))),
          !any(grepl(perfil$lenh_pattern, c(classes_h, "desconhecida"))))
metodo <- paste(e$monitora_v30_escopo(), collapse = " ")
relatorio <- paste(deparse(body(e$monitora_relatorios_analiticos_gerar)), collapse = " ")
stopifnot(grepl("101 pontos de interceptação", metodo, fixed = TRUE),
          grepl("15 categorias de plantas vasculares", relatorio, fixed = TRUE),
          grepl("registros de um componente pelo total dos dois", relatorio, fixed = TRUE))
cat("OK para 15 categorias, definição da cobertura e denominador da proporção relativa.\n")

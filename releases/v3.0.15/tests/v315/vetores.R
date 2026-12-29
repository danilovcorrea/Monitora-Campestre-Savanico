#!/usr/bin/env Rscript
# Entradas sintéticas. Não executa a leitura de dados nem as rotinas de rede.
suppressPackageStartupMessages(library(data.table))
data.table::setDTthreads(1L)
args <- commandArgs(trailingOnly = TRUE)
script <- if (length(args)) args[[1L]] else "monitora_campsav_alvo_global_v3.0.15.R"
source("tools/v308/carregar.R")
e <- monitora_v308_carregar(script)
stopifnot(identical(e$MONITORA_SCRIPT_VERSAO, "3.0.15"),
          identical(e$MONITORA_SCRIPT_BUILD_ID, "v3.0.15-20261229-r32"))
testar <- function() {
  origem <- Sys.getenv("MONITORA_PDF_VETORIAL", unset = NA_character_)
  on.exit(if (is.na(origem)) Sys.unsetenv("MONITORA_PDF_VETORIAL") else Sys.setenv(MONITORA_PDF_VETORIAL = origem))
  sha <- function(f) digest::digest(file = f, algo = "sha256")
  erro <- function(x) inherits(try(force(x), silent = TRUE), "try-error")
  dados <- data.frame(ano = 2091:2098, media = 1:8, indicacao = c("▲", "▼", "△", "▽", "◆", "◇", "≈", "▲/△"))
  p <- ggplot2::ggplot(dados, ggplot2::aes(ano, media)) +
    ggplot2::geom_line() + ggplot2::geom_jitter(width = .1, height = .1) +
    ggplot2::geom_text(ggplot2::aes(label = indicacao), nudge_y = .35) +
    ggplot2::labs(caption = "Média · ▲/△ e ▼/▽ · ◆ mudança e ◇ estabilidade")
  pasta <- tempfile("controle_grafico_")
  dir.create(pasta)
  aferir <- function(modo, arquivo) {
    Sys.setenv(MONITORA_PDF_VETORIAL = modo)
    set.seed(315)
    retorno <- withVisible(e$monitora_v315_salvar(arquivo, p, width = 7, height = 4, dpi = 160, bg = "white"))
    stopifnot(identical(retorno$value, arquivo), !retorno$visible, file.size(arquivo) > 100)
    list(hash = sha(arquivo), semente = .Random.seed, dispositivo = grDevices::dev.cur())
  }
  padrao <- file.path(pasta, "inicial.png")
  set.seed(315)
  ggplot2::ggsave(padrao, p, width = 7, height = 4, dpi = 160, bg = "white")
  referencia <- list(hash = sha(padrao), semente = .Random.seed, dispositivo = grDevices::dev.cur())
  sem_pdf <- file.path(pasta, "sem_pdf.png")
  stopifnot(identical(aferir("desligado", sem_pdf), referencia), !dir.exists(file.path(pasta, "vetoriais")))
  pasta_painel <- file.path(pasta, "painel_iniciado_2093")
  dir.create(pasta_painel)
  png <- file.path(pasta_painel, "serie.png")
  pdf <- file.path(pasta_painel, "vetoriais", "serie.pdf")
  stopifnot(identical(aferir("obrigatorio", png), referencia), file.size(pdf) > 1000L)
  canonico <- function(f) normalizePath(f, winslash = "/", mustWork = TRUE)
  stopifnot(identical(canonico(e$monitora_v315_caminho_pdf(png)), canonico(pdf)))
  anterior <- c(sha(png), sha(pdf))
  convertido <- e$monitora_v315_glifos(grid::textGrob(c("Média", dados$indicacao), gp = grid::gpar(fontfamily = "sans")))
  stopifnot(identical(convertido$label, c("Média", dados$indicacao)),
            convertido$gp$fontfamily[[1L]] == "sans", all(convertido$gp$fontfamily[-1L] != "sans"))
  corpo <- e$monitora_v315_desenhar_pdf
  on.exit(e$monitora_v315_desenhar_pdf <- corpo, add = TRUE)
  e$monitora_v315_desenhar_pdf <- function(...) stop("Falha simulada de dispositivo.")
  stopifnot(erro(aferir("obrigatorio", png)), identical(anterior, c(sha(png), sha(pdf))))
  auto <- file.path(pasta, "auto.png")
  aviso <- FALSE
  gravado <- withCallingHandlers(aferir("auto", auto), warning = function(w) {
    if (grepl("Falha simulada", conditionMessage(w), fixed = TRUE)) {
      aviso <<- TRUE
      invokeRestart("muffleWarning")
    }
  })
  stopifnot(aviso, identical(gravado, referencia), !file.exists(e$monitora_v315_caminho_pdf(auto)))
  stopifnot(erro(aferir("desligado", png)), identical(anterior, c(sha(png), sha(pdf))))
  stopifnot(erro(aferir("invalido", png)), identical(anterior, c(sha(png), sha(pdf))))
  stopifnot(!any(grepl("^(graf_|ev_backup_)", list.files(pasta, recursive = TRUE, include.dirs = TRUE))))
  cat("PASS vetores, símbolos, PNG, pasta de painel, preservação da semente, dispositivo, modos e falha simulada.\n")
}
testar()

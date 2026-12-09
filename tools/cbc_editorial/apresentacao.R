# Regras de apresentação das revisões CBC. Os produtos analíticos são mantidos.
monitora_cbc_legenda_mapa_fogo <- function(arquivo) {
  nome <- basename(arquivo)
  simbolo <- switch(nome,
    fogo_sentinel_historico_geral.png = "Círculo: histórico geral.",
    fogo_sentinel_historico_incendio.png = "Triângulo: incêndio.",
    fogo_sentinel_historico_prescrita.png = "Quadrado: queima prescrita.",
    if (grepl("^fogo_sentinel_detalhe_[0-9]+[.]png$", nome))
      "Círculo: histórico geral."
  )
  prefixo <- paste0("Histórico cartográfico por UA sobre a base orbital disponível — ",
    monitora_v30_rotulo_mapa(arquivo), ".")
  if (is.null(simbolo)) return(prefixo)
  modalidade <- nome %in% c("fogo_sentinel_historico_incendio.png",
    "fogo_sentinel_historico_prescrita.png")
  paste(prefixo, simbolo,
    "As cores indicam o número de anos distintos com registro cartográfico no recorte. Zero indica ausência de registro no recorte.",
    "O ano parcial fica fora dos totais. Cinza, quando presente, indica contagem indeterminada.",
    if (modalidade) paste(
      "A comparação por modalidade usa as camadas anuais completas disponíveis a partir de 2020.",
      "Uma UA pode ter registro de mais de uma modalidade no mesmo ano."
    ) else ""
  ) |> trimws()
}

monitora_cbc_hipoteses_fogo_documento <- function(hipoteses) {
  motivo <- unique(as.character(hipoteses$Motivo))
  campos <- c("Hipotese", "Teste", "Situacao", "Motivo", "Formacao", "Indicador", "Modalidade")
  sem_estrato <- function(coluna) all(!is.na(coluna) & coluna == "—")
  if (nrow(hipoteses) && all(campos %in% names(hipoteses)) &&
      all(hipoteses$Situacao %in% "NE — não estimável") &&
      length(motivo) == 1L && !is.na(motivo) && nzchar(trimws(motivo)) &&
      all(!is.na(hipoteses$Teste) & nzchar(hipoteses$Teste)) &&
      sem_estrato(hipoteses$Formacao) && sem_estrato(hipoteses$Indicador) &&
      sem_estrato(hipoteses$Modalidade)) {
    testes <- paste0(hipoteses$Hipotese, " (", hipoteses$Teste, ")")
    return(paste0("Hipóteses previstas. ", paste(testes, collapse = ", "),
      ". Todos os testes ficaram não estimáveis. Motivo registrado. ", motivo,
      " O quadro completo está em fogo_hipoteses_e_decisoes.csv."))
  }
  monitora_relatorios_analiticos_kable(monitora_v30_rotulos_fogo(hipoteses), id = "fogo-hipoteses")
}

monitora_cbc_legenda_simbolos <- function(auditoria, id) {
  nomes <- c("plot_id", "rotulo_estatistico", "simbolo_composicao_plotado")
  if (!all(nomes %in% names(auditoria))) return("")
  exibidos <- auditoria$plot_id %in% id
  tem <- function(coluna) any(!is.na(coluna) & nzchar(coluna))
  categoria <- tem(auditoria$rotulo_estatistico[exibidos])
  conjunto <- tem(auditoria$simbolo_composicao_plotado[exibidos])
  if (categoria && conjunto)
    return(" Os símbolos indicam as comparações temporais por categoria e a análise conjunta da composição.")
  if (categoria) return(" Os símbolos indicam as comparações temporais por categoria.")
  if (conjunto) return(" Os símbolos indicam a análise conjunta da composição.")
  ""
}

monitora_cbc_continuidade_resumir <- function(anos, continuidade, esforco) {
  length(anos) == 1L && nrow(continuidade) == 1L &&
    continuidade[["Classe de continuidade"]] %in% "Amostrada em todas as campanhas" &&
    isTRUE(continuidade$UAs == esforco)
}


monitora_cbc_tabela_continuidade <- function(continuidade, anos) {
  anos <- sort(unique(anos))
  n <- continuidade$n_anos_amostrados
  campanhas_desde_entrada <- length(anos) - match(continuidade$primeiro_ano, anos) + 1L
  classe <- data.table::fcase(
    n == length(anos), "Amostrada em todas as campanhas",
    n == 1L, "Amostrada em uma campanha",
    n == campanhas_desde_entrada, "Entrada posterior e amostragem em todas as campanhas desde a entrada",
    default = "Pelo menos uma campanha ausente após a entrada"
  )
  tabela <- data.table::data.table(`Classe de continuidade` = classe)
  tabela[, .(UAs = .N), by = `Classe de continuidade`]
}
